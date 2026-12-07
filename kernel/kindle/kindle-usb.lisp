;;;; kindle-usb.lisp -- touch and a keyboard for the Kindle's simulator: an EHCI host on each of the
;;;; i.MX's two ChipIdea USB controllers, one HID device on each.
;;;;
;;;; QEMU's sabrelite has no touch controller; what Linux finds there, given `-device
;;;; usb-tablet,bus=usb-bus.0 -device usb-kbd,bus=usb-bus.1`, is a QEMU USB Tablet (absolute X and
;;;; Y, 0..#x7FFF, and buttons) on the first ChipIdea controller (#x02184000) and a USB keyboard on
;;;; the second (#x02184200), each alone on its controller's one port, full speed.  This is that,
;;;; bare: the tablet's button and position become taps for the desk (kindle-keys.lisp's keyboard),
;;;; the keyboard's keys characters for the REPL.  The Kindle's own touch is an I2C chip; this is
;;;; the simulator's stand-in, as it is Linux's there.
;;;;
;;;; EHCI, minimally (the EHCI 1.0 specification; the ChipIdea core's capability registers at
;;;; +#x100, its operational registers at +#x140, USBMODE at +#x1A8):
;;;;   - per controller one control QH (the asynchronous list's head, linked to itself) and one
;;;;     interrupt QH, every entry of a 1024-frame periodic list pointing at it;
;;;;   - control transfers as SETUP / DATA / STATUS qTDs hung on the control QH, waited for;
;;;;   - the interrupt endpoint as one qTD, re-armed after each report.
;;;; Descriptors, buffers and lists live in RAM the stub maps uncached at +KBU-VA+ (PA +KBU-PA+, the
;;;; board's :LOW-MAPS), so the controller's DMA and the CPU agree without cache maintenance.
;;;; Registers go through %MMIO-WRITE32 / %MMIO-READ32 (one 32-bit access each).  USBINTR's UI bit
;;;; makes each completed report an interrupt (IDs 75 and 72 at the GIC: imx6q-sabrelite.dtb), which
;;;; wakes the desk's WFI like a UART byte.
;;;;
;;;; Built after kindle-epdc.lisp (KB-REG-*) and kindle-keys.lisp, before kindle-bare.lisp, which
;;;; calls KBU-INIT, KBU-POLL, and takes characters from *KBU-CHARS* and taps through KD-TAP-*.

(defconstant +kbu-va+ #x0ED00000 "1 MB of DMA memory: VA.")
(defconstant +kbu-pa+ #x9FB00000 "... and its PA (top 16 MB of RAM, past the EPDC's buffers).")
(defconstant +kbu-regs+ (+ #x0EE00000 #x84000) "VA of the first controller (PA #x02184000, AIPS-2).")
(defconstant +kbu-irqs+ '(75 72) "The controllers' interrupts (GIC IDs: SPI 43 and 40).")

(defvar *kbu* nil "Per controller: a vector (KIND ADDR EPS MPS0 EP MPS ARMED LAST) or NIL.")
(defvar *kbu-chars* '() "Characters the USB keyboard typed, oldest first.")
(defvar *kbu-taps* '() "Tablet events, oldest first: (:down x y) or (:up).")
(defvar *kbu-log* '() "What enumeration found, for the console.")

;;; ---- memory -------------------------------------------------------------------
(defun kbu-base (c) (* c #x8000))
(defun kbu-va (c off) (+ +kbu-va+ (kbu-base c) off))
(defun kbu-pa (c off) (+ +kbu-pa+ (kbu-base c) off))
(defconstant +kbu-framelist+ #x0000)
(defconstant +kbu-cqh+ #x1000) (defconstant +kbu-iqh+ #x1040)
(defconstant +kbu-td0+ #x1080) (defconstant +kbu-td1+ #x10A0) (defconstant +kbu-td2+ #x10C0)
(defconstant +kbu-itd+ #x10E0)
(defconstant +kbu-setup+ #x1100) (defconstant +kbu-data+ #x1200) (defconstant +kbu-report+ #x1400)

(defun kbu-put (addr v)
  "A descriptor word into RAM, high half first: a qTD's Active bit is in the low half, and the
   controller must not see it before the byte count and toggle beside it."
  (setf (mem-ref (+ addr 2) :u16) (logand (ash v -16) #xFFFF)
        (mem-ref addr :u16) (logand v #xFFFF)))
(defun kbu-get (addr) (+ (mem-ref addr :u16) (* 65536 (mem-ref (+ addr 2) :u16))))

;;; ---- registers ----------------------------------------------------------------
(defun kbu-reg (c off) (+ +kbu-regs+ (* c #x200) off))
(defun kbu-r (c off) (%mmio-read32 (kbu-reg c off)))
(defun kbu-w (c off v) (%mmio-write32 (kbu-reg c off) v))
(defconstant +kbu-usbcmd+ #x140) (defconstant +kbu-usbsts+ #x144) (defconstant +kbu-usbintr+ #x148)
(defconstant +kbu-periodic+ #x154) (defconstant +kbu-async+ #x158) (defconstant +kbu-configflag+ #x180)
(defconstant +kbu-portsc+ #x184) (defconstant +kbu-usbmode+ #x1A8)

(defun kbu-wait-ms (ms)
  (let ((end (+ (get-internal-real-time) (floor (* ms internal-time-units-per-second) 1000))))
    (loop (when (>= (get-internal-real-time) end) (return)))))

(defun kbu-until (test ms)
  "TEST until true or MS milliseconds: T or NIL."
  (let ((end (+ (get-internal-real-time) (floor (* ms internal-time-units-per-second) 1000))))
    (loop (when (funcall test) (return t))
          (when (>= (get-internal-real-time) end) (return nil)))))

;;; ---- the controller -------------------------------------------------------------
(defun kbu-controller-init (c)
  "Reset controller C into host mode, its lists in place, running.  T, or NIL if it would not."
  (kbu-w c +kbu-usbcmd+ 0)
  (kbu-until (lambda () (logbitp 12 (kbu-r c +kbu-usbsts+))) 100)          ; HCHalted
  (kbu-w c +kbu-usbcmd+ 2)                                                ; HCRESET
  (unless (kbu-until (lambda () (not (logbitp 1 (kbu-r c +kbu-usbcmd+)))) 200)
    (return-from kbu-controller-init nil))
  (kbu-w c +kbu-usbmode+ 3)                                               ; host
  ;; the lists: the control QH, the async head, linked to itself; the interrupt QH under every
  ;; frame of the periodic list, linking nowhere
  (dotimes (i 64) (kbu-put (kbu-va c (+ +kbu-cqh+ (* 4 i))) 0))
  (kbu-put (kbu-va c +kbu-cqh+) (logior (kbu-pa c +kbu-cqh+) 2))          ; horizontal link: QH
  (kbu-put (kbu-va c (+ +kbu-cqh+ 4)) (ash 1 15))                         ; H: the list's head
  (kbu-put (kbu-va c (+ +kbu-cqh+ 16)) 1)                                 ; overlay next: T
  (kbu-put (kbu-va c (+ +kbu-cqh+ 20)) 1)
  (kbu-put (kbu-va c +kbu-iqh+) 1)                                        ; link: T
  (kbu-put (kbu-va c (+ +kbu-iqh+ 16)) 1)
  (kbu-put (kbu-va c (+ +kbu-iqh+ 20)) 1)
  (dotimes (f 1024) (kbu-put (kbu-va c (+ +kbu-framelist+ (* 4 f))) (logior (kbu-pa c +kbu-iqh+) 2)))
  (kbu-w c +kbu-periodic+ (kbu-pa c +kbu-framelist+))
  (kbu-w c +kbu-async+ (kbu-pa c +kbu-cqh+))
  (kbu-w c +kbu-usbintr+ 0)
  ;; run: RS, the periodic and async schedules, interrupts at most every microframe
  (kbu-w c +kbu-usbcmd+ (logior #x10000 #x20 #x10 1))
  (kbu-w c +kbu-configflag+ 1)
  (kbu-until (lambda () (not (logbitp 12 (kbu-r c +kbu-usbsts+)))) 100))

(defun kbu-port-reset (c)
  "Power and reset controller C's port; its device's speed as an EHCI EPS (0 full, 1 low, 2 high),
   or NIL with nothing attached."
  (let ((ps (kbu-r c +kbu-portsc+)))
    (unless (logbitp 12 ps) (kbu-w c +kbu-portsc+ (logior (logand ps (lognot #x2A)) #x1000))))  ; PP
  (unless (kbu-until (lambda () (logbitp 0 (kbu-r c +kbu-portsc+))) 500)                      ; CCS
    (return-from kbu-port-reset nil))
  (kbu-w c +kbu-portsc+ (logior (logand (kbu-r c +kbu-portsc+) (lognot #x2E)) #x100))        ; PR
  (kbu-wait-ms 50)
  (kbu-w c +kbu-portsc+ (logand (kbu-r c +kbu-portsc+) (lognot #x12E)))                      ; PR off
  (kbu-until (lambda () (let ((p (kbu-r c +kbu-portsc+))) (and (not (logbitp 8 p)) (logbitp 2 p)))) 200)
  (kbu-wait-ms 20)
  ;; PSPD (27:26): 0 full, 1 low, 2 high -- EPS's own numbering
  (ldb (byte 2 26) (kbu-r c +kbu-portsc+)))

;;; ---- control transfers ------------------------------------------------------------
(defun kbu-td (c off next pid bytes toggle ioc buf-off)
  (let ((a (kbu-va c off)))
    (kbu-put a (if next (kbu-pa c next) 1))
    (kbu-put (+ a 4) 1)
    (kbu-put (+ a 12) (if buf-off (kbu-pa c buf-off) 0))
    (dotimes (i 4) (kbu-put (+ a 16 (* 4 i)) 0))
    (kbu-put (+ a 8) (logior (if toggle #x80000000 0) (ash bytes 16) (if ioc #x8000 0)
                             (ash 3 10) (ash pid 8) #x80))))               ; CERR 3, Active

(defun kbu-td-status (c off) (logand (kbu-get (kbu-va c (+ off 8))) #xFF))

(defun kbu-control (c addr eps mps0 rtype req value index len)
  "One control transfer on controller C: the 8-byte setup, LEN bytes of data (IN when RTYPE's bit
   7 is set) through the data buffer.  T when it completed without error."
  (let ((s (kbu-va c +kbu-setup+)) (in (logbitp 7 rtype)))
    (setf (mem-ref s :u8) rtype (mem-ref (+ s 1) :u8) req
          (mem-ref (+ s 2) :u8) (logand value #xFF) (mem-ref (+ s 3) :u8) (ash value -8)
          (mem-ref (+ s 4) :u8) (logand index #xFF) (mem-ref (+ s 5) :u8) (ash index -8)
          (mem-ref (+ s 6) :u8) (logand len #xFF) (mem-ref (+ s 7) :u8) (ash len -8))
    ;; status: the opposite direction, toggle 1, interrupt on completion
    (kbu-td c +kbu-td2+ nil (if (and in (> len 0)) 0 1) 0 t t nil)
    (when (> len 0) (kbu-td c +kbu-td1+ +kbu-td2+ (if in 1 0) len t nil +kbu-data+))
    (kbu-td c +kbu-td0+ (if (> len 0) +kbu-td1+ +kbu-td2+) 2 8 nil nil +kbu-setup+)
    ;; the control QH: this device, endpoint 0; DTC (the qTDs carry the toggles); C for a
    ;; full- or low-speed control endpoint; the overlay pointed at the SETUP qTD
    (let ((q (kbu-va c +kbu-cqh+)))
      (kbu-put (+ q 4) (logior addr (ash eps 12) (ash 1 14) (ash 1 15) (ash mps0 16)
                               (if (= eps 2) 0 (ash 1 27))))
      (kbu-put (+ q 8) (ash 1 30))
      (kbu-put (+ q 12) 0)
      (kbu-put (+ q 24) 0)                                                 ; overlay token
      (kbu-put (+ q 20) 1)
      (kbu-put (+ q 16) (kbu-pa c +kbu-td0+)))                             ; overlay next: go
    (and (kbu-until (lambda () (not (logbitp 7 (kbu-td-status c +kbu-td2+)))) 1000)
         (zerop (logand (logior (kbu-td-status c +kbu-td0+) (kbu-td-status c +kbu-td1+)
                                (kbu-td-status c +kbu-td2+))
                        #x7C)))))

(defun kbu-data (c i) (mem-ref (kbu-va c (+ +kbu-data+ i)) :u8))

;;; ---- enumeration and the interrupt endpoint ---------------------------------------
(defun kbu-arm (c)
  "The interrupt endpoint's qTD, active again, and the interrupt QH pointed at it."
  (let ((st (aref *kbu* c)))
    (kbu-td c +kbu-itd+ nil 1 (aref st 5) nil t +kbu-report+)
    (let ((q (kbu-va c +kbu-iqh+)))
      (when (logbitp 6 (kbu-get (+ q 24))) (kbu-put (+ q 24) 0))           ; halted: clear
      (kbu-put (+ q 16) (kbu-pa c +kbu-itd+)))))

(defun kbu-enumerate (c)
  "The device on controller C's port, addressed (as 1), configured, its HID interrupt endpoint
   polled.  T, with *KBU*'s slot filled; NIL, and why on *KBU-LOG*."
  (let ((eps (kbu-port-reset c)))
    (unless eps (push (format nil "usb~D: nothing on the port" c) *kbu-log*)
            (return-from kbu-enumerate nil))
    (flet ((fail (what) (push (format nil "usb~D: ~A failed" c what) *kbu-log*)
                        (return-from kbu-enumerate nil)))
      (unless (kbu-control c 0 eps 8 #x80 6 #x100 0 8) (fail "GET_DESCRIPTOR (device)"))
      (let ((mps0 (max 8 (kbu-data c 7))))
        (unless (kbu-control c 0 eps mps0 0 5 1 0 0) (fail "SET_ADDRESS"))
        (kbu-wait-ms 5)
        (unless (kbu-control c 1 eps mps0 #x80 6 #x200 0 9) (fail "GET_DESCRIPTOR (configuration)"))
        (let ((total (min 255 (+ (kbu-data c 2) (* 256 (kbu-data c 3))))))
          (unless (kbu-control c 1 eps mps0 #x80 6 #x200 0 total) (fail "GET_DESCRIPTOR (all)"))
          (let ((cfg (kbu-data c 5)) (iface nil) (proto 0) (ep nil) (mps 8) (i 0))
            ;; the first HID interface and its interrupt-IN endpoint
            (loop while (< i total)
                  do (let ((len (kbu-data c i)) (type (kbu-data c (+ i 1))))
                       (when (zerop len) (return))
                       (cond ((and (= type 4) (null ep))
                              (if (= (kbu-data c (+ i 5)) 3)
                                  (setq iface (kbu-data c (+ i 2)) proto (kbu-data c (+ i 7)))
                                  (setq iface nil)))
                             ((and (= type 5) iface (null ep)
                                   (logbitp 7 (kbu-data c (+ i 2)))
                                   (= (logand (kbu-data c (+ i 3)) 3) 3))
                              (setq ep (logand (kbu-data c (+ i 2)) 15)
                                    mps (+ (kbu-data c (+ i 4)) (* 256 (logand (kbu-data c (+ i 5)) 7))))))
                       (incf i len)))
            (unless ep (fail "finding a HID interrupt endpoint"))
            (unless (kbu-control c 1 eps mps0 0 9 cfg 0 0) (fail "SET_CONFIGURATION"))
            (kbu-control c 1 eps mps0 #x21 #x0A 0 iface 0)                  ; SET_IDLE: changes only
            (when (= proto 1) (kbu-control c 1 eps mps0 #x21 #x0B 0 iface 0)) ; keyboard: boot protocol
            (setf (aref *kbu* c) (vector (if (= proto 1) :keyboard :tablet) 1 eps mps0 ep mps nil 0))
            ;; the interrupt QH: endpoint EP, the toggle kept in the QH; S-mask microframe 0 and,
            ;; for a full- or low-speed device, its complete-splits (C-mask 2-4)
            (let ((q (kbu-va c +kbu-iqh+)))
              (kbu-put (+ q 4) (logior 1 (ash ep 8) (ash eps 12) (ash mps 16)))
              (kbu-put (+ q 8) (logior (ash 1 30) 1 (if (= eps 2) 0 (ash #x1C 8))))
              (kbu-put (+ q 24) 0))
            (kbu-arm c)
            (push (format nil "usb~D: ~(~A~), endpoint ~D, ~D-byte reports"
                          c (aref (aref *kbu* c) 0) ep mps)
                  *kbu-log*)
            t))))))

(defun kbu-init ()
  "Both controllers up, their devices enumerated, completions as interrupts.  The number found."
  (setq *kbu* (vector nil nil) *kbu-chars* '() *kbu-taps* '() *kbu-log* '())
  ;; CCM: the USB controllers' clock (CCGR6, usboh3: bits 1:0) on
  (%mmio-write32 (+ #x0E0C4000 #x80) (logior (%mmio-read32 (+ #x0E0C4000 #x80)) 3))
  (let ((n 0))
    (dotimes (c 2 n)
      (if (not (kbu-controller-init c))
          (push (format nil "usb~D: the controller did not reset" c) *kbu-log*)
          (when (kbu-enumerate c)
            (incf n)
            (kbu-w c +kbu-usbsts+ #x3F)                                    ; clear
            (kbu-w c +kbu-usbintr+ 3)                                      ; UI, UEI
            (kb-gic-enable (nth c +kbu-irqs+)))))))

;;; ---- reports ------------------------------------------------------------------------
(defun kbu-usage-char (u shift)
  "A boot keyboard's usage U as a character code, or NIL (net/usb-hid-split.lisp's HID-USAGE-CHAR,
   the characters a REPL types)."
  (cond ((<= 4 u 29) (+ u (if shift 61 93)))
        ((<= 30 u 39) (if shift
                          (case u (30 33) (31 64) (32 35) (33 36) (34 37) (35 94) (36 38) (37 42) (38 40) (t 41))
                          (if (= u 39) 48 (+ u 19))))
        ((= u 40) 10) ((= u 42) 127) ((= u 43) 9) ((= u 44) 32)
        ((<= 45 u 56) (if shift
                          (case u (45 95) (46 43) (47 123) (48 125) (49 124) (50 126) (51 58) (52 34)
                                  (53 126) (54 60) (55 62) (t 63))
                          (case u (45 45) (46 61) (47 91) (48 93) (49 92) (50 35) (51 59) (52 39)
                                  (53 96) (54 44) (55 46) (t 47))))
        (t nil)))

(defun kbu-report (c st)
  (let ((b (lambda (i) (mem-ref (kbu-va c (+ +kbu-report+ i)) :u8))))
    (if (eq (aref st 0) :keyboard)
        ;; boot report: modifiers, reserved, six keys -- a key typed is one not in the last report
        (let ((shift (logtest (funcall b 0) #x22)) (last (aref st 6)) (now '()))
          (loop for i from 2 below 8
                do (let ((u (funcall b i)))
                     (when (> u 3)
                       (push u now)
                       (unless (member u last)
                         (let ((ch (kbu-usage-char u shift)))
                           (when ch (setq *kbu-chars* (append *kbu-chars* (list ch)))))))))
          (setf (aref st 6) now))
        ;; QEMU's tablet: buttons, X (16 bits), Y (16 bits), wheel -- X and Y 0..#x7FFF
        (let* ((buttons (funcall b 0))
               (x (floor (* (+ (funcall b 1) (* 256 (funcall b 2))) *kd-w*) #x8000))
               (y (floor (* (+ (funcall b 3) (* 256 (funcall b 4))) *kd-h*) #x8000))
               (was (aref st 7)) (down (logbitp 0 buttons)))
          (cond ((and down (not (logbitp 0 was)))
                 (setq *kbu-taps* (append *kbu-taps* (list (list :down x y)))))
                ((and (not down) (logbitp 0 was))
                 (setq *kbu-taps* (append *kbu-taps* (list (list :up))))))
          (setf (aref st 7) buttons)))))

(defun kbu-poll ()
  "Collect what the devices reported (characters onto *KBU-CHARS*, taps onto *KBU-TAPS*), re-arm,
   and clear the controllers' interrupts."
  (when *kbu*
    (dotimes (c 2)
      (let ((st (aref *kbu* c)))
        (when st
          (let ((s (kbu-td-status c +kbu-itd+)))
            (unless (logbitp 7 s)                                        ; no longer Active
              (when (zerop (logand s #x7C)) (kbu-report c st))
              (kbu-arm c)))
          (kbu-w c +kbu-usbsts+ #x3F))))))
