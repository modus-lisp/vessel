;;;; pc-uhci.lisp -- USB keyboards and mice on UHCI controllers (x64 desk).
;;;;
;;;; WHERE UHCI IS.  Intel's full- and low-speed USB through the ICH10 (to 2009) and in VIA's
;;;; chipsets: the companions of an EHCI without Intel's rate-matching hub, two ports each.  The
;;;; Core 2 Macs (2006-2009) and most PCs of those years have their keyboard on one.  An EHCI beside
;;;; it owns every port until it hands one to its companion (t420-usb.lisp releases a port whose
;;;; device is not high speed), so the EHCI controllers are taken first.
;;;;
;;;; THE CONTROLLER (UHCI 1.1).  Its registers are I/O ports at BAR 4, which the image's IO-IN-*
;;;; and IO-OUT-* cannot reach: their port is a constant.  So four routines of machine code in a
;;;; page of the JIT's exec arena (as t420-x64.lisp's blit), their arguments in the block at
;;;; #x0F4FF080 -- +0 port, +4 value, +12 the value read.  The schedule is a 1024-entry frame list,
;;;; every entry -> eight keyboards' and mice's QHs -> the control QH; a QH's element is the
;;;; first TD of its queue, and the controller moves it along as TDs complete.  Polled.
;;;;
;;;; MEMORY.  Each controller has 16 KB of the xHCI block (pc-xhci.lisp, #x0F400000) after the
;;;; OHCI controllers': +#x60000 + 16 KB * k, eight at most.  RAM is identity-mapped (VA = PA).
;;;;   +#x0000 frame list    +#x1020 control QH    +#x1200 control TDs (140 x 16 bytes)
;;;;   +#x1C00 setup packet  +#x2000 control data (4 KB)
;;;;   +#x3000 / +#x3100 / +#x3400 the keyboards' and mice's QHs, TDs and reports

(in-package :cl-user)

(defvar *pu-ctls* nil
  "The UHCI controllers taken: plists (:bdf :io :area :ports :devices :hid :next :toggle :reports :errors).")
(defvar *pu-log* nil "What bring-up said, newest first.")

(defun %pu-say (fmt &rest args)
  (let ((s (apply #'format nil fmt args)))
    (push s *pu-log*)
    (when (fboundp 't4-log) (funcall 't4-log "uhci: ~A" s))
    s))

;;; ---- port I/O at a port only known at run time -----------------------------------------------
;;;   push rdx; push rbx; mov ebx,0x0F4FF080; mov edx,[rbx]; <op>; pop rbx; pop rdx; xor eax,eax; ret
;;; with <op>: in16 xor eax,eax; in ax,dx; mov [rbx+12],eax   in32 in eax,dx; mov [rbx+12],eax
;;;            out16 mov eax,[rbx+4]; out dx,ax               out32 mov eax,[rbx+4]; out dx,eax
(defparameter *pu-io-code*
  (flet ((wrap (op) (append '(#x52 #x53 #xBB #x80 #xF0 #x4F #x0F #x8B #x13) op '(#x5B #x5A #x31 #xC0 #xC3))))
    (list (wrap '(#x31 #xC0 #x66 #xED #x89 #x43 #x0C))
          (wrap '(#xED #x89 #x43 #x0C))
          (wrap '(#x8B #x43 #x04 #x66 #xEF))
          (wrap '(#x8B #x43 #x04 #xEF)))))
(defvar *pu-io* nil "The four routines: in16 in32 out16 out32.")
(defun %pu-io (i)
  (aref (or *pu-io* (setq *pu-io* (map 'vector #'%t4x-install-code *pu-io-code*))) i))
(defun %pu-in16 (port)
  (setf (mem-ref #x0F4FF080 :u32) port) (funcall (%pu-io 0)) (logand (mem-ref #x0F4FF08C :u32) #xFFFF))
(defun %pu-in32 (port)
  (setf (mem-ref #x0F4FF080 :u32) port) (funcall (%pu-io 1)) (mem-ref #x0F4FF08C :u32))
(defun %pu-out16 (port v)
  (setf (mem-ref #x0F4FF080 :u32) port (mem-ref #x0F4FF084 :u32) (logand v #xFFFF)) (funcall (%pu-io 2)))
(defun %pu-out32 (port v)
  (setf (mem-ref #x0F4FF080 :u32) port (mem-ref #x0F4FF084 :u32) (logand v #xFFFFFFFF)) (funcall (%pu-io 3)))

;;; ---- words -------------------------------------------------------------------------------------
(defun %pu-w (a v) (modus-int::%mmio-write32 a (logand v #xFFFFFFFF)))
(defun %pu-r (a) (modus-int::%mmio-read32 a))
(defun %pu-clear (a bytes) (loop for o from 0 below bytes by 4 do (%pu-w (+ a o) 0)))
(defun %pu-byte (a i) (mem-ref (+ a i) :u8))
(defun %pu-u16 (a i) (logior (%pu-byte a i) (ash (%pu-byte a (+ i 1)) 8)))
(defun %pu-sleep (ms) (modus-int::%sleep-ms ms))
(defun %pu-wait (pred ms)
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (when (funcall pred) (return t))
          (when (> (get-internal-real-time) end) (return nil)))))

(defun %pu-reg (c off) (+ (getf c :io) off))
(defun %pu-portsc (c p) (%pu-reg c (+ #x10 (* 2 (- p 1)))))
(defun %pu-at (c off) (+ (getf c :area) off))
(defun %pu-frames (c) (%pu-at c #x0000))
(defun %pu-int-qh (c k) (%pu-at c (+ #x3000 (* k #x10))))
(defun %pu-ctl-qh (c) (%pu-at c #x1020))
(defun %pu-int-td (c k) (%pu-at c (+ #x3100 (* k #x20))))
(defun %pu-ctl-td (c i) (%pu-at c (+ #x1200 (* i #x10))))
(defun %pu-setup (c) (%pu-at c #x1C00))
(defun %pu-report-buf (c k) (%pu-at c (+ #x3400 (* k #x40))))
(defun %pu-data (c) (%pu-at c #x2000))

;;; ---- finding and taking ------------------------------------------------------------------------
(defun %pu-find ()
  "Every UHCI controller on the PCI bus: (bus dev fn) each."
  (let ((out nil))
    (dotimes (bus 256)
      (dotimes (dev 32)
        (let ((id0 (modus-int::pci-config-read bus dev 0 0)))
          (unless (= (logand id0 #xFFFF) #xFFFF)
            (let ((fns (if (logbitp 23 (modus-int::pci-config-read bus dev 0 #xC)) 8 1)))
              (dotimes (fn fns)
                (let ((id (modus-int::pci-config-read bus dev fn 0)))
                  (when (and (/= (logand id #xFFFF) #xFFFF)
                             (= (ash (modus-int::pci-config-read bus dev fn 8) -8) #x0C0300))
                    (push (list bus dev fn) out)))))))))
    (nreverse out)))

(defun %pu-take (bus dev fn k)
  "Take the UHCI controller at BUS:DEV.FN from the firmware, reset it, run its frame list.  Its
   plist, or NIL."
  ;; legacy keyboard emulation and its SMIs off (LEGSUP: the write-1-to-clear bits, as Linux)
  (modus-int::pci-config-write bus dev fn #xC0 #x8F00)
  (modus-int::pci-config-write bus dev fn 4 (logior (modus-int::pci-config-read bus dev fn 4) 5))
  (let* ((io (logand (modus-int::pci-config-read bus dev fn #x20) #xFFE0))
         (c (list :bdf (list bus dev fn) :io io :area (+ #x0F460000 (* k #x4000)) :devices nil
                  :hid (%t4u-no-hid) :lost nil :next 1 :toggle (%t4u-counts)
                  :reports (%t4u-counts) :errors (%t4u-counts))))
    (when (zerop io) (%pu-say "~X:~X.~X has no I/O ports" bus dev fn) (return-from %pu-take nil))
    (%pu-out16 (%pu-reg c 0) 0)                           ; stop
    (%pu-wait (lambda () (logbitp 5 (%pu-in16 (%pu-reg c 2)))) 50)
    (%pu-out16 (%pu-reg c 0) 4) (%pu-sleep 50) (%pu-out16 (%pu-reg c 0) 0) (%pu-sleep 10)   ; GRESET
    (%pu-out16 (%pu-reg c 0) 2)                           ; HCRESET
    (unless (%pu-wait (lambda () (not (logbitp 1 (%pu-in16 (%pu-reg c 0))))) 50)
      (%pu-say "~X:~X.~X: reset did not finish" bus dev fn) (return-from %pu-take nil))
    ;; the schedule: every frame -> the keyboards' and mice's QHs -> control QH, all empty
    (%pu-clear (getf c :area) #x4000)
    (%pu-w (%pu-ctl-qh c) 1) (%pu-w (+ (%pu-ctl-qh c) 4) 1)
    (dotimes (k *t4u-hids*)
      (%pu-w (%pu-int-qh c k) (logior (if (= k (- *t4u-hids* 1)) (%pu-ctl-qh c) (%pu-int-qh c (+ k 1))) 2))
      (%pu-w (+ (%pu-int-qh c k) 4) 1))
    (dotimes (i 1024) (%pu-w (+ (%pu-frames c) (* 4 i)) (logior (%pu-int-qh c 0) 2)))
    (%pu-out16 (%pu-reg c 4) 0)                           ; no interrupts: polled
    (%pu-out16 (%pu-reg c 6) 0)
    (%pu-out32 (%pu-reg c 8) (%pu-frames c))
    (%pu-out16 (%pu-reg c 2) #x3F)
    (%pu-out16 (%pu-reg c 0) #xC1)                        ; run, configured, 64-byte packets
    ;; its ports: bit 7 always reads 1 on a port that is there
    (setf (getf c :ports)
          (loop for p from 1 to 7
                for v = (%pu-in16 (%pu-portsc c p))
                while (and (logbitp 7 v) (/= v #xFFFF))
                count t))
    (%pu-say "took ~X:~X.~X (~8,'0X) at port ~X, ~D ports" bus dev fn
             (modus-int::pci-config-read bus dev fn 0) io (getf c :ports))
    c))

;;; ---- control transfers -------------------------------------------------------------------------
(defun %pu-status (low &key spd) (logior (ash 1 23) (ash 3 27) (if low (ash 1 26) 0) (if spd (ash 1 29) 0)))
(defun %pu-token (pid addr ep toggle len)
  (logior pid (ash addr 8) (ash ep 15) (ash toggle 19) (ash (logand (- len 1) #x7FF) 21)))
(defun %pu-done-p (td) (not (logbitp 23 (%pu-r (+ td 4)))))
(defun %pu-error-p (td) (/= 0 (logand (%pu-r (+ td 4)) #x760000)))   ; stall, buffer, babble, CRC/timeout, bitstuff
(defun %pu-actlen (td) (logand (+ (logand (%pu-r (+ td 4)) #x7FF) 1) #x7FF))

(defun %pu-control (c dev rtype req value index len)
  "A control transfer to DEV (:addr :low :mps0), data in or out of (%PU-DATA C): the bytes
   moved, or NIL."
  (let* ((qh (%pu-ctl-qh c)) (setup (%pu-setup c)) (data (%pu-data c)) (in (logbitp 7 rtype))
         (addr (getf dev :addr)) (low (getf dev :low)) (mps (or (getf dev :mps0) 8))
         (tds nil) (n 0))
    (%pu-w (+ qh 4) 1)                                    ; the queue emptied first
    (%pu-sleep 1)
    (%pu-w setup (logior rtype (ash req 8) (ash value 16)))
    (%pu-w (+ setup 4) (logior index (ash len 16)))
    (flet ((td (status token buf)
             (let ((va (%pu-ctl-td c n)))
               (incf n)
               (%pu-w (+ va 4) status) (%pu-w (+ va 8) token) (%pu-w (+ va 12) buf)
               (push va tds)
               va)))
      (td (%pu-status low) (%pu-token #x2D addr 0 0 8) setup)
      (let ((toggle 1))
        (loop for off from 0 below len by mps
              while (< n 136)
              do (td (%pu-status low :spd in) (%pu-token (if in #x69 #xE1) addr 0 toggle (min mps (- len off)))
                     (+ data off))
                 (setq toggle (- 1 toggle))))
      (td (%pu-status low) (%pu-token (if (and in (plusp len)) #xE1 #x69) addr 0 1 0) 0))
    (setq tds (nreverse tds))
    ;; linked depth first, the last one terminating
    (loop for (a b) on tds do (%pu-w a (if b (logior b 4) 1)))
    (let ((status-td (car (last tds))))
      (%pu-w (+ qh 4) (first tds))
      (let ((ok (%pu-wait
                 (lambda ()
                   (or (%pu-done-p status-td)
                       (some (lambda (td) (and (%pu-done-p td) (%pu-error-p td))) tds)
                       ;; a short packet stopped the queue at a data TD: on to the status stage
                       (let ((at (logand (%pu-r (+ qh 4)) (lognot #xF))))
                         (when (and (/= at status-td) (member at tds) (%pu-done-p at)
                                    (not (%pu-error-p at)))
                           (%pu-w (+ qh 4) status-td))
                         nil)))
                 500)))
        (%pu-w (+ qh 4) 1)
        (cond ((not ok) nil)
              ((some (lambda (td) (and (%pu-done-p td) (%pu-error-p td))) tds) nil)
              ((not (%pu-done-p status-td)) nil)
              (t (loop for td in (butlast (rest tds)) when (%pu-done-p td) sum (%pu-actlen td))))))))

(defun %pu-get-descriptor (c dev type index len)
  (%pu-control c dev #x80 6 (logior (ash type 8) index) 0 len))

;;; ---- devices and hubs --------------------------------------------------------------------------
(defun %pu-address (c low where parent port)
  (let ((dev (list :addr 0 :low low :mps0 8 :where where :parent parent :port port :class 0 :hub-ports 0 :depth 0)))
    (unless (>= (or (%pu-get-descriptor c dev 1 0 8) 0) 8) (return-from %pu-address nil))
    (let ((mps0 (max 8 (%pu-byte (%pu-data c) 7))) (a (getf c :next)))
      (setf (getf dev :mps0) mps0)
      (unless (%pu-control c dev #x00 5 a 0 0) (return-from %pu-address nil))   ; SET_ADDRESS
      (%pu-sleep 5)
      (setf (getf c :next) (+ a 1) (getf dev :addr) a)
      (when (>= (or (%pu-get-descriptor c dev 1 0 18) 0) 18)
        (setf (getf dev :id) (logior (ash (%pu-u16 (%pu-data c) 8) 16) (%pu-u16 (%pu-data c) 10))
              (getf dev :class) (%pu-byte (%pu-data c) 4))
        (%pu-say "~A: ~8,'0X class ~D, ~:[full~;low~] speed, address ~D"
                 where (getf dev :id) (getf dev :class) low a)
        dev))))

(defun %pu-device (c low where depth parent port)
  "Address the device just reset on PORT of the hub at address PARENT (0: the root hub); walk or bind it."
  (let ((dev (ignore-errors (%pu-address c low where parent port))))
    (when dev
      (push dev (getf c :devices))
      (if (= (getf dev :class) 9)
          (ignore-errors (%pu-hub c dev depth))
          (ignore-errors (%pu-bind c dev))))))

(defun %pu-hub (c hub depth)
  "Configure HUB (full speed) and walk its ports."
  (when (>= depth 5) (return-from %pu-hub nil))
  (%pu-get-descriptor c hub 2 0 9)
  (%pu-control c hub #x00 9 (%pu-byte (%pu-data c) 5) 0 0)
  (unless (>= (or (%pu-control c hub #xA0 6 #x2900 0 9) 0) 7) (return-from %pu-hub nil))
  (let ((ports (%pu-byte (%pu-data c) 2)) (good (* 2 (%pu-byte (%pu-data c) 5))))
    (%pu-say "~A: a hub, ~D ports" (getf hub :where) ports)
    (loop for p from 1 to ports do (%pu-control c hub #x23 3 8 p 0))
    (%pu-sleep (+ good 100))
    (setf (getf hub :hub-ports) (min ports 15) (getf hub :depth) depth)
    (loop for p from 1 to (min ports 15)
          do (when (logbitp 0 (or (%pu-hub-status c hub p) 0)) (%pu-hub-port c hub p)))))

(defun %pu-hub-status (c hub p)
  "Port P of HUB: its status, and what changed << 16; or NIL."
  (when (eql (%pu-control c hub #xA3 0 0 p 4) 4)
    (logior (%pu-u16 (%pu-data c) 0) (ash (%pu-u16 (%pu-data c) 2) 16))))

(defun %pu-hub-port (c hub p)
  "Reset port P of HUB; address what is behind it."
  (%pu-control c hub #x23 3 4 p 0)                             ; PORT_RESET
  (%pu-wait (lambda () (logbitp 20 (or (%pu-hub-status c hub p) 0))) 500)
  (%pu-sleep 20)
  (let ((st (or (%pu-hub-status c hub p) 0)))
    (dolist (f '(20 16 17)) (%pu-control c hub #x23 1 f p 0))
    (when (logbitp 1 st)
      (%pu-device c (logbitp 9 st) (format nil "~A.~D" (getf hub :where) p) (+ (getf hub :depth) 1)
                  (getf hub :addr) p))))

(defun %pu-root-port (c p)
  "Reset root port P; address what is behind it."
  (let ((r (%pu-portsc c p)))
    (when (logbitp 0 (%pu-in16 r))
      (%pu-out16 r (ash 1 9)) (%pu-sleep 50)              ; reset
      (%pu-out16 r 0) (%pu-sleep 10)
      (%pu-out16 r (logior (ash 1 2) (ash 1 1) (ash 1 3))) ; enable, changes cleared
      (%pu-wait (lambda () (logbitp 2 (%pu-in16 r))) 50)
      (%pu-sleep 10)
      (when (logbitp 2 (%pu-in16 r))
        (%pu-device c (logbitp 8 (%pu-in16 r))
                    (format nil "~X:~X.~X port ~D" (first (getf c :bdf)) (second (getf c :bdf))
                            (third (getf c :bdf)) p)
                    0 0 p)))))

;;; ---- HID ---------------------------------------------------------------------------------------
(defun %pu-hid-scan (c dev)
  "DEV's boot keyboard / mouse interfaces: ((proto iface ep mps cfg) ...)."
  (when (>= (or (%pu-get-descriptor c dev 2 0 9) 0) 9)
    (let ((total (min 1024 (%pu-u16 (%pu-data c) 2))))
      (when (>= (or (%pu-get-descriptor c dev 2 0 total) 0) 9)
        (let ((b (%pu-data c)) (cfg (%pu-byte (%pu-data c) 5)) (pos 0) (iface nil) (proto 0) (out nil))
          (loop while (< pos total)
                do (let ((len (%pu-byte b pos)) (typ (%pu-byte b (+ pos 1))))
                     (when (zerop len) (return))
                     (cond ((= typ 4)
                            (if (and (= (%pu-byte b (+ pos 5)) 3) (= (%pu-byte b (+ pos 6)) 1)
                                     (member (%pu-byte b (+ pos 7)) '(1 2)))
                                (setq iface (%pu-byte b (+ pos 2)) proto (%pu-byte b (+ pos 7)))
                                (setq iface nil)))
                           ((and (= typ 5) iface (logbitp 7 (%pu-byte b (+ pos 2)))
                                 (= (logand (%pu-byte b (+ pos 3)) 3) 3))
                            (push (list proto iface (logand (%pu-byte b (+ pos 2)) #xF)
                                        (logand (%pu-u16 b (+ pos 4)) #x7FF) cfg)
                                  out)
                            (setq iface nil)))
                     (incf pos len)))
          (nreverse out))))))

(defun %pu-arm (c k)
  "Queue the report TD on interrupt QH K again, with the next data toggle."
  (let* ((h (aref (getf c :hid) k)) (dev (first h)) (td (%pu-int-td c k)))
    (%pu-w td 1)
    (%pu-w (+ td 8) (%pu-token #x69 (getf dev :addr) (second h) (aref (getf c :toggle) k) (third h)))
    (%pu-w (+ td 12) (%pu-report-buf c k))
    (%pu-w (+ td 4) (%pu-status (getf dev :low)))
    (%pu-w (+ (%pu-int-qh c k) 4) td)))

(defun %pu-bind (c dev)
  "Bind DEV's boot keyboard and boot mouse interfaces."
  (let ((configured nil))
    (dolist (i (ignore-errors (%pu-hid-scan c dev)))
      (destructuring-bind (proto iface ep mps cfg) i
        (let ((kind (- proto 1)) (k (position nil (getf c :hid))))
          (when k
            (unless configured (%pu-control c dev #x00 9 cfg 0 0) (setq configured t))
            (%pu-control c dev #x21 #x0B 0 iface 0)              ; SET_PROTOCOL: boot
            (%pu-control c dev #x21 #x0A 0 iface 0)              ; SET_IDLE: report on change
            (setf (aref (getf c :hid) k) (list dev ep (min 64 mps) iface kind (make-array 8 :initial-element 0)) (aref (getf c :toggle) k) 0)
            (%pu-arm c k)
            (%pu-say "~[keyboard~;mouse~]: ~A, endpoint ~D" kind (getf dev :where) ep)))))))

(defun %pu-events (c)
  "C's keyboards' and mice's reports since the last call, as desk events."
  (dotimes (k *t4u-hids*)
    (let ((h (aref (getf c :hid) k)))
      (when h
        (let ((td (%pu-int-td c k)))
          (when (%pu-done-p td)
            (if (%pu-error-p td)
                (incf (aref (getf c :errors) k))
                (let ((n (%pu-actlen td)) (b (%pu-report-buf c k)))
                  (incf (aref (getf c :reports) k))
                  (setf (aref (getf c :toggle) k) (- 1 (aref (getf c :toggle) k)))
                  (when (plusp n)
                    (if (= (fifth h) 0)
                        (let ((*t4u-keys-down* (sixth h))) (%t4u-kbd-report b))
                        (when (>= n 3) (%t4u-mouse-report b n))))))
            (%pu-arm c k)))))))

;;; ---- devices that come and go: t420-usb.lisp's rules ---------------------------------------------
(defun %pu-dev (c addr) (find addr (getf c :devices) :key (lambda (d) (getf d :addr))))
(defun %pu-dev-at (c parent p)
  (find-if (lambda (d) (and (eql (getf d :parent) parent) (eql (getf d :port) p))) (getf c :devices)))

(defun %pu-forget (c dev)
  "DEV, and what is behind it if a hub, off the list, their keyboards and mice let go."
  (dolist (d (getf c :devices))
    (when (eql (getf d :parent) (getf dev :addr)) (%pu-forget c d)))
  (setf (getf c :devices) (remove dev (getf c :devices)))
  (let ((hid (getf c :hid)))
    (dotimes (k *t4u-hids*)
      (when (and (aref hid k) (eq dev (first (aref hid k))))
        (setf (aref hid k) nil)
        (%pu-w (+ (%pu-int-qh c k) 4) 1)
        (setq *t4u-repeat* nil))))
  (%pu-sleep 2))                                                  ; the frame it was in goes by

(defun %pu-port-state (c parent p)
  (if (zerop parent)
      (let ((v (%pu-in16 (%pu-portsc c p)))) (values (logbitp 0 v) (logbitp 1 v) t))
      (let* ((hub (%pu-dev c parent)) (v (and hub (%pu-hub-status c hub p))))
        (if v (values (logbitp 0 v) (logbitp 16 v) t) (values nil nil nil)))))

(defun %pu-look-at (c parent p)
  (multiple-value-bind (on changed said) (%pu-port-state c parent p)
    (when said
      (let ((dev (%pu-dev-at c parent p)))
        (setf (getf c :lost)
              (%t4u-looked (getf c :lost) (list parent p) on changed dev
                           (lambda ()
                             (if (zerop parent)
                                 (let ((r (%pu-portsc c p))) (%pu-out16 r (logior (logand (%pu-in16 r) (lognot #xA)) 2)))
                                 (%pu-control c (%pu-dev c parent) #x23 1 16 p 0)))
                           (lambda () (%pu-say "~A: unplugged" (getf dev :where)) (%pu-forget c dev))))))))

(defun %pu-look (c)
  "C's round of looking at ports: its root ports, one hub port, and those due to be asked again."
  (dotimes (i (getf c :ports)) (%pu-look-at c 0 (+ i 1)))
  (let ((n (reduce #'+ (getf c :devices) :key (lambda (d) (getf d :hub-ports)))))
    (when (plusp n)
      (let ((i (mod *t4u-watch-n* n)))
        (dolist (d (getf c :devices))
          (let ((ports (getf d :hub-ports)))
            (when (< i ports) (%pu-look-at c (getf d :addr) (+ i 1)) (return))
            (decf i ports))))))
  (setf (getf c :lost)
        (%t4u-lost-due (getf c :lost)
                       (lambda (key)
                         (destructuring-bind (parent p) key
                           (or (not (values (%pu-port-state c parent p)))
                               (%pu-dev-at c parent p)
                               (progn
                                 (setf (getf c :next)              ; after every address in use
                                       (1+ (reduce #'max (getf c :devices) :key (lambda (d) (getf d :addr))
                                                                           :initial-value 0)))
                                 (if (zerop parent) (%pu-root-port c p) (%pu-hub-port c (%pu-dev c parent) p))
                                 (%pu-dev-at c parent p))))))))

;;; ---- the desk's calls --------------------------------------------------------------------------
(defun pu-start ()
  "Take the UHCI controllers, address what is on their ports, bind their keyboards and
   mice.  The number of devices found."
  (setq *pu-log* nil *pu-ctls* nil)
  (let ((k 0))
    (dolist (bdf (%pu-find))
      (when (< k 8)
        (let ((c (ignore-errors (%pu-take (first bdf) (second bdf) (third bdf) k))))
          (when c
            (incf k)
            (dotimes (p (getf c :ports)) (ignore-errors (%pu-root-port c (+ p 1))))
            (push c *pu-ctls*))))))
  (setq *pu-ctls* (nreverse *pu-ctls*))
  (reduce #'+ *pu-ctls* :key (lambda (c) (length (getf c :devices)))))

(defun pu-poll ()
  (dolist (c *pu-ctls*)
    (%pu-events c)
    (when *t4u-watch-due* (%pu-look c))))
