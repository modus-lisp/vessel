;;;; t420-usb.lisp -- USB keyboards and mice on a PC's EHCI controller (the T420's).
;;;;
;;;; THE T420'S BUS (read from Linux on this machine, 2026-11-23).  Two EHCI controllers, each
;;;; with Intel's rate-matching hub (8087:0024) on root port 1 and no companion controllers:
;;;;   00:1a.0  RMH: port 1 the boot disk (the rig's Zero), 5 the dock's hub, 6 the camera
;;;;   00:1d.0  RMH: port 2 an Anker USB-C hub (high speed, multi-TT): a Keychron Q3 (full
;;;;            speed, boot keyboard), a Microsoft mouse (low speed, boot mouse), an RTL8153,
;;;;            a card reader
;;;; The BIOS boots from the first and goes on reading the disk through it (INT 13h: the desk's
;;;; log and command channel), so only controllers in *T4-USB-CONTROLLERS* are taken -- by
;;;; default the second.  Taking one ends the BIOS's use of it (the USBLEGSUP handoff).
;;;;
;;;; THE SAME DESIGN AS THE ZERO'S (kernel/net/usb-tree.lisp, usb-hid-split.lisp): the tree is
;;;; walked from the root port, hubs inside hubs, each port reset alone and its device
;;;; addressed; a full- or low-speed device is reached through the transaction translator of
;;;; the nearest high-speed hub above it; the first boot keyboard and boot mouse are bound and
;;;; their boot reports decoded.  What differs is the controller: EHCI does the split
;;;; transactions itself, given the hub and port in each endpoint's queue head, and polls
;;;; interrupt endpoints from its periodic schedule.  This is runtime code (the desk system), so
;;;; it can be redefined from the disk command channel while the desk runs; once it has run on
;;;; the hardware it is meant to become usb-tree's EHCI backend in the kernel.
;;;;
;;;; MEMORY.  The controller reads its schedules by physical address, so they live in the net
;;;; block (#x0F000000, mapped by the boot stub, physical base at #x80AC), in the quarter the
;;;; E1000 leaves alone: #x0F300000 .. #x0F30FFFF.  Every word the controller may read while it
;;;; runs is written with ONE 32-bit store (%MMIO-WRITE32): a MEM-REF :U32 store on this tower is
;;;; two 16-bit halves, and a token half-written is a transfer half-armed.

;;; ---- configuration ----------------------------------------------------------------------------

(defparameter *t4-usb-controllers* :scan
  "PCI (bus dev fn) of the EHCI controllers to take, or :SCAN: every EHCI on the bus but the
   boot disk's (t420-usb-disk.lisp *T4D-CONTROLLER*) -- on the T420, 00:1d.0.")

(defun %t4u-find-ehci ()
  "Every EHCI controller on the PCI bus: (bus dev fn) each."
  (let ((out nil))
    (dotimes (bus 256)
      (dotimes (dev 32)
        (let ((id0 (modus-int::pci-config-read bus dev 0 0)))
          (unless (= (logand id0 #xFFFF) #xFFFF)
            (let ((fns (if (logbitp 23 (modus-int::pci-config-read bus dev 0 #xC)) 8 1)))
              (dotimes (fn fns)
                (let ((id (modus-int::pci-config-read bus dev fn 0)))
                  (when (and (/= (logand id #xFFFF) #xFFFF)
                             (= (ash (modus-int::pci-config-read bus dev fn 8) -8) #x0C0320))
                    (push (list bus dev fn) out)))))))))
    (nreverse out)))

(defun %t4u-controllers ()
  "The EHCI controllers the desk takes for keyboards and mice (*T4-USB-CONTROLLERS*)."
  (if (eq *t4-usb-controllers* :scan)
      (remove (and (boundp '*t4d-controller*) (symbol-value '*t4d-controller*)) (%t4u-find-ehci)
              :test #'equal)
      *t4-usb-controllers*))

(defvar *t4-usb* nil "The controller in use: a plist (:bdf :ops :ports), or NIL.")
(defparameter *t4u-areas* '(#x0F300000 #x0F310000 #x0F340000 #x0F350000 #x0F360000 #x0F370000)
  "Each EHCI controller's 64 KB of schedules, in the order taken.")
(defvar *t4u-more* nil
  "The controllers after the first (a PC can have several with keyboards and mice on them: a
   Mac's internal keyboard is on one, a USB mouse on another), each a plist (:ctl :area :devices
   :hid :reports :errors :halts :lost) -- the first is *T4-USB* and its globals, as on the T420.")
(defvar *t4-usb-devices* nil
  "The bus, as enumerated: plists (:addr :parent :port :speed :tthub :ttport :id :class :name
   :mps0 :hub-ports).  Speed 0 full, 1 low, 2 high (EHCI's EPS encoding).")
(defvar *t4-usb-log* nil "What bring-up said, newest first.")

(defun %t4u-say (fmt &rest args)
  (let ((s (apply #'format nil fmt args)))
    (push s *t4-usb-log*)
    (when (fboundp 't4-log) (funcall 't4-log "usb: ~A" s))
    s))

;;; ---- memory ---------------------------------------------------------------------------------

(defconstant +t4u-area+ #x0F300000)
(defvar *t4u-area* +t4u-area+
  "The schedules' area of the controller being worked: the keyboard's and mouse's controller
   here, the boot disk's elsewhere (t420-usb-disk.lisp binds it, with *T4-USB* and the bus).")
(defun %t4u-va (off) (+ *t4u-area* off))
(defun %t4u-pa (va)
  ;; i386: the net block's physical base; x64 (UEFI): RAM is identity-mapped, VA = PA
  (if (> most-positive-fixnum #xFFFFFFFF) va (+ (- va #x0F000000) (mem-ref #x80AC :u32))))
(defun %t4u-w (va v) (modus-int::%mmio-write32 va (logand v #xFFFFFFFF)))
(defun %t4u-r (va) (modus-int::%mmio-read32 va))

;; A QH is 68 bytes and a qTD 52 on a controller with 64-bit addressing (HCCPARAMS bit 0, as
;; the PCH's are): five more dwords, the upper halves of the buffer pointers, which the
;; controller writes back with the overlay.  At 64 bytes apart the keyboard QH's write-back
;; zeroed the mouse QH's link (its dword 0, at +64): a link of 0 is an iTD at PHYSICAL 0, and
;; the controller walked the real-mode interrupt table every frame -- the hangs.  128 apart.
(defun %t4u-frame-list () (%t4u-va #x0000))       ; 1024 x 4, 4 KB aligned
(defun %t4u-head-qh () (%t4u-va #x1000))           ; the async ring's head
(defun %t4u-ctl-qh () (%t4u-va #x1080))
(defun %t4u-ctl-td (k) (%t4u-va (+ #x1100 (* k 64))))   ; setup, data, status
(defparameter *t4u-hids* 8 "Keyboards and mice a controller can have bound at once.")
(defun %t4u-int-qh (k) (%t4u-va (+ #x3400 (* k 128))))  ; one for each keyboard or mouse bound
(defun %t4u-int-td (k) (%t4u-va (+ #x3800 (* k 64))))
(defun %t4u-setup-buf () (%t4u-va #x1400))
(defun %t4u-data-buf () (%t4u-va #x2000))           ; one page: control data
(defun %t4u-int-buf (k) (%t4u-va (+ #x3000 (* k 64))))

(defun %t4u-clear (va bytes) (loop for o from 0 below bytes by 4 do (%t4u-w (+ va o) 0)))
(defun %t4u-byte (va i) (mem-ref (+ va i) :u8))
(defun %t4u-u16 (va i) (logior (%t4u-byte va i) (ash (%t4u-byte va (+ i 1)) 8)))

;;; ---- the controller's registers ---------------------------------------------------------------

(defun %t4u-op (off) (+ (getf *t4-usb* :ops) off))
(defun %t4u-opr (off) (%t4u-r (%t4u-op off)))
(defun %t4u-opw (off v) (%t4u-w (%t4u-op off) v))
(defun %t4u-portsc (p) (%t4u-op (+ #x44 (* 4 (- p 1)))))
(defun %t4u-sleep (ms) (modus-int::%sleep-ms ms))

(defun %t4u-wait (pred ms)
  "Poll PRED until it holds, for up to MS by the clock: T when it held.  (It slept a
   \"millisecond\" between polls, and the bare %SLEEP-MS is a calibrated spin that is far longer
   on the T420: a 32 KB disk read took 30 ms, 1.0 MB/s; polling, 38.5 MB/s.)"
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (when (funcall pred) (return t))
          (when (> (get-internal-real-time) end) (return nil)))))

(defun %t4u-take (bus dev fn)
  "Take the EHCI controller at BUS:DEV.FN from the BIOS, reset it and start its schedules.
   The plist for *T4-USB*, or NIL."
  (let* ((id (modus-int::pci-config-read bus dev fn 0))
         (class (ash (modus-int::pci-config-read bus dev fn 8) -8)))
    (unless (= class #x0C0320)
      (%t4u-say "~X:~X.~X is not EHCI (class ~6,'0X)" bus dev fn class)
      (return-from %t4u-take nil))
    ;; memory space and bus mastering on
    (modus-int::pci-config-write bus dev fn 4 (logior (modus-int::pci-config-read bus dev fn 4) 6))
    (let* ((bar (logand (modus-int::pci-config-read bus dev fn #x10) (lognot #xFF)))
           (base (modus-int::pc-mmio-map bar #x400))
           (caplen (logand (%t4u-r base) #xFF))
           (hcs (%t4u-r (+ base 4)))
           (hcc (%t4u-r (+ base 8)))
           (eecp (logand (ash hcc -8) #xFF))
           (*t4-usb* (list :bdf (list bus dev fn) :ops (+ base caplen) :ports (logand hcs #xF)
                           :id id)))
      ;; THE BIOS HANDOFF: USBLEGSUP (capability 1) -- set OS-owned, wait for BIOS-owned to clear,
      ;; and turn off the SMIs it routed to the BIOS
      (when (>= eecp #x40)
        (let ((leg (modus-int::pci-config-read bus dev fn eecp)))
          (when (= (logand leg #xFF) 1)
            ;; as Linux's ehci_bios_handoff: SMI on OS-ownership change on first, so the BIOS's
            ;; handler hears of the request (without it a BIOS that is busy with the controller --
            ;; the boot disk's, at the desk's start -- is not told, and keeps driving it)
            (when (logbitp 16 leg)
              (modus-int::pci-config-write bus dev fn (+ eecp 4)
                                           (logior (modus-int::pci-config-read bus dev fn (+ eecp 4)) (ash 1 13))))
            (modus-int::pci-config-write bus dev fn eecp (logand (logior leg (ash 1 24)) (lognot (ash 1 16))))
            (unless (%t4u-wait (lambda () (not (logbitp 16 (modus-int::pci-config-read bus dev fn eecp)))) 5000)
              (%t4u-say "the BIOS kept ~X:~X.~X; taking it anyway" bus dev fn))
            ;; every SMI off (and their status bits cleared)
            (modus-int::pci-config-write bus dev fn (+ eecp 4) #xE0000000))))
      ;; stop, reset
      (%t4u-opw 0 (logand (%t4u-opr 0) (lognot 1)))
      (%t4u-wait (lambda () (logbitp 12 (%t4u-opr 4))) 50)
      (%t4u-opw 0 2)
      (unless (%t4u-wait (lambda () (not (logbitp 1 (%t4u-opr 0)))) 250)
        (%t4u-say "reset did not finish")
        (return-from %t4u-take nil))
      ;; the schedules: an async ring of one head QH, and a frame list that points nowhere yet
      (%t4u-clear *t4u-area* #x4000)
      (dotimes (i 1024) (%t4u-w (+ (%t4u-frame-list) (* 4 i)) 1))
      (let ((h (%t4u-head-qh)))
        (%t4u-w h (logior (%t4u-pa h) 2))
        (%t4u-w (+ h 4) (logior (ash 1 15) (ash 2 12) (ash 64 16)))   ; H, high speed
        (%t4u-w (+ h 8) (ash 1 30))
        (%t4u-w (+ h 16) 1) (%t4u-w (+ h 20) 1))
      (%t4u-opw #x10 0)                                ; CTRLDSSEGMENT
      (%t4u-opw 8 0)                                   ; no interrupts: polled
      (%t4u-opw #x14 (%t4u-pa (%t4u-frame-list)))
      (%t4u-opw #x18 (%t4u-pa (%t4u-head-qh)))
      ;; run: 1024-entry list, periodic + async on, an interrupt threshold of 1 microframe
      (%t4u-opw 0 (logior (ash 1 16) (ash 1 5) (ash 1 4) 1))
      (%t4u-opw #x40 1)                                ; CONFIGFLAG: every port routed here
      (%t4u-wait (lambda () (not (logbitp 12 (%t4u-opr 4)))) 50)
      (dotimes (p (getf *t4-usb* :ports))              ; port power, where the ports switch it
        (let ((sc (%t4u-portsc (+ p 1))))
          (%t4u-w sc (logior (logand (%t4u-r sc) (lognot #x2A)) (ash 1 12)))))
      (%t4u-sleep 50)
      (%t4u-say "took ~X:~X.~X (~8,'0X), ~D ports" bus dev fn id (getf *t4-usb* :ports))
      *t4-usb*)))

;;; ---- control transfers ----------------------------------------------------------------------

(defun %t4u-td (va next toggle bytes pid buf)
  (%t4u-w va (if next (%t4u-pa next) 1))
  (%t4u-w (+ va 4) 1)
  (%t4u-w (+ va 12) (if buf (%t4u-pa buf) 0))
  (loop for o from 16 below 52 by 4 do (%t4u-w (+ va o) 0))   ; buffer pointers, high halves too
  (%t4u-w (+ va 8) (logior (if toggle (ash 1 31) 0) (ash bytes 16) (ash 3 10) (ash pid 8) #x80)))

(defun %t4u-qh-chars (addr ep mps speed &key control head (rl 0))
  (logior (ash rl 28) (if (and control (/= speed 2)) (ash 1 27) 0) (ash (logand mps #x7FF) 16)
          (if head (ash 1 15) 0) (if control (ash 1 14) 0) (ash speed 12) (ash ep 8) addr))

(defun %t4u-qh-caps (tthub ttport smask cmask)
  (logior (ash 1 30) (ash ttport 23) (ash tthub 16) (ash cmask 8) smask))

(defvar *t4u-ring* nil
  "((AREA QH ...) ...): per controller (its schedule area), the QHs that stay in its async ring --
   the boot disk's bulk pipes, a USB NIC's -- in ring order after the head, the last linking back
   to it.  A control transfer goes in front of them and leaves them there.")

(defun %t4u-ring-next ()
  "What the async head links to when no control transfer is in the ring: physical address."
  (let ((l (cdr (assoc *t4u-area* *t4u-ring*))))
    (%t4u-pa (if l (first l) (%t4u-head-qh)))))

(defun %t4u-ring-add (qhs &key front)
  "Make QHs (virtual addresses) resident in this controller's async ring, FRONT or after those
   already there, and link the ring: head -> resident ... -> head.  Each link is one store of a
   valid QH, so the controller never walks off the ring."
  (let* ((old (remove-if (lambda (q) (member q qhs)) (cdr (assoc *t4u-area* *t4u-ring*))))
         (l (if front (append qhs old) (append old qhs))) (h (%t4u-head-qh)))
    (setq *t4u-ring* (cons (cons *t4u-area* l) (remove *t4u-area* *t4u-ring* :key #'car)))
    (loop for (q next) on l
          do (%t4u-w q (logior (%t4u-pa (or next h)) 2)))
    (%t4u-w h (logior (%t4u-ring-next) 2))))

(defun %t4u-unlink-async ()
  "Take everything but the head and the resident QHs (*T4U-RING*) out of the async ring, and wait
   for the controller to let go."
  (let ((h (%t4u-head-qh)))
    (%t4u-w h (logior (%t4u-ring-next) 2))
    (%t4u-opw 0 (logior (%t4u-opr 0) (ash 1 6)))     ; interrupt on async advance
    (%t4u-wait (lambda () (logbitp 5 (%t4u-opr 4))) 20)
    (%t4u-opw 4 (ash 1 5))))

(defun t4-usb-control (addr speed tthub ttport mps0 rtype req value index len &optional out)
  "A control transfer.  IN data lands in the data page.  The bytes moved (>= 0), or -1."
  (let* ((in (logbitp 7 rtype))
         (s (%t4u-setup-buf)) (d (%t4u-data-buf))
         (qh (%t4u-ctl-qh)) (t0 (%t4u-ctl-td 0)) (t1 (%t4u-ctl-td 1)) (t2 (%t4u-ctl-td 2)))
    (setf (mem-ref s :u8) rtype (mem-ref (+ s 1) :u8) req
          (mem-ref (+ s 2) :u8) (logand value #xFF) (mem-ref (+ s 3) :u8) (ash value -8)
          (mem-ref (+ s 4) :u8) (logand index #xFF) (mem-ref (+ s 5) :u8) (ash index -8)
          (mem-ref (+ s 6) :u8) (logand len #xFF) (mem-ref (+ s 7) :u8) (ash len -8))
    (when (and out (not in)) (dotimes (i len) (setf (mem-ref (+ d i) :u8) (aref out i))))
    ;; SETUP, DATA (if any), STATUS (the other direction, toggle 1)
    (if (plusp len)
        (progn (%t4u-td t2 nil t 0 (if in 0 1) nil)
               (%t4u-td t1 t2 t len (if in 1 0) d)
               (%t4u-td t0 t1 nil 8 2 s))
        (progn (%t4u-td t2 nil t 0 1 nil)
               (%t4u-td t0 t2 nil 8 2 s)))
    (%t4u-w qh (logior (%t4u-ring-next) 2))
    (%t4u-w (+ qh 4) (%t4u-qh-chars addr 0 mps0 speed :control t))
    (%t4u-w (+ qh 8) (%t4u-qh-caps (if (= speed 2) 0 tthub) (if (= speed 2) 0 ttport) 0 0))
    (%t4u-w (+ qh 12) 0)
    (%t4u-w (+ qh 16) (%t4u-pa t0))
    (%t4u-w (+ qh 20) 1)
    (loop for o from 24 below 68 by 4 do (%t4u-w (+ qh o) 0))
    (%t4u-w (%t4u-head-qh) (logior (%t4u-pa qh) 2))       ; into the ring
    (let* ((last t2)
           (done (%t4u-wait (lambda ()
                              (or (not (logbitp 7 (%t4u-r (+ last 8))))
                                  (logbitp 6 (%t4u-r (+ t0 8))) (logbitp 6 (%t4u-r (+ t1 8)))))
                            500))
           (bad (some (lambda (td) (let ((tok (%t4u-r (+ td 8)))) (and (logbitp 6 tok) tok)))
                      (if (plusp len) (list t0 t1 t2) (list t0 t2)))))
      (%t4u-unlink-async)
      (cond ((or (not done) bad) -1)
            ((and in (plusp len)) (- len (logand (ash (%t4u-r (+ t1 8)) -16) #x7FFF)))
            (t len)))))

;;; ---- the tree ---------------------------------------------------------------------------------

(defun %t4u-dev (addr) (find addr *t4-usb-devices* :key (lambda (d) (getf d :addr))))

(defun %t4u-ctl (dev rtype req value index len)
  (t4-usb-control (getf dev :addr) (getf dev :speed) (getf dev :tthub) (getf dev :ttport)
                  (getf dev :mps0) rtype req value index len))

(defun %t4u-string (dev index)
  "String descriptor INDEX of DEV (English), or NIL."
  (when (plusp index)
    (let ((n (%t4u-ctl dev #x80 6 (logior #x300 index) #x409 64)))
      (when (> n 2)
        (let ((len (min n (%t4u-byte (%t4u-data-buf) 0))))
          (coerce (loop for i from 2 below len by 2
                        for c = (%t4u-u16 (%t4u-data-buf) i)
                        collect (if (< 31 c 127) (code-char c) #\?))
                  'string))))))

(defvar *t4u-next-addr* 1)

(defun %t4u-identify (parent port speed tthub ttport)
  "The device just reset at address 0: address it and read what it is.  Its plist, or NIL."
  (let ((mps0 0) (probe (list :addr 0 :speed speed :tthub tthub :ttport ttport :mps0 8)))
    (dotimes (k 3)
      (when (>= (%t4u-ctl probe #x80 6 #x100 0 8) 8)
        (setq mps0 (max 8 (%t4u-byte (%t4u-data-buf) 7)))
        (return))
      (%t4u-sleep 20))
    (when (plusp mps0)
      (let ((addr *t4u-next-addr*))
        (setf (getf probe :mps0) mps0)
        (when (>= (%t4u-ctl probe #x00 5 addr 0 0) 0)
          (incf *t4u-next-addr*)
          (%t4u-sleep 10)
          (let ((dev (list :addr addr :parent parent :port port :speed speed
                           :tthub tthub :ttport ttport :mps0 mps0)))
            (when (>= (%t4u-ctl dev #x80 6 #x100 0 18) 18)
              (let ((b (%t4u-data-buf)))
                (setf (getf dev :id) (logior (ash (%t4u-u16 b 8) 16) (%t4u-u16 b 10))
                      (getf dev :class) (%t4u-byte b 4))
                (let ((iprod (%t4u-byte b 15)) (iman (%t4u-byte b 14)))
                  (setf (getf dev :name) (or (ignore-errors (%t4u-string dev iprod))
                                             (ignore-errors (%t4u-string dev iman)))))
                (setf *t4-usb-devices* (append *t4-usb-devices* (list dev)))
                (%t4u-say "~D: ~4,'0X:~4,'0X ~A (~[full~;low~;high~] speed, on ~D port ~D)"
                          addr (ash (getf dev :id) -16) (logand (getf dev :id) #xFFFF)
                          (or (getf dev :name) "?") speed parent port)
                dev))))))))

(defun %t4u-hub (hub)
  "HUB is a hub: configure it, power its ports and walk them."
  (when (and (>= (%t4u-ctl hub #x80 6 #x200 0 9) 9)
             (>= (%t4u-ctl hub #x00 9 (%t4u-byte (%t4u-data-buf) 5) 0 0) 0)
             (>= (%t4u-ctl hub #xA0 6 #x2900 0 8) 7))
    (let ((n (min 15 (%t4u-byte (%t4u-data-buf) 2)))
          (pwr (* 2 (%t4u-byte (%t4u-data-buf) 5))))
      (nconc hub (list :hub-ports n))                                  ; the same plist as the bus's
      (loop for p from 1 to n do (%t4u-ctl hub #x23 3 8 p 0))          ; PORT_POWER
      (%t4u-sleep (max 100 pwr))
      (loop for p from 1 to n
            do (when (> (%t4u-ctl hub #xA3 0 0 p 4) 0)
                 (when (logbitp 0 (%t4u-byte (%t4u-data-buf) 0))       ; connected
                   (%t4u-port hub p)))))))

(defun %t4u-port (hub p)
  "Reset port P of HUB and enumerate what is behind it."
  (%t4u-ctl hub #x23 3 4 p 0)                                          ; PORT_RESET
  (%t4u-sleep 60)
  (dotimes (k 10)
    (when (and (> (%t4u-ctl hub #xA3 0 0 p 4) 0)
               (not (logbitp 4 (%t4u-byte (%t4u-data-buf) 0))))        ; reset over
      (return))
    (%t4u-sleep 20))
  (let* ((st (%t4u-u16 (%t4u-data-buf) 0)))
    (%t4u-ctl hub #x23 1 20 p 0)                                       ; C_PORT_RESET
    (%t4u-ctl hub #x23 1 16 p 0)                                       ; C_PORT_CONNECTION
    (%t4u-sleep 20)
    (when (and (logbitp 0 st) (logbitp 1 st))
      (let* ((speed (cond ((logbitp 9 st) 1) ((logbitp 10 st) 2) (t 0)))
             (hub-hs (= (getf hub :speed) 2))
             (tthub (cond ((= speed 2) 0) (hub-hs (getf hub :addr)) (t (getf hub :tthub))))
             (ttport (cond ((= speed 2) 0) (hub-hs p) (t (getf hub :ttport))))
             (dev (%t4u-identify (getf hub :addr) p speed tthub ttport)))
        (when (and dev (= (getf dev :class) 9))
          (%t4u-hub dev))))))

(defun %t4u-root-port (p)
  "Reset root port P; enumerate the (high-speed) device behind it."
  (let ((sc (%t4u-portsc p)))
    (when (logbitp 0 (%t4u-r sc))
      (%t4u-w sc (logior (logand (%t4u-r sc) (lognot #x2E)) (ash 1 8)))   ; PR on, PE off
      (%t4u-sleep 50)
      (%t4u-w sc (logand (%t4u-r sc) (lognot (logior #x2A (ash 1 8)))))   ; PR off
      (%t4u-wait (lambda () (not (logbitp 8 (%t4u-r sc)))) 50)
      (%t4u-sleep 10)
      ;; the connect change the plug-in left: cleared, so a later one means the device went
      ;; (%T4U-WATCH-PORTS).  RWC bits: 1 clears; PE (bit 2) written as read.
      (let ((v (%t4u-r sc))) (%t4u-w sc (logior (logand v (lognot #x2A)) #x02)))
      (if (logbitp 2 (%t4u-r sc))
          (let ((dev (%t4u-identify 0 p 2 0 0)))
            (when (and dev (= (getf dev :class) 9)) (%t4u-hub dev)))
          ;; full or low speed: the port to the companion controller (an OHCI or UHCI beside
          ;; this one, pc-ohci.lisp / pc-uhci.lisp), if the chipset has one
          (progn
            (%t4u-w sc (logior (logand (%t4u-r sc) (lognot #x2E)) (ash 1 13)))
            (%t4u-say "root port ~D: not high speed, to the companion controller" p))))))

;;; ---- HID: every boot keyboard and mouse ----------------------------------------------------------
;;; All of them, not the first of each: a receiver for a keyboard and mouse left in a port held both
;;; places, and the keyboard and mouse the user then plugged in and typed on did nothing (2026-12-27).

(defun %t4u-no-hid () (make-array *t4u-hids* :initial-element nil))
(defvar *t4u-hid* (%t4u-no-hid)
  "The keyboards and mice bound: (dev ep mps iface kind keys) each, KIND 0 a keyboard and 1 a mouse, KEYS a
   keyboard's last report; or NIL.")
(defun %t4u-hid-any (hid &optional kind)
  "HID's first keyboard (KIND 0) or mouse (1), or either; or NIL."
  (find-if (lambda (h) (and h (or (null kind) (= (fifth h) kind)))) hid))

(defun %t4u-hid-scan (dev)
  "DEV's boot keyboard / mouse interfaces: ((proto iface ep mps cfg) ...)."
  (let ((total (when (>= (%t4u-ctl dev #x80 6 #x200 0 9) 9) (%t4u-u16 (%t4u-data-buf) 2))))
    (when (and total (>= (%t4u-ctl dev #x80 6 #x200 0 (min total 1024)) 9))
      (let ((b (%t4u-data-buf)) (cfg (%t4u-byte (%t4u-data-buf) 5)) (pos 0) (iface nil) (proto 0) (out nil))
        (loop while (< pos (min total 1024))
              do (let ((len (%t4u-byte b pos)) (typ (%t4u-byte b (+ pos 1))))
                   (when (zerop len) (return))
                   (cond ((= typ 4)
                          (if (and (= (%t4u-byte b (+ pos 5)) 3) (= (%t4u-byte b (+ pos 6)) 1)
                                   (member (%t4u-byte b (+ pos 7)) '(1 2)))
                              (setq iface (%t4u-byte b (+ pos 2)) proto (%t4u-byte b (+ pos 7)))
                              (setq iface nil)))
                         ((and (= typ 5) iface (logbitp 7 (%t4u-byte b (+ pos 2)))
                               (= (logand (%t4u-byte b (+ pos 3)) 3) 3))
                          (push (list proto iface (logand (%t4u-byte b (+ pos 2)) #xF)
                                      (logand (%t4u-u16 b (+ pos 4)) #x7FF) cfg)
                                out)
                          (setq iface nil)))
                   (incf pos len)))
        (nreverse out)))))

(defun %t4u-arm (k)
  "Arm interrupt qTD K for one report and hang it on its QH."
  (let ((h (aref *t4u-hid* k)) (td (%t4u-int-td k)) (qh (%t4u-int-qh k)))
    (%t4u-td td nil nil (min 64 (third h)) 1 (%t4u-int-buf k))
    ;; a halted transfer leaves the QH's overlay halted, and the controller then skips the QH:
    ;; clear it (the data toggle starts again at 0, as after a halt it must)
    (when (logbitp 6 (%t4u-r (+ qh 24))) (%t4u-w (+ qh 24) 0))
    (%t4u-w (+ qh 16) (%t4u-pa td))))

;; Setting a configuration again resets every endpoint's data toggle on the device.  On the boot
;; disk's controller (t420-usb-disk.lisp) the rig's Zero is ONE device: the disk the desk is
;; driving, and a keyboard and a mouse beside it -- so only when it is not in that one already.
(defun %t4u-configure (dev cfg)
  (unless (and (= (%t4u-ctl dev #x80 8 0 0 1) 1) (= (%t4u-byte (%t4u-data-buf) 0) cfg))
    (%t4u-ctl dev #x00 9 cfg 0 0)))                      ; SET_CONFIGURATION

;; THE WHEEL: a boot-protocol report is buttons, X, Y -- three bytes, no wheel -- so a mouse kept in
;; boot protocol never scrolled (the user's Microsoft USB Optical Mouse, 2026-12-13).  Most mice's
;; own report is that layout with the wheel as a fourth byte, which %T4U-MOUSE-REPORT reads; such a
;; mouse is put in report protocol.  Any other layout (a report ID, wider X/Y) stays in boot.
(defun %t4u-wheel-layout-p (dev iface)
  "Whether DEV's interface IFACE reports, in report protocol, buttons in byte 0 and X, Y and the
   wheel as one signed byte each after them, with no report ID: its HID report descriptor read."
  (let ((n (ignore-errors (%t4u-ctl dev #x81 6 #x2200 iface 255))))
    (when (and (integerp n) (> n 0))
      (let ((b (%t4u-data-buf)) (pos 0) (bit 0) (page 0) (size 0) (count 0)
            (usages nil) (umin nil) (umax nil) (fields nil))
        (loop while (< pos n)
              do (let* ((p (%t4u-byte b pos)) (len (aref #(0 1 2 4) (logand p 3)))
                        (type (logand (ash p -2) 3)) (tag (ash p -4)) (v 0))
                   (when (= p #xFE)                              ; a long item: skip it
                     (incf pos (+ 3 (if (< (+ pos 1) n) (%t4u-byte b (+ pos 1)) 0)))
                     (setq len -1))
                   (when (>= len 0)
                     (dotimes (i len) (setq v (logior v (ash (%t4u-byte b (+ pos 1 i)) (* 8 i)))))
                     (case type
                       (1 (case tag (0 (setq page v)) (7 (setq size v)) (8 (return-from %t4u-wheel-layout-p nil))
                                (9 (setq count v))))
                       (2 (case tag (0 (setq usages (append usages (list (logior (ash page 16) v)))))
                                (1 (setq umin v)) (2 (setq umax v))))
                       (0 (when (= tag 8)                            ; Input: COUNT fields of SIZE bits
                            (dotimes (i count)
                              (let ((u (cond (usages (if (cdr usages) (pop usages) (car usages)))
                                             ((and umin umax) (logior (ash page 16) (min umax (+ umin i))))
                                             (t nil))))
                                (when u (push (list u bit size) fields))
                                (incf bit size))))
                         (setq usages nil umin nil umax nil)))
                     (incf pos (+ 1 len)))))
        (flet ((at (u) (let ((f (find u fields :key #'first))) (and f (list (second f) (third f))))))
          (and (equal (at #x90001) '(0 1))                         ; button 1: bit 0
               (equal (at #x10030) '(8 8)) (equal (at #x10031) '(16 8)) (equal (at #x10038) '(24 8))))))))

(defun %t4u-hid-links (fn)
  "FN of each bound QH's address and the link it should have, the last one's first; the first one's link."
  (let ((chain 1))
    (loop for k from (- *t4u-hids* 1) downto 0
          do (when (aref *t4u-hid* k)
               (let ((qh (%t4u-int-qh k)))
                 (funcall fn qh chain)
                 (setq chain (logior (%t4u-pa qh) 2)))))
    chain))

(defun %t4u-hid-schedule ()
  "The periodic schedule: every frame -> the first bound QH -> the next ...  A QH taken out is the
   controller's no more once the frame it is in has gone by."
  (let ((chain (%t4u-hid-links #'%t4u-w)))
    (dotimes (i 1024) (%t4u-w (+ (%t4u-frame-list) (* 4 i)) chain)))
  (%t4u-sleep 2))

(defun %t4u-hid-bind-dev (dev)
  "Bind DEV's boot keyboards and mice (%T4U-HID-SCHEDULE then has them polled)."
  (unless (= (getf dev :class) 9)
    (dolist (i (ignore-errors (%t4u-hid-scan dev)))
      (destructuring-bind (proto iface ep mps cfg) i
        (let ((kind (- proto 1)) (k (position nil *t4u-hid*)))
          (if (null k)
              (%t4u-say "~A: no place for one more keyboard or mouse" (or (getf dev :name) "?"))
              (progn
                (%t4u-configure dev cfg)
                ;; SET_PROTOCOL: boot, or report for a mouse whose own report carries its wheel
                (let ((wheel (and (= kind 1) (%t4u-wheel-layout-p dev iface)))
                      (split (/= (getf dev :speed) 2)) (qh (%t4u-int-qh k)))
                  (%t4u-ctl dev #x21 #x0B (if wheel 1 0) iface 0)
                  (%t4u-ctl dev #x21 #x0A 0 iface 0)               ; SET_IDLE: report on change
                  (setf (aref *t4u-hid* k) (list dev ep mps iface kind (make-array 8 :initial-element 0)))
                  (%t4u-clear qh 128)
                  (%t4u-w qh 1)
                  (%t4u-w (+ qh 4) (%t4u-qh-chars (getf dev :addr) ep mps (getf dev :speed)))
                  ;; each starts in one of the frame's first four microframes: a hub's translator has
                  ;; one full-speed frame for all behind it, and a split must end inside it
                  (%t4u-w (+ qh 8) (%t4u-qh-caps (getf dev :tthub) (getf dev :ttport) (ash 1 (logand k 3))
                                                 (if split (ash #x1C (logand k 3)) 0)))
                  (%t4u-w (+ qh 20) 1)
                  (%t4u-arm k)
                  (%t4u-say "~[keyboard~;mouse~]: ~A (address ~D, endpoint ~D~:[~;, its wheel~])" kind
                            (or (getf dev :name) "?") (getf dev :addr) ep wheel)))))))))

(defun %t4u-hid-bind ()
  "Bind every boot keyboard and mouse of the bus; build the periodic schedule for them."
  (setf *t4u-hid* (%t4u-no-hid))
  (%t4u-hid-schedule)                                       ; empty: what a last binding left is let go
  (dolist (dev *t4-usb-devices*) (%t4u-hid-bind-dev dev))
  (%t4u-hid-schedule)
  *t4u-hid*)

;;; ---- reports into events -----------------------------------------------------------------------

;; HID usage -> (plain . shifted) character codes for usages 4..56
(defparameter *t4u-usage-chars*
  (let ((v (make-array 57 :initial-element nil)))
    (loop for u from 4 to 29 for c from 97 do (setf (svref v u) (cons c (- c 32))))
    (loop for u from 30 for (p s) in '((#\1 #\!) (#\2 #\@) (#\3 #\#) (#\4 #\$) (#\5 #\%) (#\6 #\^)
                                       (#\7 #\&) (#\8 #\*) (#\9 #\() (#\0 #\)))
          do (setf (svref v u) (cons (char-code p) (char-code s))))
    (loop for (u p s) in '((44 #\Space #\Space) (45 #\- #\_) (46 #\= #\+) (47 #\[ #\{) (48 #\] #\})
                           (49 #\\ #\|) (51 #\; #\:) (52 #\' #\") (53 #\` #\~) (54 #\, #\<)
                           (55 #\. #\>) (56 #\/ #\?))
          do (setf (svref v u) (cons (char-code p) (char-code s))))
    v))

(defun %t4u-keysym (u mods)
  "The X11 keysym for usage U under modifier byte MODS, or NIL."
  (case u
    (40 #xff0d) (41 #xff1b) (42 #xff08) (43 #xff09) (76 #xffff) (73 #xff63) (70 #xff61)
    (74 #xff50) (75 #xff55) (77 #xff57) (78 #xff56)
    (79 #xff53) (80 #xff51) (81 #xff54) (82 #xff52)
    (t (cond ((<= 58 u 69) (+ #xffbe (- u 58)))
             ((and (< u 57) (svref *t4u-usage-chars* u))
              (let* ((e (svref *t4u-usage-chars* u))
                     (c (if (logtest mods #x22) (cdr e) (car e))))
                ;; Ctrl and a letter: the control code, as the PS/2 keyboard (t420.lisp) gives it
                (if (and (logtest mods #x11) (<= 97 (car e) 122)) (- (car e) 96) c)))))))

(defvar *t4u-keys-down* (make-array 8 :initial-element 0) "The last report of the keyboard being heard.")
(defvar *t4u-repeat* nil "(keysym . next-time) of the key that repeats, or NIL.")
(defparameter *t4u-repeat-delay-ms* 500)
(defparameter *t4u-repeat-period-ms* 33)
(defvar *t4u-buttons* 0)

(defun %t4u-now-ms () (floor (get-internal-real-time) (floor internal-time-units-per-second 1000)))

(defun %t4u-key (ks)
  (setf *t4-events* (nconc *t4-events* (list (+ (* 4 1099511627776) ks)))))

(defun %t4u-raw-report (b)
  "*T4-RAW-KEYS*: what a report B says was pressed and let go since the one before."
  (flet ((say (ks up) (setf *t4-events* (nconc *t4-events* (list (%t4-raw-key ks up))))))
    (let ((was (aref *t4u-keys-down* 0)) (now (%t4u-byte b 0)))
      (loop for ks in '(#xffe3 #xffe1 #xffe9 #xffeb #xffe4 #xffe2 #xffea #xffec) for i from 0
            unless (eq (logbitp i was) (logbitp i now)) do (say ks (logbitp i was))))
    (loop for i from 2 to 7
          do (let ((old (aref *t4u-keys-down* i)) (new (%t4u-byte b i)))
               (when (and (> old 3) (loop for j from 2 to 7 never (= old (%t4u-byte b j))))
                 (let ((ks (%t4u-keysym old 0))) (when ks (say ks t))))
               (when (and (> new 3) (loop for j from 2 to 7 never (= new (aref *t4u-keys-down* j))))
                 (let ((ks (%t4u-keysym new 0))) (when ks (say ks nil))))))
    (dotimes (i 8) (setf (aref *t4u-keys-down* i) (%t4u-byte b i)))))

(defun %t4u-kbd-report (b)
  (when *t4-raw-keys* (return-from %t4u-kbd-report (%t4u-raw-report b)))
  (let ((mods (%t4u-byte b 0)) (newest nil))
    ;; Alt (left #x04, right #x40) and the Windows keys, a Mac's Command (#x08, #x80): a press alone
    ;; (8) and a release (9) as it changes, a Mac's modifiers' events, so an app sees Meta held
    ;; (Lem's M-x, a Terminal's ESC)
    (loop for (bit ks) in '((#x04 #xffe9) (#x40 #xffea) (#x08 #xffeb) (#x80 #xffec))
          for was = (logtest bit (aref *t4u-keys-down* 0)) for now = (logtest bit mods)
          unless (eq was now)
            do (setf *t4-events* (nconc *t4-events*
                                        (list (+ (* (if now 8 9) 1099511627776) ks)))))
    (loop for i from 2 to 7
          do (let ((u (%t4u-byte b i)))
               (when (and (> u 3) (not (find u *t4u-keys-down*)))
                 (let ((ks (%t4u-keysym u mods)))
                   (when ks (%t4u-key ks) (setq newest ks))))))
    (cond (newest (setq *t4u-repeat* (cons newest (+ (%t4u-now-ms) *t4u-repeat-delay-ms*))))
          ((loop for i from 2 to 7 never (> (%t4u-byte b i) 3)) (setq *t4u-repeat* nil)))
    (dotimes (i 8) (setf (aref *t4u-keys-down* i) (%t4u-byte b i)))))

(defun %t4u-repeat-tick ()
  (let ((r *t4u-repeat*))
    (when (and r (>= (%t4u-now-ms) (cdr r)))
      (%t4u-key (car r))
      (setf (cdr r) (+ (%t4u-now-ms) *t4u-repeat-period-ms*)))))

(defun %t4u-s8 (v) (if (> v 127) (- v 256) v))

;; X11's button bits: 1 left 2 middle 4 right; a mouse's: bit 0 left, 1 right, 2 middle
(defun %t4u-mouse-buttons (b) (logior (logand b 1) (if (logbitp 2 b) 2 0) (if (logbitp 1 b) 4 0)))

(defun %t4u-pointer (dx dy buttons wheel)
  "The pointer moved by (DX,DY), Y downward, with a mouse's BUTTONS down and the wheel turned by WHEEL: as
   desk events.  For whatever reports as a mouse does (pc-i2c-hid.lisp's touchpads too)."
  (%t4u-pointer-at (+ *t4-px* (* dx *t4-scale*)) (+ *t4-py* (* dy *t4-scale*)) buttons wheel))

(defun %t4u-pointer-at (x y buttons wheel)
  "The pointer at (X,Y) of the screen, or as near as there is: %T4U-POINTER's, for what says places (pc-hid.lisp)."
  (let ((mask (%t4u-mouse-buttons buttons)))
    (setf *t4-px* (max 0 (min (- *t4-w* 1) x))
          *t4-py* (max 0 (min (- *t4-h* 1) y)))
    (setq *t4u-buttons* mask)
    (%t4-pointer-hide) (%t4-pointer-show)
    (flet ((ev (m) (setf *t4-events* (nconc *t4-events*
                                            (list (+ (* m 281474976710656)
                                                     (%t4-event 12 *t4-px* *t4-py*)))))))
      (ev mask)
      ;; the wheel: X11's buttons 4 (8) and 5 (16), pressed and let go
      (unless (zerop wheel)
        (let ((w (if (plusp wheel) 8 16)))
          (dotimes (i (min 5 (abs wheel))) (ev (logior mask w)) (ev mask)))))))

(defun %t4u-mouse-report (b n)
  "A boot mouse's report of N bytes at B, or one with the wheel after it."
  (%t4u-pointer (%t4u-s8 (%t4u-byte b 1)) (%t4u-s8 (%t4u-byte b 2)) (%t4u-byte b 0)
                (if (> n 3) (%t4u-s8 (%t4u-byte b 3)) 0)))

(defun %t4u-counts () (make-array *t4u-hids* :initial-element 0))
(defvar *t4u-reports* (%t4u-counts) "Reports taken from each keyboard and mouse (*T4U-HID*'s places).")
(defvar *t4u-errors* (%t4u-counts) "Interrupt transfers that ended halted.")
(defvar *t4u-link-repairs* 0)

(defun %t4u-check-links ()
  "The periodic schedule's links as %T4U-HID-BIND made them.  A QH whose link reads 0 sends
   the controller to physical address 0 -- the real-mode interrupt table and the BIOS's data,
   which INT 13h then runs on -- and that was seen once (cause not found): repair and log."
  (%t4u-hid-links
   (lambda (va v)
     (let ((now (%t4u-r va)))
       (unless (= now v)
         (incf *t4u-link-repairs*)
         (%t4u-say "periodic link at ~8,'0X was ~8,'0X, not ~8,'0X: repaired" va now v)
         (%t4u-w va v))))))

(defparameter +t4u-halts-to-reset+ 50)
(defvar *t4u-halt-runs* (%t4u-counts) "Consecutive halted transfers of each bound keyboard and mouse.")
(defvar *t4u-lost* nil
  "Ports with something on them to enumerate: a list of ((hub-addr port) next-ms tries), hub-addr 0
   for a root port.")

(defvar *t4u-watch-next* 0 "When (ms) to look at the ports again.")
(defvar *t4u-watch-due* nil "Whether this round of T4-USB-POLL looks at ports (every controller's).")
(defvar *t4u-watch-n* 0 "The rounds that did.  Root ports are looked at in each, a hub's one a round.")

(defmacro with-t4u-ctx ((c) &body body)
  "BODY with the EHCI code's globals bound to the controller plist C (*T4U-MORE*'s)."
  `(let ((*t4-usb* (getf ,c :ctl)) (*t4u-area* (getf ,c :area)) (*t4-usb-devices* (getf ,c :devices))
         (*t4u-hid* (getf ,c :hid))
         (*t4u-reports* (getf ,c :reports)) (*t4u-errors* (getf ,c :errors))
         (*t4u-halt-runs* (getf ,c :halts)) (*t4u-lost* (getf ,c :lost)))
     ,@body))

(defun %t4u-ctx-now (&optional (hid *t4u-hid*))
  "The controller being worked, as a plist for *T4U-MORE*."
  (list :ctl *t4-usb* :area *t4u-area* :devices *t4-usb-devices* :hid hid
        :reports (%t4u-counts) :errors (%t4u-counts) :halts (%t4u-counts) :lost nil))

(defun t4-usb-poll ()
  "Collect what the bound keyboards and mice reported since the last call, as desk events: the
   controllers', and the boot disk's (t420-usb-disk.lisp T4D-HID-POLL: the rig's Zero)."
  (let ((now (%t4u-now-ms)))
    (setq *t4u-watch-due* (>= now *t4u-watch-next*))
    (when *t4u-watch-due* (setq *t4u-watch-next* (+ now 100)) (incf *t4u-watch-n*)))
  (when *t4-usb* (%t4u-poll-hid))
  ;; the context keeps what recovery changes (%T4U-REENUMERATE: the tree, the bound devices)
  (dolist (c *t4u-more*)
    (with-t4u-ctx (c)
      (%t4u-poll-hid)
      (setf (getf c :devices) *t4-usb-devices* (getf c :hid) *t4u-hid* (getf c :lost) *t4u-lost*)))
  (when (fboundp 'po-poll) (funcall 'po-poll))          ; OHCI's (pc-ohci.lisp)
  (when (fboundp 'pu-poll) (funcall 'pu-poll))          ; UHCI's (pc-uhci.lisp)
  (when (fboundp 't4d-hid-poll) (funcall 't4d-hid-poll))
  (when (fboundp 'px-poll) (funcall 'px-poll))          ; xHCI's (pc-xhci.lisp)
  (when (fboundp 'pc-i2c-hid-poll) (funcall 'pc-i2c-hid-poll))     ; a laptop's touchpad (pc-i2c-hid.lisp)
  (%t4u-repeat-tick))

(defun %t4u-poll-hid ()
  "One controller's keyboards and mice (*T4-USB*, *T4U-AREA*, *T4U-HID* bound to it), and its ports."
  (%t4u-check-links)
  (dotimes (k *t4u-hids*)
    (let ((h (aref *t4u-hid* k)))
      (when h
        (let ((tok (%t4u-r (+ (%t4u-int-td k) 8))))
          (unless (logbitp 7 tok)                                   ; not active: done
            (if (logbitp 6 tok) (incf (aref *t4u-errors* k)) (incf (aref *t4u-reports* k)))
            (%t4u-note-halt k (logbitp 6 tok))
            (unless (logbitp 6 tok)                                 ; not halted
              (let ((n (- (min 64 (third h)) (logand (ash tok -16) #x7FFF))))
                (when (plusp n)
                  (if (= (fifth h) 0)
                      (let ((*t4u-keys-down* (sixth h))) (%t4u-kbd-report (%t4u-int-buf k)))
                      (when (>= n 3) (%t4u-mouse-report (%t4u-int-buf k) n))))))
            (%t4u-arm k))))))
  (when *t4u-watch-due* (%t4u-look)))

;;; ---- a device that stopped answering --------------------------------------------------------------
;;; The user's Microsoft mouse, low speed behind the Anker hub's transaction translator, answered 1119
;;; reports and then only ERR (2026-12-18: qTD status #x41, its error counter spent, ~100 halts a
;;; second).  Re-arming a halted qTD retried it for ever, and the mouse was gone until a reboot.  Now a
;;; device whose transfers halt +T4U-HALTS-TO-RESET+ times in a row has its port reset and is
;;; enumerated again (a new address: the hub's translator and the device both start clean), and the
;;; keyboard and mouse are bound again; one that is not there any more is looked for on that port
;;; every few seconds, so plugging it back in brings it back.

(defun %t4u-note-halt (k halted)
  (if halted
      (when (= (incf (aref *t4u-halt-runs* k)) +t4u-halts-to-reset+)
        (let* ((h (aref *t4u-hid* k)) (dev (first h)) (key (list (getf dev :parent) (getf dev :port))))
          (unless (%t4u-owned-p dev)
            (%t4u-say "~[keyboard~;mouse~] ~A stopped answering (~D halts): its port again"
                      (fifth h) (or (getf dev :name) "?") +t4u-halts-to-reset+)
            (unless (find key *t4u-lost* :key #'first :test #'equal)
              (push (list key 0 0) *t4u-lost*)))))
      (setf (aref *t4u-halt-runs* k) 0)))

;;; ---- devices that come and go ----------------------------------------------------------------------
;;; Every controller's driver (this, pc-xhci.lisp, pc-ohci.lisp, pc-uhci.lisp) looks at its ports ten times
;;; a second: its root ports, which are registers, and one port of its hubs, which is a request.  What was
;;; there and is not is forgotten; what is there and was not is enumerated, and bound if a keyboard or mouse.
;;; What does not answer is asked again later and later.  LOST is a driver's list of the ports to ask, as
;;; *T4U-LOST*: (KEY next-ms tries).

(defun %t4u-looked (lost key on changed dev clear forget)
  "LOST after a look at the port KEY: ON something there, CHANGED since the last look (CLEAR forgets that),
   DEV what the driver has there (FORGET lets it go)."
  (when changed (funcall clear))
  (when (and dev (or changed (not on))) (funcall forget) (setq dev nil))
  (cond ((not on) (if lost (remove key lost :key #'first :test #'equal) lost))
        ((or dev (find key lost :key #'first :test #'equal)) lost)
        (t (cons (list key (+ (%t4u-now-ms) 200) 0) lost))))     ; 200 ms: the plug settles

(defun %t4u-lost-due (lost try)
  "LOST after TRY of each key whose time has come.  TRY's true answer: nothing more to do there."
  (when lost
    (dolist (l lost)
      (when (>= (%t4u-now-ms) (second l))
        (if (ignore-errors (funcall try (first l)))
            (setq lost (remove l lost))
            (setf (second l) (+ (%t4u-now-ms) (if (< (third l) 10) 3000 30000))
                  (third l) (1+ (third l)))))))
  lost)

(defun %t4u-at (hub-addr port)
  (find-if (lambda (d) (and (eql (getf d :parent) hub-addr) (eql (getf d :port) port))) *t4-usb-devices*))

(defun %t4u-owned-p (dev)
  "Whether DEV, or something behind it, is a driver's that looks after it itself: the boot disk (the rig's
   Zero is a disk, a keyboard and a mouse, and its port reset re-addressed it under the disk's feet -- the
   T420 lost its disk 36 s after the desk came up, 2026-12-18), an open USB Ethernet adapter."
  (or (and (boundp '*t4d*) (symbol-value '*t4d*) (eq dev (getf (symbol-value '*t4d*) :dev))
           (not (getf (symbol-value '*t4d*) :gone)))
      (and (boundp '*pun*) (symbol-value '*pun*) (eq dev (getf (symbol-value '*pun*) :dev)))
      (and (= (getf dev :class) 9)
           (some (lambda (d) (and (eql (getf d :parent) (getf dev :addr)) (%t4u-owned-p d))) *t4-usb-devices*))))

(defun %t4u-port-state (hub-addr port)
  "Of PORT of the hub at HUB-ADDR (0: the root port): whether something is plugged in, whether that changed
   since it was last cleared, and whether the port said."
  (if (zerop hub-addr)
      (let ((v (%t4u-r (%t4u-portsc port))))                    ; bit 13: a companion controller has it
        (values (and (logbitp 0 v) (not (logbitp 13 v))) (logbitp 1 v) t))
      (let ((hub (%t4u-dev hub-addr)))
        (if (and hub (> (%t4u-ctl hub #xA3 0 0 port 4) 0))
            (values (logbitp 0 (%t4u-byte (%t4u-data-buf) 0)) (logbitp 0 (%t4u-byte (%t4u-data-buf) 2)) t)
            (values nil nil nil)))))

(defun %t4u-port-connected-p (hub-addr port) (values (%t4u-port-state hub-addr port)))

(defun %t4u-clear-change (hub-addr port)
  (if (zerop hub-addr)
      (let* ((sc (%t4u-portsc port)) (v (%t4u-r sc)))
        (%t4u-w sc (logior (logand v (lognot #x2A)) #x02)))     ; write 1 to clear it, PE kept
      (let ((hub (%t4u-dev hub-addr))) (when hub (%t4u-ctl hub #x23 1 16 port 0)))))

(defun %t4u-forget (dev)
  "DEV, and what is behind it if a hub, out of the tree, their keyboards and mice let go."
  (dolist (d *t4-usb-devices*)
    (when (eql (getf d :parent) (getf dev :addr)) (%t4u-forget d)))
  (setf *t4-usb-devices* (remove dev *t4-usb-devices*))
  (when (find dev *t4u-hid* :key #'first)
    (dotimes (k *t4u-hids*)
      (when (eq dev (first (aref *t4u-hid* k)))
        (setf (aref *t4u-hid* k) nil (aref *t4u-halt-runs* k) 0)))
    (setq *t4u-repeat* nil)                                     ; a key held as it went
    (%t4u-hid-schedule)))

(defun %t4u-reenumerate (hub-addr port)
  "Reset PORT of the hub at HUB-ADDR, enumerate what is there, bind its keyboards and mice.
   Whether a device answered on it."
  (let ((old (%t4u-at hub-addr port)))
    (when old (%t4u-forget old))
    (let ((had *t4-usb-devices*)
          ;; the next address after every one in use (the bring-up's counter was its own binding)
          (*t4u-next-addr* (1+ (reduce #'max *t4-usb-devices* :key (lambda (d) (getf d :addr))
                                       :initial-value 0))))
      (if (zerop hub-addr)
          (%t4u-root-port port)
          (let ((hub (%t4u-dev hub-addr))) (when hub (%t4u-port hub port))))
      (let ((new (remove-if (lambda (d) (member d had)) *t4-usb-devices*)))
        (when new
          (mapc #'%t4u-hid-bind-dev new)
          (%t4u-hid-schedule)
          t)))))

(defun %t4u-look-at (hub-addr port)
  (multiple-value-bind (on changed said) (%t4u-port-state hub-addr port)
    (when said
      (let ((dev (%t4u-at hub-addr port)))
        (unless (and dev (%t4u-owned-p dev))
          (setq *t4u-lost*
                (%t4u-looked *t4u-lost* (list hub-addr port) on changed dev
                             (lambda () (%t4u-clear-change hub-addr port))
                             (lambda () (%t4u-say "~A: unplugged" (or (getf dev :name) (getf dev :addr)))
                               (%t4u-forget dev)))))))))

(defun %t4u-look ()
  "This controller's round of looking at ports, and the ports due to be asked again."
  (loop for p from 1 to (or (getf *t4-usb* :ports) 0) do (%t4u-look-at 0 p))
  (let ((n (reduce #'+ *t4-usb-devices* :key (lambda (d) (or (getf d :hub-ports) 0)))))
    (when (plusp n)
      (let ((i (mod *t4u-watch-n* n)))
        (dolist (d *t4-usb-devices*)
          (let ((ports (or (getf d :hub-ports) 0)))
            (when (< i ports) (%t4u-look-at (getf d :addr) (+ i 1)) (return))
            (decf i ports))))))
  (setq *t4u-lost*
        (%t4u-lost-due *t4u-lost*
                       (lambda (key)
                         (destructuring-bind (hub-addr port) key
                           (or (not (%t4u-port-connected-p hub-addr port))
                               (%t4u-reenumerate hub-addr port)))))))

;;; ---- bring-up -----------------------------------------------------------------------------------

(defun t4-usb-start ()
  "Take the controllers (%T4U-CONTROLLERS), enumerate each one's bus, bind the keyboards
   and mice on each.  The first is *T4-USB* and its globals; the rest go on *T4U-MORE*, each with
   its own 64 KB of schedules after the first's.  The devices found."
  ;; the boot disk's controller is there already, when it had a keyboard or a mouse and no disk of
  ;; the desk's (t420-usb-disk.lisp %T4D-ADOPT-HID): kept, after the others
  (let ((k 0) (n 0)
        (kept (and (boundp '*t4d-area*)
                   (remove (symbol-value '*t4d-area*) *t4u-more* :test-not #'eql :key (lambda (c) (getf c :area))))))
    (setf *t4-usb* nil *t4-usb-devices* nil *t4u-next-addr* 1 *t4u-more* nil *t4u-hid* (%t4u-no-hid))
    (dolist (bdf (%t4u-controllers))
      ;; 64 KB each from #x0F300000, not USB audio's (#x0F320000, t420-usb-audio.lisp) nor the
      ;; boot disk's (#x0F380000)
      (when (< k (length *t4u-areas*))
        (let ((*t4u-area* (nth k *t4u-areas*)) (*t4-usb-devices* nil) (*t4u-next-addr* 1)
              (*t4u-hid* (%t4u-no-hid)) (*t4-usb* nil))
          ;; %T4U-TAKE binds *T4-USB* while it works and answers the plist: it is set here
          (when (setq *t4-usb* (ignore-errors (apply #'%t4u-take bdf)))
            (dotimes (p (getf *t4-usb* :ports))
              (ignore-errors (%t4u-root-port (+ p 1))))
            (ignore-errors (%t4u-hid-bind))
            (incf n (length *t4-usb-devices*))
            (push (%t4u-ctx-now) *t4u-more*)
            (incf k)))))
    (setq *t4u-more* (nreverse *t4u-more*))
    ;; the first, into the globals (the settings panel's controller)
    (let ((c (pop *t4u-more*)))
      (when c
        (setf *t4-usb* (getf c :ctl) *t4u-area* (getf c :area) *t4-usb-devices* (getf c :devices)
              *t4u-hid* (getf c :hid))))
    (setq *t4u-more* (append *t4u-more* kept))
    ;; then the companions, which have the ports the EHCI controllers just let go of
    (dolist (f '(po-start pu-start))
      (when (fboundp f) (incf n (or (ignore-errors (funcall f)) 0))))
    n))
