;;;; pc-ohci.lisp -- USB keyboards and mice on OHCI controllers (x64 desk).
;;;;
;;;; WHERE OHCI IS.  Full- and low-speed USB beside EHCI on chipsets without Intel's rate-matching
;;;; hub: NVIDIA's MCP79 (the 2008-2010 MacBooks, MacBook Pros, Mac minis, iMacs -- the internal
;;;; keyboard and trackpad are a full-speed device on its OHCI), AMD and SiS chipsets, and many
;;;; ARM boards.  An EHCI beside it owns every port until it hands one to its companion
;;;; (t420-usb.lisp: a port whose device is not high speed is released), so the EHCI controllers
;;;; are taken first (T4-USB-START calls PO-START last).
;;;;
;;;; THE CONTROLLER (OHCI 1.0a).  Registers at BAR 0.  The host controller communications area
;;;; (HCCA, 256 bytes) holds the 32-entry interrupt table; endpoint descriptors (EDs, 16 bytes)
;;;; on the control list and in the interrupt table each hold a queue of transfer descriptors
;;;; (TDs, 16 bytes) that ends in a dummy TD the controller does not run: a transfer is queued by
;;;; filling the dummy, giving it a new dummy after it, and moving the ED's tail pointer there.
;;;; A TD is done when its condition code is no longer "not accessed" (the ED's head reaches its
;;;; tail).  Polled: no interrupts.  Low-speed devices are an ED bit (the controller sends the
;;;; preamble a full-speed hub needs).
;;;;
;;;; MEMORY.  The controller reads its schedules by physical address (32 bits): each controller
;;;; has 16 KB of the xHCI block (pc-xhci.lisp, #x0F400000) after the xHCI's own page tables,
;;;; +#x50000 + 16 KB * k, four controllers at most.  RAM is identity-mapped on x64 (VA = PA).
;;;;   +#x000 HCCA          +#x100 control ED
;;;;   +#x200 control TDs (setup, data, status, dummy)  +#x400 setup packet
;;;;   +#x1000 control data (4 KB)
;;;; and for each of the eight keyboards and mice bound at once:
;;;;   +#x2000 EDs          +#x2100 interrupt TDs, two each, alternating      +#x2800 reports

(in-package :cl-user)

(defvar *po-ctls* nil
  "The OHCI controllers taken: plists (:bdf :base :area :ports :devices :hid :next :reports :errors).")
(defvar *po-log* nil "What bring-up said, newest first.")

(defun %po-say (fmt &rest args)
  (let ((s (apply #'format nil fmt args)))
    (push s *po-log*)
    (when (fboundp 't4-log) (funcall 't4-log "ohci: ~A" s))
    s))

;;; ---- words -------------------------------------------------------------------------------------
(defun %po-w (a v) (modus-int::%mmio-write32 a (logand v #xFFFFFFFF)))
(defun %po-r (a) (modus-int::%mmio-read32 a))
(defun %po-clear (a bytes) (loop for o from 0 below bytes by 4 do (%po-w (+ a o) 0)))
(defun %po-byte (a i) (mem-ref (+ a i) :u8))
(defun %po-u16 (a i) (logior (%po-byte a i) (ash (%po-byte a (+ i 1)) 8)))
(defun %po-sleep (ms) (modus-int::%sleep-ms ms))
(defun %po-wait (pred ms)
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (when (funcall pred) (return t))
          (when (> (get-internal-real-time) end) (return nil)))))

(defun %po-reg (c off) (+ (getf c :base) off))
(defun %po-rr (c off) (%po-r (%po-reg c off)))
(defun %po-rw (c off v) (%po-w (%po-reg c off) v))
(defun %po-port (c p) (%po-reg c (+ #x54 (* 4 (- p 1)))))

(defun %po-at (c off) (+ (getf c :area) off))
(defun %po-hcca (c) (%po-at c #x000))
(defun %po-ctl-ed (c) (%po-at c #x100))
(defun %po-int-ed (c k) (%po-at c (+ #x2000 (* k #x10))))
(defun %po-ctl-td (c i) (%po-at c (+ #x200 (* i #x10))))
(defun %po-int-td (c k i) (%po-at c (+ #x2100 (* k #x20) (* i #x10))))
(defun %po-setup (c) (%po-at c #x400))
(defun %po-report-buf (c k) (%po-at c (+ #x2800 (* k #x40))))
(defun %po-data (c) (%po-at c #x1000))

;;; ---- finding and taking ------------------------------------------------------------------------
(defun %po-find ()
  "Every OHCI controller on the PCI bus: (bus dev fn) each."
  (let ((out nil))
    (dotimes (bus 256)
      (dotimes (dev 32)
        (let ((id0 (modus-int::pci-config-read bus dev 0 0)))
          (unless (= (logand id0 #xFFFF) #xFFFF)
            (let ((fns (if (logbitp 23 (modus-int::pci-config-read bus dev 0 #xC)) 8 1)))
              (dotimes (fn fns)
                (let ((id (modus-int::pci-config-read bus dev fn 0)))
                  (when (and (/= (logand id #xFFFF) #xFFFF)
                             (= (ash (modus-int::pci-config-read bus dev fn 8) -8) #x0C0310))
                    (push (list bus dev fn) out)))))))))
    (nreverse out)))

(defun %po-take (bus dev fn k)
  "Take the OHCI controller at BUS:DEV.FN from the firmware, reset it, run it with an empty
   control list and interrupt table.  Its plist, or NIL."
  (modus-int::pci-config-write bus dev fn 4 (logior (modus-int::pci-config-read bus dev fn 4) 6))
  (let* ((bar (logand (modus-int::pci-config-read bus dev fn #x10) (lognot #xFFF)))
         (c (list :bdf (list bus dev fn) :base (modus-int::pc-mmio-map bar #x1000)
                  :area (+ #x0F450000 (* k #x4000)) :devices nil :hid (%t4u-no-hid) :lost nil :next 1
                  :cur (%t4u-counts) :reports (%t4u-counts) :errors (%t4u-counts))))
    ;; the firmware's: SMM's (InterruptRouting) -- ask for it (OwnershipChangeRequest) -- and the
    ;; legacy keyboard emulation off
    (when (logbitp 8 (%po-rr c 4))
      (%po-rw c 8 (ash 1 3))
      (unless (%po-wait (lambda () (not (logbitp 8 (%po-rr c 4)))) 500)
        (%po-say "~X:~X.~X: SMM kept it; taking it anyway" bus dev fn)))
    (when (logbitp 8 (%po-rr c 0)) (%po-rw c #x100 0))
    (let ((fi (let ((v (logand (%po-rr c #x34) #x3FFF))) (if (< v #x2000) #x2EDF v))))
      (%po-rw c #x14 #xFFFFFFFF)                        ; every interrupt off: polled
      (%po-rw c 8 1)                                    ; HostControllerReset
      (unless (%po-wait (lambda () (not (logbitp 0 (%po-rr c 8)))) 50)
        (%po-say "~X:~X.~X: reset did not finish" bus dev fn)
        (return-from %po-take nil))
      ;; within 2 ms of the reset: the schedules, then operational
      (%po-clear (getf c :area) #x3000)
      (let ((ed (%po-ctl-ed c)))
        (%po-w ed (ash 1 14))                           ; skipped until a transfer
        (%po-w (+ ed 4) (%po-ctl-td c 3)) (%po-w (+ ed 8) (%po-ctl-td c 3)))
      (%po-rw c #x18 (%po-hcca c))
      (%po-rw c #x20 (%po-ctl-ed c))
      (%po-rw c #x24 0)
      (%po-rw c #x28 0)
      (%po-rw c #x34 (logior (if (logbitp 31 (%po-rr c #x34)) 0 (ash 1 31))
                             (ash (floor (* (- fi 210) 6) 7) 16) fi))
      (%po-rw c #x40 (floor (* fi 9) 10))
      (%po-rw c #x44 #x628)
      (%po-rw c #xC #xFFFFFFFF)
      ;; operational, periodic and control lists on, 4:1 control/bulk
      (%po-rw c 4 (logior 3 (ash 1 2) (ash 1 4) (ash 2 6))))
    ;; the root hub's ports, powered (globally, and per port where they switch one at a time)
    (let* ((da (%po-rr c #x48)) (n (logand da #xFF)))
      (setf (getf c :ports) n)
      (%po-rw c #x50 (ash 1 16))
      (dotimes (p n) (%po-w (%po-port c (+ p 1)) (ash 1 8)))
      (%po-sleep (max 20 (* 2 (ash da -24)))))
    (%po-say "took ~X:~X.~X (~8,'0X), ~D ports" bus dev fn
             (modus-int::pci-config-read bus dev fn 0) (getf c :ports))
    c))

;;; ---- control transfers -------------------------------------------------------------------------
(defun %po-td (va dp toggle buf len next &key round)
  "Fill the general TD at VA: DP 0 setup, 1 out, 2 in; TOGGLE 0/1 (DATA0/1), or NIL from the ED."
  (%po-w va (logior (if round (ash 1 18) 0) (ash dp 19) (ash 7 21)
                    (if toggle (ash (logior 2 toggle) 24) 0) (ash #xF 28)))
  (%po-w (+ va 4) (if (plusp len) buf 0))
  (%po-w (+ va 8) next)
  (%po-w (+ va 12) (if (plusp len) (+ buf len -1) 0)))

(defun %po-cc (va) (ash (%po-r va) -28))

(defun %po-control (c dev rtype req value index len)
  "A control transfer to DEV (a plist with :addr :low :mps0), data in or out of (%PO-DATA C):
   the bytes moved, or NIL."
  (let* ((ed (%po-ctl-ed c)) (setup (%po-setup c)) (data (%po-data c))
         (in (logbitp 7 rtype))
         (td0 (%po-ctl-td c 0)) (td1 (%po-ctl-td c 1)) (td2 (%po-ctl-td c 2)) (dummy (%po-ctl-td c 3)))
    ;; the ED skipped while it is rewritten, a frame for the controller to let go of it
    (%po-w ed (logior (%po-r ed) (ash 1 14)))
    (%po-sleep 1)
    (%po-w setup (logior rtype (ash req 8) (ash value 16)))
    (%po-w (+ setup 4) (logior index (ash len 16)))
    (%po-clear dummy 16)
    (%po-td td0 0 0 setup 8 (if (plusp len) td1 td2))
    (when (plusp len) (%po-td td1 (if in 2 1) 1 data len td2 :round t))
    (%po-td td2 (if (and in (plusp len)) 1 2) 1 0 0 dummy)
    (%po-w (+ ed 4) dummy)
    (%po-w (+ ed 8) td0)                                 ; head, toggle carry and halt cleared
    (%po-w (+ ed 12) 0)
    (%po-w ed (logior (getf dev :addr) (if (getf dev :low) (ash 1 13) 0)
                      (ash (or (getf dev :mps0) 8) 16)))  ; EN 0, D from the TD, not skipped
    (%po-rw c 8 (ash 1 1))                               ; ControlListFilled
    (let ((ok (%po-wait (lambda () (or (/= (%po-cc td2) #xF) (logbitp 0 (%po-r (+ ed 8))))) 500)))
      (%po-rw c #xC 2)                                   ; WritebackDoneHead, acknowledged
      (cond ((not ok) nil)
            ((logbitp 0 (%po-r (+ ed 8))) nil)          ; halted: a stall or an error
            ((or (/= (%po-cc td0) 0) (/= (%po-cc td2) 0)) nil)
            ((zerop len) 0)
            (t (let ((cbp (%po-r (+ td1 4)))) (if (zerop cbp) len (- cbp data))))))))

(defun %po-get-descriptor (c dev type index len)
  (%po-control c dev #x80 6 (logior (ash type 8) index) 0 len))

;;; ---- devices and hubs --------------------------------------------------------------------------
(defun %po-address (c low where parent port)
  "The device just reset at address 0 (LOW: low speed), given the next address: its plist, or NIL."
  (let ((dev (list :addr 0 :low low :mps0 8 :where where :parent parent :port port :class 0 :hub-ports 0 :depth 0)))
    (unless (>= (or (%po-get-descriptor c dev 1 0 8) 0) 8) (return-from %po-address nil))
    (let ((mps0 (max 8 (%po-byte (%po-data c) 7))) (a (getf c :next)))
      (setf (getf dev :mps0) mps0)
      (unless (%po-control c dev #x00 5 a 0 0) (return-from %po-address nil))   ; SET_ADDRESS
      (%po-sleep 5)
      (setf (getf c :next) (+ a 1) (getf dev :addr) a)
      (when (>= (or (%po-get-descriptor c dev 1 0 18) 0) 18)
        (setf (getf dev :id) (logior (ash (%po-u16 (%po-data c) 8) 16) (%po-u16 (%po-data c) 10))
              (getf dev :class) (%po-byte (%po-data c) 4))
        (%po-say "~A: ~8,'0X class ~D, ~:[full~;low~] speed, address ~D"
                 where (getf dev :id) (getf dev :class) low a)
        dev))))

(defun %po-device (c low where depth parent port)
  "Address the device just reset on PORT of the hub at address PARENT (0: the root hub); walk or bind it."
  (let ((dev (ignore-errors (%po-address c low where parent port))))
    (when dev
      (push dev (getf c :devices))
      (if (= (getf dev :class) 9)
          (ignore-errors (%po-hub c dev depth))
          (ignore-errors (%po-bind c dev))))))

(defun %po-hub (c hub depth)
  "Configure HUB (full speed: the only kind on OHCI) and walk its ports."
  (when (>= depth 5) (return-from %po-hub nil))
  (%po-get-descriptor c hub 2 0 9)
  (%po-control c hub #x00 9 (%po-byte (%po-data c) 5) 0 0)            ; SET_CONFIGURATION
  (unless (>= (or (%po-control c hub #xA0 6 #x2900 0 9) 0) 7) (return-from %po-hub nil))
  (let ((ports (%po-byte (%po-data c) 2)) (good (* 2 (%po-byte (%po-data c) 5))))
    (%po-say "~A: a hub, ~D ports" (getf hub :where) ports)
    (loop for p from 1 to ports do (%po-control c hub #x23 3 8 p 0))   ; PORT_POWER
    (%po-sleep (+ good 100))
    (setf (getf hub :hub-ports) (min ports 15) (getf hub :depth) depth)
    (loop for p from 1 to (min ports 15)
          do (when (logbitp 0 (or (%po-hub-status c hub p) 0)) (%po-hub-port c hub p)))))

(defun %po-hub-status (c hub p)
  "Port P of HUB: its status, and what changed << 16; or NIL."
  (when (eql (%po-control c hub #xA3 0 0 p 4) 4)
    (logior (%po-u16 (%po-data c) 0) (ash (%po-u16 (%po-data c) 2) 16))))

(defun %po-hub-port (c hub p)
  "Reset port P of HUB; address what is behind it."
  (%po-control c hub #x23 3 4 p 0)                             ; PORT_RESET
  (%po-wait (lambda () (logbitp 20 (or (%po-hub-status c hub p) 0))) 500)
  (%po-sleep 20)
  (let ((st (or (%po-hub-status c hub p) 0)))
    (dolist (f '(20 16 17)) (%po-control c hub #x23 1 f p 0))
    (when (logbitp 1 st)
      (%po-device c (logbitp 9 st) (format nil "~A.~D" (getf hub :where) p) (+ (getf hub :depth) 1)
                  (getf hub :addr) p))))

(defun %po-root-port (c p)
  "Reset root port P; address what is behind it."
  (let ((ps (%po-port c p)))
    (when (logbitp 0 (%po-r ps))
      (%po-w ps (ash 1 4))                                               ; SetPortReset
      (%po-wait (lambda () (logbitp 20 (%po-r ps))) 100)
      (%po-w ps (logior (ash 1 20) (ash 1 16) (ash 1 17)))              ; clear PRSC CSC PESC
      (%po-sleep 10)
      (when (logbitp 1 (%po-r ps))
        (%po-device c (logbitp 9 (%po-r ps))
                    (format nil "~X:~X.~X port ~D" (first (getf c :bdf)) (second (getf c :bdf))
                            (third (getf c :bdf)) p)
                    0 0 p)))))

;;; ---- HID ---------------------------------------------------------------------------------------
(defun %po-hid-scan (c dev)
  "DEV's boot keyboard / mouse interfaces: ((proto iface ep mps cfg) ...)."
  (when (>= (or (%po-get-descriptor c dev 2 0 9) 0) 9)
    (let ((total (min 1024 (%po-u16 (%po-data c) 2))))
      (when (>= (or (%po-get-descriptor c dev 2 0 total) 0) 9)
        (let ((b (%po-data c)) (cfg (%po-byte (%po-data c) 5)) (pos 0) (iface nil) (proto 0) (out nil))
          (loop while (< pos total)
                do (let ((len (%po-byte b pos)) (typ (%po-byte b (+ pos 1))))
                     (when (zerop len) (return))
                     (cond ((= typ 4)
                            (if (and (= (%po-byte b (+ pos 5)) 3) (= (%po-byte b (+ pos 6)) 1)
                                     (member (%po-byte b (+ pos 7)) '(1 2)))
                                (setq iface (%po-byte b (+ pos 2)) proto (%po-byte b (+ pos 7)))
                                (setq iface nil)))
                           ((and (= typ 5) iface (logbitp 7 (%po-byte b (+ pos 2)))
                                 (= (logand (%po-byte b (+ pos 3)) 3) 3))
                            (push (list proto iface (logand (%po-byte b (+ pos 2)) #xF)
                                        (logand (%po-u16 b (+ pos 4)) #x7FF) cfg)
                                  out)
                            (setq iface nil)))
                     (incf pos len)))
          (nreverse out))))))

(defun %po-arm (c k)
  "Queue one report transfer on interrupt ED K: fill its dummy TD, the other one the new dummy."
  (let* ((h (aref (getf c :hid) k)) (ed (%po-int-ed c k))
         (i (aref (getf c :cur) k)) (td (%po-int-td c k i)) (next (%po-int-td c k (- 1 i))))
    (%po-clear next 16)
    (%po-td td 2 nil (%po-report-buf c k) (min 64 (third h)) next :round t)
    (%po-w (+ ed 4) next)))

(defun %po-int-chain (c)
  "The interrupt table: every entry -> the first bound ED -> the next ..."
  (let ((chain 0))
    (loop for k from (- *t4u-hids* 1) downto 0
          do (when (aref (getf c :hid) k)
               (%po-w (+ (%po-int-ed c k) 12) chain)
               (setq chain (%po-int-ed c k))))
    (dotimes (i 32) (%po-w (+ (%po-hcca c) (* 4 i)) chain))))

(defun %po-bind (c dev)
  "Bind DEV's boot keyboard and boot mouse interfaces."
  (let ((configured nil))
    (dolist (i (ignore-errors (%po-hid-scan c dev)))
      (destructuring-bind (proto iface ep mps cfg) i
        (let ((kind (- proto 1)) (k (position nil (getf c :hid))))
          (when k
            (unless configured (%po-control c dev #x00 9 cfg 0 0) (setq configured t))
            (%po-control c dev #x21 #x0B 0 iface 0)              ; SET_PROTOCOL: boot
            (%po-control c dev #x21 #x0A 0 iface 0)              ; SET_IDLE: report on change
            (let ((ed (%po-int-ed c k)) (td (%po-int-td c k 0)))
              (setf (aref (getf c :hid) k) (list dev ep (min 64 mps) iface kind (make-array 8 :initial-element 0)) (aref (getf c :cur) k) 0)
              (%po-clear (%po-int-td c k 0) 32)
              (%po-w (+ ed 4) td) (%po-w (+ ed 8) td)
              (%po-w ed (logior (getf dev :addr) (ash ep 7) (if (getf dev :low) (ash 1 13) 0)
                                (ash (min 64 mps) 16)))
              (%po-arm c k)
              (%po-int-chain c))
            (%po-say "~[keyboard~;mouse~]: ~A, endpoint ~D" kind (getf dev :where) ep)))))))

(defun %po-events (c)
  "C's keyboards' and mice's reports since the last call, as desk events."
  (%po-rw c #xC 2)                                       ; WritebackDoneHead, acknowledged
  (dotimes (k *t4u-hids*)
    (let ((h (aref (getf c :hid) k)))
      (when h
        (let* ((ed (%po-int-ed c k)) (head (%po-r (+ ed 8))))
          (cond ((logbitp 0 head)                        ; halted: count it, let it run again
                 (incf (aref (getf c :errors) k))
                 (%po-w (+ ed 8) (logand head (lognot 3))))
                ((= (logand head (lognot #xF)) (logand (%po-r (+ ed 4)) (lognot #xF)))
                 ;; the armed TD is done: its report, then the next one
                 (let* ((i (aref (getf c :cur) k)) (td (%po-int-td c k i)))
                   (when (zerop (%po-cc td))
                     (let* ((cbp (%po-r (+ td 4))) (b (%po-report-buf c k))
                            (n (if (zerop cbp) (third h) (- cbp b))))
                       (incf (aref (getf c :reports) k))
                       (when (plusp n)
                         (if (= (fifth h) 0)
                             (let ((*t4u-keys-down* (sixth h))) (%t4u-kbd-report b))
                             (when (>= n 3) (%t4u-mouse-report b n))))))
                   (setf (aref (getf c :cur) k) (- 1 i))
                   (%po-arm c k)))))))))

;;; ---- devices that come and go: t420-usb.lisp's rules ---------------------------------------------
(defun %po-dev (c addr) (find addr (getf c :devices) :key (lambda (d) (getf d :addr))))
(defun %po-dev-at (c parent p)
  (find-if (lambda (d) (and (eql (getf d :parent) parent) (eql (getf d :port) p))) (getf c :devices)))

(defun %po-forget (c dev)
  "DEV, and what is behind it if a hub, off the list, their keyboards and mice let go."
  (dolist (d (getf c :devices))
    (when (eql (getf d :parent) (getf dev :addr)) (%po-forget c d)))
  (setf (getf c :devices) (remove dev (getf c :devices)))
  (let ((hid (getf c :hid)))
    (dotimes (k *t4u-hids*)
      (when (and (aref hid k) (eq dev (first (aref hid k))))
        (setf (aref hid k) nil)
        (%po-int-chain c)
        (setq *t4u-repeat* nil))))
  (%po-sleep 2))                                                  ; the frame it was in goes by

(defun %po-port-state (c parent p)
  (if (zerop parent)
      (let ((v (%po-r (%po-port c p)))) (values (logbitp 0 v) (logbitp 16 v) t))
      (let* ((hub (%po-dev c parent)) (v (and hub (%po-hub-status c hub p))))
        (if v (values (logbitp 0 v) (logbitp 16 v) t) (values nil nil nil)))))

(defun %po-look-at (c parent p)
  (multiple-value-bind (on changed said) (%po-port-state c parent p)
    (when said
      (let ((dev (%po-dev-at c parent p)))
        (setf (getf c :lost)
              (%t4u-looked (getf c :lost) (list parent p) on changed dev
                           (lambda ()
                             (if (zerop parent)
                                 (%po-w (%po-port c p) (ash 1 16))
                                 (%po-control c (%po-dev c parent) #x23 1 16 p 0)))
                           (lambda () (%po-say "~A: unplugged" (getf dev :where)) (%po-forget c dev))))))))

(defun %po-look (c)
  "C's round of looking at ports: its root ports, one hub port, and those due to be asked again."
  (dotimes (i (getf c :ports)) (%po-look-at c 0 (+ i 1)))
  (let ((n (reduce #'+ (getf c :devices) :key (lambda (d) (getf d :hub-ports)))))
    (when (plusp n)
      (let ((i (mod *t4u-watch-n* n)))
        (dolist (d (getf c :devices))
          (let ((ports (getf d :hub-ports)))
            (when (< i ports) (%po-look-at c (getf d :addr) (+ i 1)) (return))
            (decf i ports))))))
  (setf (getf c :lost)
        (%t4u-lost-due (getf c :lost)
                       (lambda (key)
                         (destructuring-bind (parent p) key
                           (or (not (values (%po-port-state c parent p)))
                               (%po-dev-at c parent p)
                               (progn
                                 (setf (getf c :next)              ; after every address in use
                                       (1+ (reduce #'max (getf c :devices) :key (lambda (d) (getf d :addr))
                                                                           :initial-value 0)))
                                 (if (zerop parent) (%po-root-port c p) (%po-hub-port c (%po-dev c parent) p))
                                 (%po-dev-at c parent p))))))))

;;; ---- the desk's calls --------------------------------------------------------------------------
(defun po-start ()
  "Take the OHCI controllers, address what is on their ports, bind their keyboards and
   mice.  The number of devices found."
  (setq *po-log* nil *po-ctls* nil)
  (let ((k 0))
    (dolist (bdf (%po-find))
      (when (< k 4)
        (let ((c (ignore-errors (%po-take (first bdf) (second bdf) (third bdf) k))))
          (when c
            (incf k)
            (dotimes (p (getf c :ports)) (ignore-errors (%po-root-port c (+ p 1))))
            (push c *po-ctls*))))))
  (setq *po-ctls* (nreverse *po-ctls*))
  (reduce #'+ *po-ctls* :key (lambda (c) (length (getf c :devices)))))

(defun po-poll ()
  (dolist (c *po-ctls*)
    (%po-events c)
    (when *t4u-watch-due* (%po-look c))))
