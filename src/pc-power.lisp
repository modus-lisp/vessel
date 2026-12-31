;;;; pc-power.lisp -- the desk's Power menu: Restart and Shut Down, with everything written to the disk first.
;;;;
;;;;   (pc-restart)     (pc-shut-down)
;;;;
;;;; SHUTTING DOWN is ACPI's sleep state S5: a type and an "enter" bit written to the power management control
;;;; register.  Where that register is stands in the FADT; the type is in the package _S5_ of the DSDT (or an SSDT), a
;;;; list of small constants that is read here without an interpreter.  (An operating system runs the methods _PTS
;;;; and _GTS first; they are programs, and are not run.)  Intel's chipsets have a fallback: their register is found
;;;; in the LPC bridge and their S5 is type 7.
;;;; RESTARTING is the chipset's reset register, then the FADT's, then the keyboard controller's line.

(in-package :cl-user)

(defun %pcw-say (fmt &rest args) (t4-log "power: ~?" fmt args))

(defun %pcw-save ()
  "What is not on the disk yet goes there."
  (handler-case (progn (when (fboundp 'pc-session-save) (funcall 'pc-session-save)) (when (fboundp '%pcv-flush) (funcall '%pcv-flush)) (t4-log-flush) (pc-disk-sync)) (error (e) (%pcw-say "not everything was saved: ~A" e) nil)))

;;; ---- what ACPI's tables say ---------------------------------------------------------------------------------

(defun %pcw-s5 (tables)
  "The two sleep types of _S5_ as a list, or NIL: Name(_S5_, Package(n) {a, b ...}), each a byte or Zero or One."
  (loop for (s a n) in tables
        when (member s '("DSDT" "SSDT") :test #'string=)
          do (loop for i from (+ a 36) below (+ a n -16)
                   do (when (and (= (mem-ref i :u8) #x5F) (= (%acpi-u32 i) #x5F35535F) (= (mem-ref (+ i 4) :u8) #x12))
                        (let ((p (+ i 7 (ash (mem-ref (+ i 5) :u8) -6))))        ; past the length and the count
                          (flet ((small ()
                                   (let ((b (mem-ref p :u8)))
                                     (incf p)
                                     (case b (0 0) (1 1) (#x0A (prog1 (mem-ref p :u8) (incf p))) (t nil)))))
                            (let* ((x (small)) (y (small)))
                              (when x (return-from %pcw-s5 (list (logand x 7) (logand (or y x) 7)))))))))))

(defun %pcw-plan (&optional (tables (acpi-tables)))
  "How this machine is turned off, a plist: :A and :B, the control registers' ports (0: none), :TYPES, :SMI and :ENABLE
   (ACPI's switch), :EVENTS and :GPES ((port . octets) ...).  NIL: it is not known."
  (let ((f (second (find "FACP" tables :key #'first :test #'string=))) (types (%pcw-s5 tables)))
    (cond ((and f types (plusp (%acpi-u32 (+ f 64))))
           (flet ((block-at (at len) (when (plusp (%acpi-u32 (+ f at))) (list (cons (%acpi-u32 (+ f at)) (mem-ref (+ f len) :u8))))))
             (list :a (%acpi-u32 (+ f 64)) :b (%acpi-u32 (+ f 68)) :types types
                   :smi (%acpi-u32 (+ f 48)) :enable (mem-ref (+ f 52) :u8)
                   :events (append (block-at 56 88) (block-at 60 88)) :gpes (append (block-at 80 92) (block-at 84 93)))))
          ;; Intel's LPC bridge, 0:31.0: PMBASE at #x40
          ((and (= #x8086 (logand #xFFFF (modus-int::pci-config-read 0 31 0 0)))
                (let ((base (logand #xFF80 (modus-int::pci-config-read 0 31 0 #x40))))
                  (when (plusp base)
                    (list :a (+ base 4) :b 0 :types '(7 7) :smi 0 :enable 0 :events (list (cons base 4)) :gpes nil))))))))

;;; ---- off, and on again --------------------------------------------------------------------------------------

(defvar *pcw-out8* nil "The routine that writes an octet to a port known only at run time.")
(defun %pcw-out8 (port v)
  "An octet to PORT (pc-uhci.lisp's routines write words: the neighbour's register too)."
  (setf (mem-ref #x0F4FF080 :u32) port (mem-ref #x0F4FF084 :u32) (logand v #xFF))
  ;; push rdx; push rbx; mov ebx,0x0F4FF080; mov edx,[rbx]; mov eax,[rbx+4]; out dx,al; pop rbx; pop rdx; xor eax,eax; ret
  (funcall (or *pcw-out8*
               (setq *pcw-out8* (%t4x-install-code '(#x52 #x53 #xBB #x80 #xF0 #x4F #x0F #x8B #x13 #x8B #x43 #x04 #xEE
                                                     #x5B #x5A #x31 #xC0 #xC3))))))

(defun %pcw-off (plan)
  (destructuring-bind (&key a b types smi enable events gpes) plan
    ;; ACPI's own mode, if the firmware still has the registers
    (when (and (evenp (%pu-in16 a)) (plusp smi) (plusp enable))
      (%pcw-out8 smi enable)
      (loop repeat 100 while (evenp (%pu-in16 a)) do (modus-int::%sleep-ms 5)))
    ;; nothing that already happened, and no device, is to start it again; the power button always does
    (loop for (port . n) in gpes
          do (loop for k from (floor n 2) below (- n 1) by 2 do (%pu-out16 (+ port k) 0))
             (loop for k from 0 below (- (floor n 2) 1) by 2 do (%pu-out16 (+ port k) #xFFFF)))
    (loop for (port . nil) in events do (%pu-out16 port #xFFFF))
    (flet ((enter (port type)
             (let ((v (logior (logand (%pu-in16 port) #xC3FF) (ash type 10))))
               (%pu-out16 port v) (%pu-out16 port (logior v #x2000)))))
      (enter a (first types))
      (when (plusp b) (enter b (second types))))
    (modus-int::%sleep-ms 3000)))

(defun pc-shut-down ()
  "The computer off, or NIL after three seconds: it cannot be turned off from here, and all is saved."
  (let ((plan (ignore-errors (%pcw-plan))))
    (%pcw-say "shutting down~:[: how this machine is turned off is not known~;~]" plan)
    (%pcw-save)
    (when plan (handler-case (%pcw-off plan) (error (e) (%pcw-say "~A" e))))
    (%pcw-say "still on")
    nil))

(defun pc-restart ()
  (%pcw-say "restarting") (%pcw-save)
  (modus-int::io-out-byte #xCF9 2) (modus-int::%sleep-ms 50) (modus-int::io-out-byte #xCF9 6)
  (modus-int::%sleep-ms 500)
  ;; the FADT's reset register, when it is a port
  (let ((f (find "FACP" (ignore-errors (acpi-tables)) :key #'first :test #'string=)))
    (when (and f (>= (third f) 129) (logbitp 10 (%acpi-u32 (+ (second f) 112))) (= 1 (mem-ref (+ (second f) 116) :u8)))
      (ignore-errors (%pcw-out8 (%acpi-u32 (+ (second f) 120)) (mem-ref (+ (second f) 128) :u8)))
      (modus-int::%sleep-ms 500)))
  (modus-int::io-out-byte #x64 #xFE)
  (modus-int::%sleep-ms 1000)
  nil)

;;; ---- the menu -----------------------------------------------------------------------------------------------

(defun %pcw-still-on (fb)
  "What Shut Down shows when the computer is still on."
  (let ((drawn nil))                                       ; the look it was drawn in
    (values (lambda (code down) (declare (ignore code down)) nil)
            (lambda (mask x y) (declare (ignore mask x y)) nil)
            (lambda ()
              (unless (eq drawn glass:*look*)
                (setq drawn glass:*look*)
                (glass:fb-fill fb (glass:look :paper))
                (glass:fb-text fb 16 20 "Everything is saved." :size 15 :color (glass:look :ink))
                (glass:fb-text fb 16 46 "This computer does not turn off by itself:" :size 13 :color (glass:look :soft))
                (glass:fb-text fb 16 66 "hold its power button down for five seconds." :size 13 :color (glass:look :soft))
                t)))))

(defun %pcw-menu-shut-down (desk)
  (pc-shut-down)
  ;; opened from the menu for a moment only: it is not an application to choose
  (%kiln-desk-register-app desk "Power" #'%pcw-still-on :width 340 :height 100)
  (%kiln-desk-open desk "Power")
  (%pcw-menu desk))

(defun %pcw-menu (desk)
  (when (%wm-desk-p desk)
    (eval `(setf (,(%wm-sym "WM-APPS") ',desk) ',(remove "Power" (%wm-call "WM-APPS" desk) :key #'first :test #'string=)))
    ;; a menu of its own, so that no slip of the hand on the desk's menu turns the computer off
    (%kiln-desk-register-action desk "Power" (list :submenu (cons "Restart" (lambda () (pc-restart)))
                                                   (cons "Shut Down" (lambda () (%pcw-menu-shut-down desk)))))))

(defun %pcw-on-desk (desk dw dh) (declare (ignore dw dh)) (%pcw-menu desk))
(pushnew '%pcw-on-desk *kiln-desk-setup-hooks*)
