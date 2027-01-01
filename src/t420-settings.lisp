;;;; t420-settings.lisp -- a PC's tabs of the Settings window (desk-settings.lisp): Display and USB.
;;;;
;;;;   Display  the panel's native mode (or the BIOS's VBE one), the fitter, write-combining
;;;;   USB      each EHCI controller and who owns it (modus, or the BIOS: the boot disk's), the
;;;;            bus walked by t420-usb.lisp -- hubs, speeds, names -- the keyboard and mouse bound,
;;;;            the PS/2 keyboard and TrackPoint beside them, the data volume on the boot disk's
;;;;            second unit (t420-data.lisp), and Rescan.

(defun %t4s-ehci-controllers ()
  "Every EHCI controller on bus 0: ((dev fn id) ...)."
  (let ((out nil))
    (dotimes (dev 32)
      (dotimes (fn 8)
        (let ((id (ignore-errors (modus-int::pci-config-read 0 dev fn 0))))
          (when (and id (/= (logand id #xFFFF) #xFFFF)
                     (= (ash (modus-int::pci-config-read 0 dev fn 8) -8) #x0C0320))
            (push (list dev fn id) out)))))
    (nreverse out)))

(defun %t4s-speed (s) (case s (0 "full") (1 "low") (2 "high") (t "?")))

(defun %t4s-depth (dev)
  "How many hubs above DEV on its bus."
  (let ((d 0) (p (getf dev :parent)))
    (loop while (and p (plusp p))
          do (incf d)
             (setq p (let ((up (find p *t4-usb-devices* :key (lambda (x) (getf x :addr)))))
                       (and up (getf up :parent)))))
    d))

(defvar *t4s-ctrls* :unset "%T4S-EHCI-CONTROLLERS, as last looked at.")

(defun %t4s-display-panel (y)
  "Display."
  (%t4s-text 12 y "Panel" :size 13 :bold t)
  (%t4s-text 112 y (format nil "~D x ~D, ~:[the BIOS's VBE mode~;native, the panel fitter off~]"
                      *t4-w* *t4-h* *t4-native-on*))
  (incf y 22)
  (%t4s-text 12 y "Framebuffer" :size 13 :bold t)
  (%t4s-text 112 y (format nil "~D bytes a row, ~:[uncached~;write-combining (~:*~D pages)~]"
                      *t4-pitch* *t4-wc-pages*))
  (incf y 22)
  (multiple-value-bind (ew eh) (ignore-errors (modus-int::%vbe-edid-size))
    (%t4s-text 12 y "EDID" :size 13 :bold t)
    (%t4s-text 112 y (if ew (format nil "~D x ~D preferred" ew eh) "none read")))
  (incf y 22)
  (%t4s-text 12 y "Chrome" :size 13 :bold t)
  (%t4s-text 112 y (format nil "~Dx (glass.wm density)" *kiln-wm-scale*)))

(defun %t4s-usb-panel (y)
  "USB, the data volume and PS/2."
  (%t4s-text 12 y "Controllers" :size 13 :bold t)
  (incf y 20)
  (when (eq *t4s-ctrls* :unset) (setq *t4s-ctrls* (ignore-errors (%t4s-ehci-controllers))))
  (dolist (c *t4s-ctrls*)
    (destructuring-bind (dev fn id) c
      (let ((ours (and *t4-usb* (equal (getf *t4-usb* :bdf) (list 0 dev fn)))))
        (%t4s-text 24 y (format nil "EHCI 00:~2,'0X.~D  ~4,'0X:~4,'0X  ~A" dev fn
                           (logand id #xFFFF) (ash id -16)
                           (cond (ours "modus") ((member (list 0 dev fn) (%t4u-controllers) :test #'equal)
                                                 "modus (not started)")
                                 (t "the BIOS (the boot disk)")))
              :size 12 :color (if ours +t4s-ink+ +t4s-dim+))
        (incf y 18))))
  (incf y 6)
  (%t4s-text 12 y "Devices" :size 13 :bold t)
  ;; the walk blocks the desk a second or two
  (%t4s-button 112 (- y 4) 84 22 (if *t4s-busy* "..." "Rescan")
               (list :later (lambda () (ignore-errors (t4-usb-start)) (setq *t4s-ctrls* (ignore-errors (%t4s-ehci-controllers))) nil)))
  (incf y 22)
  (if (null *t4-usb-devices*)
      (progn (%t4s-text 24 y "none found" :size 12 :color +t4s-dim+) (incf y 18))
      (dolist (d *t4-usb-devices*)
        (let* ((role (cond ((find d *t4u-hid* :key #'first)
                            (let ((kinds (loop for h across *t4u-hid* when (and h (eq d (first h))) collect (fifth h))))
                              (format nil "~:[~;keyboard~]~:[~; and ~]~:[~;mouse~]" (member 0 kinds)
                                      (and (member 0 kinds) (member 1 kinds)) (member 1 kinds))))
                           ((= (getf d :class) 9) (format nil "hub, ~D ports" (or (getf d :hub-ports) 0)))
                           (t nil))))
          (%t4s-text (+ 24 (* 16 (%t4s-depth d))) y
                (format nil "~A  ~4,'0X:~4,'0X  ~A speed~@[  -- ~A~]"
                        (string-trim " " (or (getf d :name) "?"))
                        (ash (or (getf d :id) 0) -16) (logand (or (getf d :id) 0) #xFFFF)
                        (%t4s-speed (getf d :speed)) role)
                :size 12 :color (if role +t4s-ink+ +t4s-dim+))
          (incf y 18))))
  (incf y 6)
  (%t4s-text 12 y "Data" :size 13 :bold t)
  (%t4s-text 112 y (format nil "~A~@[  -- ~D entr~:@P at the top~]"
                      (if (fboundp 't4-data-status) (funcall 't4-data-status) "?")
                      (and (boundp '*t4-data*) *t4-data*
                           (length (ignore-errors (funcall 't4-data-list "/")))))
        :size 12)
  (incf y 20)
  (%t4s-text 12 y "PS/2" :size 13 :bold t)
  (%t4s-text 112 y (format nil "keyboard ~:[not answering~;on~]; TrackPoint / touchpad ~:[not answering~;on~]"
                      *t4-kbd-ok* *t4-mouse-ok*)
        :size 12))

(setq *t4s-tabs* (list (list :display "Display" 90 '%t4s-display-panel) (list :usb "USB" 60 '%t4s-usb-panel))
      *t4s-first-tab* :usb)

(defun %t4s-first-windows (desk dw dh)
  "app.lisp's desk-setup hook: the desk starts with the Station Clock at the left and Activity at the
   right -- open from the start, they hold the desk's recent past (the sweep's hitches, the last
   120 s of frames and memory) for whoever looks, or a webcam's recording, after a freeze."
  (declare (ignore desk dh))
  (setq *kiln-desk-first-windows* (list (list "Station Clock" 16 48)
                                        (list "Activity" (max 16 (- dw 460 16)) 48))))

(pushnew '%t4s-first-windows *kiln-desk-setup-hooks*)
