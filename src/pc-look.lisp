;;;; src/pc-look.lisp -- the desk's look, dark or light: glass.wm's (WM-SET-LOOK), chosen on the root menu and kept.
;;;;
;;;; What the menu chose last is in the settings file (:LOOK); CONFIG.TXT's `look = light' is what a desk that was
;;;; never asked starts with.  Dark otherwise, as most of the applications are.

(defun %pc-look-asked ()
  "The look to start with, or NIL: glass.wm's own."
  (let ((v (%t4h-setting :look "look")))
    (cond ((member v '(:dark :light)) v)
          ((stringp v) (cond ((string-equal v "dark") :dark) ((string-equal v "light") :light))))))

(defun %pc-look-on-desk (desk dw dh)
  "app.lisp's desk-setup hook."
  (declare (ignore dw dh))
  (when (and (%wm-desk-p desk) (%wm-sym "WM-REGISTER-LOOK"))
    (let ((look (ignore-errors (%pc-look-asked)))) (when look (%wm-call "WM-SET-LOOK" desk look)))
    (%wm-call "WM-REGISTER-LOOK" desk (lambda (look) (t4-setting-keep :look look)))))

(pushnew '%pc-look-on-desk *kiln-desk-setup-hooks*)
