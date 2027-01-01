;;;; pc-power-menu.lisp -- the desk's Power menu: Restart and Shut Down.  Any machine's: its PC-RESTART and PC-SHUT-DOWN
;;;; (a PC's are in pc-power.lisp) save everything first.

(in-package :cl-user)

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
