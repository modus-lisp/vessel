;;;; palm-pen-test.lisp -- sbcl --script test/palm-pen-test.lisp: kernel/palm/palm-input.lisp's
;;;; PM-PEN-ACCEPT, which keeps the pen's garbage readings (a light touch, landing or lifting) out of
;;;; strokes.  Exit 1 on a failure.

(handler-bind ((warning #'muffle-warning))   ; its device-only callees are undefined here
  (load (merge-pathnames "../kernel/palm/palm-input.lisp" *load-truename*)))

(defvar *cal* (list #x159 #xE6E #x0E7 #xB41))
(defvar *fails* 0)

(defun check (name want x1 y1 x2 y2 &optional (cal *cal*))
  (let ((got (multiple-value-list (pm-pen-accept x1 y1 x2 y2 cal))))
    (unless (equal (if want got (car got)) want)
      (incf *fails*)
      (format t "FAIL ~A: ~S, wanted ~S~%" name got want))))

(check "steady" '(800 1200) 800 1200 800 1200)
(check "jitter averaged" '(805 1205) 800 1200 810 1210)
(check "x disagrees (lifting)" nil 800 1200 #x020 1200)
(check "y disagrees" nil 800 1200 800 1300)
(check "far left, agreeing" nil #x020 1200 #x024 1201)
(check "far right" nil #xFE0 1200 #xFE2 1200)
(check "above the screen" nil 800 #x020 800 #x022)
(check "the silk-screen" '(800 #xD00) 800 #xD00 800 #xD00)
(check "past the silk-screen" nil 800 #xFF0 800 #xFF0)
(check "the left edge, in margin" '(#x130 1200) #x130 1200 #x130 1200)
(check "a reading missing" nil 800 1200 nil nil)
(check "Y the other way" '(800 1200) 800 1200 800 1200 (list #x159 #xE6E #xB41 #x0E7))
(check "Y the other way, past the top" nil 800 #xB90 800 #xB90 (list #x159 #xE6E #xB41 #x0E7))
;; a calibration: this panel's, a near one, and what two stray taps made on the device (2026-12-24)
(flet ((ok (name want cal) (unless (eq (and (pm-cal-ok-p cal) t) want) (incf *fails*) (format t "FAIL ~A~%" name))))
  (ok "the panel's" t *cal*)
  (ok "one a little off" t (list #x120 #xEA0 #x130 #xB00))
  (ok "two stray taps'" nil '(1136 1606 2632 2208))
  (ok "none" nil nil)
  (ok "not numbers" nil '(1 2 nil 4)))
(format t "palm-pen: ~:[ok~;~:*~D failed~]~%" (and (plusp *fails*) *fails*))
(sb-ext:exit :code (if (plusp *fails*) 1 0))
