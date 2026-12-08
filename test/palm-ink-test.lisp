;;;; palm-ink-test.lisp -- sbcl --script test/palm-ink-test.lisp: kernel/palm/palm-ink.lisp's
;;;; recognizer on strokes made from its own alphabet as a hand would write them: drawn at a random
;;;; size and place, stretched, slanted, wobbled and sampled unevenly.  Fails (exit 1) below 97%.

(load (merge-pathnames "../kernel/palm/palm-ink.lisp" *load-truename*))

(defvar *rs* (sb-ext:seed-random-state 1208))
(defun rnd (lo hi) (+ lo (random (- hi lo) *rs*)))

(defun hand (path)
  "PATH (grid points) as a pixel stroke written by hand."
  (let* ((sx (rnd 35 70)) (sy (rnd 40 70)) (slant (rnd -25 25)) (ox (rnd 5 60)) (oy (rnd 5 30))
         (pts '()))
    (loop for (a b) on path while b
          do (let ((steps (rnd 2 9)))
               (dotimes (k steps)
                 (let* ((x (+ (* (first a) (- steps k)) (* (first b) k)))
                        (y (+ (* (second a) (- steps k)) (* (second b) k)))
                        (px (round (* x sx) (* 10 steps))) (py (round (* y sy) (* 10 steps))))
                   (push (cons (+ ox px (round (* slant (- (* 10 sy) py)) 100) (rnd -2 3))
                               (+ oy py (rnd -2 3)))
                         pts)))))
    (let ((z (car (last path))))
      (push (cons (+ ox (round (* (first z) sx) 10) (round (* slant (- (* 10 sy) (round (* (second z) sy) 10))) 100))
                  (+ oy (round (* (second z) sy) 10)))
            pts))
    (nreverse pts)))

(defun check (table digits)
  (let ((ok 0) (n 0) (miss '()))
    (dolist (e table)
      (dotimes (i 200)
        (let ((got (ink-recognize (hand (cdr e)) :digits digits))
              (want (if (and digits (eql (car e) #\.)) #\+ (car e))))
          (incf n)
          (if (eql got want) (incf ok) (push (cons want got) miss)))))
    (format t "~A: ~D/~D~%" (if digits "digits" "letters") ok n)
    (let ((counts '()))
      (dolist (m miss) (let ((c (assoc m counts :test #'equal))) (if c (incf (cdr c)) (push (cons m 1) counts))))
      (dolist (c (sort counts #'> :key #'cdr)) (format t "  ~A as ~A: ~D~%" (caar c) (cdar c) (cdr c))))
    (/ ok n)))

(defun gesture (name pts want)
  (let ((got (ink-recognize pts)))
    (format t "gesture ~A: ~A~%" name (if (eq got want) "ok" (format nil "FAIL (~A)" got)))
    (eq got want)))

(let* ((a (check +ink-letters+ nil)) (b (check +ink-digits+ t))
       (g (every #'identity
                 (list (gesture "space" '((10 . 50) (40 . 52) (90 . 51)) :space)
                       (gesture "delete" '((90 . 50) (40 . 49) (10 . 51)) :delete)
                       (gesture "shift" '((50 . 90) (51 . 50) (50 . 10)) :shift)
                       (gesture "tap" '((50 . 50) (52 . 51)) :tap)
                       (gesture "enter" '((80 . 10) (60 . 31) (40 . 50) (20 . 71) (5 . 90)) :enter)))))
  (sb-ext:exit :code (if (and (>= a 97/100) (>= b 97/100) g) 0 1)))
