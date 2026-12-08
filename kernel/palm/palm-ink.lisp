;;;; palm-ink.lisp -- single-stroke handwriting for the Palm desk (kernel/palm/palm-desk.lisp's pad).
;;;;
;;;; Each character is one pen stroke.  A stroke is resampled to +INK-N+ points evenly spaced along
;;;; its path, moved so its bounding box is centred and scaled (the same in X and Y, so a line stays a
;;;; line) to +INK-SIZE+, then compared point by point with each template made the same way: the
;;;; nearest wins.  Direction counts (a stroke down is not a stroke up).  The alphabet is this desk's
;;;; own: letters close to their printed form, each drawn without lifting the pen.  Letters and
;;;; digits are separate sets (the pad's two boxes), so O and 0, I and 1, Z and 2 do not compete.
;;;; Gestures in either box: a line right is a space, left a backspace, up a shift for the next
;;;; letter, a tap a full stop; a slash down to the left a return (a template in both sets).
;;;;
;;;; Pure Lisp, integers only: host-testable with SBCL (vessel test/palm-ink-test.lisp).

(defconstant +ink-n+ 32)
(defconstant +ink-size+ 1000)

(defun ink-isqrt (n)
  (if (< n 2) n
      (let ((x n) (y (floor (1+ n) 2)))
        (loop while (< y x) do (setq x y y (floor (+ x (floor n x)) 2)))
        x)))

(defun ink-dist (ax ay bx by) (ink-isqrt (+ (* (- ax bx) (- ax bx)) (* (- ay by) (- ay by)))))

(defun ink-length (pts)
  (let ((s 0))
    (loop for (a b) on pts while b do (incf s (ink-dist (car a) (cdr a) (car b) (cdr b))))
    s))

(defun ink-resample (pts &optional (n +ink-n+))
  "PTS (conses X . Y, at least one) as N points evenly spaced along the path, as a vector of 2N."
  (let* ((v (make-array (* 2 n))) (total (ink-length pts)))
    (if (or (zerop total) (null (cdr pts)))
        (dotimes (i n) (setf (aref v (* 2 i)) (car (first pts)) (aref v (1+ (* 2 i))) (cdr (first pts))))
        (let ((seg pts) (done 0))           ; done: path length before (first seg)
          (dotimes (i n)
            (let ((want (floor (* i total) (1- n))))
              (loop while (and (cddr seg)
                               (> want (+ done (ink-dist (car (first seg)) (cdr (first seg))
                                                         (car (second seg)) (cdr (second seg))))))
                    do (incf done (ink-dist (car (first seg)) (cdr (first seg))
                                            (car (second seg)) (cdr (second seg))))
                       (setq seg (cdr seg)))
              (let* ((a (first seg)) (b (second seg))
                     (len (ink-dist (car a) (cdr a) (car b) (cdr b)))
                     (k (min (max 0 (- want done)) len)))
                (setf (aref v (* 2 i))
                      (if (zerop len) (car a) (+ (car a) (round (* k (- (car b) (car a))) len)))
                      (aref v (1+ (* 2 i)))
                      (if (zerop len) (cdr a) (+ (cdr a) (round (* k (- (cdr b) (cdr a))) len)))))))))
    v))

(defun ink-normalize (v)
  "V (from INK-RESAMPLE) centred on its box's middle and scaled to +INK-SIZE+ by its larger side."
  (let ((x0 most-positive-fixnum) (y0 most-positive-fixnum) (x1 most-negative-fixnum) (y1 most-negative-fixnum)
        (n (floor (length v) 2)))
    (dotimes (i n)
      (let ((x (aref v (* 2 i))) (y (aref v (1+ (* 2 i)))))
        (setq x0 (min x0 x) x1 (max x1 x) y0 (min y0 y) y1 (max y1 y))))
    (let ((side (max 1 (- x1 x0) (- y1 y0))) (cx (+ x0 x1)) (cy (+ y0 y1)) (out (make-array (* 2 n))))
      (dotimes (i n out)
        (setf (aref out (* 2 i)) (round (* (- (* 2 (aref v (* 2 i))) cx) +ink-size+) (* 2 side))
              (aref out (1+ (* 2 i))) (round (* (- (* 2 (aref v (1+ (* 2 i)))) cy) +ink-size+) (* 2 side)))))))

(defun ink-shape (pts) (ink-normalize (ink-resample pts)))

(defun ink-score (a b)
  (let ((s 0))
    (dotimes (i (floor (length a) 2) s)
      (incf s (ink-dist (aref a (* 2 i)) (aref a (1+ (* 2 i))) (aref b (* 2 i)) (aref b (1+ (* 2 i))))))))

;;; The alphabet: each a path on a 10 x 10 grid, Y down.  Several forms may share a character.

(defparameter +ink-letters+
  '((#\a (0 10) (5 0) (10 10))                                   ; a peak, no bar
    (#\b (0 0) (0 10) (7 10) (10 8) (7 6) (0 6))                  ; down, then the bowl
    (#\c (10 1) (4 0) (0 5) (4 10) (10 9))
    (#\d (10 0) (10 10) (3 10) (0 8) (3 6) (10 6))
    (#\e (9 1) (5 0) (1 2) (5 5) (1 8) (5 10) (9 9))              ; a backwards 3
    (#\f (10 0) (1 0) (1 10))
    (#\g (10 1) (4 0) (0 5) (4 10) (10 9) (10 5) (6 5))
    (#\h (0 0) (0 10) (0 5) (10 5) (10 10))
    (#\i (5 0) (5 10))
    (#\j (8 0) (8 8) (5 10) (1 8))
    (#\k (10 0) (0 5) (10 10))
    (#\l (0 0) (0 10) (8 10))
    (#\m (0 10) (0 0) (5 6) (10 0) (10 10))
    (#\n (0 10) (0 0) (10 10) (10 0))
    (#\o (5 0) (1 2) (0 5) (1 8) (5 10) (9 8) (10 5) (9 2) (5 0))
    (#\p (0 10) (0 0) (7 0) (10 2) (7 4) (0 4))
    (#\q (5 0) (1 2) (0 5) (1 8) (5 10) (9 8) (10 5) (9 2) (5 0) (5 5) (10 10))
    (#\r (0 10) (0 0) (7 0) (10 2) (7 4) (0 4) (10 10))
    (#\s (10 1) (5 0) (0 2) (5 5) (10 8) (5 10) (0 9))
    (#\t (0 0) (10 0) (5 0) (5 10))
    (#\u (0 0) (0 7) (3 10) (7 10) (10 7) (10 0))
    (#\v (0 0) (5 10) (10 0))
    (#\w (0 0) (2 10) (5 4) (8 10) (10 0))
    (#\x (0 0) (10 10) (0 10) (10 0))
    (#\y (0 0) (5 5) (10 0) (5 5) (5 10))
    (#\z (0 0) (10 0) (0 10) (10 10))
    (:enter (10 0) (0 10))))                                     ; a slash down to the left: return

(defparameter +ink-digits+
  '((#\0 (5 0) (1 2) (0 5) (1 8) (5 10) (9 8) (10 5) (9 2) (5 0))
    (#\1 (5 0) (5 10))
    (#\2 (0 2) (5 0) (10 2) (0 10) (10 10))
    (#\3 (0 1) (5 0) (9 2) (4 5) (9 8) (5 10) (0 9))
    (#\4 (7 10) (7 0) (0 7) (10 7))
    (#\5 (10 0) (1 0) (0 4) (7 4) (10 7) (6 10) (0 9))
    (#\6 (8 0) (2 4) (0 8) (4 10) (8 8) (6 5) (1 6))
    (#\7 (0 0) (10 0) (3 10))
    (#\8 (10 1) (5 0) (0 2) (5 5) (10 8) (5 10) (0 8) (5 5) (10 2))
    (#\9 (9 3) (5 0) (1 3) (5 5) (9 3) (9 10))
    (#\. (0 5) (10 5) (5 5) (5 0) (5 10))                       ; not a digit: a plus, written as one
    (:enter (10 0) (0 10))))

(defun ink-templates (table)
  (mapcar (lambda (e) (cons (car e) (ink-shape (mapcar (lambda (p) (cons (* 100 (first p)) (* 100 (second p))))
                                                        (cdr e)))))
          table))

(defvar *ink-letters* nil) (defvar *ink-digits* nil)

(defun ink-init ()
  (setq *ink-letters* (ink-templates +ink-letters+)
        *ink-digits* (subst #\+ #\. (ink-templates +ink-digits+))))

(defun ink-box (pts)
  (let ((x0 (car (first pts))) (x1 (car (first pts))) (y0 (cdr (first pts))) (y1 (cdr (first pts))))
    (dolist (p pts) (setq x0 (min x0 (car p)) x1 (max x1 (car p)) y0 (min y0 (cdr p)) y1 (max y1 (cdr p))))
    (values x0 y0 x1 y1)))

(defun ink-gesture (pts tap)
  "A gesture's keyword for PTS, or NIL: TAP is the size (pixels) below which a stroke is a tap."
  (multiple-value-bind (x0 y0 x1 y1) (ink-box pts)
    (let* ((w (- x1 x0)) (h (- y1 y0)) (a (first pts)) (z (car (last pts)))
           (dx (- (car z) (car a))) (dy (- (cdr z) (cdr a))))
      (cond ((and (< w tap) (< h tap)) :tap)
            ((and (> w (* 4 h)) (> (abs dx) (* 3 (floor w 4)))) (if (plusp dx) :space :delete))
            ((and (> h (* 4 w)) (< dy 0) (> (- dy) (* 3 (floor h 4)))) :shift)))))

(defun ink-recognize (pts &key digits (tap 6))
  "PTS (the stroke, conses X . Y in pixels) as a character, a gesture keyword, or NIL; second value
the score (lower is closer).  DIGITS: the digit box's set."
  (unless *ink-letters* (ink-init))
  (let ((g (and pts (ink-gesture pts tap))))
    (cond ((null pts) nil)
          (g (values g 0))
          (t (let ((s (ink-shape pts)) (best nil) (score most-positive-fixnum))
               (dolist (tpl (if digits *ink-digits* *ink-letters*))
                 (let ((d (ink-score s (cdr tpl))))
                   (when (< d score) (setq best (car tpl) score d))))
               (values best score))))))
