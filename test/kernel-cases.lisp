;;;; kernel-cases.lisp -- kernels written in Lisp and what they must leave in memory, worked out in plain Lisp: for
;;;; test/kernel-test.lisp, which has no card, and test/kepler-gpu-check.lisp, which has.
;;;; A case is (name kernel threads groups words-of-constants buffers wanted-buffers); a buffer is a vector of numbers.

(in-package :kiln-shader)

(defun %case-axpy ()                                        ; the last group is not full: its other threads leave
  (let ((i (place 64)))
    (only-when (< i (uniform-whole 1 1)))
    (store 0 i (* (+ (fetch 0 i) (fetch 1 i)) (uniform 1 0)))))

(defun %case-rows ()                                        ; a thread a row: the row by a vector, and the largest of it
  (let ((row (thread)) (n (uniform-whole 1 0)))
    (destructuring-bind (sum most) (repeat n (list 0.0 -1.0e30)
                                           (lambda (k sum most) (let ((x (fetch 0 (+ (* row n) k)))) (list (+ sum (* x (fetch 1 k))) (max most x)))))
      (store 2 row (- sum)) (store 3 row most))))

(defun %case-loops ()                                       ; numbers that change places, a loop in a loop, a store in each round
  (let* ((i (thread)) (f (repeat i '(0 1) (lambda (k a b) (declare (ignore k)) (list b (+ a b))))))
    (store 0 i (first f))
    (repeat 5 '() (lambda (k)
                    (let ((s (repeat (+ k 1) '(0) (lambda (j s) (list (+ s (* j i)))))))
                      (store 1 (+ (* i 5) k) (first s)) nil)))
    ;; its own memory read again after each store
    (repeat 6 '() (lambda (k) (store 2 i (+ (fetch-whole 2 i) (* k k))) nil))))

(defun %case-group ()                                       ; the sum over a group, halved again and again in its own memory
  (let ((i (thread)) (n (uniform-whole 1 0)) (g (group)))
    (keep i (first (repeat (shift-right (+ (- n i) 31) 5) '(0.0) (lambda (k s) (list (+ s (fetch 0 (+ (* g n) i (* 32 k)))))))))
    (barrier 32)
    (loop for k = 16 then (ash k -1) while (plusp k)
          do (keep i (+ (kept i) (kept (both-bits (+ i k) 31))) (< i k)) (barrier 32))
    (store 1 (+ (* 32 g) i) (* (fetch 0 (+ (* g n) i)) (kept 0)))))

(defun %case-bits ()
  (let* ((i (thread)) (w (fetch-whole 0 i)) (x (fetch 1 i)))
    (store 2 (* 8 i) (list (bits-of w 8 8 t) (bits-of w (* 8 (both-bits i 3)) 8) (shift-right w 5) (either-bits (shift-left w 3) 5)
                           (nearest x) (to-half x) (both-bits w #x7F00FF00) (as-whole (- x))))
    (store 3 i (from-half (to-half (* x 1.001))))))

(defun %case-four ()                                        ; four read at once, before and after a store among them
  (let* ((i (thread)) (a (fetch-four 0 (* 4 i))) (w (fetch-four 1 (+ 4 (* 4 i)) t)))
    (store 0 (+ 1 (* 4 i)) (dot a a))
    (store 2 i (+ (reduce #'+ (fetch-four 0 (* 4 i))) (to-float (differing-bits (nth 2 w) (nth 3 w)))))))

(defun %case-idle ()                                        ; a loop's result wanted in a loop some threads never enter, and after it
  (let* ((i (thread)) (tens (first (repeat 3 '(0) (lambda (k s) (list (+ s (* 10 k))))))))
    (repeat (shift-right i 4) '() (lambda (k) (store 0 (+ i (* 32 k)) (* i (+ tens k))) nil))
    (store 1 i (+ i tens))))

(defun kernel-cases ()
  (flet ((ramp (n f) (let ((v (make-array n))) (dotimes (i n v) (setf (aref v i) (funcall f i)))))
         (x (i) (cl:* 0.25 (cl:- (mod (cl:* i 37) 101) 50))))
    (let* ((n 150) (a (ramp n #'x)) (b (ramp n (lambda (i) (cl:* 0.5 (x (cl:+ i 7)))))) (zeros (lambda (n z) (make-array n :initial-element z)))
           (m (ramp (cl:* 32 20) #'x)) (v (ramp 20 (lambda (i) (cl:- i 9.5)))) (words (ramp 32 (lambda (i) (logand #xFFFFFFFF (cl:* i i 1000003 977))))) (y (ramp 32 (lambda (i) (cl:+ 0.5 (cl:- (cl:* i 0.75) 10.0)))))
           (g (ramp (cl:* 3 50) #'x)))
      (flet ((row (r) (loop for k below 20 collect (aref m (cl:+ (cl:* r 20) k)))) (sum (l) (reduce #'cl:+ l)))
        (list (list :axpy '%case-axpy '(64 1 1) '(3 1 1) (list 1.5 n) (list a b) (list (ramp n (lambda (i) (cl:* 1.5 (cl:+ (aref a i) (aref b i))))) b))
              (list :rows '%case-rows '(32 1 1) '(1 1 1) '(20) (list m v (funcall zeros 32 0.0) (funcall zeros 32 0.0))
                    (list m v (ramp 32 (lambda (r) (cl:- (sum (map 'list #'cl:* (row r) v))))) (ramp 32 (lambda (r) (reduce #'cl:max (row r))))))
              (list :loops '%case-loops '(32 1 1) '(1 1 1) '(0) (list (funcall zeros 32 0) (funcall zeros 160 0) (ramp 32 #'identity))
                    (list (ramp 32 (lambda (i) (let ((a 0) (b 1)) (dotimes (k i a) (psetq a b b (cl:+ a b))))))
                          (ramp 160 (lambda (j) (multiple-value-bind (i k) (cl:floor j 5) (cl:* i (cl:/ (cl:* k (cl:+ k 1)) 2)))))
                          (ramp 32 (lambda (i) (cl:+ i 55)))))
              (list :idle '%case-idle '(64 1 1) '(1 1 1) '(0) (list (funcall zeros 192 0) (funcall zeros 64 0))
                    (list (let ((v (make-array 192 :initial-element 0))) (dotimes (i 64 v) (dotimes (k (ash i -4)) (setf (aref v (cl:+ i (cl:* 32 k))) (cl:* i (cl:+ 30 k))))))
                          (ramp 64 (lambda (i) (cl:+ i 30)))))
              (list :group '%case-group '(32 1 1) '(3 1 1) '(50) (list g (funcall zeros 96 0.0))
                    (list g (ramp 96 (lambda (j) (multiple-value-bind (k i) (cl:floor j 32) (cl:* (aref g (cl:+ (cl:* 50 k) i)) (sum (coerce (subseq g (cl:* 50 k) (cl:* 50 (cl:+ k 1))) 'list))))))))
              (let* ((a (ramp 128 #'x)) (w (ramp 132 (lambda (i) (cl:* i 13)))) (end (copy-seq a)))
                (dotimes (i 32) (setf (aref end (cl:+ 1 (cl:* 4 i))) (sum (loop for k below 4 collect (expt (aref a (cl:+ k (cl:* 4 i))) 2)))))
                (list :four '%case-four '(32 1 1) '(1 1 1) '(0) (list a w (funcall zeros 32 0.0))
                      (list end w (ramp 32 (lambda (i) (cl:+ (sum (loop for k below 4 collect (aref end (cl:+ k (cl:* 4 i)))))
                                                             (float (logxor (aref w (cl:+ 6 (cl:* 4 i))) (aref w (cl:+ 7 (cl:* 4 i)))))))))))
              (list :bits '%case-bits '(32 1 1) '(1 1 1) '(0) (list words y (funcall zeros 256 0) (funcall zeros 32 0.0))
                    (list words y
                          (coerce (loop for i below 32 for w = (aref words i) for x = (aref y i)
                                        append (mapcar (lambda (n) (logand n #xFFFFFFFF))
                                                       (list (cl:- (logxor 128 (ldb (byte 8 8) w)) 128) (ldb (byte 8 (cl:* 8 (mod i 4))) w) (ash w -5) (logior 5 (ash w 3))
                                                             (round x) (half-bits x) (logand w #x7F00FF00) (cl-user::nvk-f32 (cl:- x)))))
                                  'vector)
                          (ramp 32 (lambda (i) (half-value (half-bits (cl:* (aref y i) 1.001))))))))))))

(defun half-bits (x)
  "X, neither tiny nor huge, as 16 bits: the nearest, the even one of two."
  (if (zerop x) 0
      (multiple-value-bind (m e s) (integer-decode-float (coerce x 'single-float))
        (let* ((n (round m (ash 1 13))) (e (cl:+ e 13 10 15))) (cl:+ (if (cl:< s 0) #x8000 0) (ash (cl:- e 1) 10) n)))))
(defun half-value (h)
  (if (zerop h) 0.0 (cl:* (if (logbitp 15 h) -1.0 1.0) (cl:+ 1024 (ldb (byte 10 0) h)) (expt 2.0 (cl:- (ldb (byte 5 10) h) 25)))))
