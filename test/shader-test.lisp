;;;; shader-test.lisp -- shader.lisp and the Kepler compiler without a card: each case is compiled, its
;;;; instructions are run here over a set of registers, and the answers are the graph's own.
;;;;   sbcl --script test/shader-test.lisp        (from vessel's root; Modus runs it too)
;;;; What it cannot check is the encoding: that is read back with envytools' envydis, and by the card
;;;; (NVX-TEST in src/pc-kepler-compute.lisp).

(in-package :cl-user)
(dolist (f '("pc-kepler-asm" "shader" "pc-kepler-shader")) (load (format nil "src/~A.lisp" f)))

(in-package :kiln-shader)

(defun test-cases (i)
  "What to work out of the thread's number I: (name . numbers)."
  (let* ((x (* 0.013 (- (to-float i) 500.0))) (y (+ 0.25 (* 0.007 (to-float i)))) (z (- 3.0 (* x 0.5))) (v (list x y z)) (u (uniform 1 0 3)))
    (list (cons :many-tests                                ; more at a time than there are registers for them
                (loop for k below 5 collect (reduce #'+ (loop for j below 12 collect (choose (> x (cl:* 0.4 (cl:- j k))) (part v (mod j 3)) (* y k))))))
          (list :arithmetic (+ (* x y) z) (- (* x y) z) (- z (* x y)) (- (* x (- y)) 1.7) (/ x y) (* x -0.3) (+ x 1.0e-3))
          (list :uniform (* x (part u 0)) (+ (* x (part u 1)) (part u 2)) (+ (* (part u 0) (part u 1)) x) (- (part u 2) x) (* (part u 0) (part u 1)) (- (part u 1)))
          (list :limits (min x 0.5) (max x (- y)) (clamp x -1.0 0.7) (clamp x 0.0 1.0) (clamp (* x y) 0.0 1.0) (clamp (+ (* x y) z) 0.0 1.0) (clamp (- z x) 0.0 1.0) (clamp (+ x 1.0e-3) 0.0 1.0) (/ y (/ 1.0 z)) (abs x) (abs (- z)) (floor x) (floor (- x)))
          (list :roots (sqrt y) (sqrt (max x 0.0)) (magnitude v) (power y 2.2) (power (max x 0.0) 32.0) (sin x) (cos (* 3.0 x)))
          (cons :vectors (vec (normalize v) (cross v (list y z 0.5)) (dot v u)))
          (cons :mixes (vec (mix v u 0.3) (smoothstep -1.0 2.5 x) (transform (list v u (list z y x)) (list y x 2.0))))
          (list :tests (choose (< x 0.0) 1.0 2.0) (choose (>= x y) x y) (choose (both (> x 0.0) (< z 2.0)) x z) (choose (either (< x -1.0) (> x 1.0)) 5.5 y)
                (choose (opposite (< x 0.5)) (- y) (part u 1)) (choose (<= (to-float (remainder i 6)) 2.0) x (- x)) (choose (is (remainder i 3) 1) (abs x) 0.0))
          (list :whole (to-float (quotient i 6)) (to-float (remainder i 6)) (to-float (+ (* i 3) 7)) (to-float (to-integer x)) (to-float (- i 100)))
          (list :memory (fetch 0 i) (fetch 0 (+ 5 (* 2 (quotient i 4)))) (fetch 0 (+ i 3)))
          ;; many values alive at once, each used again at the end
          (cons :crowded (let ((vs (loop for k below 40 collect (sin (* x (cl:+ 1.0 k)))))) (list (reduce #'+ vs) (reduce #'+ (reverse vs)) (reduce #'max vs)))))))

(in-package :cl-user)

(defvar *constants* '(0.75 -1.25 2.5))
(defun stored (k) (* 0.125 (- (mod (* k 37) 101) 50)))

(defun run-code (code number)
  "The results of CODE for thread NUMBER.  A register holds the number last put there, a float or a whole one."
  (let ((r (make-array 64 :initial-element 0)) (p (make-array 8 :initial-element nil)) (results nil))
    (labels ((wrap (n) (let ((n (logand n #xFFFFFFFF))) (if (logbitp 31 n) (- n (ash 1 32)) n)))
             (get-it (x)
               (cond ((integerp x) (aref r x)) ((floatp x) x) ((eq x :z) 0)
                     (t (ecase (car x)
                          (:- (- (get-it (second x)))) (:abs (abs (get-it (second x)))) (:i (second x)) (:p (aref p (second x)))
                          (:c (if (= (second x) 1) (nth (floor (third x) 4) *constants*) (list :base (third x))))))))
             (compare (how a b) (ecase how (:< (< a b)) (:> (> a b)) (:<= (<= a b)) (:>= (>= a b)) (:= (= a b)) (:/= (/= a b)))))
      (dolist (i code (nreverse results))
        (destructuring-bind (op &optional d a b c) i
          (flet ((put (v) (setf (aref r d) v)) (a () (get-it a)) (b () (get-it b)) (c () (get-it c)))
            (ecase op
              (:number (put number)) (:mov (put (a))) (:result (push (cons d (a)) results)) (:exit)
              (:fadd (put (+ (a) (b)))) (:fmul (put (* (a) (b)))) (:fma (put (+ (* (a) (b)) (c)))) ((:fsat :fadd-sat :fmul-sat :fma-sat) (put (max 0.0 (min 1.0 (ecase op (:fsat (a)) (:fadd-sat (+ (a) (b))) (:fmul-sat (* (a) (b))) (:fma-sat (+ (* (a) (b)) (c))))))))
              (:fmin (put (min (a) (b)))) (:fmax (put (max (a) (b))))
              (:rcp (put (/ 1.0 (a)))) (:rsq (put (/ 1.0 (sqrt (a))))) ((:range-sin :range-exp) (put (a))) (:sin (put (sin (a)))) (:cos (put (cos (a))))
              (:log2 (put (if (plusp (a)) (coerce (log (a) 2.0d0) 'single-float) -1.0e30)))
              (:exp2 (put (if (< (a) -126.0) 0.0 (coerce (expt 2.0d0 (a)) 'single-float))))
              (:floor (put (values (ffloor (a))))) (:i2f (put (float (a) 1.0))) (:f2i (put (truncate (a))))
              ((:fcmp :icmp) (setf (aref p (second d)) (compare c (a) (b)))) (:sel (put (if (c) (a) (b))))
              (:iadd (put (if (consp (b)) (list :address (cadr (b)) (a)) (wrap (+ (a) (b)))))) (:imul (put (wrap (* (a) (b))))) (:shl (put (ash (a) (cadr b))))
              (:load (destructuring-bind (tag base at) (a) (declare (ignore tag)) (assert (= base +nvs-bases+)) (put (stored (floor (+ at b) 4))))))))))))

;; on a GPU 1/0 is infinity, and no trap
(defmacro as-a-gpu (&body body)
  #+sbcl `(sb-int:with-float-traps-masked (:divide-by-zero :overflow :invalid :inexact) ,@body)
  #-sbcl `(progn ,@body))

(let ((bad 0))
  (as-a-gpu (kiln-shader:with-shader ()
    (loop for (name . roots) in (kiln-shader::test-cases (kiln-shader:vertex-number))
          do (multiple-value-bind (code top) (nvs-compile roots :compute)
               ;; every instruction has an encoding, and there are registers enough
               (nvk-asm (remove-if (lambda (i) (member (car i) '(:number :result))) code))
               (let ((worst 0.0))
                 (loop for n from 0 below 1024 by 7
                       for want = (kiln-shader:shader-value roots (lambda (op &optional a b) (declare (ignorable a)) (ecase op (:vertex-number n) (:uniform (nth b *constants*)) (:fetch (stored b)))))
                       for got = (mapcar #'cdr (sort (run-code code n) #'< :key #'car))
                       do (loop for w in want for g in got do (setq worst (max worst (/ (abs (- g w)) (max 1.0 (abs w)))))))
                 (format t "~12A ~3D instructions, ~2D registers: ~A (~A)~%" name (length code) top (if (< worst 1.0e-4) "ok" (progn (incf bad) "WRONG")) worst))))))
  (format t "~:[~D WRONG~;ok~]~%" (zerop bad) bad)
  #+sbcl (sb-ext:exit :code (min bad 1)))
