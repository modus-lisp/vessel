;;;; pc-gpu-bench.lisp -- the card measured by programs whose numbers are published for many cards under Windows and
;;;; Linux with NVIDIA's driver, so that ours can be put beside them.  Through KILN-GPU's compute, kernels in Lisp.
;;;;
;;;;   (gpu-bench)          all of it, a line each: (name value unit published)
;;;;
;;;; FLUID: the lattice Boltzmann method, D3Q19 with one relaxation time, 256^3 cells in single precision, periodic,
;;;; no walls: what FluidX3D's benchmark runs (github.com/ProjectPhysX/FluidX3D, its README has the table), in
;;;; millions of cells a second (MLUPs), the best of the runs of ten steps.  Written from the papers, not from its
;;;; source: the streaming in place is M. Lehmann's "esoteric pull" (Computation 10(6), 92, 2022), and what is kept is
;;;; each population less its weight.  153 bytes a cell are read and written, so it measures the memory.
;;;; FLOPS, INTS, READ, COPY: the processors and the memory alone, as clpeak does; beside them stands what the data
;;;; sheet says.

(in-package :kiln-shader)

(defparameter *lbm-e*                                       ; each even one is the way back of the odd one before it
  '((0 0 0) (1 0 0) (-1 0 0) (0 1 0) (0 -1 0) (0 0 1) (0 0 -1) (1 1 0) (-1 -1 0) (1 0 1) (-1 0 -1) (0 1 1) (0 -1 -1)
    (1 -1 0) (-1 1 0) (1 0 -1) (-1 0 1) (0 1 -1) (0 -1 1)))
(defparameter *lbm-w* (loop for (x y z) in *lbm-e* collect (cl:/ 1.0 (ecase (cl:+ (cl:* x x) (cl:* y y) (cl:* z z)) (0 3) (1 18) (2 36)))))

(defun %lbm-sum (l) "The numbers of L added two by two." (if (cdr l) (%lbm-sum (loop for (a b) on l by #'cddr collect (if b (+ a b) a))) (car l)))

(defun %lbm-moments (f)
  "Density less one, and the velocity, of the populations F."
  (let* ((r (%lbm-sum f)) (rho (+ r 1.0)))
    (cons r (loop for axis below 3
                  collect (/ (%lbm-sum (loop for x in f for e in *lbm-e* for s = (nth axis e) unless (zerop s) collect (if (plusp s) x (- x)))) rho)))))

(defun %lbm-balance (r u)
  "The populations at rest with the moments R and U."
  (let* ((rho (+ r 1.0)) (rest (* -1.5 (dot u u))))
    (loop for e in *lbm-e* for w in *lbm-w*
          collect (let ((c (%lbm-sum (or (loop for s in e for v in u unless (zerop s) collect (if (plusp s) v (- v))) (list 0.0)))))
                    (* w (+ r (* rho (+ rest (* c (+ 3.0 (* 4.5 c)))))))))))

(defun %lbm-step (size odd)
  "One step of SIZE^3 cells, a power of two; the ODD steps find each population where the even ones left it."
  (let* ((bits (integer-length (cl:- size 1))) (m (cl:- size 1)) (n (place 64)) (cells (cl:* size size size))
         (at (list (both-bits n m) (both-bits (shift-right n bits) m) (shift-right n (cl:* 2 bits))))
         (flag (bits-of (fetch-whole 1 (shift-right n 2)) (shift-left (both-bits n 3) 3) 8))
         (next (loop for i from 1 below 19 by 2              ; the neighbour each odd one goes to
                     collect (destructuring-bind (x y z) (loop for a in at for s in (nth i *lbm-e*) collect (if (zerop s) a (both-bits (+ a s) m)))
                               (either-bits x (either-bits (shift-left y bits) (shift-left z (cl:* 2 bits)))))))
         (places (cons n (loop for i from 1 below 19 by 2 for j in next
                               append (list (+ n (cl:* cells (if odd i (cl:+ i 1)))) (+ j (cl:* cells (if odd (cl:+ i 1) i)))))))
         (f (loop for p in places collect (fetch 0 p))))
    (only-when (is flag 0))
    (destructuring-bind (r . u) (%lbm-moments f)
      (let* ((omega (uniform 1 0)) (new (loop for x in f for b in (%lbm-balance r u) collect (+ x (* omega (- b x))))))
        (store 0 n (first new))
        (loop for i from 1 below 19 by 2                    ; each where its way back was read
              do (store 0 (nth (cl:+ i 1) places) (nth i new))
                 (store 0 (nth i places) (nth (cl:+ i 1) new)))))))

(defun %lbm-wave (size)
  "A shear wave to start from: across along y, a sine of x."
  (let* ((n (place 64)) (cells (cl:* size size size)) (v (* (uniform 1 1) (sin (* (to-float (both-bits n (cl:- size 1))) (cl:/ 6.2831855 size))))))
    ;; at rest with that velocity, each put where an even step of its cell looks for it
    (let* ((bits (integer-length (cl:- size 1))) (m (cl:- size 1)) (at (list (both-bits n m) (both-bits (shift-right n bits) m) (shift-right n (cl:* 2 bits)))))
      (loop for x in (%lbm-balance 0.0 (list 0.0 v 0.0)) for e in *lbm-e* for i from 0
            do (cond ((zerop i) (store 0 n x))
                     ((oddp i) (store 0 (+ n (cl:* cells (cl:+ i 1))) x))
                     (t (destructuring-bind (x* y z) (loop for a in at for s in e collect (if (zerop s) a (both-bits (- a s) m)))
                          (store 0 (+ (cl:* cells (cl:- i 1)) (either-bits x* (either-bits (shift-left y bits) (shift-left z (cl:* 2 bits))))) x))))))))

(defun %bench-flops ()
  (let ((x (to-float (thread))) (a (uniform 1 0)))
    (destructuring-bind (x y) (repeat 128 (list x (* x 0.5))
                                      (lambda (k x y) (declare (ignore k)) (loop repeat 16 do (setq x (+ (* y x) y) y (+ (* x y) x))) (list x y)))
      (store 0 (thread) (+ x y a) (is (+ x y) a)))))
(defun %bench-ints ()
  (let ((x (thread)) (a (uniform-whole 1 0)))
    (destructuring-bind (x y) (repeat 128 (list x (+ x 7))
                                      (lambda (k x y) (declare (ignore k)) (loop repeat 16 do (setq x (+ (* y x) y) y (+ (* x y) x))) (list x y)))
      (store 0 (thread) (+ x y) (is (+ x y) a)))))
(defun %bench-read ()                                       ; 128 bytes a thread, one after another
  (let* ((n (* (place 64) 32)) (s (%lbm-sum (loop for i below 8 append (fetch-four 0 (+ n (cl:* 4 i)))))))
    (store 1 (thread) s (is s (uniform 1 0)))))
(defun %bench-copy () (let ((n (* (place 64) 4))) (store 1 n (fetch-four 0 n))))

(in-package :cl-user)

(defun %gb-words (&rest numbers)
  (let ((v (make-array (* 4 (length numbers)) :element-type '(unsigned-byte 8))))
    (loop for x in numbers for i from 0 do (let ((b (if (floatp x) (nvk-f32 x) x))) (dotimes (k 4) (setf (aref v (+ (* 4 i) k)) (ldb (byte 8 (* 8 k)) b)))))
    v))

(defun %gb-float (v at)
  (let* ((b (loop for i below 4 sum (ash (aref v (+ at i)) (* 8 i)))) (e (ldb (byte 8 23) b)))
    (if (zerop e) 0.0 (* (if (logbitp 31 b) -1.0 1.0) (logior (ldb (byte 23 0) b) (ash 1 23)) (expt 2.0 (- e 150))))))

(defun %gb-run (kernel buffers constants groups times)
  "KERNEL, or those of a list in turn, TIMES over GROUPS: seconds."
  (nvg-sync)
  (let ((t0 (get-internal-real-time)))
    (kiln-gpu:with-gpu-compute (p)
      (dotimes (i times)
        (kiln-gpu:gpu-use p (if (consp kernel) (nth (mod i (length kernel)) kernel) kernel))
        (loop for b in buffers for k from 0 do (kiln-gpu:gpu-bind p b k))
        (kiln-gpu:gpu-constants p constants 1)
        (kiln-gpu:gpu-dispatch p groups)))
    (nvg-sync)
    (/ (float (- (get-internal-real-time) t0) 1.0) internal-time-units-per-second)))

(defun %gb-kernel (name function &rest args)
  (let ((f (if args (lambda () (apply function args)) function))) (kiln-gpu:gpu-compute (list (list* name '(64 1 1) f)) name)))

(defun gpu-bench-fluid (&key (size 256) (runs 10) (steps 10))
  "Millions of cells a second, the best run; and all runs."
  (let* ((cells (expt size 3)) (f (kiln-gpu:gpu-storage (* 4 19 cells))) (flags (kiln-gpu:gpu-storage cells)))
    (unwind-protect
         (let* ((step (list (%gb-kernel "even" 'kiln-shader::%lbm-step size nil) (%gb-kernel "odd" 'kiln-shader::%lbm-step size t)))
                (all (loop repeat runs collect (/ (* 1.0e-6 cells steps) (%gb-run step (list f flags) (%gb-words (/ 1.0 3.5)) (/ cells 64) steps)))))
           (values (reduce #'max all) all))
      (kiln-gpu:gpu-free f) (kiln-gpu:gpu-free flags))))

(defun gpu-bench-fluid-check (&key (size 64) (steps 100) (nu 0.1))
  "Is it a fluid?  A shear wave dies away as e^(-nu k^2 t): (its height after STEPS over what it was, what that should be)."
  (let* ((cells (expt size 3)) (f (kiln-gpu:gpu-storage (* 4 19 cells))) (flags (kiln-gpu:gpu-storage cells)) (k (/ 6.2831855 size))
         (constants (%gb-words (/ 1.0 (+ 0.5 (* 3.0 nu))) 0.01)) (v (make-array (* 4 size) :element-type '(unsigned-byte 8))) (sum 0.0))
    (unwind-protect
         (progn
           (%gb-run (%gb-kernel "wave" 'kiln-shader::%lbm-wave size) (list f flags) constants (/ cells 64) 1)
           (%gb-run (list (%gb-kernel "even" 'kiln-shader::%lbm-step size nil) (%gb-kernel "odd" 'kiln-shader::%lbm-step size t)) (list f flags) constants (/ cells 64) steps)
           ;; after an even number of steps as at the start: along the row of cells with y = z = 0
           (flet ((row (i) (kiln-gpu:gpu-read f v (* 4 i cells))
                    (let ((r (make-array size))) (dotimes (x size r) (setf (aref r x) (%gb-float v (* 4 x)))))))
             (let ((moment (make-array size :initial-element 0.0)))
               (loop for i below 19 for e in kiln-shader::*lbm-e*
                     do (unless (zerop (second e))
                          (let ((r (row (if (oddp i) (+ i 1) (- i 1)))))
                            (dotimes (x size)
                              ;; an odd one lies in its cell; an even one where it goes to, so read at the cell it left
                              (let ((x* (if (oddp i) x (mod (- x (first e)) size))))
                                (incf (aref moment x) (* (second e) (aref r x*))))))))
               (dotimes (x size) (incf sum (* (aref moment x) (sin (* k x)))))))
           (list (/ (* 2.0 sum) (* size 0.01)) (exp (- (* nu k k steps)))))
      (kiln-gpu:gpu-free f) (kiln-gpu:gpu-free flags))))

(defun gpu-bench-raw ()
  "The processors and the memory: ((what value unit) ...), the best of five each."
  (let* ((n (ash 1 30)) (from (kiln-gpu:gpu-storage n)) (to (kiln-gpu:gpu-storage n)) (little (kiln-gpu:gpu-storage 4096)) (one (%gb-words 1.2345)) (out nil))
    (flet ((best (what kernel buffers groups work unit)
             (push (list what (/ (* 1.0e-9 work) (loop repeat 5 minimize (%gb-run kernel buffers one groups 1))) unit) out)))
      (unwind-protect
           (let ((g (ash 1 19)))
             (best "FP32" (%gb-kernel "flops" 'kiln-shader::%bench-flops) (list little) g (* g 64 8192.0) "GFLOPS")
             (best "INT32" (%gb-kernel "ints" 'kiln-shader::%bench-ints) (list little) (ash g -1) (* g 32 8192.0) "GIOPS")
             (best "memory read" (%gb-kernel "read" 'kiln-shader::%bench-read) (list from little) (ash n -13) n "GB/s")
             (best "memory copy, both ways" (%gb-kernel "copy" 'kiln-shader::%bench-copy) (list from to) (ash n -10) (* 2.0 n) "GB/s"))
        (dolist (b (list from to little)) (kiln-gpu:gpu-free b))))
    (reverse out)))

(defparameter *gb-published*
  '(("RTX 4060"  :fluid 1614 :fp32 15110 :memory 272)
    ("RTX 3090"  :fluid 5418 :fp32 39050 :memory 936)
    ("GTX 660"   :fluid 505  :fp32 1980  :memory 144))
  "FluidX3D's README (2026-12): what it measures with NVIDIA's driver, and what each card can do by its data sheet.")

(defun gpu-bench (&optional (card (cond (*nvq* (if (nv-ada-p) "RTX 4060" "RTX 3090")) (t "GTX 660"))))
  "Everything measured, and beside each what CARD is published to do: a line each."
  (let ((known (cdr (assoc card *gb-published* :test #'string=))) (lines nil))
    (flet ((line (what value unit published whose)
             (push (format nil "~24A ~8,1F ~6A~@[   ~A~]~@[ ~A~]~@[ (~D%)~]" what value unit published whose (and published (round (* 100 value) published))) lines)))
      (line "fluid, 256^3 cells" (gpu-bench-fluid) "MLUPs" (getf known :fluid) "with NVIDIA's driver")
      (loop for (what value unit) in (gpu-bench-raw)
            do (line what value unit (cond ((string= what "FP32") (getf known :fp32)) ((search "memory" what) (getf known :memory))) "on the data sheet"))
      (reverse lines))))
