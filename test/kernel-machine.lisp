;;;; kernel-machine.lisp -- kernels compiled for a Kepler card (src/pc-kepler-shader.lisp) and run here: registers of 32
;;;; bits as the card's are, a group's threads each as far as the next barrier.  After pc-kepler-asm, shader and
;;;; pc-kepler-shader; for kernel-test.lisp and for whoever writes kernels.

(in-package :cl-user)

(defun bits-float (b)
  (let ((e (ldb (byte 8 23) b)) (m (ldb (byte 23 0) b)))
    (if (zerop e) 0.0 (* (if (logbitp 31 b) -1.0 1.0) (scale-float (float (logior m (ash 1 23)) 1.0) (- e 150))))))
(defun number-bits (x) (if (floatp x) (nvk-f32 x) (logand x #xFFFFFFFF)))
(defun signed-32 (n) (let ((n (logand n #xFFFFFFFF))) (if (logbitp 31 n) (- n (ash 1 32)) n)))

(defvar *memory*) (defvar *words*) (defvar *shared*)
(defvar *nv-words* nil "Run the program as a card from Turing on would, from its words (nv-machine.lisp)?")

(defun run-thread (code thread group &optional (row 0))
  "A closure that runs CODE for the thread to its next barrier: true while there is more to do.  Its registers hold
   what the last to use them left, on a card, so here something that shows."
  (let ((r (make-array 64 :initial-element #x5EAD0003)) (p (make-array 8 :initial-element (oddp thread))) (at code) (breaks nil) (steps 0))
    (labels ((bits (x) (cond ((integerp x) (aref r x)) ((eq x :z) 0) ((floatp x) (nvk-f32 x))
                             (t (ecase (car x)
                                  (:- (logxor #x80000000 (bits (second x)))) (:abs (logand #x7FFFFFFF (bits (second x)))) (:i (logand (second x) #xFFFFFFFF))
                                  (:c (if (= (second x) 1) (number-bits (nth (floor (third x) 4) *words*))
                                          (multiple-value-bind (b high) (floor (- (third x) +nvs-bases+) 8) (if (zerop high) (ash b 24) 77))))))))
             (f (x) (bits-float (bits x))) (n (x) (signed-32 (bits x)))
             (truth (x) (cond ((eq x :t) t) ((eq (car x) :-) (not (truth (second x)))) (t (aref p (second x)))))
             (cell (address offset) (assert (= 77 (aref r (+ address 1)))) (floor (+ (aref r address) offset) 4))
             (compare (how a b) (ecase how (:< (< a b)) (:> (> a b)) (:<= (<= a b)) (:>= (>= a b)) (:= (= a b)) (:/= (/= a b))))
             (jump (label) (setq at (member label code)))
             (one (i)                                       ; :EXIT, :BARRIER or nothing much
               (destructuring-bind (op &optional d a b c &rest more) i (declare (ignore more))
                 (flet ((put (v) (setf (aref r d) (number-bits v)) nil))
                   (ecase op
                     (:if (when (truth d) (one (cddr i))))
                     (:exit :exit) (:barrier :barrier) (:membar nil)
                     (:pbk (push d breaks) nil) (:brk (jump (pop breaks)) nil) (:bra (jump d) nil)
                     (:sreg (put (ecase a (#x21 thread) (#x25 group) (#x26 row))))
                     (:mov (put (bits a)))
                     (:fadd (put (+ (f a) (f b)))) (:fmul (put (* (f a) (f b)))) (:fma (put (+ (* (f a) (f b)) (f c)))) ((:fsat :fadd-sat :fmul-sat :fma-sat) (put (max 0.0 (min 1.0 (ecase op (:fsat (f a)) (:fadd-sat (+ (f a) (f b))) (:fmul-sat (* (f a) (f b))) (:fma-sat (+ (* (f a) (f b)) (f c))))))))
                     (:fmin (put (min (f a) (f b)))) (:fmax (put (max (f a) (f b))))
                     (:rcp (put (if (zerop (f a)) 3.0e38 (/ 1.0 (f a))))) (:rsq (put (/ 1.0 (sqrt (f a))))) (:floor (put (ffloor (f a))))
                     (:range-exp (put (f a))) (:exp2 (put (if (< (f a) -126.0) 0.0 (coerce (expt 2.0d0 (min 127.9 (f a))) 'single-float))))
                     (:round (put (float (round (f a)) 1.0))) (:f2i (put (truncate (f a)))) (:i2f (put (float (n a) 1.0)))
                     (:to-half (put (kiln-shader::half-bits (f a)))) (:from-half (put (kiln-shader::half-value (logand #xFFFF (bits a)))))
                     (:fcmp (setf (aref p (second d)) (compare c (f a) (f b))) nil) (:icmp (setf (aref p (second d)) (compare c (n a) (n b))) nil)
                     (:sel (put (if (truth c) (bits a) (bits b))))
                     (:iadd (put (+ (n a) (n b)))) (:imul (put (* (n a) (n b)))) (:and (put (logand (bits a) (bits b)))) (:or (put (logior (bits a) (bits b)))) (:xor (put (logxor (bits a) (bits b))))
                     (:shl (put (ash (bits a) (n b)))) (:shr (put (ash (bits a) (- (n b)))))
                     ((:bfe :bfs) (let* ((k (ldb (byte 8 8) (n b))) (v (ldb (byte k (ldb (byte 8 0) (n b))) (bits a)))) (put (if (and (eq op :bfs) (logbitp (- k 1) v)) (- v (ash 1 k)) v))))
                     (:load (multiple-value-bind (buffer word) (floor (cell a b) (ash 1 22))
                              (assert (zerop (mod word (or c 1)))) (dotimes (i (or c 1)) (setf (aref r (+ d i)) (number-bits (aref (nth buffer *memory*) (+ word i)))))) nil)
                     (:store (multiple-value-bind (buffer word) (floor (cell a b) (ash 1 22)) (setf (aref (nth buffer *memory*) word) (bits d)) nil))
                     (:kept (put (aref *shared* (floor (+ (bits a) b) 4)))) (:keep (setf (aref *shared* (floor (+ (bits a) b) 4)) (bits d)) nil))))))
      (lambda ()
        (loop
          (let ((i (pop at)))
            (when (> (incf steps) 200000) (error "it goes on for ever"))
            (unless (symbolp i) (case (one i) (:exit (return nil)) (:barrier (return t))))))))))

(defun kernel-run (function threads groups words buffers)
  "The kernel FUNCTION over GROUPS (x y z), of them x and y are run, with the constants WORDS: what BUFFERS, vectors of
   numbers, hold in the end, as 32 bits each; and the number of instructions and registers."
  (multiple-value-bind (code top shared) (nvs-kernel function threads)
    (if *nv-words* (setq code (nvt-asm code)) (nvk-asm code))       ; every instruction has an encoding
    (setq *memory* (mapcar (lambda (b) (map 'vector #'number-bits b)) buffers) *words* words)
    (dotimes (row (second groups))
      (dotimes (g (first groups))
        (setq *shared* (make-array (floor shared 4) :initial-element #x5EAD0003))
        (let ((threads (loop for k below (first threads) collect (funcall (if *nv-words* 'nv-run-thread 'run-thread) code k g row))))
          (loop while threads do (setq threads (loop for x in threads when (funcall x) collect x))))))
    (values *memory* (if *nv-words* (floor (length code) 4) (length code)) top)))

(defun kernel-check (cases)
  "Runs CASES (kernel-cases.lisp says what one is) and prints a line on each: how many came out wrong."
  (loop for (name function threads groups words buffers wanted) in cases
        count (multiple-value-bind (memory length top) (kernel-run function threads groups words buffers)
                (let ((wrong (loop for got in memory for want in wanted for b from 0
                                   append (loop for x across got for w across want for k from 0
                                                unless (if (floatp w) (<= (abs (- (bits-float x) w)) (* 1.0e-5 (max 1.0 (abs w)))) (= x (number-bits w)))
                                                  collect (list b k (if (floatp w) (bits-float x) x) w)))))
                  (format t "~14A ~3D instructions, ~2D registers: ~:[ok~;~D WRONG, first ~S~]~%" name length top wrong (length wrong) (first wrong))
                  wrong))))
