;;;; gpu-bench-test.lisp -- pc-gpu-bench.lisp's fluid without a card: its kernels compiled for NVIDIA cards from Turing
;;;; on and run from their words, loads made to reach as little for 16^3 cells as they do for 256^3: a shear wave on 16^3 cells for ten steps.  It must die away as a fluid's does.
;;;;   sbcl --script test/gpu-bench-test.lisp        (from vessel's root)

(in-package :cl-user)
(dolist (f '("src/pc-kepler-asm" "src/pc-nv-asm" "src/shader" "src/pc-kepler-shader" "test/kernel-machine" "test/nv-machine")) (load (format nil "~A.lisp" f)))
(let ((s (open "src/pc-gpu-bench.lisp")))                   ; the kernels only: the rest needs a card
  (loop for form = (read s) until (equal form '(in-package :cl-user)) do (eval form)))
(in-package :cl-user)

(let* ((*nv-words* t) (*nvs-registers* 128) (*nvs-reach* (ash 1 14)) (size 16) (cells (expt size 3)) (nu 0.1) (steps 10) (k (/ 6.2831855 size)) (groups (list (/ cells 64) 1 1))
       (words (list (/ 1.0 (+ 0.5 (* 3 nu))) 0.01)) (memory (list (make-array (* 19 cells) :initial-element 0.0) (make-array (/ cells 4) :initial-element 0))))
  (flet ((run (name f)
           (multiple-value-bind (m length top) (kernel-run f '(64 1 1) groups words memory)
             (setq memory (list (map 'vector #'bits-float (first m)) (second m)))
             (when name (format t "~6A ~D instructions, ~D registers~%" name length top))))
         (height ()
           (let ((f (first memory)) (sum 0.0))
             (loop for (nil ey) in kiln-shader::*lbm-e* for (ex) in kiln-shader::*lbm-e* for i from 0
                   do (unless (zerop ey)
                        (dotimes (x size)
                          (incf sum (* ey (sin (* k x)) (aref f (if (oddp i) (+ x (* cells (+ i 1))) (+ (mod (- x ex) size) (* cells (- i 1))))))))))
             (/ (* 2.0 sum) (* size 0.01)))))
    (run "wave" (lambda () (kiln-shader::%lbm-wave size)))
    (let ((h (height)))
      (dotimes (i steps) (run (when (< i 2) (if (evenp i) "even" "odd")) (lambda () (kiln-shader::%lbm-step size (oddp i)))))
      (let ((got (/ (height) h)) (want (exp (- (* nu k k steps)))))
        (format t "at first ~,4F; after ~D steps ~,4F of it, a fluid ~,4F: ~:[WRONG~;ok~]~%" h steps got want (< (abs (- got want)) 0.01))
        (sb-ext:exit :code (if (< (abs (- got want)) 0.01) 0 1))))))
