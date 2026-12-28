;;;; kernel-test.lisp -- the kernels of kernel-cases.lisp compiled for a Kepler card and run by kernel-machine.lisp.
;;;;   sbcl --script test/kernel-test.lisp        (from vessel's root; Modus runs it too)

(in-package :cl-user)
(dolist (f '("src/pc-kepler-asm" "src/shader" "src/pc-kepler-shader" "test/kernel-machine" "test/kernel-cases")) (load (format nil "~A.lisp" f)))

(let ((bad (kernel-check (kiln-shader::kernel-cases))))
  (format t "~:[~D WRONG~;ok~]~%" (zerop bad) bad)
  #+sbcl (sb-ext:exit :code (min bad 1)))
