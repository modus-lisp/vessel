;;;; nv-kernel-test.lisp -- the kernels of kernel-cases.lisp compiled for NVIDIA cards from Turing on, and run from their
;;;; words by nv-machine.lisp, which also checks when each instruction may start.
;;;;   sbcl --script test/nv-kernel-test.lisp        (from vessel's root; Modus runs it too)

(in-package :cl-user)
(dolist (f '("src/pc-kepler-asm" "src/pc-nv-asm" "src/shader" "src/pc-kepler-shader" "test/kernel-machine" "test/nv-machine" "test/kernel-cases")) (load (format nil "~A.lisp" f)))

;; a fragment shader that is done with W at its last varying: that one must not lie where W does (an error here if so)
(kiln-shader:with-shader ()
  (nvt-asm (nvs-compile (let ((in (kiln-shader:varying 0 3))) (kiln-shader:vec (kiln-shader:* (kiln-shader:part (kiln-shader:sample 0 (kiln-shader:part in 0 1)) :rgb) (kiln-shader:part in 2)) 1.0))
                        :fragment)))

(let ((bad (let ((*nv-words* t)) (kernel-check (kiln-shader::kernel-cases)))))
  (format t "~:[~D WRONG~;ok~]~%" (zerop bad) bad)
  #+sbcl (sb-ext:exit :code (min bad 1)))
