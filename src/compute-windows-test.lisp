;;;; compute-windows-test.lisp -- gpu.lisp's compute on Windows (Direct3D 11), without a window:
;;;;
;;;;   modus.exe --script vessel\src\compute-windows-test.lisp       (from the workspace)
;;;;
;;;; A kernel scales the sum of a storage buffer and a read-only buffer by a constant; a second pass reads the
;;;; first's output.  Prints COMPUTE OK, or what differs.

(defvar *workspace*
  (let ((w (modus-int::%cli-getenv "VESSEL_WORKSPACE")))
    (if (and w (> (length w) 0))
        (if (member (char w (1- (length w))) '(#\/ #\\)) w (concatenate 'string w "/"))
        (namestring (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*))))))
(defun workspace-file (rel) (concatenate 'string *workspace* rel))
(dolist (repo '("seal" "natrium" "cl-transport" "modus"))
  (push (workspace-file (concatenate 'string repo "/")) asdf:*central-registry*))
(asdf:load-system "seal")
(defvar *kiln-frame-hooks* nil)
(defvar *term-cursor* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defun decode-ptr-addr ()
  (+ (modus-int::%gc-word-of *term-cursor* (modus-int::%conv-addr #x100050A0)) 7))
(load (workspace-file "modus/net/term.lisp"))
(load (workspace-file "vessel/src/win-host.lisp"))
(vessel-windows:host-init)
(load (workspace-file "vessel/src/ios-swift.lisp"))
(vessel-windows:install-bridge)
(load (workspace-file "vessel/src/gpu.lisp"))

(defpackage #:compute-test (:use #:cl #:kiln-gpu))
(in-package #:compute-test)

(defparameter *hlsl* "
cbuffer Params : register(b0) { float scale; uint n; uint2 pad; };
RWByteAddressBuffer acc : register(u0);
ByteAddressBuffer add : register(t1);
[numthreads(64, 1, 1)]
void axpy(uint3 id : SV_DispatchThreadID) {
  if (id.x >= n) return;
  float a = asfloat(acc.Load(id.x * 4)), b = asfloat(add.Load(id.x * 4));
  acc.Store(id.x * 4, asuint((a + b) * scale));
}")

(let* ((n 1000)
       (a (make-array n :element-type 'single-float))
       (b (make-array n :element-type 'single-float))
       (params (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
  (dotimes (i n) (setf (aref a i) (float i 1.0) (aref b i) (float (* 2 i) 1.0)))
  (let* ((shader (gpu-shader *hlsl*))
         (k (gpu-compute shader "axpy"))
         (sa (gpu-storage a))
         (sb (gpu-buffer b))
         (out (make-array n :element-type 'single-float)))
    (flet ((params (scale)
             (let ((bits (logand (modus-int::%single->bits scale) #xFFFFFFFF)))
               (dotimes (j 4) (setf (aref params j) (ldb (byte 8 (* 8 j)) bits)))
               (dotimes (j 4) (setf (aref params (+ 4 j)) (ldb (byte 8 (* 8 j)) n))))
             params))
      ;; acc = (acc + add) * 0.5, then again * 2.0: (((i + 2i) / 2) + 2i) * 2 = 7i
      (with-gpu-compute (p)
        (gpu-use p k) (gpu-bind p sa 0) (gpu-bind p sb 1)
        (gpu-constants p (params 0.5) 0)
        (gpu-dispatch p (ceiling n 64)))
      (with-gpu-compute (p)
        (gpu-use p k) (gpu-bind p sa 0) (gpu-bind p sb 1)
        (gpu-constants p (params 2.0) 0)
        (gpu-dispatch p (ceiling n 64)))
      (gpu-read sa out)
      (let ((bad (loop for i below n unless (= (aref out i) (float (* 7 i) 1.0)) collect (list i (aref out i)))))
        (if bad
            (format t "~&COMPUTE WRONG: ~d of ~d, first ~s~%" (length bad) n (subseq bad 0 (min 5 (length bad))))
            (format t "~&COMPUTE OK: ~d values, out[999] = ~a~%" n (aref out 999))))
      (gpu-free sa) (gpu-free sb))))
