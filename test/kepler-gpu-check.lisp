;;;; kepler-gpu-check.lisp -- KILN-GPU on a Kepler card, checked by its pixels: (kepler-gpu-check) on the running
;;;; desk, after pc-kepler-gpu.lisp.  Shows nothing; answers what is wrong, or :OK.

(in-package :cl-user)

(defun %kgc-vertex (i)
  "8 floats a vertex: position, colour, place in the picture; constants 2: how far it is moved, and an alpha."
  (let ((at (kiln-shader:* 8 i)))
    (kiln-shader:vec (kiln-shader:+ (kiln-shader:fetch 0 at 3) (kiln-shader:uniform 2 0 3)) 1.0
                     (kiln-shader:fetch 0 (kiln-shader:+ at 3) 3) (kiln-shader:fetch 0 (kiln-shader:+ at 6) 2))))
(defun %kgc-plain (in) (kiln-shader:vec (kiln-shader:part in 0 1 2) (kiln-shader:uniform 2 3)))
(defun %kgc-picture (in) (kiln-shader:sample 0 (kiln-shader:part in 3 4)))
(defun %kgc-side (in) (declare (ignore in)) (kiln-shader:vec (kiln-shader:choose (kiln-shader:front-facing) 1.0 0.0) 0.0 0.0 1.0))

(defun kepler-gpu-check ()
  (let* ((view (kiln-gpu:gpu-view 0 0 256 256)) (raw (nv-surface 256 256 :sysmem t)) (wrong nil)
         (shader '(("v" . %kgc-vertex) ("plain" . %kgc-plain) ("picture" . %kgc-picture) ("side" . %kgc-side)))
         (solid (kiln-gpu:gpu-pipeline shader "v" "plain" :blend :none)) (over (kiln-gpu:gpu-pipeline shader "v" "plain"))
         (add (kiln-gpu:gpu-pipeline shader "v" "plain" :blend :add)) (picture (kiln-gpu:gpu-pipeline shader "v" "picture" :blend :none))
         (side (kiln-gpu:gpu-pipeline shader "v" "side" :blend :none)) (bytes (make-array 64 :element-type '(unsigned-byte 8)))
         (stripes (make-array (* 4 200 200) :element-type '(unsigned-byte 8) :initial-element 255)))
    ;; a square 64 pixels wide, its corner at the middle of the view: red; counter-clockwise, then the same clockwise
    (let ((square (kiln-gpu:gpu-buffer (kiln-gpu:floats 0 0 0 1 0 0 0 1  0.5 0 0 1 0 0 1 1  0.5 0.5 0 1 0 0 1 0  0 0.5 0 1 0 0 0 0)))
          (ccw (kiln-gpu:gpu-indices '(0 1 2 0 2 3))) (cw (kiln-gpu:gpu-indices #(0 2 1 0 3 2) :bits 32)) texture small)
      (dotimes (i 16) (setf (aref bytes (* 4 i)) (* 16 i) (aref bytes (+ 1 (* 4 i))) 100 (aref bytes (+ 2 (* 4 i))) (- 255 i) (aref bytes (+ 3 (* 4 i))) 255))
      (dotimes (y 200) (dotimes (x 200) (when (evenp x) (dotimes (c 3) (setf (aref stripes (+ c (* 4 (+ x (* 200 y))))) 0)))))
      (setq texture (kiln-gpu:gpu-texture bytes 4 4) small (kiln-gpu:gpu-texture stripes 200 200))
      (flet ((draw (pass pipeline indices x y z alpha &key (depth :test-and-write) (cull :back))
               (kiln-gpu:gpu-use pass pipeline) (kiln-gpu:gpu-depth pass depth) (kiln-gpu:gpu-cull pass cull)
               (kiln-gpu:gpu-bind pass square 0) (kiln-gpu:gpu-constants pass (kiln-gpu:floats x y z alpha) 2)
               (kiln-gpu:gpu-draw-indexed pass indices 6))
             (see (what x y want &optional (near 0))
               (let ((got (logand #xFFFFFF (%nvg-r32 (+ (getf raw :pa) (* y (getf raw :pitch)) (* 4 x))))))
                 (unless (loop for s in '(0 8 16) always (<= (abs (- (ldb (byte 8 s) got) (ldb (byte 8 s) want))) near))
                   (push (list what (format nil "~6,'0X, not ~6,'0X" got want)) wrong)))))
        (let ((p (kiln-gpu:gpu-pass-begin view :clear #x204060)))
          (draw p solid ccw 0 0 0.5 1)                      ; right of the middle, above it
          (draw p solid cw -0.5 0 0.5 1)                    ; its back: not drawn
          (draw p over ccw 0 -0.5 0.5 0.5)                  ; half of red over the ground
          (draw p add ccw -0.5 -0.5 0.5 0.5)
          (draw p solid ccw 0.25 0.25 0.2 1) (draw p over ccw 0.25 0.25 0.9 0 :cull :none)        ; the second is behind the first
          (kiln-gpu:gpu-scissor p 0 0 16 16) (draw p solid ccw -1 0.5 0.5 1) (kiln-gpu:gpu-scissor p 0 0 256 256)
          (kiln-gpu:gpu-bind-texture p texture 0 :filter :nearest :wrap :clamp) (draw p picture ccw -1 -0.5 0.5 1)
          (kiln-gpu:gpu-bind-texture p small 0) (draw p picture ccw -1 -1 0.5 1)
          (draw p side cw 0.5 -1 0.5 1 :cull :none) (draw p side ccw 0 -1 0.5 1 :cull :none)
          (kiln-gpu:gpu-pass-end p :present nil))
        (let ((p (kiln-gpu:gpu-pass-begin view :clear nil)))        ; a second pass keeps the picture, not the depth
          (draw p solid ccw 0.5 0.5 0.95 1)
          (%nvw-list (nv3-resolve (kiln-gpu::gview-color view) raw)) (nvg-sync (kiln-gpu::%submit)) p)
        (see :ground 250 120 #x204060) (see :front 140 100 #xFF0000) (see :back 90 100 #x204060) (see :over 150 150 #x902030 1) (see :add 90 150 #xA04060 1)
        (see :near 170 70 #xFF0000) (see :scissor-in 10 10 #xFF0000) (see :scissor-out 20 10 #x204060) (see :second-pass 200 30 #xFF0000)
        (loop for (x y i) in '((4 132 0) (60 132 3) (4 188 12) (60 188 15) (20 150 5))
              do (see (list :texel i) x y (logior (ash (* 16 i) 16) (ash 100 8) (- 255 i))))
        (see :smaller-levels 30 220 #x808080 3) (see :side-back 210 220 0) (see :side-front 150 220 #xFF0000)))
    (kiln-gpu:gpu-view-remove view)
    (or (reverse wrong) :ok)))

(defun kepler-compute-check (&optional (cases (kiln-shader::kernel-cases)))
  "The kernels of CASES (kernel-cases.lisp) on the card; then more bytes than a frame holds there and back."
  (flet ((octets (numbers)
           (let ((v (make-array (* 4 (length numbers)) :element-type '(unsigned-byte 8))) (i 0))
             (map nil (lambda (x) (let ((b (if (floatp x) (nvk-f32 x) x))) (dotimes (k 4) (setf (aref v i) (ldb (byte 8 (* 8 k)) b)) (incf i)))) numbers)
             v))
         (word (v k) (loop for i below 4 sum (ash (aref v (+ i (* 4 k))) (* 8 i))))
         (near (b w) (if (floatp w) (<= (abs (- (loop with e = (ldb (byte 8 23) b) return (if (zerop e) 0.0 (* (if (logbitp 31 b) -1.0 1.0) (logior (ldb (byte 23 0) b) (ash 1 23)) (expt 2.0 (- e 150))))) w))
                                            (* 1.0e-5 (max 1.0 (abs w))))
                         (= b (logand w #xFFFFFFFF)))))
    (let ((wrong nil))
      (loop for (name function threads groups words buffers wanted) in cases
            do (let ((kernel (kiln-gpu:gpu-compute (list (list* name threads function)) name)) (on-card (mapcar (lambda (b) (kiln-gpu:gpu-storage (octets b))) buffers)))
                 (kiln-gpu:with-gpu-compute (p)
                   (kiln-gpu:gpu-use p kernel)
                   (loop for b in on-card for i from 0 do (kiln-gpu:gpu-bind p b i))
                   (kiln-gpu:gpu-constants p (octets words) 1)
                   (apply #'kiln-gpu:gpu-dispatch p groups))
                 (loop for b in on-card for want in wanted for i from 0
                       do (let ((got (kiln-gpu:gpu-read b (make-array (* 4 (length want)) :element-type '(unsigned-byte 8)))))
                            (let ((n (loop for w across want for k from 0 count (not (near (word got k) w)))) (k (loop for w across want for k from 0 unless (near (word got k) w) return k)))
                              (when k (push (list name i n k (format nil "~X" (word got k)) (aref want k)) wrong))))
                          (kiln-gpu:gpu-free b))))
      (let* ((n 1500001) (v (make-array n :element-type '(unsigned-byte 8))))
        (dotimes (i n) (setf (aref v i) (logand (* i 167) 255)))
        (let* ((b (kiln-gpu:gpu-storage v)) (back (kiln-gpu:gpu-read b (make-array n :element-type '(unsigned-byte 8)))))
          (unless (equalp v back) (push (list :there-and-back (mismatch v back)) wrong))
          (kiln-gpu:gpu-free b))
        (let ((b (kiln-gpu:gpu-storage 4096))) (unless (every #'zerop (kiln-gpu:gpu-read b (make-array 4096 :element-type '(unsigned-byte 8)))) (push :not-cleared wrong)) (kiln-gpu:gpu-free b)))
      (or (reverse wrong) :ok))))
