;;;; pc-shot-card.lisp -- what a picture of the screen (pc-screenshot.lisp) asks of an x64 desk.
;;;;
;;;; Over the desk's framebuffer can lie pictures that are never in it: a window an NVIDIA card draws (*NV-OVERLAYS*), a
;;;; view that has the whole screen (*NV-WHOLE*), a film on Intel's sprite plane (t420-x64.lisp).

(in-package :cl-user)

(defvar *shot-back* nil "A surface in memory the size of the screen, where a card's pictures are copied to be read.")

(defun %shot-words (px w h at pitch x0 y0 x1 y1)
  "The box X0,Y0..X1,Y1 of the picture at address AT (PITCH bytes a row) into the W x H pixels PX, at the same place."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type fixnum w h at pitch x0 y0 x1 y1))
  (let ((x0 (max x0 0)) (x1 (min x1 w)))
    (declare (type fixnum x0 x1))
    (loop for y fixnum from (max y0 0) below (min y1 h)
          do (let ((a (+ at (* y pitch))) (o (* y w)))
               (declare (type fixnum a o))
               (loop for x fixnum from x0 below x1
                     do (setf (aref px (+ o x)) (logand #xFFFFFF (mem-ref (+ a (* 4 x)) :u32))))))))

(defun %shot-card-pictures ()
  "What an NVIDIA card shows that is not in the desk's framebuffer: a list of (surface x y w h to-x to-y)."
  (cond (*nv-whole* (list (list *nv-whole* 0 0 *t4-w* *t4-h* 0 0)))
        (*nv-overlays* (loop for f in *nv-overlays* append (ignore-errors (funcall f))))))

(defun %shot-card (px w h)
  "The card's pictures over PX: its copy engine brings them to memory (a read through the bus is a hundred times slower)."
  (let ((over (%shot-card-pictures)))
    (when over
      (unless *shot-back* (setq *shot-back* (nv-surface *t4-w* *t4-h* :sysmem t)))
      (loop for (s x y ow oh to-x to-y) in over do (nv-copy-rect s x y *shot-back* to-x to-y ow oh))
      (nv-ce-sync)
      (loop for (nil nil nil ow oh to-x to-y) in over
            do (%shot-words px w h (getf *shot-back* :pa) (getf *shot-back* :pitch) to-x to-y (+ to-x ow) (+ to-y oh))))))

(defun %shot-film (px w h base placed)
  "The film on the sprite plane, PLACED as *T4P-PLACED* says and its picture at address BASE, over PX where the key is."
  (declare (type (simple-array (unsigned-byte 32) (*)) px))
  (destructuring-bind (sx sy dw dh srcw srch off stride key) placed
    (loop for j from 0 below (min dh (- h sy))
          for row = (+ base off (* stride (floor (* j srch) dh)))
          do (loop for i from 0 below (min dw (- w sx))
                   for o = (+ (* (+ sy j) w) sx i)
                   when (= key (logand #xFFFFFF (aref px o)))
                     do (let* ((fx (floor (* i srcw) dw)) (pair (mem-ref (+ row (* 4 (ash fx -1))) :u32)))   ; Y0 U Y1 V
                          (setf (aref px o) (glass::%ycc-rgb (ldb (byte 8 (if (oddp fx) 16 0)) pair)
                                                             (ldb (byte 8 8) pair) (ldb (byte 8 24) pair))))))))

(defun %shot-over (px w h)
  (%shot-card px w h)
  (when (and *t4p-placed* *t4p-buf*) (%shot-film px w h (+ *t4-base* *t4p-buf*) *t4p-placed*)))

(defun %shot-only-there (x y w h)
  (loop for (nil nil nil ow oh to-x to-y) in (%shot-card-pictures)
        thereis (and (< x (+ to-x ow)) (< to-x (+ x w)) (< y (+ to-y oh)) (< to-y (+ y h)))))

(defun %shot-size () (values *t4-w* *t4-h*))
(defun %shot-desk-fb () (%t4-desk-fb))
(defun %shot-whole-p () *nv-whole*)
(defun %shot-pointer () (values *t4-px* *t4-py* *t4-arrow* *t4-scale*))
(defun %shot-volumes () (loop for (name nil write) in *pc-volumes* when write collect name))

(defun %shot-hands (ours)
  "While something is chosen (OURS) the pointer drawn is the choice's, and every key is told pressed and let go."
  (%t4-pointer-hide)
  (setq *t4-pointer-off* ours *t4-raw-keys* ours *t4u-repeat* nil)
  (%t4-pointer-show))
