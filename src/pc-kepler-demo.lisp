;;;; pc-kepler-demo.lisp -- "GPU demo" on a Kepler card: cubes in space, the middle one wearing the desk, drawn by
;;;; the 3D engine (pc-kepler-3d.lisp) and shown between two pictures.  The engine starts at the demo's first run.

(in-package :cl-user)

(defun %nv3-cube-vertex (i)
  "Vertex I: 8 floats of buffer 0 (position, normal, place in the picture); constants: the matrix by rows, the light."
  (let* ((at (kiln-shader:* 8 i)) (p (kiln-shader:vec (kiln-shader:fetch 0 at 3) 1.0)) (n (kiln-shader:fetch 0 (kiln-shader:+ at 3) 3)))
    (kiln-shader:vec (loop for row below 4 collect (kiln-shader:dot p (kiln-shader:uniform 0 (* 4 row) 4)))
                     (kiln-shader:fetch 0 (kiln-shader:+ at 6) 2)
                     (kiln-shader:+ (kiln-shader:max (kiln-shader:dot n (kiln-shader:uniform 0 16 3)) 0.0) (kiln-shader:uniform 0 19)))))

(defun %nv3-cube-fragment (in)
  (kiln-shader:vec (kiln-shader:* (kiln-shader:part (kiln-shader:sample 0 (kiln-shader:part in 0 1)) :rgb) (kiln-shader:part in 2)) 1.0))

(defun %nv3-cube-vertices (at)
  "36 vertices of 8 floats at memory AT: the cube from -1 to 1."
  (flet ((put (list) (dolist (x list) (%nvg-w32 at (nvk-f32 x)) (incf at 4))))
    (loop for (n u v) in '(((0 0 -1) (1 0 0) (0 1 0)) ((0 0 1) (-1 0 0) (0 1 0)) ((-1 0 0) (0 0 -1) (0 1 0))
                           ((1 0 0) (0 0 1) (0 1 0)) ((0 1 0) (1 0 0) (0 0 1)) ((0 -1 0) (1 0 0) (0 0 -1)))
          do (loop for (a b) in '((-1 -1) (1 -1) (1 1) (-1 -1) (1 1) (-1 1))
                   do (put (mapcar (lambda (n u v) (float (+ n (* a u) (* b v)) 1.0)) n u v)) (put (mapcar (lambda (n) (float n 1.0)) n))
                      (put (list (/ (+ 1.0 a) 2.0) (/ (- 1.0 b) 2.0)))))))

(defun %nv3-cube-constants (x y z size ax ay az aspect)
  "The shader's 20 constants for a cube at X Y Z, turned by AX, AY and AZ: the matrix, the light in the cube's own frame."
  (let* ((sx (sin ax)) (cx (cos ax)) (sy (sin ay)) (cy (cos ay)) (sz (sin az)) (cz (cos az))
         (r (list (list (* cy cz) (- (* sx sy cz) (* cx sz)) (+ (* cx sy cz) (* sx sz)))
                  (list (* cy sz) (+ (* sx sy sz) (* cx cz)) (- (* cx sy sz) (* sx cz)))
                  (list (- sy) (* sx cy) (* cx cy))))
         (f 2.0) (near 1.0) (far 60.0) (a (/ far (- far near))) (light '(0.35 0.55 -0.75)))
    (flet ((row (i k at) (append (mapcar (lambda (e) (* k size e)) (nth i r)) (list at))))
      (mapcar #'nvk-f32
              (append (row 0 (/ f aspect) (* (/ f aspect) x)) (row 1 f (* f y)) (row 2 a (- (* a z) (* near a))) (row 2 1.0 z)
                      (loop for j below 3 collect (loop for i below 3 sum (* (nth i light) (nth j (nth i r))))) (list 0.25))))))

(defvar *nv3-demo* nil)
(defun nv3-demo-up (w h)
  "The demo's pictures, shaders and textures."
  (unless *nv3* (nv3-up))
  (let ((c (nv3-target w h)) (z (nv3-target w h :depth t)) (vb (nv3-memory 8192 :sysmem t)) (check (nv3-target 256 256)) (raw (nv-surface 256 256 :sysmem t)))
    (%nv3-cube-vertices (first vb))
    (dotimes (y 256)
      (dotimes (x 256)
        (%nvg-w32 (+ (getf raw :pa) (* y (getf raw :pitch)) (* 4 x))
                  (cond ((or (< x 8) (< y 8) (>= x 248) (>= y 248)) #xFFFFFF) ((evenp (+ (ash x -5) (ash y -5))) #xE8A030) (t (logior #x2050 (ash x 16) (ash y -1)))))))
    (nv3-texture 0 (or (nvw-screen) raw)) (nv3-texture 1 check) (nv3-sampler 0 :clamp t) (nv3-sampler 1)
    (nvg-submit (append (nv3-bring raw check) (nv3-tables-changed) (nv3-pictures-changed)))
    (nvg-sync)
    (setq *nv3-demo* (list :c c :z z :vb vb :w w :h h :program (nv3-program '%nv3-cube-vertex '%nv3-cube-fragment)))))

(defun nv3-demo-frame (s to)
  "The scene at S seconds, on the surface TO."
  (destructuring-bind (&key c z vb w h program) *nv3-demo*
    (let ((aspect (/ (float w 1.0) h)))
      (flet ((cube (texture &rest where)
               (append (nv3-unit 0 texture texture) (nv3-constants 0 (apply #'%nv3-cube-constants (append where (list aspect)))) (nv3-draw 0 36))))
        (nvg-submit (append (nv3-draw-on c z) (nv3-clear 0.043 0.063 0.125) (apply #'nv3-use-shaders program) (nv3-storage 0 0 (second vb))
                            (nv3-m #x1918 0) (nv3-pictures-changed)
                            (cube 0 0.0 0.0 6.0 1.2 (* s 0.7) (* s 1.1) (* s 0.3))
                            (loop for i below 4 for a = (+ (* s 0.8) (* i 1.5707964))
                                  append (cube 1 (* 3.4 (cos a)) (* 1.2 (sin a)) (+ 6.0 (* 3.0 (sin a))) 0.5 (* s (+ 1.3 (* i 0.2))) (* s 0.9) (* s (- 0.5 (* i 0.1)))))
                            (nv3-resolve c to)))))))

(defvar *nv3-screens* nil "The three pictures the demo shows in turn: one on the screen, one that is next, one drawn on.")

(defun %nv3-show (s)
  "Show the surface S, the screen's size, or with NIL the desk again."
  (setq *nv-whole* s)
  (cond (*nvq* (if s (nvr-window-show s) (nvr-window-give)))
        (t (let ((s (or s (if *t4-present* (first *nvk-shown*) *nvk-screen*)))) (nvd-core (list (list #x460 (ash (getf s :pa) -8)) '(#x80 0)))))))

(defun %nv3-until-shown ()
  "Clock units until what was last shown is on the screen; on cards where showing waits for that itself, none."
  (if *nvq* 0 (%nvk-until-blank)))

(defun nv3-demo (&key seconds (flip t))
  "The demo until a key or a button (or for SECONDS), then the desk again: (frames seconds).  Without FLIP it draws as
   fast as the card can and shows nothing."
  (unless (or *nvq* *nvg*) (nvg-up))
  (unless *nv3-demo* (nv3-demo-up *t4-w* *t4-h*))
  (unless *nv3-screens* (setq *nv3-screens* (loop repeat 3 collect (nv-surface *t4-w* *t4-h*))))
  (let* ((t0 (get-internal-real-time)) (hz internal-time-units-per-second) (frames 0) (due 0) (pointer *t4-hw-pointer*))
    (%t4d-input-p)
    (unwind-protect
         (progn
           (when pointer (funcall pointer *t4-w* *t4-h*) (setf *t4-hw-pointer* (lambda (x y) (declare (ignore x y)) nil)))
           (loop
             (let ((s (/ (float (- (get-internal-real-time) t0) 1.0) hz)) (back (nth (mod frames 3) *nv3-screens*)))
               (when (or (and seconds (>= s seconds)) (and (not seconds) (%t4d-input-p))) (return (list frames s)))
               (nv3-demo-frame s back) (nvg-sync)
               (when flip
                 (loop while (plusp (- due (get-internal-real-time))) do (modus-int::io-in-byte #x80))
                 (%nv3-show back)
                 (setq due (+ (get-internal-real-time) (%nv3-until-shown))))
               (incf frames))))
      (when pointer (setf *t4-hw-pointer* pointer) (funcall pointer *t4-px* *t4-py*))
      (%nv3-show nil))))

(defun %nv3-on-desk (desk dw dh)
  "app.lisp's desk-setup hook: the demo on the root menu, on a machine whose screen is this driver's."
  (declare (ignore dw dh))
  (when (nvw-screen)
    (%kiln-desk-register-action desk "GPU demo"
                                (lambda ()
                                  (handler-case (let ((r (nv3-demo))) (t4-log "gpu demo: ~D frames in ~,1F s" (first r) (second r)))
                                    (error (c) (t4-log "gpu demo: ~A" c)))))))

(pushnew '%nv3-on-desk *kiln-desk-setup-hooks*)
