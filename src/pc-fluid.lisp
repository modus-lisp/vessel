;;;; pc-fluid.lisp -- "Fluid" on the desk's menu: wind past a ball, worked out and drawn by the card as one watches.
;;;; The benchmark's lattice Boltzmann method (pc-gpu-bench.lisp, which comes before) on 256 x 128 x 128 cells, a few
;;;; steps a picture.  What shows is how fast the air turns: each picture's curl of the velocity, as glowing smoke.
;;;;
;;;;   (fluid-demo)         until Esc or F12; drag turns the view, the wheel goes nearer, the arrow keys lean the wind
;;;;
;;;; A cell's flag: 0 air, 1 the ball, 2 where the wind is held (both ends).  A solid cell is only left out: with the
;;;; streaming in place, what a neighbour sends into it is what that neighbour finds there next, its way back.
;;;; Eddies smaller than a cell are Smagorinsky's, from the stress at the cell itself (Hou, Sterling, Chen, Doolen 1996).

(in-package :kiln-shader)

(defun %flow-place (n nx ny)
  "Cell N's x, y and z."
  (let ((bx (integer-length (cl:1- nx))) (by (integer-length (cl:1- ny))))
    (list (both-bits n (cl:1- nx)) (both-bits (shift-right n bx) (cl:1- ny)) (shift-right n (cl:+ bx by)))))
(defun %flow-cell (at nx ny)
  (destructuring-bind (x y z) at
    (let ((bx (integer-length (cl:1- nx))) (by (integer-length (cl:1- ny))))
      (either-bits x (either-bits (shift-left y bx) (shift-left z (cl:+ bx by)))))))

(defun %flow-start (nx ny nz)
  "Everywhere the wind (constants 1 to 3), and the flags of a ball: its middle in constants 4 to 6, its radius the seventh."
  (let ((n (place 64)) (cells (cl:* nx ny nz)))
    (loop for x in (%lbm-balance 0.0 (uniform 1 1 3)) for i from 0        ; the same in every cell, so whose place it is does not matter
          do (store 0 (+ n (cl:* cells (cond ((zerop i) 0) ((oddp i) (cl:1+ i)) (t (cl:1- i))))) x))
    (only-when (is (both-bits n 3) 0))
    (destructuring-bind (x y z) (%flow-place n nx ny)
      (let ((yz (let ((dy (- (to-float y) (uniform 1 5))) (dz (- (to-float z) (uniform 1 6)))) (+ (* dy dy) (* dz dz)))) (word 0))
        (dotimes (k 4)
          (let* ((dx (- (to-float (+ x k)) (uniform 1 4))) (in (< (+ (* dx dx) yz) (* (uniform 1 7) (uniform 1 7)))))
            (setq word (either-bits word (shift-left (choose in 1 (choose (either (is (+ x k) 0) (is (+ x k) (cl:1- nx))) 2 0)) (cl:* 8 k))))))
        (store 1 (shift-right n 2) word)))))

(defun %flow-step (nx ny nz odd shown)
  "One step.  Constants: the relaxation time, the wind, and how much the smallest eddies slow what turns.  SHOWN: the
   velocities into buffer 2, four numbers a cell."
  (let* ((n (place 64)) (cells (cl:* nx ny nz)) (at (%flow-place n nx ny))
         (flag (bits-of (fetch-whole 1 (shift-right n 2)) (shift-left (both-bits n 3) 3) 8))
         (places (cons n (loop for i from 1 below 19 by 2
                               append (let ((there (%flow-cell (loop for a in at for s in (nth i *lbm-e*) for size in (list nx ny nz) collect (if (zerop s) a (both-bits (+ a s) (cl:1- size)))) nx ny)))
                                        (list (+ n (cl:* cells (if odd i (cl:1+ i)))) (+ there (cl:* cells (if odd (cl:1+ i) i))))))))
         (f (loop for p in places collect (fetch 0 p))) (held (is flag 2)))
    (only-when (opposite (is flag 1)))
    (destructuring-bind (r . u) (%lbm-moments f)
      (let* ((r (choose held 0.0 r)) (u (choose held (uniform 1 1 3) u)) (balance (%lbm-balance r u)) (off (mapcar #'- f balance))
             (stress (loop for (a b) in '((0 0) (1 1) (2 2) (0 1) (0 2) (1 2))
                           collect (%lbm-sum (loop for x in off for e in *lbm-e* for s = (cl:* (nth a e) (nth b e)) unless (zerop s) collect (if (plusp s) x (- x))))))
             (size (sqrt (+ (dot (subseq stress 0 3) (subseq stress 0 3)) (* 2.0 (dot (subseq stress 3) (subseq stress 3))) 1.0e-20)))
             (tau (uniform 1 0)) (omega (choose held 1.0 (/ 2.0 (+ tau (sqrt (+ (* tau tau) (* (uniform 1 4) size)))))))
             (new (loop for x in f for o in off collect (- x (* omega o)))))
        (when shown (loop for v in (append u (list r)) for i from 0 do (store 2 (+ (* 4 n) i) v)))
        (store 0 n (first new))
        (loop for i from 1 below 19 by 2
              do (store 0 (nth (cl:1+ i) places) (nth i new)) (store 0 (nth i places) (nth (cl:1+ i) new)))))))

(defun %flow-swirl (nx ny nz)
  "How fast the air of a cell turns: the length of its velocity's curl, from the six cells around."
  (let* ((n (place 64)) (at (%flow-place n nx ny)))
    (flet ((slope (axis)                                    ; of the three velocities along AXIS
             (flet ((there (s) (fetch 0 (* 4 (%flow-cell (loop for a in at for i from 0 for size in (list nx ny nz) collect (if (cl:= i axis) (both-bits (+ a s) (cl:1- size)) a)) nx ny)) 3)))
               (- (there 1) (there -1)))))
      (destructuring-bind ((xx xy xz) (yx yy yz) (zx zy zz)) (list (slope 0) (slope 1) (slope 2))
        (declare (ignore xx yy zz))
        (let ((c (list (- yz zy) (- zx xz) (- xy yx)))) (store 1 n (* 0.5 (sqrt (+ (dot c c) 1.0e-12)))))))))

(defun %fraction (x) (- x (floor x)))

(defun %flow-see (nx ny nz w h)
  "A picture W x H, four floats a point: a ray from the eye through each, the smoke along it, and the ball.  Constants
   (four words each): the eye; to the right edge; to the upper; straight on; the ball's middle and radius; and how
   strongly it glows."
  (let* ((i (thread)) (px (+ (* 8 (group)) (both-bits i 7))) (py (+ (* 8 (group 1)) (shift-right i 3))) (eye (uniform 1 0 3))
         (d (normalize (+ (uniform 1 12 3) (* (uniform 1 4 3) (- (* (+ (to-float px) 0.5) (cl:/ 2.0 w)) 1.0)) (* (uniform 1 8 3) (- 1.0 (* (+ (to-float py) 0.5) (cl:/ 2.0 h)))))))
         (back (/ 1.0 (+ d 1.0e-6)))
         (a (* (- 1.0 eye) back)) (b (* (- (list (cl:- nx 2.01) (cl:- ny 2.01) (cl:- nz 2.01)) eye) back))
         (near (max (reduce #'max (min a b)) 0.0)) (far (reduce #'min (max a b)))
         (middle (uniform 1 16 3)) (from (- eye middle)) (along (dot from d)) (under (- (* along along) (- (dot from from) (* (uniform 1 19) (uniform 1 19)))))
         (hit (both (> under 0.0) (< along 0.0))) (ball (- (- along) (sqrt (max under 1.0e-9)))) (far (choose hit (min far ball) far))
         (count (to-integer (clamp (- far near) 0.0 400.0)))
         ;; each ray starts a little further on, another way beside each: no rings
         (start (+ near (%fraction (* 52.98292 (%fraction (+ (* 0.06711056 (to-float px)) (* 0.00583715 (to-float py)))))))) (glow (uniform 1 20)))
    (only-when (both (< px w) (< py h)))
    (destructuring-bind (red green blue clear)
        (repeat count '(0.0 0.0 0.0 1.0)
                (lambda (k red green blue clear)
                  (let* ((p (+ eye (* d (+ start (to-float k))))) (low (floor p)) (part (- p low)) (n (%flow-cell (max-whole (to-integer low)) nx ny)) (row nx) (sheet (cl:* nx ny)))
                    (destructuring-bind (fx fy fz) part
                      (flet ((line (n) (let ((v (fetch 0 n 2))) (mix (first v) (second v) fx))))
                        (let* ((bare (- p middle)) (skin (clamp (* 0.4 (- (* (dot bare bare) (/ 0.5 (uniform 1 19))) (* 0.5 (uniform 1 19)))) 0.0 1.0))     ; the ball's own skin of slowed air would hide it
                               (q (max (- (* skin glow (mix (mix (line n) (line (+ n row)) fy) (mix (line (+ n sheet)) (line (+ n (cl:+ row sheet))) fy) fz)) 0.18) 0.0))
                               (thick (clamp (* 0.055 (* q q)) 0.0 0.5)) (warm (clamp (* q 0.45) 0.0 1.0)) (hot (clamp (* 0.4 (- q 1.6)) 0.0 1.0))
                               (color (mix (mix '(0.03 0.16 0.55) '(0.25 0.80 1.00) warm) '(1.00 0.70 0.34) hot)) (part (* clear thick)))
                          (list (+ red (* part (first color))) (+ green (* part (second color))) (+ blue (* part (third color))) (- clear part))))))))
      (let* ((n (* (+ from (* d ball)) (/ 1.0 (uniform 1 19)))) (light (max (dot n '(-0.45 0.75 -0.48)) 0.0)) (rim (- 1.0 (abs (dot n d))))
             (stone (+ (* '(0.62 0.64 0.70) (+ 0.10 (* 0.8 light))) (* '(0.10 0.18 0.30) (* rim rim)))) (sky (mix '(0.010 0.013 0.022) '(0.030 0.040 0.065) (+ 0.5 (* 0.5 (second d)))))
             (behind (choose hit stone sky)))
        (store 1 (* 4 (+ (* py w) px)) (append (sqrt (min (+ (list red green blue) (* clear behind)) 1.0)) (list 1.0)))))))
(defun max-whole (at) "AT, places not below zero." (choose-each (lambda (a) (choose (< a 0) 0 a)) at))
(defun choose-each (f l) (mapcar f l))

(defun %flow-corner (n)
  "Three corners of a triangle that covers the screen, and where on it each is, 0 to 1 and on to 2."
  (let ((x (to-float (* 2 (both-bits n 1)))) (y (to-float (both-bits n 2))))
    (list (- (* 2.0 x) 1.0) (- 1.0 (* 2.0 y)) 0.5 1.0 x y)))
(defun %flow-point (w h)
  (lambda (in)
    (destructuring-bind (u v) in
      (let* ((x (clamp (- (* u (float w 1.0)) 0.5) 0.0 (cl:- w 1.01))) (y (clamp (- (* v (float h 1.0)) 0.5) 0.0 (cl:- h 1.01))) (x0 (floor x)) (y0 (floor y))
             (n (+ (* (to-integer y0) w) (to-integer x0))))
        (flet ((line (n) (mix (fetch-four 0 (* 4 n)) (fetch-four 0 (* 4 (+ n 1))) (- x x0))))
          ;; and a little off, each point its own way, so that the dark has no bands
          (let ((off (* (- (%fraction (* 52.98292 (%fraction (+ (* 0.06711056 (floor (* u (cl:* 2.0 w)))) (* 0.00583715 (floor (* v (cl:* 2.0 h)))))))) 0.5) (cl:/ 1.0 255.0))))
            (append (+ (subseq (mix (line n) (line (+ n w)) (- y y0)) 0 3) off) (list 1.0))))))))

(in-package :cl-user)

(defun fluid-demo (&key (nx 256) (ny 128) (nz 128) (steps 6) (tau 0.501) (wind 0.1) (eddies 0.25) (glow 1.0) seconds on-frame)
  "The wind until Esc or F12, or for SECONDS: the pictures shown and the seconds they took."
  (let* ((view (kiln-gpu:gpu-view 0 0 0 0)) (cells (* nx ny nz)) (w (floor *t4-w* 2)) (h (floor *t4-h* 2)) (buffers nil) (ball (list (* nx 0.2) (* ny 0.5) (* nz 0.5) (* ny 0.14)))
         (turn 1.0) (rise 0.3) (away (* nx 0.72)) (lean-y 0.0) (lean-z 0.0) (keys nil) (mask 0) (px 0) (py 0) (over nil) (frames 0) (t0 (get-internal-real-time)))
    (labels ((storage (n) (let ((b (kiln-gpu:gpu-storage n))) (push b buffers) b))
             (kernel (name threads function) (kiln-gpu:gpu-compute (list (list* name threads function)) name))
             (run (p kernel buffers constants x &optional (y 1))
               (kiln-gpu:gpu-use p kernel) (loop for b in buffers for i from 0 do (kiln-gpu:gpu-bind p b i))
               (when constants (kiln-gpu:gpu-constants p constants 1)) (kiln-gpu:gpu-dispatch p x y))
             (events ()
               (loop for e = (%t4-game-event) until (zerop e)
                     do (let ((type (ldb (byte 8 40) e)))
                          (case type
                            ((8 9 4) (let ((key (ldb (byte 40 0) e)))
                                       (when (and (/= type 9) (member key '(#xFF1B #xFFC9))) (setq over t))
                                       (if (= type 8) (pushnew key keys) (setq keys (remove key keys)))))
                            (12 (let ((x (ldb (byte 20 0) e)) (y (ldb (byte 20 20) e)) (m (ldb (byte 8 48) e)))
                                  (when (and (logtest m 1) (logtest mask 1))
                                    (decf turn (* 0.006 (- x px))) (setq rise (max -1.4 (min 1.4 (+ rise (* 0.006 (- y py)))))))
                                  (when (logtest m 8) (setq away (max (* nx 0.35) (* away 0.92)))) (when (logtest m 16) (setq away (min (* nx 3.0) (* away 1.08))))
                                  (setq mask m px x py y)))))))
             (toward (now key more) (+ now (* 0.05 (- (cond ((member key keys) 0.5) ((member more keys) -0.5) (t 0.0)) now))))
             (sight (s)
               "The eye's constants: it goes around the box's middle, slowly by itself."
               (let* ((a (+ turn (* 0.05 s))) (c (cos rise)) (on (list (- (* c (cos a))) (- (sin rise)) (- (* c (sin a))))) (right (list (sin a) 0.0 (- (cos a))))
                      (up (list (- (* (second right) (third on)) (* (third right) (second on))) (- (* (third right) (first on)) (* (first right) (third on)))
                                (- (* (first right) (second on)) (* (second right) (first on)))))
                      (up (if (minusp (second up)) (mapcar #'- up) up)) (wide (* 0.5 (/ (float *t4-w* 1.0) *t4-h*))))
                 (flet ((four (l &optional (by 1.0) (last 0.0)) (append (mapcar (lambda (x) (float (* x by) 1.0)) l) (list (float last 1.0)))))
                   (apply #'%gb-words (append (four (mapcar (lambda (m o) (- m (* away o))) (list (* nx 0.5) (* ny 0.5) (* nz 0.5)) on)) (four right wide) (four up 0.5) (four on)
                                              (four (subseq ball 0 3) 1.0 (fourth ball)) (list (* glow (/ 3.2 wind)) 0.0 0.0 0.0)))))))
      (unwind-protect
           (let* ((f (storage (* 76 cells))) (flags (storage cells)) (u (storage (* 16 cells))) (swirl (storage (* 4 cells))) (picture (storage (* 16 w h)))
                  (one '(64 1 1)) (groups (/ cells 64))
                  (stepping (loop for i below steps collect (let ((odd (oddp i)) (shown (= i (- steps 1)))) (kernel (format nil "step~D" i) one (lambda () (kiln-shader::%flow-step nx ny nz odd shown))))))
                  (swirling (kernel "swirl" one (lambda () (kiln-shader::%flow-swirl nx ny nz)))) (seeing (kernel "see" one (lambda () (kiln-shader::%flow-see nx ny nz w h))))
                  (drawing (kiln-gpu:gpu-pipeline (list (cons "corner" 'kiln-shader::%flow-corner) (cons "point" (kiln-shader::%flow-point w h))) "corner" "point" :blend :none)))
             (assert (evenp steps))                         ; each picture's first step finds them as the first of all did
             (%t4-game-keys t)
             (kiln-gpu:with-gpu-compute (p)
               (run p (kernel "start" one (lambda () (kiln-shader::%flow-start nx ny nz))) (list f flags) (apply #'%gb-words 0.0 wind 0.0 0.0 (mapcar (lambda (x) (float x 1.0)) ball)) groups))
             (loop until (or over (and seconds (>= (- (get-internal-real-time) t0) (* seconds internal-time-units-per-second))))
                   do (events)
                      (setq lean-y (toward lean-y #xFF52 #xFF54) lean-z (toward lean-z #xFF53 #xFF51))
                      (let* ((s (/ (float (- (get-internal-real-time) t0) 1.0) internal-time-units-per-second)) (wobble (* 0.02 (sin (* 1.7 s))))
                             (blow (%gb-words tau wind (* wind (+ lean-y wobble)) (* wind (+ lean-z (* 0.7 wobble))) eddies)) (eye (sight s)))
                        (kiln-gpu:with-gpu-compute (p)
                          (dolist (k stepping) (run p k (list f flags u) blow groups))
                          (run p swirling (list u swirl) nil groups)
                          (run p seeing (list swirl picture) eye (ceiling w 8) (ceiling h 8)))
                        (kiln-gpu:with-gpu-pass (p view :clear 0)
                          (kiln-gpu:gpu-use p drawing) (kiln-gpu:gpu-depth p :none) (kiln-gpu:gpu-cull p :none)
                          (kiln-gpu:gpu-bind p picture 0 :stage :fragment) (kiln-gpu:gpu-draw p 3))
                        (incf frames) (when on-frame (funcall on-frame frames)))))
        (%t4-game-keys nil)
        (kiln-gpu:gpu-view-remove view)
        (dolist (b buffers) (kiln-gpu:gpu-free b)))
      (list frames (/ (float (- (get-internal-real-time) t0) 1.0) internal-time-units-per-second)))))

(defun %fluid-on-desk (desk dw dh)
  "On the menu where the card has the registers for it (from Ampere on)."
  (declare (ignore dw dh))
  (when (and (nvw-screen) *nvq*)
    (%kiln-desk-register-action desk "Fluid" (lambda () (handler-case (let ((r (fluid-demo))) (t4-log "fluid: ~D frames in ~,1F s" (first r) (second r))) (error (c) (t4-log "fluid: ~A" c)))))))

(pushnew '%fluid-on-desk *kiln-desk-setup-hooks*)
