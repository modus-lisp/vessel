;;;; pc-fluid.lisp -- "Fluid" on the desk's menu: wind past a ball, worked out, measured and drawn by the card as one
;;;; watches.  The benchmark's lattice Boltzmann method (pc-gpu-bench.lisp, which comes before) on 256 x 128 x 128 cells,
;;;; a few steps a picture.  What shows are the eddies: surfaces around where the air turns more than it is sheared (the
;;;; Q criterion of Hunt, Wray and Moin 1988), coloured by its speed, or, with S, how fast it turns, as smoke.
;;;;
;;;;   "Fluid"              in a window: drag turns the view, the wheel goes nearer, the arrow keys lean the wind
;;;;   (fluid-demo)         on the whole screen, until Esc or F12
;;;;
;;;; A cell's flag: 0 air, 1 the ball, 2 where the wind is held (both ends).  A solid cell is only left out: with the
;;;; streaming in place, what a neighbour sends into it is what that neighbour finds there next, its way back.
;;;; Eddies smaller than a cell are Smagorinsky's, from the stress at the cell itself (Hou, Sterling, Chen, Doolen 1996).
;;;;
;;;; Every number shown is measured on the card: the ball's drag from what the air hands over to its cells (momentum
;;;; exchange, Ladd 1994), the greatest speed and the energy from all cells.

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
      (let* ((r (choose held 0.0 r)) (u (choose held (uniform 1 1 3) u)) (balance (%lbm-balance r u)) (rho (+ r 1.0))
             ;; what the populations carry past what they would at rest, whose own part is known: R/3 each way and RHO U U.
             ;; So the 19 differences are never all there at once, and a Kepler card's 63 registers are enough
             (stress (loop for (a b) in '((0 0) (1 1) (2 2) (0 1) (0 2) (1 2))
                           collect (let ((s (- (%lbm-sum (loop for x in f for e in *lbm-e* for s = (cl:* (nth a e) (nth b e)) unless (zerop s) collect (if (plusp s) x (- x))))
                                               (* rho (nth a u) (nth b u)))))
                                     (if (cl:= a b) (- s (* r (cl:/ 1.0 3))) s))))
             (size (sqrt (+ (dot (subseq stress 0 3) (subseq stress 0 3)) (* 2.0 (dot (subseq stress 3) (subseq stress 3))) 1.0e-20)))
             (tau (uniform 1 0)) (omega (choose held 1.0 (/ 2.0 (+ tau (sqrt (+ (* tau tau) (* (uniform 1 4) size)))))))
             ;; sound: what of the stress presses alike from all sides goes to rest at once, not as slowly as what shears, or
             ;; waves of a few cells ring in the box for good, and the ball's colour flickers.  It is in the still
             ;; population and the twelve along two axes only
             (press (* (- 1.0 omega) (%lbm-sum (subseq stress 0 3))))
             (new (loop for x in f for b in balance for e in *lbm-e*
                        collect (let ((x (+ x (* omega (- b x)))))
                                  (ecase (count 0 e) (3 (+ x (* 0.5 press))) (2 x) (1 (- x (* (cl:/ 1.0 24) press))))))))
        (when shown (loop for v in (append u (list r)) for i from 0 do (store 2 (+ (* 4 n) i) v)))
        (store 0 n (first new))
        (loop for i from 1 below 19 by 2
              do (store 0 (nth (cl:1+ i) places) (nth i new)) (store 0 (nth i places) (nth (cl:1+ i) new)))))))

(defun %fraction (x) (- x (floor x)))
(defun choose-each (f l) (mapcar f l))
(defun max-whole (at) "AT, places not below zero." (choose-each (lambda (a) (choose (< a 0) 0 a)) at))

;;; ---- what the card measures ----------------------------------------------------------------------------------

(defun %flow-turning (nx ny nz eddies)
  "How the air of a cell turns, from the six cells around, by constant 0: EDDIES, Q, half of how much more the square of
   its turning is than that of its shearing, or else the length of the velocity's curl."
  (let* ((n (place 64)) (at (%flow-place n nx ny)))
    (flet ((slope (axis)                                    ; of the three velocities along AXIS
             (flet ((there (s) (fetch 0 (* 4 (%flow-cell (loop for a in at for i from 0 for size in (list nx ny nz) collect (if (cl:= i axis) (both-bits (+ a s) (cl:1- size)) a)) nx ny)) 3)))
               (* 0.5 (- (there 1) (there -1))))))
      (destructuring-bind ((xx xy xz) (yx yy yz) (zx zy zz)) (list (slope 0) (slope 1) (slope 2))
        (store 1 n (* (uniform 1 0) (if eddies
                                        (- (+ (* 0.5 (+ (* xx xx) (* yy yy) (* zz zz))) (* xy yx) (* xz zx) (* yz zy)))
                                        (let ((c (list (- yz zy) (- zx xz) (- xy yx)))) (sqrt (+ (dot c c) 1.0e-12))))))))))

(defun %flow-push (nx ny nz &optional (side 64))
  "What the air hands over to the ball in a step, a cell of the SIDE x SIDE x SIDE from constants 0 to 2 on: three numbers into
   buffer 2.  Between an odd step and an even one, when what arrives in a cell is where the even one looks for it."
  (let* ((i (place 64)) (at (+ (%flow-place i side side) (to-integer (uniform 1 0 3)))) (n (%flow-cell at nx ny)) (cells (cl:* nx ny nz)))
    (flet ((flag (n) (bits-of (fetch-whole 1 (shift-right n 2)) (shift-left (both-bits n 3) 3) 8))
           (beside (e s) (%flow-cell (loop for a in at for d in e for size in (list nx ny nz) collect (if (zerop d) a (both-bits (+ a (cl:* s d)) (cl:1- size)))) nx ny)))
      (only-when (is (flag n) 1))
      (let ((sum (list 0.0 0.0 0.0)))
        (loop for i from 1 below 19 by 2
              do (let* ((e (nth i *lbm-e*)) (there (beside e 1)) (here (beside e -1))
                        ;; what goes in now, and what went in a step ago and comes out
                        (both-ways (lambda (n) (+ (fetch 0 (+ n (cl:* cells i))) (fetch 0 (+ n (cl:* cells (cl:1+ i)))))))
                        (more (- (choose (is (flag here) 1) 0.0 (funcall both-ways n)) (choose (is (flag there) 1) 0.0 (funcall both-ways there)))))
                   (setq sum (loop for s in sum for d in e collect (cond ((zerop d) s) ((plusp d) (+ s more)) (t (- s more)))))))
        (store 2 (* 4 i) sum)))))

(defun %flow-tally ()
  "64 cells a thread: the sum of their speeds' squares, 0, 0 and the greatest speed's square, into buffer 1."
  (let ((i (place 64)))
    (destructuring-bind (sum most)
        (repeat 64 '(0.0 0.0) (lambda (k sum most) (let* ((u (fetch 0 (* 4 (+ (* 64 i) k)) 3)) (q (dot u u))) (list (+ sum q) (max most q)))))
      (store 1 (* 4 i) (list sum 0.0 0.0 most)))))

(defun %flow-gather (rows at)
  "ROWS of buffer 0, three sums and a greatest one, to 64 of buffer 1 from row AT on."
  (let ((i (thread)))
    (store 1 (* 4 (+ i at))
           (repeat (cl:/ rows 64) '(0.0 0.0 0.0 0.0)
                   (lambda (k a b c most) (destructuring-bind (x y z m) (fetch-four 0 (* 4 (+ (* 64 k) i))) (list (+ a x) (+ b y) (+ c z) (max most m))))))))

;;; ---- the picture ---------------------------------------------------------------------------------------------
;;; Constants, four words each: the eye, and one over the speed that is the scale's end; to the right edge, and how many
;;; points wide the picture is; to the upper edge, how many high; straight on, and how much turning is an eddy (or how
;;; strongly the smoke glows); the ball's middle and radius; and, for what is drawn beside it: where the ball's middle and
;;; the tips of three axes are on the screen, its size, and what the air's thickness is multiplied by for the ball's colour.

(defun %ramp (x &rest stops)
  "Where X, 0 to 1, lies on the colours STOPS, as far apart one as the other."
  (let ((k (* x (float (cl:1- (length stops)) 1.0))) (color (first stops)))
    (loop for (a b) on stops for i from 0 while b do (setq color (+ color (* (clamp (- k (float i 1.0)) 0.0 1.0) (mapcar #'cl:- b a)))))
    color))
(defun %speed-color (x) (%ramp x '(0.17 0.12 0.45) '(0.10 0.42 0.86) '(0.08 0.74 0.78) '(0.45 0.85 0.36) '(0.98 0.80 0.18) '(0.93 0.33 0.10)))
(defun %signed-color (x) (%ramp x '(0.05 0.18 0.62) '(0.35 0.62 0.93) '(0.93 0.94 0.95) '(0.97 0.58 0.36) '(0.68 0.06 0.10)))

(defun %turn-color (x) (%ramp x '(0.45 0.85 1.00) '(0.10 0.40 0.90) '(0.055 0.070 0.105) '(0.90 0.32 0.10) '(1.00 0.82 0.40)))

(defun %flow-ray (u v nx ny nz)
  "The ray through U, V of the picture (0 to 1, down): the eye, its direction, the near and the far way through each pair of
   the box's faces, and where it enters and leaves the box."
  (let* ((eye (uniform 1 0 3)) (d (normalize (+ (uniform 1 12 3) (* (uniform 1 4 3) (- (* 2.0 u) 1.0)) (* (uniform 1 8 3) (- 1.0 (* 2.0 v))))))
         (back (/ 1.0 (+ d 1.0e-6))) (a (* (- 1.0 eye) back)) (b (* (- (list (cl:- nx 2.01) (cl:- ny 2.01) (cl:- nz 2.01)) eye) back)) (lo (min a b)) (hi (max a b)))
    (values eye d lo hi (max (reduce #'max lo) 0.0) (reduce #'min hi))))
(defun %flow-ball (eye d)
  "Whether the ray meets the ball, and how far on."
  (let* ((from (- eye (uniform 1 16 3))) (along (dot from d)) (under (- (* along along) (- (dot from from) (* (uniform 1 19) (uniform 1 19))))))
    (values (both (> under 0.0) (< along 0.0)) (- (- along) (sqrt (max under 1.0e-9))))))

(defun %flow-see (nx ny nz eddies)
  "The eddies' surfaces, or the smoke, up to the ball: four floats a point, a colour and how much shows of what is behind."
  (let* ((i (thread)) (px (+ (* 8 (group)) (both-bits i 7))) (py (+ (* 8 (group 1)) (shift-right i 3))) (w (uniform 1 7)) (h (uniform 1 11)) (row nx) (sheet (cl:* nx ny)))
    (only-when (both (< (to-float px) w) (< (to-float py) h)))
    (multiple-value-bind (eye d lo hi near far) (%flow-ray (/ (+ (to-float px) 0.5) w) (/ (+ (to-float py) 0.5) h) nx ny nz)
      (declare (ignore lo hi))
      (multiple-value-bind (hit ball) (%flow-ball eye d)
        (let* ((far (choose hit (min far ball) far)) (count (to-integer (clamp (- far near) 0.0 400.0)))
               ;; each ray starts a little further on, another way beside each: no rings
               (start (+ near (%fraction (* 52.98292 (%fraction (+ (* 0.06711056 (to-float px)) (* 0.00583715 (to-float py)))))))) (much (uniform 1 15)))
          (labels ((between (p) (let* ((low (floor p))) (values (%flow-cell (max-whole (to-integer low)) nx ny) (- p low))))
                   (turning (p)
                     (multiple-value-bind (n part) (between p)
                       (destructuring-bind (fx fy fz) part
                         (flet ((line (n) (let ((v (fetch 0 n 2))) (mix (first v) (second v) fx))))
                           (mix (mix (line n) (line (+ n row)) fy) (mix (line (+ n sheet)) (line (+ n (cl:+ row sheet))) fy) fz)))))
                   (speed (p)
                     (multiple-value-bind (n part) (between p)
                       (destructuring-bind (fx fy fz) part
                         (flet ((line (n) (mix (fetch 2 (* 4 n) 3) (fetch 2 (* 4 (+ n 1)) 3) fx)))
                           (magnitude (+ 1.0e-6 (mix (mix (line n) (line (+ n row)) fy) (mix (line (+ n sheet)) (line (+ n (cl:+ row sheet))) fy) fz)))))))
                   (inside (p) (max (min p (list (cl:- nx 3.01) (cl:- ny 3.01) (cl:- nz 3.01))) 2.0)))
            (store 1 (* 4 (+ (* py (to-integer w)) px))
                   (if eddies
                       (destructuring-bind (before at)
                           (repeat count '(0.0 -1.0)
                                   (lambda (k before at)
                                     (let* ((t0 (+ start (to-float k))) (p (+ eye (* d t0))) (bare (- p (uniform 1 16 3)))
                                            ;; the ball's own skin of slowed air would hide it: nothing within two cells, all from five on
                                            (q (* (turning p) (clamp (- (* (dot bare bare) (/ 0.1667 (uniform 1 19))) (+ (* 0.1667 (uniform 1 19)) 0.67)) 0.0 1.0))))
                                       (list q (choose (both (< at 0.0) (> q much)) (- t0 (clamp (/ (- q much) (max (- q before) 1.0e-6)) 0.0 1.0)) at)))))
                         (declare (ignore before))
                         (let* ((found (> at 0.0)) (p (inside (+ eye (* d (max at 0.0)))))
                                (n (normalize (+ 1.0e-9 (loop for axis below 3 collect (flet ((there (s) (turning (loop for a in p for k from 0 collect (if (cl:= k axis) (+ a s) a))))) (- (there -1.0) (there 1.0)))))))
                                (n (* n (choose (> (dot n d) 0.0) -1.0 1.0)))
                                (light (max (dot n '(-0.45 0.80 -0.40)) 0.0)) (shine (max (dot n (normalize (- '(-0.45 0.80 -0.40) d))) 0.0)) (shine2 (* shine shine)) (shine4 (* shine2 shine2)) (shine8 (* shine4 shine4))
                                (rim (- 1.0 (abs (dot n d))))
                                (color (+ (* (%speed-color (* (speed p) (uniform 1 3))) (+ 0.30 (* 0.62 light) (* 0.22 (- 1.0 rim)))) (* 0.32 shine8 shine8) (* '(0.05 0.07 0.10) rim))))
                           (choose found (append (min color 1.0) (list 0.0)) (list 0.0 0.0 0.0 1.0))))
                       (repeat count '(0.0 0.0 0.0 1.0)
                               (lambda (k red green blue clear)
                                 (let* ((p (+ eye (* d (+ start (to-float k))))) (bare (- p (uniform 1 16 3)))
                                        (skin (clamp (* 0.4 (- (* (dot bare bare) (/ 0.5 (uniform 1 19))) (* 0.5 (uniform 1 19)))) 0.0 1.0))     ; the ball's own skin of slowed air would hide it
                                        (q (max (- (* skin much (turning p)) 0.18) 0.0)) (thick (clamp (* 0.055 (* q q)) 0.0 0.5)) (warm (clamp (* q 0.45) 0.0 1.0)) (hot (clamp (* 0.4 (- q 1.6)) 0.0 1.0))
                                        (color (mix (mix '(0.03 0.16 0.55) '(0.25 0.80 1.00) warm) '(1.00 0.70 0.34) hot)) (part (* clear thick)))
                                   (list (+ red (* part (first color))) (+ green (* part (second color))) (+ blue (* part (third color))) (- clear part)))))))))))))

(defun %flow-corner (n)
  "Three corners of a triangle that covers the screen, and where on it each is, 0 to 1 and on to 2."
  (let ((x (to-float (* 2 (both-bits n 1)))) (y (to-float (both-bits n 2))))
    (list (- (* 2.0 x) 1.0) (- 1.0 (* 2.0 y)) 0.5 1.0 x y)))

(defun %flow-point (nx ny nz)
  "A point of the scene: the box's far walls with a line each ball's width, its edges, the ball in the colours of the
   air's pressure on it, before them what %FLOW-SEE saw (buffer 0), and the axes over all."
  (lambda (in)
    (as-written)                                            ; 43 registers; 73 the other way, and a Kepler card has 63
    (destructuring-bind (u v) in
      (multiple-value-bind (eye d lo hi near far) (%flow-ray u v nx ny nz)
        (multiple-value-bind (hit ball) (%flow-ball eye d)
          (let* ((w (uniform 1 28)) (h (uniform 1 29)) (middle (uniform 1 16 3)) (r (uniform 1 19)) (inside (> far near)) (foot (* (/ 2.0 h) (magnitude (uniform 1 8 3))))
                 (sky (mix '(0.095 0.115 0.165) '(0.030 0.036 0.055) v)) (low 1.0) (high (list (cl:- nx 2.01) (cl:- ny 2.01) (cl:- nz 2.01))))
            (flet ((face (at ways grid)
                     "At the ray's way AT, on the face WAYS says it meets there: how much a line of the grid, and an edge, covers of the point."
                     (let ((p (+ eye (* d at))) (lines 0.0) (edges 0.0))
                       (dotimes (i 3 (values lines edges))
                         (let ((on (choose (< (abs (- (nth i ways) at)) 1.0e-3) 1.0 0.0)) (steep (/ 1.0 (max (abs (nth i d)) 0.02))))
                           (dotimes (j 3)
                             (unless (cl:= i j)
                               (let* ((x (nth j p)) (wide (* foot at (+ 1.0 (* (abs (nth j d)) steep)))) (one (/ 1.0 wide)))
                                 (when grid
                                   (let ((c (/ (- x (nth j middle)) (* 2.0 r)))) (setq lines (max lines (* on (clamp (- 1.0 (* one 2.0 r (abs (- (%fraction (+ c 0.5)) 0.5)))) 0.0 1.0))))))
                                 (setq edges (max edges (* on (clamp (- 1.6 (* one (min (- x low) (- (nth j high) x)))) 0.0 1.0))))))))))))
              (multiple-value-bind (lines far-edges) (face far hi t)
                (multiple-value-bind (none near-edges) (face near lo nil)
                  (declare (ignore none))
                  (let* ((wall (mix (mix (+ (* sky 0.55) '(0.030 0.038 0.052)) '(0.42 0.50 0.62) (* 0.30 lines)) '(0.62 0.70 0.82) (* 0.75 far-edges)))
                         (p (+ eye (* d ball))) (n (* (- p middle) (/ 1.0 r))) (light (max (dot n '(-0.45 0.80 -0.40)) 0.0)) (rim (- 1.0 (abs (dot n d))))
                         (q (+ middle (* n (+ r 1.8)))) (part (floor q)) (cell (%flow-cell (to-integer (min (max part 0.0) (list (cl:- nx 2.0) (cl:- ny 2.0) (cl:- nz 2.0)))) nx ny))
                         (press (destructuring-bind (fx fy fz) (- q part)
                                  (flet ((line (n) (mix (part (fetch-four 1 (* 4 n)) 3) (part (fetch-four 1 (* 4 (+ n 1))) 3) fx)))
                                    (mix (mix (line cell) (line (+ cell nx)) fy) (mix (line (+ cell (cl:* nx ny))) (line (+ cell (cl:* nx (cl:1+ ny)))) fy) fz))))
                         (stone (+ (* (%signed-color (clamp (+ 0.5 (* press (uniform 1 30))) 0.0 1.0)) (+ 0.34 (* 0.66 light))) (* '(0.08 0.11 0.16) (* rim rim))))
                         (behind (choose hit stone (choose inside wall sky)))
                         ;; what was seen, between its four nearest points
                         (pw (uniform 1 7)) (ph (uniform 1 11)) (x (clamp (- (* u pw) 0.5) 0.0 (- pw 1.01))) (y (clamp (- (* v ph) 0.5) 0.0 (- ph 1.01))) (x0 (floor x)) (y0 (floor y)) (row (to-integer pw)) (at (+ (* (to-integer y0) row) (to-integer x0)))
                         (seen (flet ((line (n) (mix (fetch-four 0 (* 4 n)) (fetch-four 0 (* 4 (+ n 1))) (- x x0)))) (mix (line at) (line (+ at row)) (- y y0))))
                         (color (+ (subseq seen 0 3) (* behind (fourth seen)))) (color (choose inside (mix color '(0.72 0.80 0.92) (* 0.55 near-edges)) color))
                         (at (list (* u w) (* v h))) (origin (uniform 1 20 2)))
                    ;; the axes from the ball's middle, and a dot there
                    (loop for tip from 22 by 2 for shade in '((1.00 0.36 0.30) (0.45 0.90 0.40) (0.40 0.62 1.00))
                          do (let* ((to (- (uniform 1 tip 2) origin)) (from (- at origin)) (long (sqrt (+ (dot to to) 1.0e-6))) (s (clamp (/ (dot from to) (* long long)) 0.0 1.0)) (off (- from (* to s))) (left (* long (- 1.0 s)))
                                    (half (choose (< left 15.0) (* 0.36 left) 1.4)))
                               (setq color (mix color shade (clamp (+ 0.5 (- half (sqrt (+ (dot off off) 1.0e-6)))) 0.0 1.0)))))
                    (let ((from (- at origin))) (setq color (mix color '(1.0 1.0 1.0) (clamp (- 4.5 (sqrt (+ (dot from from) 1.0e-6))) 0.0 1.0))))
                    ;; and a little off, each point its own way, so that the dark has no bands
                    (append (+ color (* (- (%fraction (* 52.98292 (%fraction (+ (* 0.06711056 (floor (* u w))) (* 0.00583715 (floor (* v h))))))) 0.5) (cl:/ 1.0 255.0))) (list 1.0))))))))))))

;;; ---- text, scales, slices and the plot over it: rectangles -----------------------------------------------------
;;; Twelve numbers each: where and how large (points of the screen), where in the letters' picture, what it is, and its
;;; colour.  Constants: the screen's size, the plot's, one over the speed and over the turning at the scales' ends, the
;;; ball's middle and radius, and which of the plot's numbers is the oldest.
(defconstant +letters-wide+ 1024)

(defun %mark-corner (n)
  (let* ((i (quotient n 6)) (c (remainder n 6)) (s (to-float (both-bits (shift-right #b011010 c) 1))) (r (to-float (both-bits (shift-right #b110100 c) 1))))
    (destructuring-bind ((x y w h) (u v kind spare) color) (loop for k below 3 collect (fetch-four 0 (+ (* 12 i) (cl:* 4 k))))
      (declare (ignore spare))
      (append (list (- (/ (* 2.0 (+ x (* s w))) (uniform 1 0)) 1.0) (- 1.0 (/ (* 2.0 (+ y (* r h))) (uniform 1 1))) 0.5 1.0 (+ u (* s w)) (+ v (* r h)) s r kind) color))))

(defun %mark-point (nx ny nz letters)
  "LETTERS: how many points their picture has.  Kinds: 0 the colour, 1 a letter, 2 the speeds in the middle of the box, 3 the
   turning there, 4 and 5 their scales, 6 the plot."
  (lambda (in)
    (destructuring-bind (u v s r kind . color) in
      (flet ((kind (k) (< (abs (- kind (float k 1.0))) 0.5)) (solid (c) (append c (list 1.0))))
        (let* ((ink (fetch 0 (within (+ (* (to-integer v) +letters-wide+) (to-integer u)) 0 (cl:1- letters)))) ; at an edge V may be a row off
               ;; a slice's cell and those around it
               (cx (* s (float nx 1.0))) (cy (* (- 1.0 r) (float ny 1.0))) (x (within (+ 1 (to-integer cx)) 1 (cl:- nx 2))) (y (within (+ 1 (to-integer cy)) 1 (cl:- ny 2)))
               (ball (let ((o (- (list cx cy) (uniform 1 6 2)))) (< (dot o o) (* (uniform 1 9) (uniform 1 9))))) (z (cl:floor nz 2)))
          (flet ((air (x y) (fetch-four 1 (* 4 (%flow-cell (list x y z) nx ny)))))
            (let* ((here (subseq (air x y) 0 3)) (speed (%speed-color (clamp (* (uniform 1 4) (magnitude (+ here 1.0e-7))) 0.0 1.0)))
                   (turn (* 0.5 (- (- (second (air (+ x 1) y)) (second (air (- x 1) y))) (- (first (air x (+ y 1))) (first (air x (- y 1)))))))
                   (stone '(0.55 0.60 0.68))
                   ;; the plot: the line between two of its 256 numbers
                   (k (* s 254.99)) (i (to-integer k)) (first (to-integer (uniform 1 10)))
                   (one (fetch 2 (both-bits (+ first i) 255))) (two (fetch 2 (both-bits (+ first i 1) 255))) (known (both (> one -0.5) (> two -0.5)))
                   (high (uniform 1 3)) (level (mix one two (%fraction k))) (slope (* (- two one) (/ (* 255.0 high) (uniform 1 2))))
                   (off (/ (* high (- (- 1.0 r) level)) (sqrt (+ 1.0 (* slope slope))))) (line (clamp (- 1.6 (abs off)) 0.0 1.0)) (under (choose (< off 0.0) 0.16 0.0)))
              (choose (kind 0) color
                (choose (kind 1) (append (subseq color 0 3) (list (* (fourth color) ink)))
                  (choose (kind 2) (solid (choose ball stone speed))
                    (choose (kind 3) (solid (choose ball stone (%turn-color (clamp (+ 0.5 (* 0.5 turn (uniform 1 5))) 0.0 1.0))))
                      (choose (kind 4) (solid (%speed-color s))
                        (choose (kind 5) (solid (%turn-color s))
                          (append (subseq color 0 3) (list (choose known (max line under) 0.0))))))))))))))))
(defun within (a low high) "A whole number, no less than LOW and no more than HIGH." (let ((a (choose (< a high) a high))) (choose (< a low) low a)))

(in-package :cl-user)

;;; ---- letters ---------------------------------------------------------------------------------------------------

(defvar *fluid-letters* nil "(the letters' picture as floats, ((size bold) . a vector of (u v w h advance) by code) ...), once made.")

(defun %fluid-letters ()
  (or *fluid-letters*
      (let* ((fb (glass:make-framebuffer kiln-shader::+letters-wide+ 160 0 :xrgb)) (x 0) (y 0) (tall 0)
             (tables (loop for (size bold) in '((12 nil) (14 nil) (14 t) (24 t))
                           collect (let ((font (glass:default-font bold)) (table (make-array 1024 :initial-element nil)) (h (ceiling (* size 27/20))))
                                     (dolist (c (append (loop for c from 32 to 126 collect c) '(#xB0 #xB2 #xB7 #xD7 #x3C9 #x3BD)))
                                       (let* ((s (string (code-char c))) (w (+ 2 (glass:text-width s :size size :font font))))
                                         (when (> (+ x w 1) kiln-shader::+letters-wide+) (setq x 0 y (+ y tall 1) tall 0))
                                         (setq tall (max tall h))
                                         (glass:fb-text fb (+ x 1) y s :size size :color #xFFFFFF :font font)
                                         (setf (aref table c) (list x y w h (/ (glass:text-width (make-string 16 :initial-element (code-char c)) :size size :font font) 16.0)))
                                         (incf x (+ w 1))))
                                     (cons (list size bold) table))))
             (n (* kiln-shader::+letters-wide+ (+ y tall))) (ink (make-array n :element-type 'single-float)) (px (glass:fb-pixels fb)))
        (dotimes (i n) (setf (aref ink i) (/ (logand 255 (aref px i)) 255.0)))
        (setq *fluid-letters* (cons ink tables)))))

(defstruct (marks (:constructor %marks (words))) words (count 0))
(defun make-marks (n) (%marks (make-array (* 12 n) :element-type 'single-float :initial-element 0.0)))
(defun marks-clear (m) (fill (marks-words m) 0.0) (setf (marks-count m) 0))
(defun mark (m x y w h color &key (kind 0) (u 0) (v 0) (alpha 1.0))
  (let ((at (* 12 (marks-count m))) (words (marks-words m)))
    (when (<= (+ at 12) (length words))
      (loop for n in (list x y w h u v kind 0 (/ (ldb (byte 8 16) color) 255.0) (/ (ldb (byte 8 8) color) 255.0) (/ (ldb (byte 8 0) color) 255.0) alpha) for i from at
            do (setf (aref words i) (float n 1.0)))
      (incf (marks-count m)))))
(defun %text-long (s size bold)
  (let ((table (cdr (assoc (list size bold) (cdr (%fluid-letters)) :test #'equal)))) (loop for c across s sum (let ((l (aref table (min 1023 (char-code c))))) (if l (fifth l) 0.0)))))
(defun mark-text (m x y s color &key (size 12) bold (align :left) (alpha 1.0))
  "S from X on, or, ALIGN, up to it or around it; Y its top."
  (let* ((table (cdr (assoc (list size bold) (cdr (%fluid-letters)) :test #'equal))) (x (ecase align (:left x) (:right (- x (%text-long s size bold))) (:center (- x (/ (%text-long s size bold) 2))))))
    (loop for c across s
          do (let ((l (aref table (min 1023 (char-code c)))))
               (when l
                 (destructuring-bind (u v w h advance) l
                   (unless (char= c #\Space) (mark m (- (round x) 1) (round y) w h color :kind 1 :u u :v v :alpha alpha))
                   (incf x advance)))))))

(defun %with-commas (n) (format nil "~:D" n))

;;; ---- the demonstration -------------------------------------------------------------------------------------------

(defstruct (fluid (:constructor %make-fluid))
  view buffers nx ny nz steps tau wind eddies ball
  f flags u turning picture force tally results letters static live ticks history   ; on the card
  starting stepping pushing tallying gathering-force gathering-tally turning-eddies turning-smoke seeing-eddies seeing-smoke scene marking   ; what it runs
  (static-marks (make-marks 900)) (live-marks (make-marks 400)) (tick-marks (make-marks 220)) laid
  (measured (make-array 512 :element-type 'single-float :initial-element 0.0)) measuring
  (drags (make-array 256 :element-type 'single-float :initial-element -1.0)) (drag-at 0) (drag-sum 0.0) (drag-count 0) (drag nil) (most 0.0) (energy 0.0)
  (turn 1.12) (rise 0.30) (away 1.02) (lean-y 0.0) (lean-z 0.0) keys (mask 0) (px 0) (py 0) smoke (help t)
  (frames 0) (stepped 0) (told-stepped 0) (pace 0.0) (t0 (get-internal-real-time)) (told 0) (told-frames 0) (rate 0.0) (clock 0.0))

(defconstant +fluid-drag+ 1.0 "The plot's top.")
(defconstant +fluid-ready+ 12.0 "How long (in ball's widths of wind) until there is a wake: up to then the steps of four pictures go into one.")

(defun fluid-width (fl) (* 2 (fourth (fluid-ball fl))))

(defun fluid-up (view &key (nx 256) (ny 128) (nz 128) (steps 4) (tau 0.501) (wind 0.1) (eddies 0.25))
  "The box of air on the card, about to move, to be drawn on VIEW: a FLUID."
  (assert (evenp steps))                                    ; each picture's first step finds them as the first of all did
  (let* ((cells (* nx ny nz)) (one '(64 1 1)) (points (* (ceiling *t4-w* 2) (ceiling *t4-h* 2))) (points (max points 1100000)) (buffers nil) (ink (first (%fluid-letters)))
         (fl (%make-fluid :view view :nx nx :ny ny :nz nz :steps steps :tau tau :wind wind :eddies eddies :ball (list (* nx 0.2) (* ny 0.5) (* nz 0.5) (* ny 0.14)))))
    (labels ((storage (n) (let ((b (kiln-gpu:gpu-storage n))) (push b buffers) b))
             (plain (n) (let ((b (kiln-gpu:gpu-buffer n))) (push b buffers) b))
             (kernel (name function) (kiln-gpu:gpu-compute (list (list* name one function)) name)))
      (handler-bind ((error (lambda (e) (declare (ignore e))      ; no room on the card, say: what was taken goes back
                              (loop while buffers do (kiln-gpu:gpu-free (pop buffers))) (ignore-errors (kiln-gpu:gpu-view-remove view)))))
      (setf (fluid-f fl) (storage (* 76 cells)) (fluid-flags fl) (storage cells) (fluid-u fl) (storage (* 16 cells)) (fluid-turning fl) (storage (* 4 cells)) (fluid-picture fl) (storage (* 16 points))
            (fluid-force fl) (storage (* 16 262144)) (fluid-tally fl) (storage (/ cells 4)) (fluid-results fl) (storage 2048)
            (fluid-letters fl) (plain ink) (fluid-static fl) (plain (* 48 900)) (fluid-live fl) (plain (* 48 400)) (fluid-ticks fl) (plain (* 48 220)) (fluid-history fl) (plain (fluid-drags fl))
            (fluid-buffers fl) buffers
            (fluid-starting fl) (kernel "start" (lambda () (kiln-shader::%flow-start nx ny nz)))
            (fluid-stepping fl) (loop for i below steps collect (let ((odd (oddp i)) (shown (= i (- steps 1)))) (kernel (format nil "step~D" i) (lambda () (kiln-shader::%flow-step nx ny nz odd shown)))))
            (fluid-pushing fl) (kernel "push" (lambda () (kiln-shader::%flow-push nx ny nz))) (fluid-tallying fl) (kernel "tally" #'kiln-shader::%flow-tally)
            (fluid-gathering-force fl) (kernel "gather0" (lambda () (kiln-shader::%flow-gather 262144 0))) (fluid-gathering-tally fl) (kernel "gather1" (lambda () (kiln-shader::%flow-gather (/ cells 64) 64)))
            (fluid-turning-eddies fl) (kernel "eddies" (lambda () (kiln-shader::%flow-turning nx ny nz t))) (fluid-turning-smoke fl) (kernel "smoke" (lambda () (kiln-shader::%flow-turning nx ny nz nil)))
            (fluid-seeing-eddies fl) (kernel "see eddies" (lambda () (kiln-shader::%flow-see nx ny nz t))) (fluid-seeing-smoke fl) (kernel "see smoke" (lambda () (kiln-shader::%flow-see nx ny nz nil)))
            (fluid-scene fl) (kiln-gpu:gpu-pipeline (list (cons "corner" 'kiln-shader::%flow-corner) (cons "point" (kiln-shader::%flow-point nx ny nz))) "corner" "point" :blend :none)
            (fluid-marking fl) (kiln-gpu:gpu-pipeline (list (cons "corner" 'kiln-shader::%mark-corner) (cons "point" (kiln-shader::%mark-point nx ny nz (length ink)))) "corner" "point" :blend :alpha))
      (fluid-restart fl)
      fl))))

(defun %fluid-run (p kernel buffers constants x &optional (y 1))
  (kiln-gpu:gpu-use p kernel) (loop for b in buffers for i from 0 do (kiln-gpu:gpu-bind p b i))
  (when constants (kiln-gpu:gpu-constants p constants 1)) (kiln-gpu:gpu-dispatch p x y))

(defun fluid-restart (fl)
  (let ((cells (* (fluid-nx fl) (fluid-ny fl) (fluid-nz fl))))
    (kiln-gpu:with-gpu-compute (p)
      (%fluid-run p (fluid-starting fl) (list (fluid-f fl) (fluid-flags fl)) (apply #'kiln-gpu:floats 0.0 (fluid-wind fl) 0.0 0.0 (fluid-ball fl)) (/ cells 64)))
    (fill (fluid-drags fl) -1.0)
    (setf (fluid-drag-at fl) 0 (fluid-drag-count fl) 0 (fluid-drag-sum fl) 0.0 (fluid-clock fl) 0.0)))

(defun fluid-down (fl)
  (kiln-gpu:gpu-view-remove (fluid-view fl))
  (dolist (b (fluid-buffers fl)) (kiln-gpu:gpu-free b)))

(defun fluid-key (fl down key)
  (if down (pushnew key (fluid-keys fl)) (setf (fluid-keys fl) (remove key (fluid-keys fl))))
  (when down
    (case key
      ((#x73 #x53) (setf (fluid-smoke fl) (not (fluid-smoke fl)) (fluid-laid fl) nil))
      ((#x72 #x52) (fluid-restart fl))
      ((#x68 #x48) (setf (fluid-help fl) (not (fluid-help fl)) (fluid-laid fl) nil)))))
(defun fluid-pointer (fl mask x y)
  (when (and (logtest mask 1) (logtest (fluid-mask fl) 1))
    (incf (fluid-turn fl) (* 0.006 (- x (fluid-px fl)))) (setf (fluid-rise fl) (max -1.4 (min 1.4 (+ (fluid-rise fl) (* 0.006 (- y (fluid-py fl))))))))
  (when (logtest mask 8) (setf (fluid-away fl) (max 0.35 (* (fluid-away fl) 0.92)))) (when (logtest mask 16) (setf (fluid-away fl) (min 3.0 (* (fluid-away fl) 1.08))))
  (setf (fluid-mask fl) mask (fluid-px fl) x (fluid-py fl) y))

(defun %fluid-measured (fl)
  "What the card measured with the last picture, once that is done."
  (when (fluid-measuring fl)
    (setf (fluid-measuring fl) nil)
    (let ((m (fluid-measured fl)) (u (fluid-wind fl)) (r (fourth (fluid-ball fl))) (push 0.0) (sum 0.0) (most 0.0))
      (replace m (kiln-gpu::%nvw-results m))
      (dotimes (i 64) (incf push (aref m (* 4 i))) (incf sum (aref m (+ 256 (* 4 i)))) (setq most (max most (aref m (+ 259 (* 4 i))))))
      (setf (fluid-most fl) (/ (sqrt most) u) (fluid-energy fl) (/ sum (* (fluid-nx fl) (fluid-ny fl) (fluid-nz fl) u u)))
      ;; the plot: a number for every eight pictures, once there is a wake
      (when (>= (fluid-clock fl) +fluid-ready+) (incf (fluid-drag-sum fl) (/ push (* 0.5 u u 3.14159265 r r))) (incf (fluid-drag-count fl)))
      (when (= 8 (fluid-drag-count fl))
        (let ((d (/ (fluid-drag-sum fl) 8)))
          (setf (fluid-drag-sum fl) 0.0 (fluid-drag-count fl) 0)
          (setf (aref (fluid-drags fl) (fluid-drag-at fl)) (float (max 0.0 (min 1.0 (/ d +fluid-drag+))) 1.0) (fluid-drag-at fl) (mod (+ 1 (fluid-drag-at fl)) 256))
          (kiln-gpu:gpu-write (fluid-history fl) (fluid-drags fl)))))))

(defun %fluid-drag (fl)
  "The drag of late: the mean of the plot's last 64 numbers, or NIL."
  (let ((l (loop for k from 1 to 64 for d = (aref (fluid-drags fl) (mod (- (fluid-drag-at fl) k) 256)) while (>= d 0.0) collect d))) (when l (* +fluid-drag+ (/ (reduce #'+ l) (length l))))))

;;; ---- the numbers and the frames around them ----------------------------------------------------------------------

(defconstant +ink+ #xDCE4EE) (defconstant +dim+ #x8593A6) (defconstant +panel+ #x0B0F17)
(defun %fluid-inset (w) "The insets' x and width in a picture W wide, or NIL." (when (>= w 900) (let ((iw (min 340 (floor w 5)))) (list (- w iw 24) iw))))

(defun %fluid-beside (w h)
  "What fits in a picture W by H beside the numbers, which are 312 tall and 286 wide: the scale at the bottom left
   (or NIL), and the help's middle and text."
  (let* ((scale (>= h 412)) (from (cond (scale 364) ((>= h 344) 12) (t 298))) (to (- w 12))
         (long "drag: turn    wheel: nearer    arrows: lean the wind    S: smoke    R: again    H: hide") (short "drag: turn    S: smoke    R: again    H: hide"))
    (flet ((fits (wide) (cond ((and (>= (- (floor w 2) (floor wide 2)) from)) (floor w 2)) ((>= (- to from) wide) (floor (+ from to) 2)))))
      (cond ((fits 590) (list scale (fits 590) long)) ((fits 300) (list scale (fits 300) short)) (t (list scale nil nil))))))

(defun %fluid-static (fl w h)
  "What stays: titles, names, the insets and their scales."
  (let ((m (fluid-static-marks fl)) (x 24) (y 20) (inset (%fluid-inset w)) (room (%fluid-beside w h)))
    (marks-clear m)
    (mark m (- x 12) (- y 8) 274 300 +panel+ :alpha 0.72)
    (when (first room) (mark m (- x 12) (- h 96) 340 86 +panel+ :alpha 0.72))
    (mark-text m x y "Flow past a sphere" #xFFFFFF :size 24 :bold t)
    (mark-text m x (+ y 33) (nv-card-name) #x9BE36A :size 14 :bold t)
    (mark-text m x (+ y 54) "Lattice Boltzmann D3Q19, Smagorinsky LES" +dim+)
    (mark m x (+ y 74) 250 1 +dim+ :alpha 0.45)
    (loop for name in '("Reynolds number" "Mach number" "Cells" "Cell updates / s" "Time  t U/D" "Peak speed / U" "Kinetic energy" "Drag coefficient" "Pictures / s" "GPU temperature") for i from 0
          do (mark-text m x (+ y 82 (* i 20)) name +dim+ :size 14))
    ;; the surfaces' scale, at the bottom left
    (when (first room) (let ((y (- h 62)))
      (mark-text m x (- y 22) (if (fluid-smoke fl) "Smoke: vorticity magnitude" "Vortices: Q = 4 (U/D)², coloured by speed |u| / U") +ink+)
      (unless (fluid-smoke fl)
        (mark m x y 250 10 0 :kind 4)
        (loop for s in '("0" "0.5" "1.0" "1.5") for i from 0 do (mark m (+ x (* i 83)) (+ y 10) 1 4 +dim+) (mark-text m (+ x (* i 83)) (+ y 16) s +dim+ :align (case i (0 :left) (3 :right) (t :center)))))))
    (when (and (fluid-help fl) (second room))
      (mark-text m (second room) (- h 26) (third room) +dim+ :align :center :alpha 0.8))
    (when inset
      (destructuring-bind (x iw) inset
        (let ((ih (floor iw 2)))
          (flet ((panel (y tall) (mark m (- x 10) (- y 26) (+ iw 20) (+ tall 58) +panel+ :alpha 0.72) (mark m (- x 10) (- y 26) (+ iw 20) 1 +dim+ :alpha 0.35))
                 (scale (y kind labels)
                   (mark m x y iw 8 0 :kind kind)
                   (loop for s in labels for i from 0 do (mark-text m (+ x (* i (/ iw (- (length labels) 1)))) (+ y 10) s +dim+ :align (cond ((= i 0) :left) ((= i (- (length labels) 1)) :right) (t :center))))))
            (let ((y 46))
              (panel y ih) (mark-text m x (- y 20) "Speed |u| / U,  z = 0" +ink+ :size 14)
              (mark m x y iw ih 0 :kind 2) (scale (+ y ih 6) 4 '("0" "0.5" "1.0" "1.5"))
              (incf y (+ ih 74))
              (panel y ih) (mark-text m x (- y 20) (format nil "Vorticity ~Cz D/U,  z = 0" (code-char #x3C9)) +ink+ :size 14)
              (mark m x y iw ih 0 :kind 3) (scale (+ y ih 6) 5 '("-8" "-4" "0" "4" "8"))
              (incf y (+ ih 74))
              (let ((ph (min 150 (- h y 60))))
                (when (> ph 50)
                  (panel y ph) (mark-text m x (- y 20) "Drag coefficient Cd over time" +ink+ :size 14)
                  (loop for (v s) in '((0.0 "0") (0.25 "") (0.5 "0.5") (0.75 "") (1.0 "1.0"))
                        do (let ((at (+ y (round (* (- 1.0 v) ph))))) (mark m x at iw 1 +dim+ :alpha 0.25) (mark-text m (- (+ x iw) 2) (if (= v 1.0) (+ at 1) (- at 15)) s +dim+ :align :right)))
                  (loop for i from 0 below iw by 8 do (mark m (+ x i) (+ y (round (* 0.6 ph))) 4 1 #xFFC860 :alpha 0.8))
                  (mark-text m (+ x 4) (+ y (round (* 0.6 ph)) 2) "0.4: a smooth sphere at Re 10 000" #xFFC860 :alpha 0.9)
                  (mark m x y iw ph #x6CD0FF :kind 6)
                  (mark-text m x (+ y ph 8) (format nil "the last ~D D/U" (round (* 256 8 (fluid-steps fl) (fluid-wind fl)) (fluid-width fl))) +dim+))))))))
    (kiln-gpu:gpu-write (fluid-static fl) (marks-words m))
    (setf (fluid-laid fl) (list w h))))

(defun %fluid-temperature () (if *nvq* (ash (logand (nv-r #x20460) #x1FFF8) -8) (let ((c (nvp-temperature))) (and (< c 200) c))))

(defun %fluid-live (fl)
  "The numbers beside the names."
  (let* ((m (fluid-live-marks fl)) (x 274) (y 102) (now (get-internal-real-time)) (cells (* (fluid-nx fl) (fluid-ny fl) (fluid-nz fl))) (nu (/ (- (fluid-tau fl) 0.5) 3)) (drag (%fluid-drag fl)))
    (setf (fluid-rate fl) (/ (* (- (fluid-frames fl) (fluid-told-frames fl)) internal-time-units-per-second 1.0) (max 1 (- now (fluid-told fl)))) (fluid-pace fl) (/ (* (- (fluid-stepped fl) (fluid-told-stepped fl)) cells internal-time-units-per-second 1.0) (max 1 (- now (fluid-told fl)))) (fluid-told-stepped fl) (fluid-stepped fl) (fluid-told fl) now (fluid-told-frames fl) (fluid-frames fl))
    (marks-clear m)
    (loop for s in (list (%with-commas (round (* (fluid-wind fl) (fluid-width fl)) nu)) (format nil "~,3F" (* (fluid-wind fl) (sqrt 3.0))) (%with-commas cells)
                         (format nil "~,2F G" (/ (fluid-pace fl) 1.0e9)) (format nil "~,1F" (fluid-clock fl)) (format nil "~,2F" (fluid-most fl)) (format nil "~,3F" (fluid-energy fl))
                         (if drag (format nil "~,2F" drag) "-") (format nil "~D" (round (fluid-rate fl))) (let ((c (%fluid-temperature))) (if c (format nil "~D ~CC" c (code-char #xB0)) "-")))
          for i from 0 do (mark-text m x (+ y (* i 20)) s +ink+ :size 14 :bold t :align :right))
    (kiln-gpu:gpu-write (fluid-live fl) (marks-words m))))

(defun %fluid-room (w)
  "The part of a picture W wide that numbers and insets leave: how far beside the middle its own is, in halves of W, and how many times it goes into W."
  (let* ((inset (%fluid-inset w)) (from (if (>= w 700) 290 0)) (to (if inset (- (first inset) 10) w))) (values (- (/ (+ from to) w 1.0) 1.0) (/ w (- to from) 1.0))))

(defun %fluid-sight (fl w h seconds)
  "The eye, looking at a little behind the box's middle and going around it slowly by itself: EYE, RIGHT, UP, ON, and half the width and height of
   what it sees a cell away.  ON is turned a little aside, for the box to be in the middle of %FLUID-ROOM."
  (let* ((nx (fluid-nx fl)) (a (+ (fluid-turn fl) (* 0.25 (sin (* 0.12 seconds))))) (rise (fluid-rise fl)) (c (cos rise)) (away (* 0.74 nx (fluid-away fl) (nth-value 1 (%fluid-room w)))) (wide (* 0.5 (/ (float w 1.0) h)))
         (on (list (- (* c (cos a))) (- (sin rise)) (- (* c (sin a))))) (right (list (sin a) 0.0 (- (cos a))))
         (up (list (- (* (second right) (third on)) (* (third right) (second on))) (- (* (third right) (first on)) (* (first right) (third on))) (- (* (first right) (second on)) (* (second right) (first on)))))
         (up (if (minusp (second up)) (mapcar #'- up) up)))
    (values (mapcar (lambda (m o) (- m (* away o))) (list (* nx 0.52) (* 0.46 (fluid-ny fl)) (* 0.5 (fluid-nz fl))) on)
            right up (let ((aside (* wide (%fluid-room w)))) (mapcar (lambda (o r) (- o (* aside r))) on right)) wide 0.5)))

(defun %fluid-onto (p eye right up on wide tall w h)
  "Where the place P is on the screen: x, y, and how far."
  (flet ((dot (a b) (loop for x in a for y in b sum (* x y))))
    ;; ON may be turned aside, along RIGHT
    (let* ((v (mapcar #'- p eye)) (aside (dot on right)) (z (max 1.0 (- (dot v on) (* aside (dot v right)))))) (values (* w 0.5 (+ 1.0 (/ (- (/ (dot v right) z) aside) wide))) (* h 0.5 (- 1.0 (/ (dot v up) z tall))) z))))

(defun %fluid-ticks (fl onto h)
  "Numbers along the three edges of the box that are lowest or furthest left on the screen, in ball's widths from its middle, and the axes' names."
  (let* ((m (fluid-tick-marks fl)) (ball (fluid-ball fl)) (d (fluid-width fl)) (sizes (list (fluid-nx fl) (fluid-ny fl) (fluid-nz fl))) (ends (mapcar (lambda (n) (list 1.0 (- n 2.0))) sizes))
         (middle (mapcar (lambda (n) (/ n 2.0)) sizes)))
    (marks-clear m)
    (multiple-value-bind (mx my) (funcall onto middle)
      (dotimes (axis 3)
        (flet ((place (at one other) (loop for i below 3 with others = (list one other) collect (if (= i axis) at (pop others)))))
          (let* ((others (loop for e in ends for i from 0 unless (= i axis) collect e))
                 (edge (first (sort (loop for a in (first others) append (loop for b in (second others) collect (multiple-value-bind (x y) (funcall onto (place (nth axis middle) a b)) (list (if (= axis 1) x (- y)) a b x y)))) #'< :key #'first))))
            (destructuring-bind (key a b ex ey) edge
              (declare (ignore key))
              (let* ((ox (- ex mx)) (oy (- ey my)) (long (max 1.0 (sqrt (+ (* ox ox) (* oy oy))))) (ox (/ ox long)) (oy (/ oy long)))
                (loop for k from (ceiling (- 1.0 (nth axis ball)) d) to (floor (- (nth axis sizes) 2.0 (nth axis ball)) d)
                      do (multiple-value-bind (x y) (funcall onto (place (+ (nth axis ball) (* k d)) a b)) (mark-text m (+ x (* 15 ox)) (+ y (* 13 oy) -8) (format nil "~D" k) #xAAB6C6 :align :center)))
                (multiple-value-bind (x y) (funcall onto (place (nth axis middle) a b)) (mark-text m (+ x (* 42 ox)) (+ y (* 34 oy) -9) (nth axis '("x / D" "y / D" "z / D")) +ink+ :size 14 :align :center)))))))
      ;; the axes' tips
      (loop for axis below 3 for name in '("x" "y" "z") for color in '(#xFF7A6C #x86EE78 #x82AEFF)
            do (multiple-value-bind (x y) (funcall onto (loop for c in ball for i below 3 collect (if (= i axis) (+ c (* 1.72 d)) c))) (mark-text m x (- y 9) name color :size 14 :bold t :align :center))))
    (loop with words = (marks-words m) for i below (marks-count m) when (> (aref words (+ 1 (* 12 i))) h) do (setf (aref words (+ 2 (* 12 i))) 0.0))
    (kiln-gpu:gpu-write (fluid-ticks fl) (marks-words m))))

(defun %fluid-points ()
  "How many of the screen's points one of a window's is, each way: what the desk is magnified by, times glass.wm's density."
  (* (first *kiln-desk-place*) (if (and *kiln-desk* (%wm-desk-p *kiln-desk*)) (%wm-call "WM-DENSITY" *kiln-desk*) 1)))

(defun fluid-frame (fl)
  "The next steps and the picture after them.  Its letters and scales are laid out in the desk's points, LW x LH, which on a
   fine screen are several of the screen's."
  (multiple-value-bind (w h) (kiln-gpu:gpu-view-size (fluid-view fl))
    (%fluid-measured fl)
    (let* ((view (fluid-view fl)) (now (get-internal-real-time)) (seconds (/ (float (- now (fluid-t0 fl)) 1.0) internal-time-units-per-second))
           (nx (fluid-nx fl)) (cells (* nx (fluid-ny fl) (fluid-nz fl))) (groups (/ cells 64)) (wind (fluid-wind fl)) (d (fluid-width fl)) (ball (fluid-ball fl)) (smoke (fluid-smoke fl))
           (k (%fluid-points)) (lw (floor w k)) (lh (floor h k)) (whole (<= (* w h) 1100000)) (pw (if whole w (floor w 2))) (ph (if whole h (floor h 2))) (p (kiln-gpu:gpu-compute-begin)))
      (flet ((toward (now key more) (+ now (* 0.05 (- (cond ((member key (fluid-keys fl)) 0.5) ((member more (fluid-keys fl)) -0.5) (t 0.0)) now)))))
        (setf (fluid-lean-y fl) (toward (fluid-lean-y fl) #xFF52 #xFF54) (fluid-lean-z fl) (toward (fluid-lean-z fl) #xFF53 #xFF51)))
      (unless (equal (fluid-laid fl) (list lw lh)) (%fluid-static fl lw lh))
      (when (> (- now (fluid-told fl)) (/ internal-time-units-per-second 4)) (%fluid-live fl))
      (multiple-value-bind (eye right up on wide tall) (%fluid-sight fl lw lh seconds)
        (let* ((onto (lambda (p) (%fluid-onto p eye right up on wide tall w h)))
               (screen (append (loop for i from -1 below 3 append (multiple-value-bind (x y) (funcall onto (loop for c in ball for k below 3 collect (if (= i k) (+ c (* 1.55 d)) c))) (list x y))) (list w h (/ (/ 1.0 3) (* wind wind) 1.0) 0.0)))
               (sight (apply #'kiln-gpu:floats
                             (append eye (list (/ 1.0 1.5 wind)) (mapcar (lambda (x) (* x wide)) right) (list pw) (mapcar (lambda (x) (* x tall)) up) (list ph) on (list (if smoke 1.0 4.0)) ball screen)))
               (wobble (* 0.02 (sin (* 1.7 seconds))))
               (blow (kiln-gpu:floats (fluid-tau fl) wind (* wind (+ (fluid-lean-y fl) wobble)) (* wind (+ (fluid-lean-z fl) (* 0.7 wobble))) (fluid-eddies fl))))
          (%fluid-ticks fl (lambda (p) (%fluid-onto p eye right up on wide tall lw lh)) lh)
          (dotimes (i (if (< (fluid-clock fl) +fluid-ready+) 4 1))
            (dolist (k (fluid-stepping fl)) (%fluid-run p k (list (fluid-f fl) (fluid-flags fl) (fluid-u fl)) blow groups))
            (incf (fluid-clock fl) (/ (* (fluid-steps fl) wind) d)) (incf (fluid-stepped fl) (fluid-steps fl)))
          (%fluid-run p (fluid-pushing fl) (list (fluid-f fl) (fluid-flags fl) (fluid-force fl)) (apply #'kiln-gpu:floats (mapcar (lambda (c) (- (floor c) 32)) (subseq ball 0 3))) 4096)
          (%fluid-run p (fluid-gathering-force fl) (list (fluid-force fl) (fluid-results fl)) nil 1)
          (when (zerop (mod (fluid-frames fl) 8))
            (%fluid-run p (fluid-tallying fl) (list (fluid-u fl) (fluid-tally fl)) nil (/ groups 64))
            (%fluid-run p (fluid-gathering-tally fl) (list (fluid-tally fl) (fluid-results fl)) nil 1))
          (kiln-gpu::%nvw-results-later (fluid-results fl) (fluid-measured fl)) (setf (fluid-measuring fl) t)
          (%fluid-run p (if smoke (fluid-turning-smoke fl) (fluid-turning-eddies fl)) (list (fluid-u fl) (fluid-turning fl)) (kiln-gpu:floats (if smoke (/ 3.2 wind) (expt (/ d wind) 2))) groups)
          (%fluid-run p (if smoke (fluid-seeing-smoke fl) (fluid-seeing-eddies fl)) (list (fluid-turning fl) (fluid-picture fl) (fluid-u fl)) sight (ceiling pw 8) (ceiling ph 8))
          (kiln-gpu:with-gpu-pass (p view :clear 0)
            (kiln-gpu:gpu-depth p :none) (kiln-gpu:gpu-cull p :none)
            (kiln-gpu:gpu-use p (fluid-scene fl)) (kiln-gpu:gpu-constants p sight 1)
            (kiln-gpu:gpu-bind p (fluid-picture fl) 0 :stage :fragment) (kiln-gpu:gpu-bind p (fluid-u fl) 1 :stage :fragment) (kiln-gpu:gpu-draw p 3)
            (kiln-gpu:gpu-use p (fluid-marking fl))
            (kiln-gpu:gpu-constants p (let ((iw (or (second (%fluid-inset lw)) 1))) (apply #'kiln-gpu:floats lw lh iw 150 (/ 1.0 1.5 wind) (/ d wind 8.0) (append ball (list (fluid-drag-at fl) 0.0)))) 1)
            (kiln-gpu:gpu-bind p (fluid-letters fl) 0 :stage :fragment) (kiln-gpu:gpu-bind p (fluid-u fl) 1 :stage :fragment) (kiln-gpu:gpu-bind p (fluid-history fl) 2 :stage :fragment)
            (loop for (b m) in (list (list (fluid-ticks fl) (fluid-tick-marks fl)) (list (fluid-static fl) (fluid-static-marks fl)) (list (fluid-live fl) (fluid-live-marks fl)))
                  do (when (plusp (marks-count m)) (kiln-gpu:gpu-bind p b 0) (kiln-gpu:gpu-draw p (* 6 (marks-count m)))))))
        (incf (fluid-frames fl))))))

(defun fluid-demo (&key seconds on-frame smoke)
  "On the whole screen until Esc or F12, or for SECONDS: the pictures shown and the seconds they took."
  (let* ((fl (fluid-up (kiln-gpu:gpu-view 0 0 0 0))) (over nil) (t0 (get-internal-real-time)))
    (setf (fluid-smoke fl) smoke)
    (unwind-protect
         (progn
           (%t4-game-keys t)
           (loop until (or over (and seconds (>= (- (get-internal-real-time) t0) (* seconds internal-time-units-per-second))))
                 do (loop for e = (%t4-game-event) until (zerop e)
                          do (let ((type (ldb (byte 8 40) e)) (key (ldb (byte 40 0) e)))
                               (case type
                                 ((8 9 4) (when (and (/= type 9) (member key '(#xFF1B #xFFC9))) (setq over t)) (fluid-key fl (/= type 9) key) (when (= type 4) (fluid-key fl nil key)))
                                 (12 (fluid-pointer fl (ldb (byte 8 48) e) (ldb (byte 20 0) e) (ldb (byte 20 20) e))))))
                    (fluid-frame fl)
                    (when on-frame (funcall on-frame (fluid-frames fl)))))
      (%t4-game-keys nil)
      (fluid-down fl))
    (list (fluid-frames fl) (/ (float (- (get-internal-real-time) t0) 1.0) internal-time-units-per-second))))

(defun %fluid-window (desk fb)
  "The app: a picture is begun when the one before is done, and nothing of the desk waits for it.  Covered, it rests."
  (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (k (%fluid-points)) (view nil) (fl nil) (end nil) (painted nil) (why nil))
    (flet ((say (text) (glass:fb-fill fb #x0B0F17) (glass:fb-text fb 24 20 text :size 14 :color #x8593A6)))
     (say "Fluid: asking the card ...")
     (values (lambda (down key) (when fl (fluid-key fl down key)))
            (lambda (mask x y) (when fl (fluid-pointer fl mask x y)))
            (lambda ()
              (cond ((null painted) (setq painted 1) t)
                    ((eql painted 1) (setq painted 2) nil)   ; that is on the screen: the kernels are made now
                    ((eql painted 2)
                     (setq painted 3)
                     (handler-case (progn (setq view (kiln-gpu:gpu-window-view (* k w) (* k h)) fl (fluid-up view) end (nvw-window-show desk fb view)) nil)
                       (error (e)                                  ; it is said once, and the window stays as it is
                         (setq why (substitute #\Space #\Newline (format nil "Fluid does not start: ~A" e)))
                         (t4-log "~A" why)
                         (when fl (fluid-down fl) (setq fl nil))
                         (say why) t)))
                    (why nil)
                    ((and (kiln-gpu:gpu-view-ready view) (%nvw-window-boxes desk fb)) (fluid-frame fl) nil)))
            nil
            (lambda () (when end (funcall end)) (when fl (fluid-down fl) (setq fl nil)))
            (lambda (nw nh)
              (setq w (min nw (floor *t4-w* k)) h (min nh (floor *t4-h* k))) (glass:fb-resize fb w h #x0B0F17) (if why (say why) (when view (kiln-gpu:gpu-view-resize view (* k w) (* k h)))))))))

(defun %fluid-on-desk (desk dw dh)
  "On the menu of every card KILN-GPU works on."
  (when (nvw-screen)
    (%kiln-desk-register-app desk "Fluid" (lambda (fb) (%fluid-window desk fb)) :width (min 1360 (- dw 80)) :height (min 820 (- dh 100)))))

(pushnew '%fluid-on-desk *kiln-desk-setup-hooks*)
