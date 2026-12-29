;;;; pc-kepler-present.lisp -- the desk's pictures and pointer on a Kepler card: the pointer is the
;;;; head's own cursor (a picture the head blends in, moved by a register), what changed on the desk is
;;;; shown whole, between two pictures (no tearing), and the copy engine moves windows.

(in-package :cl-user)

(defconstant +nvk-cursor-at+ #x800000 "Where in BAR1 the pointer's picture is.")
(defconstant +nvd-curs+ #x64D000 "Head 0's cursor channel (nouveau's gf119_disp_curs: number 13).")

(defvar *nvk-cursor* nil "The pointer's picture in VRAM, or NIL.")

(defun %nvk-cursor-draw (at size scale)
  "The arrow (*T4-ARROW*: 2 black, 1 white), SCALE times, in the SIZE x SIZE ARGB picture at AT."
  (dotimes (y size)
    (let ((line (nth (floor y scale) *t4-arrow*)))
      (dotimes (x size)
        (setf (mem-ref (+ at (* 4 (+ (* y size) x))) :u32)
              (let ((c (and line (< (floor x scale) (length line)) (char line (floor x scale)))))
                (case c (#\2 #xFF000000) (#\1 #xFFFFFFFF) (t 0))))))))

(defun nvk-pointer-move (x y)
  "The pointer's tip at screen (X, Y), from the next refresh on."
  (nv-w (+ +nvd-curs+ #x84) (logior (logand x #xFFFF) (ash (logand y #xFFFF) 16)))
  (nv-w (+ +nvd-curs+ #x80) 0))

(defun nvk-pointer-up (x y &optional (scale 1) (head 0))
  "The pointer on HEAD's cursor.  After NVK-DISP-UP.  T, or an error."
  (let* ((size (if (> scale 3) 128 64)) (pa (nv-vram-alloc #x20000 #x20000 nil)) (o (* head #x300)))
    (%nvk-cursor-draw (nvk-bar-map +nvk-cursor-at+ pa #x20000) size scale)
    (nv-w #x610560 1)                                      ; the channel on (gf119_disp_pioc_init)
    (unless (%nv-wait (lambda () (= #x10000 (logand #x30000 (nv-r #x610560)))) 200)
      (error "nv: the cursor channel did not start: ~X" (nv-r #x610560)))
    (nvk-pointer-move x y)
    (let ((left (nvd-state (list (list (+ #x480 o) (logior #x81000000 (ash (if (= size 128) 2 1) 26)) (ash pa -8))
                                 (list (+ #x48C o) +nvd-vram+)))))
      (when left (error "nv: the cursor was not taken: ~S" left)))
    (nvd-core '((#x80 0)))
    (setq *nvk-cursor* pa)
    (%nv-wait (lambda () (nvd-super) (nvd-error) (= (nv-r (+ #x640480 o)) (nv-r (+ #x660480 o)))) 200)))

(defvar *nvk-blank* 0 "The raster's lines before the picture's first.")

(defun nvk-beam-line ()
  "The row of the picture head 0 sends now; negative or past the last one between two pictures."
  (- (logand (nv-r #x616340) #xFFFF) *nvk-blank*))

(defvar *nvk-shown* nil "The two surfaces the head shows in turn, the one it was last told to show first.")
(defvar *nvk-stale* nil "The box in which that other one is a picture behind.")

(defun %nvk-until-blank ()
  "Clock units until the head has finished the picture it is sending, which is when a flip asked for now happens."
  (let* ((r (getf *nvd* :raster)) (line (nvk-beam-line)) (h (getf r :h)) (total (ash (getf r :size) -16)))
    (ceiling (* (+ 2 (if (< line (- h 2)) (- h line) (+ h (- total line))))
                (logand (getf r :size) #xFFFF) internal-time-units-per-second)
             (getf r :hz))))

(defun %nvk-wait-due ()
  (loop for left = (- *t4-present-due* (get-internal-real-time)) while (plusp left)
        do (cond ((> left (floor internal-time-units-per-second 800)) (%t4-waiting) (%t4-idle-pause)) (t (modus-int::io-in-byte #x80)))))

;;; Pictures of the card's own lie over the desk's in a window (*NV-OVERLAYS*, pc-nv-disp.lisp).  While there are any,
;;; what the desk draws is only noted, and a frame hook shows all of it at once: one turn of the head a frame.
(defvar *nvk-dirty* nil "The box the desk drew since the last turn, noted while pictures lie over it.")
(defvar *nvk-over* nil "What lay over the desk at the last turn.")

(defun nvk-present (x0 y0 x1 y1)
  "Show the desk's box X0,Y0..X1,Y1 (*T4-PRESENT*)."
  (if (or *nv-overlays* *nvk-over*)
      (setf *nvk-dirty* (%nv-box-union *nvk-dirty* (list x0 y0 x1 y1)))
      (%nvk-turn (list x0 y0 x1 y1) nil)))

(defun nvk-frame ()
  "A frame hook: the pictures over the desk, with what the desk drew.  Nothing when neither changed."
  (when (and (eq *t4-present* 'nvk-present) (or *nv-overlays* *nvk-over* *nvk-dirty*))
    (let* ((over (loop for f in *nv-overlays* append (ignore-errors (funcall f)))) (was *nvk-over*)
           (still (equal (mapcar #'cdr over) (mapcar #'cdr was)))
           (dirty (if still *nvk-dirty* (list 0 0 *t4-w* *t4-h*))))  ; one moved: the desk shows where it was
      (when (or dirty (not (every (lambda (a b) (eq (first a) (first b))) over was)))
        (setf *nvk-dirty* nil *nvk-over* over)
        (%nvk-turn dirty over)))))

(defun %nvk-turn (box over)
  "The copy engine brings the surface nothing shows up to date from the one the CPU draws in, BOX (or NIL) of it and
   what it is behind, and OVER on top, and the head turns to it between two pictures.  Waits for the turn before this
   one to have happened."
  (handler-case
      (destructuring-bind (now next) *nvk-shown*
        (let* ((old *nvk-stale*)
               (box (and box (destructuring-bind (x0 y0 x1 y1) box
                               (let ((x0 (max 0 x0)) (y0 (max 0 y0)) (x1 (min x1 *t4-w*)) (y1 (min y1 *t4-h*)))
                                 (and (< x0 x1) (< y0 y1) (list x0 y0 x1 y1)))))))
          (when (or box over)
            (%nvk-wait-due)
            (flet ((bring (x0 y0 x1 y1)
                     (nv-copy-rect *nvk-screen* x0 y0 next x0 y0 (- x1 x0) (- y1 y0))))
              (when (and old (not (and box (<= (first box) (first old)) (<= (second box) (second old))
                                       (>= (third box) (third old)) (>= (fourth box) (fourth old)))))
                (apply #'bring old))
              (when box (apply #'bring box)))
            (loop for (s x y w h to-x to-y) in over do (nv-copy-rect s x y next to-x to-y w h))
            (nv-ce-sync)
            (nvd-core (list (list #x460 (ash (getf next :pa) -8)) '(#x80 0)))
            (setf *t4-present-due* (+ (get-internal-real-time) (%nvk-until-blank))
                  *nvk-stale* box
                  *nvk-shown* (list next now)
                  (mem-ref #x1B000 :u64) (getf next :at)))))       ; the stub's, for the crash report
    (error (c) (nvk-present-down c))))

(defun nvk-present-down (why)
  "No more flips: the head shows what the CPU draws in, and drawing is showing again."
  (t4-log "nv: the screen goes back to one surface: ~A" why)
  (setf *t4-present* nil *kiln-show-move* nil (mem-ref #x1B000 :u64) *t4-base*)
  (nvd-core (list (list #x460 (ash (getf *nvk-screen* :pa) -8)) '(#x80 0))))

(defun nvk-present-up ()
  "The flips on: the desk draws in *NVK-SCREEN* as before, and two surfaces more are shown in turn."
  (setf *nvk-shown*
        (loop for i from 1 to 2           ; in BAR1 right after the one it draws in
              collect (let* ((s (nv-surface *t4-w* *t4-h*)) (n (* *t4-h* (getf s :pitch))))
                        (list* :at (nvk-bar-map (+ +nvk-screen-at+ (* i #x20000 (ceiling n #x20000))) (getf s :pa) n) s))))
  (dolist (s *nvk-shown*) (nv-copy-rect *nvk-screen* 0 0 s 0 0 *t4-w* *t4-h*))
  (nv-ce-sync)
  (setf *t4-present-due* 0 *nvk-stale* nil *nvk-dirty* nil *nvk-over* nil *t4-present* 'nvk-present)
  (pushnew 'nvk-frame *kiln-frame-hooks*))

(defvar *nvk-moves* 0 "Window moves the copy engine showed.")

(defun nvk-show-move (fb damage copy)
  "Show an exact move frame (app.lisp *KILN-SHOW-MOVE*): COPY on the copy engine, DAMAGE less its
   destination by the CPU.  T.  By way of the scratch surface: the two may overlap."
  (destructuring-bind (sx sy dx dy w h) copy
    (destructuring-bind (x0 y0 x1 y1) damage
      (let ((fw (glass:fb-width fb)) (fh (glass:fb-height fb)) (tmp (getf *nvc* :scratch)))
        (when (and tmp (<= 0 sx) (<= 0 sy) (<= 0 dx) (<= 0 dy) (<= fw *t4-w*) (<= fh *t4-h*)
                   (<= (+ sx w) fw) (<= (+ dx w) fw) (<= (+ sy h) fh) (<= (+ dy h) fh)
                   (<= 0 x0) (<= 0 y0) (<= x1 fw) (<= y1 fh))
          (handler-case
              (progn
                (nv-copy-rect *nvk-screen* sx sy tmp 0 0 w h)
                (nv-ce-sync)                          ; the CPU may now write over the source
                (nv-copy-rect tmp 0 0 *nvk-screen* dx dy w h)
                (%t4-drawn dx dy w h)
                (%kz-touch dy (+ dy h) dx (+ dx w)))      ; for a remote viewer, and a film (pc-film.lisp)
            (error (c)
              ;; the engine did not answer: never again, and this frame the CPU's way, whole
              (t4-log "nv: window moves go back to the CPU: ~A" c)
              (setf *kiln-show-move* nil)
              (%kiln-blit-region fb 1 0 0 x0 y0 (- x1 x0) (- y1 y0))
              (return-from nvk-show-move t)))
          (dolist (b (%t4g-box-minus (list x0 y0 (- x1 x0) (- y1 y0)) (list dx dy w h)))
            (apply '%kiln-blit-region fb 1 0 0 b))
          (incf *nvk-moves*)
          t)))))

(defun nvk-desk-up ()
  "After NVK-SCREEN: the desk's pointer, its waits for the beam and its window moves on the card.  What is on."
  (setf *nvk-blank* (+ 1 (ash (getf (getf *nvd* :raster) :blank-end) -16))
        *t4-beam-line* 'nvk-beam-line
        (getf *nvc* :scratch) (nv-surface *t4-w* *t4-h*))
  (nvk-pointer-up *t4-px* *t4-py* *t4-scale*)
  (%t4-pointer-hide)
  (setf *t4-hw-pointer* 'nvk-pointer-move)
  (nvk-present-up)
  ;; only with this pointer: one drawn into the screen would be copied along with the window
  (setf *kiln-show-move* 'nvk-show-move)
  "tear-free, hardware pointer, window moves on the copy engine")
