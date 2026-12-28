;;;; kepler-switch-check.lisp -- two more channels on a Kepler card's graphics engine, drawing and computing by turns
;;;; with nothing set again: (kepler-switch-check) on the running desk.  What the engine's processors
;;;; (pc-kepler-switch.lisp) do not put back shows as a wrong picture or a wrong number.  Answers what is wrong, or :OK.

(in-package :cl-user)

(defvar *ksc-players* nil "Each channel as a plist: its *NVG*, *NV3* and *NVX*, its picture, and what the picture must be.")

(defmacro with-ksc-player ((p) &body body)
  `(let ((*nvg* (getf ,p :nvg)) (*nv3* (getf ,p :nv3)) (*nvx* (getf ,p :nvx)))
     (multiple-value-prog1 (progn ,@body) (setf (getf ,p :nvg) *nvg* (getf ,p :nv3) *nv3* (getf ,p :nvx) *nvx*))))

(defun %ksc-picture (raw) (let ((v (make-array (* 128 128)))) (dotimes (i (* 128 128) v) (setf (svref v i) (%nvg-r32 (+ (getf raw :pa) (* (floor i 128) (getf raw :pitch)) (* 4 (mod i 128))))))))
(defun %ksc-fill (raw x) (dotimes (y 128) (dotimes (i 128) (%nvg-w32 (+ (getf raw :pa) (* y (getf raw :pitch)) (* 4 i)) x))))

(defun %ksc-draw (p)
  "Clear, draw a cube, and copy the picture out: no colour, shader, texture or place is said."
  (append (nv3-m #x19D0 #x3D) (nv3-draw 0 36) (nv3-m #x0110 0) (nv-mthd 3 #x8B0 0 0 128 128 0 1 0 1 0 0 0 0) (nvx-run (getf p :kernel) '(4 1 1) '(64 1 1) (list (list 0 (second (getf p :where)) 256)))))

(defun %ksc-player (chid others red angle)
  (let ((p (list :nvg (append (nvg-channel chid :others others) *nvg*) :nv3 nil :nvx nil)))
    (with-ksc-player (p)
      (nv3-up) (nvx-up)
      (let ((c (nv3-target 128 128)) (z (nv3-target 128 128 :depth t)) (vb (nv3-memory 8192 :sysmem t)) (check (nv3-target 64 64)) (from (nv-surface 64 64 :sysmem t))
            (raw (nv-surface 128 128 :sysmem t)) (numbers (nv3-memory 4096 :sysmem t)) (where (nv3-memory 4096 :sysmem t)))
        (%nv3-cube-vertices (first vb))
        (dotimes (y 64) (dotimes (x 64) (%nvg-w32 (+ (getf from :pa) (* y (getf from :pitch)) (* 4 x)) (if (evenp (+ (ash x -3) (ash y -3))) #xFFFFFF (logior (* 4 x) (ash red 16))))))
        (%nvg-w32 (first where) (%nv3-lo (second numbers))) (%nvg-w32 (+ 4 (first where)) (%nv3-hi (second numbers)))
        (nv3-texture 0 check) (nv3-sampler 0 :nearest t)
        (setf (getf p :raw) raw (getf p :numbers) numbers (getf p :where) where (getf p :kernel) (nvx-kernel *nvx-squares*))
        (nvg-submit (append (nv3-bring from check) (nv3-tables-changed) (nv3-pictures-changed) (nv3-draw-on c z) (nv3-clear (/ red 255.0) 0.25 0.5)
                            (apply #'nv3-use-shaders (nv3-program '%nv3-cube-vertex '%nv3-cube-fragment)) (nv3-storage 0 0 (second vb)) (nv3-m #x1918 0)
                            (nv3-unit 0 0 0) (nv3-constants 0 (%nv3-cube-constants 0.0 0.0 4.0 1.2 angle (* 2 angle) 0.3 1.0)) (nv3-draw 0 36) (nv3-resolve c raw)))
        (nvg-sync)
        (setf (getf p :wanted) (%ksc-picture raw))))
    p))

(defun kepler-switch-check (&optional (turns 60))
  (unless *ksc-players* (let ((a (%ksc-player 3 '(2) 200 0.6))) (setq *ksc-players* (list a (%ksc-player 4 '(3 2) 40 1.9)))))
  (let ((wrong nil) (last nil) (switches 0) (t0 (get-internal-real-time)))
    (when (equalp (getf (first *ksc-players*) :wanted) (getf (second *ksc-players*) :wanted)) (push :both-pictures-alike wrong))
    (when (< (length (remove-duplicates (getf (first *ksc-players*) :wanted))) 20) (push :nothing-drawn wrong))
    ;; one at a time, looked at each time
    (dotimes (turn turns)
      (loop for p in *ksc-players* for n from 0
            do (%ksc-fill (getf p :raw) #xDEAD) (dotimes (i 256) (%nvg-w32 (+ (first (getf p :numbers)) (* 4 i)) 0))
               (with-ksc-player (p) (nvg-submit (%ksc-draw p)) (nvg-sync))
               (let ((now (nv-r #x409B00))) (unless (eql now last) (incf switches) (setq last now)))
               (let ((k (mismatch (%ksc-picture (getf p :raw)) (getf p :wanted)))) (when k (push (list :turn turn :channel n :picture k) wrong)))
               (let ((k (loop for i below 256 unless (= (%nvg-r32 (+ (first (getf p :numbers)) (* 4 i))) (+ 7 (* i i))) return i))) (when k (push (list :turn turn :channel n :number k) wrong)))))
    ;; both at once, as fast as they go
    (let ((t1 (get-internal-real-time)))
      (dotimes (i 200) (dolist (p *ksc-players*) (with-ksc-player (p) (nvg-submit (%ksc-draw p)))))
      (loop for p in *ksc-players* for n from 0
            do (with-ksc-player (p) (nvg-sync)) (unless (equalp (%ksc-picture (getf p :raw)) (getf p :wanted)) (push (list :both-at-once n) wrong)))
      (let ((errors (nvg-errors)))
        (when errors (push errors wrong))
        (list (if wrong (list (length wrong) :wrong (last wrong 5)) :ok) :switches switches :of (* 2 turns)
              :ms (list (floor (* 1000 (- t1 t0)) internal-time-units-per-second) (floor (* 1000 (- (get-internal-real-time) t1)) internal-time-units-per-second)))))))
