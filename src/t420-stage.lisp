;;;; t420-stage.lisp -- "Playground" on the desk's root menu: stage's demo scene on the whole screen, where the card
;;;; is one that KILN-GPU draws on (pc-kepler-gpu.lisp).  F12 leaves it.  In an image built --with=stage.

(in-package :cl-user)

(defun play-on-desk (make)
  "The scene the function MAKE answers, until F12 or its own end; what went wrong is in the log."
  (handler-case
      (let ((t0 (get-internal-real-time)) (frames 0))
        (stage-kiln:run-on-desk make :on-frame (lambda (scene) (declare (ignore scene)) (incf frames)))
        (t4-log "stage: ~D frames in ~D s" frames (round (- (get-internal-real-time) t0) internal-time-units-per-second)))
    (error (c) (t4-log "stage: ~A" c))))

(defun %t4-stage-on-desk (desk dw dh)
  (declare (ignore dw dh))
  (when *nvk-screen*
    (%kiln-desk-register-action desk "Playground" (lambda () (play-on-desk 'stage-demo:make-playground)))))

(pushnew '%t4-stage-on-desk *kiln-desk-setup-hooks*)
