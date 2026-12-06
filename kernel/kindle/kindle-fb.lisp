;;;; kindle-fb.lisp — glass's framebuffer, as much of it as the station clock uses, for the
;;;; Kindle desk: a vector of width, height and the #xRRGGBB pixels.  host/kindle/build-kindle.sh
;;;; pastes glass/src/station-clock.lisp after this with its GLASS: calls made KDFB- ones (the
;;;; Psion's and the Nokia's PSFB- shims, vessel kernel/psion/psion-lcd.lisp, under another prefix).

(defun kdfb-make (w h &optional (bg 0))
  (vector w h (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element bg)))
(defun kdfb-make-framebuffer (w h &optional (bg 0)) (kdfb-make w h bg))
(defun kdfb-fb-width (fb) (svref fb 0))
(defun kdfb-fb-height (fb) (svref fb 1))
(defun kdfb-fb-pixels (fb) (svref fb 2))
(defun kdfb-fb-touch (fb) fb)
(defun kdfb-fb-fill (fb color) (fill (svref fb 2) color) fb)
(defun kdfb-fb-resize (fb w h &optional (bg 0))
  (setf (svref fb 0) w (svref fb 1) h
        (svref fb 2) (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element bg))
  fb)
