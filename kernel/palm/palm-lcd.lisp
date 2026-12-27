;;;; palm-lcd.lisp -- the Palm Tungsten|E2's screen for a bare arm32 image (board palmte2): its
;;;; frame filled and blitted, and glass's station clock on it.  kernel/iphone/iphone-lcd.lisp's
;;;; functions, by name, for a frame of 16-bit RGB565 pixels: glass draws #x00RRGGBB words, so a
;;;; blit converts each one.  The screen itself is kernel/palm/palm-screen.lisp, spliced before.

(defun %ip-out32 (va value)
  "One 32-bit store to the device register at VA (a :U32 MEM-REF store is two halves)."
  (%mmio-write32 va value))

(defun %ip-in32 (va) (%mmio-read32 va))

(defun %pm-565 (rgb)
  "#x00RRGGBB as RGB565."
  (declare (fixnum rgb))
  (logior (ash (logand rgb #xF80000) -8) (ash (logand rgb #xFC00) -5) (ash (logand rgb #xF8) -3)))

(defun iphone-lcd-fill (x y w h rgb)
  (let ((p (%pm-565 rgb)))
    (dotimes (r h)
      (let ((a (+ +ip-fb+ (* 2 (+ (* (+ y r) +ip-w+) x)))))
        (declare (fixnum a))
        (dotimes (i w) (setf (mem-ref (+ a (* 2 i)) :u16) p))))))

;;; glass's framebuffer, as much of it as the station clock uses (psion-lcd.lisp's shims)
(defun psfb-make (w h &optional (bg 0))
  (vector w h (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element bg)))
;; glass's framebuffers have a pixel format since; these have one, and never that of a video plane
(defun psfb-make-framebuffer (w h &optional (bg 0) format) (declare (ignore format)) (psfb-make w h bg))
(defun psfb-fb-format (fb) (declare (ignore fb)) :xrgb)
(defun psfb-fb-xrgb-rect-i420 (&rest args) (declare (ignore args)) nil)
(defun psfb-fb-width (fb) (svref fb 0))
(defun psfb-fb-height (fb) (svref fb 1))
(defun psfb-fb-pixels (fb) (svref fb 2))
(defun psfb-fb-touch (fb) fb)
(defun psfb-fb-fill (fb color) (fill (svref fb 2) color) fb)
(defun psfb-fb-resize (fb w h &optional (bg 0))
  (setf (svref fb 0) w (svref fb 1) h
        (svref fb 2) (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element bg))
  fb)

(defun palm-blit-pixels (px w x0 y0 bx0 by0 bx1 by1)
  "PX, a W-wide vector of #x00RRGGBB, box BX0 BY0 BX1 BY1 (inclusive, clipped by the caller) to
   the screen with PX's top left at X0, Y0: a pixel a 16-bit store."
  (declare (fixnum w x0 y0 bx0 by0 bx1 by1))
  (loop for y fixnum from by0 to by1
        do (let ((dst (+ +ip-fb+ (* 2 (+ (* (+ y y0) +ip-w+) x0 bx0))))
                 (src (+ (* y w) bx0)))
             (declare (fixnum dst src))
             (loop for x fixnum from bx0 to bx1
                   do (setf (mem-ref dst :u16) (%pm-565 (aref px src)))
                      (incf dst 2) (incf src)))))

(defun iphone-lcd-blit (fb x0 y0 &optional (bx0 0) (by0 0) bx1 by1)
  "FB's pixels into the frame with their top left at X0, Y0 -- all of them, or the box
   BX0 BY0 BX1 BY1 (inclusive)."
  (let* ((w (psfb-fb-width fb)) (h (psfb-fb-height fb))
         (bx0 (max 0 bx0)) (bx1 (min (1- w) (or bx1 (1- w)) (- +ip-w+ x0 1)))
         (by0 (max 0 by0)) (by1 (min (1- h) (or by1 (1- h)) (- +ip-h+ y0 1))))
    (when (and (<= bx0 bx1) (<= by0 by1))
      (palm-blit-pixels (psfb-fb-pixels fb) w x0 y0 bx0 by0 bx1 by1))
    fb))

(defun iphone-station-clock (&key (size (- +ip-w+ 20)) (zone 0) frames lean)
  "glass's railway station clock on the screen, SIZE pixels square, centred, in ZONE (hours west
   of Greenwich).  Runs for FRAMES redraws, or for ever.  LEAN: the clock's two buffers, not three
   (STATION-CLOCK-APP's :LEAN), for the device's heap."
  (iphone-lcd-init #xF2F2F2)
  (let ((fb (psfb-make size size 0))
        (x0 (floor (- +ip-w+ size) 2))
        (y0 (floor (- +ip-h+ size) 2))
        (n 0) (boxes '()))
    (multiple-value-bind (a b dirty)
        (station-clock-app fb :zone zone :lean lean
                              :damage (lambda (bx0 by0 bx1 by1) (push (list bx0 by0 bx1 by1) boxes)))
      (declare (ignore a b))
      (loop
        (setf boxes '())
        (when (funcall dirty)
          (dolist (b boxes) (iphone-lcd-blit fb x0 y0 (first b) (second b) (third b) (fourth b)))
          (incf n)
          (when (zerop (mod n 10)) (format t "~&clock: ~D frames~%" n))
          (when (and frames (>= n frames)) (return n)))))))

(defun palm-clock-desk ()
  "The Tungsten|E2's own desk when no boot payload is there (the device: its 16 MB holds the image
   and a heap, not glass.wm): the date from the RTC Palm OS keeps (BOARD-UNIVERSAL-TIME), then
   glass's station clock for ever.  NIL at once when a payload is there (QEMU's glass runs)."
  (unless (and (= (mem-ref #x0C000000 :u16) #x444D) (= (mem-ref #x0C000002 :u16) #x4C50))   ; "MDPL"
    ;; the boot stub's progress bands (:BOOT-MARKS) go on: 5 magenta, the Lisp here; 6 white,
    ;; the time read
    (iphone-lcd-fill 0 120 +ip-w+ 24 #xFF00FF)
    (let ((ut (board-universal-time)))
      (when ut (set-universal-time ut)))
    (iphone-lcd-fill 0 144 +ip-w+ 24 #xFFFFFF)
    (iphone-station-clock :lean t)))
