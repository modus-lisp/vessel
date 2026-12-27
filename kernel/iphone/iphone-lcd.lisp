;;;; iphone-lcd.lisp -- the iPhone 3G's screen for a bare arm32 image (board iphone3g: Samsung's
;;;; S5L8900 under devos50's qemu-ios, boot/boot-arm32-cl.lisp).
;;;;
;;;; THE SCREEN is 320 x 480, portrait, and the display controller (#x38900000) scans window 1 from
;;;; a frame buffer in DRAM -- the top 2 MB, PA #x0FE00000, which iBoot uses too and the board leaves
;;;; out of the heap (MODUS_ARM32_RAM_MB=126).  One word a pixel, #x00RRGGBB, as glass draws them,
;;;; so a blit is a copy.  Window 1's base is +#x60; the rest of the controller is left as iBoot
;;;; leaves it (qemu-ios scans 320 x 480 x 32 bits from that base whatever else is set).
;;;; Both are mapped low (the board's :LOW-MAPS), where MEM-REF reaches; a register is written
;;;; whole through %IP-OUT32.

;; The screen itself -- +IP-FB+ +IP-FB-PA+ +IP-LCD+ +IP-W+ +IP-H+ and IPHONE-LCD-INIT -- is the
;; board's: kernel/iphone/iphone-screen.lisp (the 3G), kernel/iphone4/iphone4-screen.lisp (the 4),
;; spliced before this file.

(defun %ip-out32 (va value)
  "One 32-bit store of VALUE to the device register at VA: a :U32 MEM-REF store is two 16-bit
   halves, and the controller takes each as a whole write.  Bare arm32's %MMIO-WRITE32 (modus
   mvm/build-cl-repl-common.lisp, translate-arm32's MMIO-DO-WRITE32 trap), as the Kindle's."
  (%mmio-write32 va value))

(defun %ip-in32 (va) (%mmio-read32 va))

(defun iphone-lcd-fill (x y w h rgb)
  (dotimes (r h)
    (let ((a (+ +ip-fb+ (* 4 (+ (* (+ y r) +ip-w+) x)))))
      (declare (fixnum a))
      (dotimes (i w) (setf (mem-ref (+ a (* 4 i)) :u32) rgb)))))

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

(defun iphone-lcd-blit (fb x0 y0 &optional (bx0 0) (by0 0) bx1 by1)
  "FB's pixels into the frame buffer with their top left at X0, Y0 -- all of them, or the box
   BX0 BY0 BX1 BY1 (inclusive).  A row is one BULK-MOVE of kind 2 (u32 elements to raw memory,
   translate-arm32): a :U32 MEM-REF store a pixel went through generic ASH for its halves, and
   was most of a station clock frame."
  (let* ((w (psfb-fb-width fb)) (h (psfb-fb-height fb)) (px (psfb-fb-pixels fb))
         (bx0 (max 0 bx0)) (bx1 (min (1- w) (or bx1 (1- w))))
         (by0 (max 0 by0)) (by1 (min (1- h) (or by1 (1- h))))
         (n (+ (- bx1 bx0) 1)))
    (declare (fixnum w h bx0 bx1 by0 by1 n))
    (when (> n 0)
      (loop for y fixnum from by0 to by1
            do (let ((dst (+ +ip-fb+ (* 4 (+ (* (+ y y0) +ip-w+) x0 bx0))))
                     (src (+ (* y w) bx0)))
                 (declare (fixnum dst src))
                 (%bulk-move dst 0 px src n 2))))
    fb))

(defun iphone-station-clock (&key (size (- +ip-w+ 20)) (zone 0) frames)
  "glass's railway station clock on the iPhone's screen, SIZE pixels square, centred, in ZONE
   (hours west of Greenwich).  Runs for FRAMES redraws, or for ever.  Prints the frame count every
   ten frames on the console."
  (iphone-lcd-init #xF2F2F2)
  (let ((fb (psfb-make size size 0))
        (x0 (floor (- +ip-w+ size) 2))
        (y0 (floor (- +ip-h+ size) 2))
        (n 0) (boxes '()))
    (multiple-value-bind (a b dirty)
        (station-clock-app fb :zone zone
                              :damage (lambda (bx0 by0 bx1 by1) (push (list bx0 by0 bx1 by1) boxes)))
      (declare (ignore a b))
      (loop
        (setf boxes '())
        (when (funcall dirty)
          (dolist (b boxes) (iphone-lcd-blit fb x0 y0 (first b) (second b) (third b) (fourth b)))
          (incf n)
          (when (zerop (mod n 10)) (format t "~&clock: ~D frames~%" n))
          (when (and frames (>= n frames)) (return n)))))))
