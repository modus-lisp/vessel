;;;; psion-lcd.lisp -- the Psion Series 5mx's screen, for the bare arm32 image (board psion5mxp).
;;;;
;;;; Its LCD is the Windermere's controller: it reads a frame buffer out of RAM -- a 32-byte header
;;;; of 16 palette entries (pen indices; byte 1's top nibble is the depth, 2 = 4 bits a pixel) and
;;;; then the pixels, two to a byte, the even pixel in the low nibble.  The board maps two windows
;;;; below #x20000000, where MEM-REF can reach (boot/boot-arm32-cl.lisp's :LOW-MAPS):
;;;;   #x0E000000 -> PA #xC1F00000, the top megabyte of RAM (MODUS_ARM32_RAM_MB=31 keeps the heap
;;;;                 below it): this frame buffer;
;;;;   #x0E100000 -> PA #x80000000, the Windermere's registers: LCD #x200.., the RTC #xD00.
;;;;
;;;; Also: a framebuffer (PSFB-*) with glass's shape, for glass's station-clock.lisp, which the build
;;;; splices in after this file with its GLASS: prefixes made PSFB- (mvm/build-cl-repl-common.lisp),
;;;; and PSION-STATION-CLOCK, which runs it on the screen.

(defconstant +psion-fb+ #x0E000000 "VA of the LCD's frame buffer (PA #xC1F00000).")
(defconstant +psion-wm+ #x0E100000 "VA of the Windermere's registers (PA #x80000000).")
(defconstant +psion-lcd-w+ 640)
(defconstant +psion-lcd-h+ 240)

(defun %psion-reg-set (offset value)
  "Windermere register OFFSET := VALUE.  A :U32 MEM-REF store on a 30-bit image is two 16-bit
   halves, low then high, and the Windermere takes most registers whole from the last write (MAME:
   LCDCTL, LCDT0/1 assign DATA; only DBAR merges by mask) -- so the high half goes first and the
   low half, which carries the value, last."
  (setf (mem-ref (+ +psion-wm+ offset 2) :u16) (ash value -16))
  (setf (mem-ref (+ +psion-wm+ offset) :u16) (logand value #xFFFF))
  value)

(defun psion-lcd-init ()
  "The frame buffer's header (16 grays, 4 bits a pixel), the pixels cleared to white, then the
   controller: base, 640 x 240, on."
  (dotimes (i 32) (setf (mem-ref (+ +psion-fb+ i) :u8) 0))
  (dotimes (i 16) (setf (mem-ref (+ +psion-fb+ (* 2 i)) :u8) i))
  (setf (mem-ref (+ +psion-fb+ 1) :u8) #x20)
  (dotimes (i (* (floor +psion-lcd-w+ 2) +psion-lcd-h+))
    (setf (mem-ref (+ +psion-fb+ 32 i) :u8) 0))
  (%psion-reg-set #x210 #x01F00000)                ; LCD_DBAR1: RAM offset of the buffer
  (%psion-reg-set #x220 (- +psion-lcd-w+ 16))       ; LCDT0: width - 16
  (%psion-reg-set #x224 (- +psion-lcd-h+ 1))        ; LCDT1: height - 1
  (%psion-reg-set #x200 1)                          ; LCDCTL: enable
  t)

(defun psion-rtc-seconds ()
  "The Windermere RTC: seconds since 2000-01-01 (MAME seeds it from the host's clock)."
  (+ (* (mem-ref (+ +psion-wm+ #xD04) :u32) 65536)
     (logand (mem-ref (+ +psion-wm+ #xD00) :u32) #xFFFF)))

(defun psion-set-time-from-rtc ()
  "GET-UNIVERSAL-TIME from the RTC: its seconds since 2000 plus 1900..2000's 3155673600."
  (set-universal-time (+ (psion-rtc-seconds) 3155673600)))

;;; glass's framebuffer, as much of it as the station clock uses: a vector of width, height and
;;; the #xRRGGBB pixels.
(defun psfb-make (w h &optional (bg 0))
  (vector w h (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element bg)))
(defun psfb-make-framebuffer (w h &optional (bg 0)) (psfb-make w h bg))
(defun psfb-fb-width (fb) (svref fb 0))
(defun psfb-fb-height (fb) (svref fb 1))
(defun psfb-fb-pixels (fb) (svref fb 2))
(defun psfb-fb-touch (fb) fb)
(defun psfb-fb-fill (fb color) (fill (svref fb 2) color) fb)
(defun psfb-fb-resize (fb w h &optional (bg 0))
  (setf (svref fb 0) w (svref fb 1) h
        (svref fb 2) (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element bg))
  fb)

(defun %psion-shade (rgb)
  "#xRRGGBB as one of the LCD's 16 levels, 15 the darkest."
  (declare (fixnum rgb))
  (- 15 (ash (+ (* 77 (logand (ash rgb -16) 255)) (* 150 (logand (ash rgb -8) 255))
                (* 29 (logand rgb 255)))
             -12)))

(defun psion-lcd-blit (fb x0 y0 &optional (bx0 0) (by0 0) bx1 by1)
  "FB's pixels onto the LCD with their top left at X0 (even), Y0 -- all of them, or the box
   BX0 BY0 BX1 BY1 (inclusive) of FB, widened to whole bytes (two pixels).  Fixnum shifts and masks
   only, and the last colour's shade kept: a dial is long runs of a few colours."
  (let* ((w (psfb-fb-width fb)) (h (psfb-fb-height fb)) (px (psfb-fb-pixels fb))
         (row (ash +psion-lcd-w+ -1))
         (bx0 (logand (max 0 bx0) -2))
         (bx1 (min (1- w) (logior (or bx1 (1- w)) 1)))
         (by0 (max 0 by0)) (by1 (min (1- h) (or by1 (1- h))))
         (lc -1) (ls 0))
    (declare (fixnum w h row bx0 bx1 by0 by1 lc ls) (type (simple-array (unsigned-byte 32) (*)) px))
    (macrolet ((shade (c)
                 `(let ((cc ,c))
                    (declare (fixnum cc))
                    (if (= cc lc)
                        ls
                        (setf lc cc
                              ls (- 15 (ash (+ (* 77 (logand (ash cc -16) 255))
                                               (* 150 (logand (ash cc -8) 255))
                                               (* 29 (logand cc 255)))
                                            -12)))))))
      (loop for y fixnum from by0 to by1
            do (let ((dst (+ +psion-fb+ 32 (* (+ y y0) row) (ash x0 -1)))
                     (src (* y w)))
                 (declare (fixnum dst src))
                 (do ((x bx0 (+ x 2))) ((> x bx1))
                   (declare (fixnum x))
                   (let* ((lo (shade (aref px (+ src x))))
                          (hi (shade (aref px (+ src x 1)))))
                     (declare (fixnum lo hi))
                     (setf (mem-ref (+ dst (ash x -1)) :u8) (logior lo (ash hi 4))))))))
    fb))

(defun psion-station-clock (&key (size 240) (zone 0) frames)
  "glass's railway station clock on the Psion's LCD, SIZE pixels square in the middle, in ZONE
   (hours west of Greenwich).  Runs for FRAMES redraws, or for ever.  Prints the frame count every
   ten frames on the console."
  (psion-lcd-init)
  (psion-set-time-from-rtc)
  (let ((fb (psfb-make size size 0))
        (x0 (* 2 (floor (- +psion-lcd-w+ size) 4)))
        (y0 (floor (- +psion-lcd-h+ size) 2))
        (n 0) (boxes '()))
    (multiple-value-bind (a b dirty)
        (station-clock-app fb :zone zone :damage (lambda (bx0 by0 bx1 by1) (push (list bx0 by0 bx1 by1) boxes)))
      (declare (ignore a b))
      (loop
        (setf boxes '())
        (when (funcall dirty)
          ;; only what the frame changed: the boxes the hands left and the ones they are in now
          (dolist (b boxes) (psion-lcd-blit fb x0 y0 (first b) (second b) (third b) (fourth b)))
          (incf n)
          (when (zerop (mod n 10)) (format t "~&clock: ~D frames~%" n))
          (when (and frames (>= n frames)) (return n)))))))
