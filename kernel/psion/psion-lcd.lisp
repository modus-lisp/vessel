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

(defun %psion-shade (rgb)
  "#xRRGGBB as one of the LCD's 16 levels, 15 the darkest."
  (declare (fixnum rgb))
  (- 15 (ash (+ (* 77 (logand (ash rgb -16) 255)) (* 150 (logand (ash rgb -8) 255))
                (* 29 (logand rgb 255)))
             -12)))

;;; --- the native blit ------------------------------------------------------------------------------
;;; As the T420 desk's %T4-COPY: a Lisp loop is ~100 instructions a pixel on this 10-MIPS machine (an
;;; AREF, the shading, a MEM-REF store, each with its checks), and this routine is ~12 -- and with
;;; the last colour's shade kept, 6 for a pixel like the last.  ROWS x COLS byte pairs of glass's
;;; pixel vector (tagged words: value << 1) to the LCD's 4-bit bytes, the even pixel in the low
;;; nibble, 15 - (77R + 150G + 29B) >> 12 as %PSION-SHADE.  Its arguments are a block at
;;; +PSION-BLIT-BLOCK+ (in the LCD's megabyte, past the frame buffer) --
;;;   +0 the first source pixel's address  +4 the first destination byte  +8 COLS (byte pairs)
;;;   +12 ROWS  +16 the source's row stride in bytes  +20 the LCD's pitch
;;; and the code is written next to it, called as the function at that address (ARM: BIC #3, MOV
;;; LR, PC; BX -- the ARM710T has BX): it saves r4-r11 and LR (r9/r10 are the allocation pointer
;;; and limit) and answers fixnum 0.  Hand-assembled; checked under Unicorn on 40 random rectangles
;;; (bytes against this file's shading, registers, stack, result).
(defconstant +psion-blit-block+ #x0E040000)
(defconstant +psion-blit-code-va+ #x0E040100)
(defparameter *psion-blit-code*
  ;; little-endian bytes, a word a line (bytes: every one a fixnum on this 30-bit image)
  '(
    #xF0 #x4F #x2D #xE9   ; push {r4-r11, lr}
    #xF8 #xC0 #x9F #xE5   ; ldr r12, =B (patched)
    #x3F #x00 #x9C #xE8   ; ldm r12, {r0-r5}: src dst cols rows sstride dpitch
    #x00 #xA0 #xE0 #xE3   ; mvn r10, #0: no last colour
    #x00 #xB0 #xA0 #xE3   ; mov r11, #0
    #x00 #x00 #x53 #xE3   ; cmp r3, #0
    #x36 #x00 #x00 #x0A   ; beq done
    #x00 #x60 #xA0 #xE1   ; mov r6, r0
    #x01 #x70 #xA0 #xE1   ; mov r7, r1
    #x02 #x80 #xA0 #xE1   ; mov r8, r2
    #x04 #x90 #x96 #xE4   ; ldr r9, [r6], #4
    #x0A #x00 #x59 #xE1   ; cmp r9, r10
    #x0B #x20 #xA0 #x01   ; moveq r2, r11
    #x0F #x00 #x00 #x0A   ; beq s1
    #x09 #xA0 #xA0 #xE1   ; mov r10, r9
    #xA9 #x58 #xA0 #xE1   ; mov r5, r9, lsr #17
    #xFF #x50 #x05 #xE2   ; and r5, r5, #255
    #x4D #xC0 #xA0 #xE3   ; mov r12, #77
    #x95 #x0C #x0E #xE0   ; mul lr, r5, r12
    #xA9 #x54 #xA0 #xE1   ; mov r5, r9, lsr #9
    #xFF #x50 #x05 #xE2   ; and r5, r5, #255
    #x96 #xC0 #xA0 #xE3   ; mov r12, #150
    #x95 #xEC #x2E #xE0   ; mla lr, r5, r12, lr
    #xA9 #x50 #xA0 #xE1   ; mov r5, r9, lsr #1
    #xFF #x50 #x05 #xE2   ; and r5, r5, #255
    #x1D #xC0 #xA0 #xE3   ; mov r12, #29
    #x95 #xEC #x2E #xE0   ; mla lr, r5, r12, lr
    #x2E #xE6 #xA0 #xE1   ; mov lr, lr, lsr #12
    #x0F #xB0 #x6E #xE2   ; rsb r11, lr, #15
    #x0B #x20 #xA0 #xE1   ; mov r2, r11
    #x04 #x90 #x96 #xE4   ; ldr r9, [r6], #4
    #x0A #x00 #x59 #xE1   ; cmp r9, r10
    #x0B #x40 #xA0 #x01   ; moveq r4, r11
    #x0F #x00 #x00 #x0A   ; beq s2
    #x09 #xA0 #xA0 #xE1   ; mov r10, r9
    #xA9 #x58 #xA0 #xE1   ; mov r5, r9, lsr #17
    #xFF #x50 #x05 #xE2   ; and r5, r5, #255
    #x4D #xC0 #xA0 #xE3   ; mov r12, #77
    #x95 #x0C #x0E #xE0   ; mul lr, r5, r12
    #xA9 #x54 #xA0 #xE1   ; mov r5, r9, lsr #9
    #xFF #x50 #x05 #xE2   ; and r5, r5, #255
    #x96 #xC0 #xA0 #xE3   ; mov r12, #150
    #x95 #xEC #x2E #xE0   ; mla lr, r5, r12, lr
    #xA9 #x50 #xA0 #xE1   ; mov r5, r9, lsr #1
    #xFF #x50 #x05 #xE2   ; and r5, r5, #255
    #x1D #xC0 #xA0 #xE3   ; mov r12, #29
    #x95 #xEC #x2E #xE0   ; mla lr, r5, r12, lr
    #x2E #xE6 #xA0 #xE1   ; mov lr, lr, lsr #12
    #x0F #xB0 #x6E #xE2   ; rsb r11, lr, #15
    #x0B #x40 #xA0 #xE1   ; mov r4, r11
    #x04 #x22 #x82 #xE1   ; orr r2, r2, r4, lsl #4
    #x01 #x20 #xC7 #xE4   ; strb r2, [r7], #1
    #x01 #x80 #x58 #xE2   ; subs r8, r8, #1
    #xD3 #xFF #xFF #x1A   ; bne col
    #x24 #xC0 #x9F #xE5   ; ldr r12, =B (patched)
    #x08 #x20 #x9C #xE5   ; ldr r2, [r12, #8]: cols again
    #x10 #x40 #x9C #xE5   ; ldr r4, [r12, #16]
    #x04 #x00 #x80 #xE0   ; add r0, r0, r4
    #x14 #x40 #x9C #xE5   ; ldr r4, [r12, #20]
    #x04 #x10 #x81 #xE0   ; add r1, r1, r4
    #x01 #x30 #x43 #xE2   ; sub r3, r3, #1
    #xC6 #xFF #xFF #xEA   ; b row
    #xF0 #x4F #xBD #xE8   ; pop {r4-r11, lr}
    #x00 #x00 #xA0 #xE3   ; mov r0, #0: fixnum 0
    #x0E #xF0 #xA0 #xE1   ; mov pc, lr
    #x00 #x00 #x04 #x0E   ; .word B
    ))
(defvar *psion-blit* nil "The routine as a function, once written; NIL before.")

(defun %psion-blit-fn ()
  (or *psion-blit*
      (let ((a +psion-blit-code-va+))
        (dolist (b *psion-blit-code*)
          (setf (mem-ref a :u8) b)
          (setq a (+ a 1)))
        (setf *psion-blit* (%word->val (logior +psion-blit-code-va+ 3))))))

(defun %psion-blit-native (px w x0 y0 bx0 by0 cols rows)
  "COLS byte pairs x ROWS of PX (row length W) from (BX0,BY0) to the LCD at (X0+BX0, Y0+BY0).
   Nothing between taking PX's address and the call allocates, so it cannot move."
  (let ((f (%psion-blit-fn)))
    (setf (mem-ref +psion-blit-block+ :u32) (+ (- (%val->word px) 5) (* 4 (+ (* by0 w) bx0)))
          (mem-ref (+ +psion-blit-block+ 4) :u32)
          (+ +psion-fb+ 32 (* (+ by0 y0) (ash +psion-lcd-w+ -1)) (ash (+ x0 bx0) -1))
          (mem-ref (+ +psion-blit-block+ 8) :u32) cols
          (mem-ref (+ +psion-blit-block+ 12) :u32) rows
          (mem-ref (+ +psion-blit-block+ 16) :u32) (* 4 w)
          (mem-ref (+ +psion-blit-block+ 20) :u32) (ash +psion-lcd-w+ -1))
    (funcall f)
    nil))

(defvar *psion-lisp-blit* nil "True: blit with the Lisp loop below, not the native routine.")

(defun psion-lcd-blit (fb x0 y0 &optional (bx0 0) (by0 0) bx1 by1)
  "FB's pixels onto the LCD with their top left at X0 (even), Y0 -- all of them, or the box
   BX0 BY0 BX1 BY1 (inclusive) of FB, widened to whole bytes (two pixels).  The native routine
   (%PSION-BLIT-NATIVE), or with *PSION-LISP-BLIT* the Lisp loop: fixnum shifts and masks only,
   and the last colour's shade kept -- a dial is long runs of a few colours."
  (let* ((w (psfb-fb-width fb)) (h (psfb-fb-height fb)) (px (psfb-fb-pixels fb))
         (row (ash +psion-lcd-w+ -1))
         (bx0 (logand (max 0 bx0) -2))
         (bx1 (min (1- w) (logior (or bx1 (1- w)) 1)))
         (by0 (max 0 by0)) (by1 (min (1- h) (or by1 (1- h))))
         (lc -1) (ls 0))
    (declare (fixnum w h row bx0 bx1 by0 by1 lc ls) (type (simple-array (unsigned-byte 32) (*)) px))
    (when (and (<= bx0 bx1) (<= by0 by1) (not *psion-lisp-blit*))
      (%psion-blit-native px w x0 y0 bx0 by0 (ash (+ (- bx1 bx0) 1) -1) (+ (- by1 by0) 1))
      (return-from psion-lcd-blit fb))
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

(defun psion-blit-selftest (&optional (x0 3) (y0 5) (x1 200) (y1 230))
  "The native blit against the Lisp one: a 240 x 240 framebuffer of a fixed pattern, its box X0 Y0
   X1 Y1 blitted each way onto a cleared LCD, the LCD's bytes compared.  (values DIFFERING-BYTES
   CHECKSUM); 0 is a pass."
  (let* ((fb (psfb-make 240 240 0)) (p (psfb-fb-pixels fb))
         (n (* (ash +psion-lcd-w+ -1) +psion-lcd-h+))
         (saved (make-array n :element-type '(unsigned-byte 8))) (bad 0) (sum 0))
    (dotimes (i (* 240 240)) (setf (aref p i) (* (logand (+ i (ash i -3) (* 7 (ash i -8))) 255) 65793)))
    (psion-lcd-init)
    (let ((*psion-lisp-blit* t)) (psion-lcd-blit fb 200 0 x0 y0 x1 y1))
    (dotimes (i n) (setf (aref saved i) (mem-ref (+ +psion-fb+ 32 i) :u8)))
    (psion-lcd-init)
    (let ((*psion-lisp-blit* nil)) (psion-lcd-blit fb 200 0 x0 y0 x1 y1))
    (dotimes (i n)
      (let ((b (mem-ref (+ +psion-fb+ 32 i) :u8)))
        (unless (= b (aref saved i)) (incf bad))
        (setf sum (logand (+ (* sum 31) b) #xFFFFFF))))
    (values bad sum)))

(defun psion-blit-bench (&optional (n 1000))
  "Microseconds a call for N native blits from compiled code: (values ONE-BYTE BOX-32 FULL-240)."
  (let ((fb (psfb-make 240 240 #x808080)) (us '()))
    (psion-lcd-init)
    (dolist (box '((0 0 1 0) (0 0 31 31) (0 0 239 239)))
      (let ((m (if (= (third box) 239) (max 1 (floor n 20)) n)) (t0 (get-internal-real-time)))
        (dotimes (i m) (psion-lcd-blit fb 200 0 (first box) (second box) (third box) (fourth box)))
        (push (floor (- (get-internal-real-time) t0) m) us)))
    (values-list (reverse us))))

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
