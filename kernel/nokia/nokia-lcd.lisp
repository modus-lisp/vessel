;;;; nokia-lcd.lisp -- the Nokia 105 (2022, TA-1423)'s screen, RTC and keypad for a bare arm32 image
;;;; (board nokia105: the UNISOC SC6531E under rohit746/nokia105-emu; boot/boot-arm32-cl.lisp).
;;;;
;;;; THE SCREEN is a 128 x 160 ST7735-style panel on SPI1 (#x69000000), fed by the LCD controller
;;;; (LCDC, #x20D00000), which composes its layers from RAM and streams the frame to the panel.  One
;;;; RGB565 layer is enough: OSD layer 1 reads a frame buffer in the chip's internal SRAM (PA
;;;; #x40000000, 64 KB, which nothing else of ours uses; 128 x 160 x 2 = 40 KB), and a refresh is a
;;;; RAMWR command to the panel plus the LCDC's refresh bit.  Register layouts are fpdoom's, as the
;;;; emulator documents them (its lcd.py).
;;;; THE TIME comes from the power chip's RTC (seconds / minutes / hours / days since 2000 at
;;;; #x82001180.., read over the ADI bus: offset to RD_CMD, value in RD_DATA's low half).
;;;; The registers are mapped low (the board's :LOW-MAPS), where MEM-REF reaches.  A :U32 store is
;;;; two 16-bit halves; %NK-SET writes the high half first, so a register whose handler acts on a
;;;; write sees the whole value last (the Psion's lesson, psion-lcd.lisp).

(defconstant +nk-fb+   #x0E000000 "VA of the frame buffer: internal SRAM, PA #x40000000.")
(defconstant +nk-lcdc+ #x0E100000 "VA of the LCD controller, PA #x20D00000.")
(defconstant +nk-spi+  #x0E200000 "VA of SPI1, the panel's bus, PA #x69000000.")
(defconstant +nk-adi+  #x0E300000 "VA of the ADI bus to the power chip, PA #x82000000.")
(defconstant +nk-kpd+  #x0E400000 "VA of the keypad, PA #x87000000.")
(defconstant +nk-w+ 128)
(defconstant +nk-h+ 160)

(defun %nk-set (addr value)
  (setf (mem-ref (+ addr 2) :u16) (ash value -16))
  (setf (mem-ref addr :u16) (logand value #xFFFF))
  value)

(defun nokia-lcd-refresh ()
  "The frame buffer to the panel: RAMWR (a command: SPI1's CTL8 bit 15 clear), then the LCDC's
   refresh bit (CTRL bit 3), which composes the layers and streams them."
  (setf (mem-ref +nk-spi+ :u16) #x2C)
  (setf (mem-ref +nk-lcdc+ :u16) 8))

(defun nokia-lcd-fill (x y w h rgb565)
  (dotimes (r h)
    (let ((a (+ +nk-fb+ (* 2 (+ (* (+ y r) +nk-w+) x)))))
      (declare (fixnum a))
      (dotimes (i w) (setf (mem-ref (+ a (* 2 i)) :u16) rgb565)))))

(defun nokia-lcd-init ()
  "The LCDC set up for one full-screen RGB565 layer from the frame buffer, cleared and shown."
  (setf (mem-ref (+ +nk-spi+ #x54) :u16) 0)                       ; CTL8: commands
  (%nk-set (+ +nk-lcdc+ #x0C) (logior +nk-w+ (ash +nk-h+ 16)))    ; LCM size
  (%nk-set (+ +nk-lcdc+ #x10) 0)                                  ; background
  (%nk-set (+ +nk-lcdc+ #x54) (ash #x40000000 -2))                ; OSD1 address / 4
  (%nk-set (+ +nk-lcdc+ #x5C) (logior +nk-w+ (ash +nk-h+ 16)))    ; OSD1 size
  (%nk-set (+ +nk-lcdc+ #x60) +nk-w+)                             ; OSD1 pitch (pixels)
  (%nk-set (+ +nk-lcdc+ #x64) 0)                                  ; OSD1 position
  (%nk-set (+ +nk-lcdc+ #x50) #x251)                              ; OSD1: on, RGB565 (5), endian 2
  (%nk-set (+ +nk-lcdc+ #xE4) (ash #x69000000 -2))                ; capture: SPI1's data register
  (nokia-lcd-fill 0 0 +nk-w+ +nk-h+ 0)
  (nokia-lcd-refresh))

(defun %nk-adi-read (offset)
  (setf (mem-ref (+ +nk-adi+ 8) :u16) offset)
  (mem-ref (+ +nk-adi+ #xC) :u16))

(defun nokia-rtc-universal-time ()
  "The RTC as a universal time: days since 2000-01-01 and the time of day, plus 1900..2000's
   3155673600 seconds."
  (let ((s (%nk-adi-read #x180)) (m (%nk-adi-read #x184))
        (h (%nk-adi-read #x188)) (d (%nk-adi-read #x18C)))
    (+ 3155673600 (* d 86400) (* h 3600) (* m 60) s)))

(defun nokia-set-time-from-rtc () (set-universal-time (nokia-rtc-universal-time)))

;;; glass's framebuffer, as much of it as the station clock uses (psion-lcd.lisp's shims)
;;; The frame buffers the desk will make (its 104-pixel clock: the picture and the clock's BASE)
;;; are made at the freeze, before the core is saved (%NOKIA-FB-POOL-FILL), so they live in the
;;; core -- which is never copied -- and not in the copying heap, where a byte of live data costs
;;; two of RAM: 2 x 43 KB at the Nokia's 1 MB.  PSFB-MAKE hands one of the size asked for out of
;;; the pool, filled with BG, before it makes one.
(defvar *psfb-pool* nil)

(defun %nokia-fb-pool-fill (w h n)
  (dotimes (i n)
    (setq *psfb-pool*
          (cons (vector w h (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element 0))
                *psfb-pool*))))

(defun psfb-make (w h &optional (bg 0))
  (let ((p (dolist (fb *psfb-pool* nil)
             (when (and (eql (svref fb 0) w) (eql (svref fb 1) h)) (return fb)))))
    (if p
        (progn (setq *psfb-pool* (remove p *psfb-pool* :count 1))
               (fill (svref p 2) bg)
               p)
        (vector w h (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element bg)))))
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

(defun nokia-lcd-blit (fb x0 y0 &optional (bx0 0) (by0 0) bx1 by1)
  "FB's #xRRGGBB pixels into the frame buffer as RGB565 with their top left at X0, Y0 -- all of
   them, or the box BX0 BY0 BX1 BY1 (inclusive).  The last colour's conversion is kept: a dial is
   long runs of a few colours.  The caller refreshes."
  (let* ((w (psfb-fb-width fb)) (h (psfb-fb-height fb)) (px (psfb-fb-pixels fb))
         (bx0 (max 0 bx0)) (bx1 (min (1- w) (or bx1 (1- w))))
         (by0 (max 0 by0)) (by1 (min (1- h) (or by1 (1- h))))
         (lc -1) (lv 0))
    (declare (fixnum w h bx0 bx1 by0 by1 lc lv) (type (simple-array (unsigned-byte 32) (*)) px))
    (loop for y fixnum from by0 to by1
          do (let ((dst (+ +nk-fb+ (* 2 (+ (* (+ y y0) +nk-w+) x0 bx0))))
                   (src (+ (* y w) bx0)))
               (declare (fixnum dst src))
               (do ((x bx0 (+ x 1))) ((> x bx1))
                 (declare (fixnum x))
                 (let ((c (aref px src)))
                   (declare (fixnum c))
                   (unless (= c lc)
                     (setq lc c
                           lv (logior (ash (logand c #xF80000) -8) (ash (logand c #xFC00) -5)
                                      (ash (logand c #xF8) -3))))
                   (setf (mem-ref dst :u16) lv))
                 (setq dst (+ dst 2) src (+ src 1)))))
    fb))
