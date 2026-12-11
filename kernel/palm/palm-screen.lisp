;;;; palm-screen.lisp -- the Palm Tungsten|E2's screen: where it is and how it is turned on (board
;;;; palmte2: a PXA255; under QEMU, vessel's machine palmte2 (tools/palm/qemu-palmte2.patch) or
;;;; -M tosa, whose PXA LCD controller is the same).
;;;; kernel/palm/palm-lcd.lisp (the blit, the station clock) draws on it.
;;;;
;;;; 320 x 320, 16 bits a pixel (RGB565: the PXA255's LCD controller has no 24- or 32-bit mode).  The
;;;; frame buffer is RAM's top megabyte (PA #xA3F00000 on QEMU's 64 MB, #xA0F00000 on the device's
;;;; 16: the boot stub keeps it from the heap, :RAM-TOP-RESERVE, and maps it here); the controller
;;;; fetches it through one DMA descriptor that points at itself, just past the pixels.  The timing
;;;; and mode registers are what Linux's palmte2 (arch/arm/mach-pxa/palmte2.c, pxafb) sets, read
;;;; under QEMU: LCCR0 #x003008F9, LCCR1 #x1B060D3F, LCCR2 #x0705013F, LCCR3 #x04700007.  All mapped
;;;; low (the board's :LOW-MAPS), where MEM-REF reaches.

(defconstant +ip-fb+    #x0E000000 "VA of the frame buffer, RAM's top megabyte.")
(defun %pm-fb-pa ()
  "The frame buffer's PA: the end of the RAM the boot stub uses (its variables' first word, at VA
   #x1000), where the reserved top megabyte starts -- known only at boot, from the ATAGs."
  (+ (* 65536 (modus-int::mem-ref #x1002 :u16)) (modus-int::mem-ref #x1000 :u16)))
(defun board-universal-time ()
  "Now, from the PXA's RTC as Palm OS keeps it -- local seconds since 1904-01-01, which the boot
   stub read at boot (its variables +168, VA #x10A8) -- plus the seconds run since: universal time
   with no zone, a wall clock's (1904 is 1460 days after 1900).  NIL when the RTC read 0.  The
   desk takes it over the harness's word (kernel/iphone/iphone-glass.lisp DESK-HOST-TIME), which on
   the device is whatever Palm OS left there; under QEMU, tools/iphone/glass-drive.py starts the
   RTC (-rtc base=) where Palm OS would have it."
  (let ((rc (+ (* 65536 (modus-int::mem-ref #x10AA :u16)) (modus-int::mem-ref #x10A8 :u16))))
    (when (> rc 0)
      (+ rc 126144000 (floor (get-internal-real-time) internal-time-units-per-second)))))
(defconstant +ip-lcd+   #x0E100000 "VA of the LCD controller, PA #x44000000.")
(defconstant +ip-w+ 320)
(defconstant +ip-h+ 320)
(defconstant +pm-desc+ #x0E032000 "VA of the frame's DMA descriptor (frame + #x32000), past the pixels.")
(defconstant +ip-scratch+ #x0E040000
  "VA of the words past the descriptor (frame + #x40000): +0 the board desk's flag, +#x10 the host's
   universal time (the harness's loader writes it), +#x10000 the synchronisation arena.")
(defconstant +ip-uart+ #x0E300000 "VA of FFUART, PA #x40100000 (RBR +0, LSR +#x14: DR bit 0).")
(defconstant +ip-ram-pa+ #xA0000000 "The RAM's base: a DMA address is VA + this.")
(defconstant +pm-gpio+ #x0E200000 "VA of the GPIO block, PA #x40E00000 (the buttons: GPLR0 +0).")

;; For code outside this package, or loaded at run time (glass.wm's desk): a constant does not
;; reach either -- it is the compiler's, inlined here.
(defun iphone-screen-geometry ()
  "(FB W H UART SCRATCH RAM-PA FORMAT): the board's screen and the rest, as the constants above;
   FORMAT says how its pixels and console differ from the iPhones' (kernel/iphone/iphone-glass.lisp)."
  (list +ip-fb+ +ip-w+ +ip-h+ +ip-uart+ +ip-scratch+ +ip-ram-pa+ '(:pixel :rgb565 :uart :pxa)))
(defun %ip-ram-pa () +ip-ram-pa+)

(defun iphone-lcd-init (&optional (bg 0))
  "The controller off, the descriptor written (itself next, the frame, its bytes), the mode as
   Linux sets it, the descriptor's address, the controller on; the frame cleared to BG (#xRRGGBB)."
  (iphone-lcd-fill 0 0 +ip-w+ +ip-h+ bg)
  (%pm-lcd-start))

(defun %pm-lcd-start ()
  "The controller from off to showing the frame: its descriptor, Linux's mode, on."
  (%ip-out32 +ip-lcd+ 0)                                       ; LCCR0: off
  (%ip-out32 +pm-desc+ (+ (%pm-fb-pa) #x32000))                ; FDADR: this descriptor again
  (%ip-out32 (+ +pm-desc+ 4) (%pm-fb-pa))                      ; FSADR: the frame
  (%ip-out32 (+ +pm-desc+ 8) 0)                                ; FIDR
  (%ip-out32 (+ +pm-desc+ 12) (* 2 +ip-w+ +ip-h+))             ; LDCMD: the frame's bytes
  (%ip-out32 (+ +ip-lcd+ 4) #x1B060D3F)                        ; LCCR1: 320 pixels a line
  (%ip-out32 (+ +ip-lcd+ 8) #x0705013F)                        ; LCCR2: 320 lines
  (%ip-out32 (+ +ip-lcd+ 12) #x04700007)                       ; LCCR3: 16 bits a pixel
  (%ip-out32 (+ +ip-lcd+ #x200) (+ (%pm-fb-pa) #x32000))       ; FDADR0
  (%ip-out32 +ip-lcd+ #x003008F9))                             ; LCCR0: active, on

;;; ---- the display's power, and the power button ------------------------------------------------
;;; As Linux's palmte2.c: GPIO 37 powers the panel, GPIO 56 the backlight.  Off: the controller
;;; stopped at a frame's end (DIS, then LCSR's LDD), then the backlight and the panel; on: the
;;; reverse, the frame as it was.  The power button is GPIO 2, high while held (found on a device,
;;; from Info's GPIO levels; Linux does not name it); PM-POWER-LEVEL is its level, a press being a
;;; change from the level at start.

(defun %pm-gpio-out (n on)
  "GPIO N an output, driven high if ON, else low."
  (let ((bank (floor n 32)) (bit (ash 1 (mod n 32))))
    (%ip-out32 (+ +pm-gpio+ #x0C (* 4 bank)) (logior (%ip-in32 (+ +pm-gpio+ #x0C (* 4 bank))) bit))
    (%ip-out32 (+ +pm-gpio+ (if on #x18 #x24) (* 4 bank)) bit)))

(defun pm-display-off ()
  (%ip-out32 +ip-lcd+ (logior (%ip-in32 +ip-lcd+) #x400))     ; DIS: stop at the frame's end
  (dotimes (i 200000) (when (logtest (%ip-in32 (+ +ip-lcd+ #x38)) 1) (return)))
  (%ip-out32 +ip-lcd+ 0)
  (%ip-out32 (+ +ip-lcd+ #x38) #xFFF)                          ; LCSR cleared
  (%pm-gpio-out 56 nil)                                        ; the backlight
  (%pm-gpio-out 37 nil))                                       ; the panel

(defun pm-display-on ()
  (%pm-gpio-out 37 t)
  (dotimes (i 20000) (%ip-in32 +pm-gpio+))                     ; the panel's power settles
  (%pm-lcd-start)
  (%pm-gpio-out 56 t))

(defun pm-power-level () (ldb (byte 1 2) (%ip-in32 +pm-gpio+)))

(defun pm-gpio-levels ()
  "GPLR0 and GPLR1 (two values): every GPIO's level, for finding a button."
  (values (%ip-in32 +pm-gpio+) (%ip-in32 (+ +pm-gpio+ 4))))

