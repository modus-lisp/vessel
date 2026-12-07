;;;; iphone4-screen.lisp -- the iPhone 4's screen: where it is and how it is turned on (board
;;;; iphone4: the Apple A4 under qemu-ios's iPhone4 machine).  kernel/iphone/iphone-lcd.lisp (the
;;;; blit, the station clock) draws on it.
;;;;
;;;; 640 x 960, portrait, one word a pixel (#x00RRGGBB).  The frame buffer is openiBoot's, RAM's top
;;;; megabytes (PA #x5F700000, 2.4 MB), out of the heap's reach; display pipe 0 (#x89000000) scans
;;;; it through window 0, whose registers are openiBoot's plat-a4 clcd.c's: +#x4040 on, +#x4044 the
;;;; buffer, +#x4048 the line bytes, +#x4060 width << 16 | height, +#x404C go.  Both are mapped low
;;;; (the board's :LOW-MAPS).  On the phone itself the CLCD, MIPI DSI and the panel come first
;;;; (clcd.c, mipi_dsim.c); here the pipe is the whole story.

(defconstant +ip-fb+   #x0E000000 "VA of the frame buffer, PA #x5F700000.")
(defconstant +ip-fb-pa+ #x5F700000)
(defconstant +ip-lcd+  #x0E300000 "VA of display pipe 0, PA #x89000000.")
(defconstant +ip-w+ 640)
(defconstant +ip-h+ 960)
(defconstant +ip-scratch+ #x0E260000
  "VA of the words past the pixels (PA #x5F960000): +0 the board desk's flag, +#x10 the host's
   universal time (the harness's loader writes it), +#x10000 the synchronisation arena.")
(defconstant +ip-uart+ #x0E400000 "VA of UART0, PA #x82500000 (UTRSTAT +#x10, URXH +#x24).")
(defconstant +ip-ram-pa+ #x40000000 "The RAM's base: a DMA address is VA + this.")
(defconstant +ip-touch-spi+  #x0E700000 "VA of SPI1, the touch screen's under qemu-ios, PA #x82100000.")
(defconstant +ip-touch-intc+ #x0E800000
  "VA of the touch screen's interrupt status under qemu-ios (3G-style: +#xA0 + 4 x group), PA #xBFA00000.")

;; For code outside this package, or loaded at run time (glass.wm's desk, the USB driver): a
;; constant does not reach either -- it is the compiler's, inlined here.
(defun iphone-screen-geometry ()
  "(FB W H UART SCRATCH RAM-PA): the board's screen and the rest, as the constants above."
  (list +ip-fb+ +ip-w+ +ip-h+ +ip-uart+ +ip-scratch+ +ip-ram-pa+))
(defun %ip-ram-pa () +ip-ram-pa+)

(defun iphone-lcd-init (&optional (bg 0))
  "Window 0 onto the frame buffer, cleared to BG."
  (iphone-lcd-fill 0 0 +ip-w+ +ip-h+ bg)
  (%ip-out32 (+ +ip-lcd+ #x4040) 1)
  (%ip-out32 (+ +ip-lcd+ #x4044) +ip-fb-pa+)
  (%ip-out32 (+ +ip-lcd+ #x4048) (logior (* 4 +ip-w+) 2))
  (%ip-out32 (+ +ip-lcd+ #x4050) 0)
  (%ip-out32 (+ +ip-lcd+ #x4060) (logior (ash +ip-w+ 16) +ip-h+))
  (%ip-out32 (+ +ip-lcd+ #x404C) 1))
