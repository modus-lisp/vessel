;;;; iphone-screen.lisp -- the iPhone 3G's screen: where it is and how it is turned on (board
;;;; iphone3g).  kernel/iphone/iphone-lcd.lisp (the blit, the station clock) draws on it.
;;;;
;;;; 320 x 480, portrait; the display controller (#x38900000) scans window 1 from a frame buffer in
;;;; DRAM -- the top 2 MB, PA #x0FE00000, which iBoot uses too and the board leaves out of the heap.
;;;; Window 1's base is +#x60; the rest of the controller is left as iBoot leaves it (qemu-ios scans
;;;; 320 x 480 x 32 bits from that base whatever else is set).

(defconstant +ip-fb+   #x0E000000 "VA of the frame buffer, PA #x0FE00000.")
(defconstant +ip-fb-pa+ #x0FE00000)
(defconstant +ip-lcd+  #x0E100000 "VA of the display controller, PA #x38900000.")
(defconstant +ip-w+ 320)
(defconstant +ip-h+ 480)
(defconstant +ip-scratch+ #x0E0A0000
  "VA of the words past the pixels (PA #x0FEA0000): +0 the board desk's flag, +#x10 the host's
   universal time (the harness's loader writes it), +#x10000 the synchronisation arena.")
(defconstant +ip-uart+ #x0E200000 "VA of UART0, PA #x3CC00000 (UTRSTAT +#x10, URXH +#x24).")
(defconstant +ip-ram-pa+ #x08000000 "The RAM's base: a DMA address is VA + this.")
(defconstant +ip-touch-spi+  #x0E300000 "VA of SPI2, the touch screen's, PA #x3D200000.")
(defconstant +ip-touch-intc+ #x0E400000 "VA of the system interrupt controller, PA #x39A00000.")

;; For code outside this package, or loaded at run time (glass.wm's desk, the USB driver): a
;; constant does not reach either -- it is the compiler's, inlined here.
(defun iphone-screen-geometry ()
  "(FB W H UART SCRATCH RAM-PA): the board's screen and the rest, as the constants above."
  (list +ip-fb+ +ip-w+ +ip-h+ +ip-uart+ +ip-scratch+ +ip-ram-pa+))
(defun %ip-ram-pa () +ip-ram-pa+)

(defun iphone-lcd-init (&optional (bg 0))
  "Window 1 onto the frame buffer, cleared to BG."
  (%ip-out32 (+ +ip-lcd+ #x60) +ip-fb-pa+)
  (iphone-lcd-fill 0 0 +ip-w+ +ip-h+ bg))

