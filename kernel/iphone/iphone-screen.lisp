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

(defun iphone-lcd-init (&optional (bg 0))
  "Window 1 onto the frame buffer, cleared to BG."
  (%ip-out32 (+ +ip-lcd+ #x60) +ip-fb-pa+)
  (iphone-lcd-fill 0 0 +ip-w+ +ip-h+ bg))

