;;;; iphone-touch.lisp -- the iPhone's touch screen (boards iphone3g, iphone4): the Zephyr multitouch
;;;; controller on SPI, as devos50's qemu-ios models it (hw/arm/ipod_touch_multitouch.c).  The 3G's
;;;; is on SPI2 with its interrupt in the SYSIC; the iPhone4 machine puts the same model on SPI1 and
;;;; the same interrupt block at the GPIO's address -- the board's screen file names both
;;;; (+IP-TOUCH-SPI+, +IP-TOUCH-INTC+).
;;;;
;;;; A new frame raises the system interrupt controller's GPIO interrupt group 4, bit 27
;;;; (SYSIC #x39A00000: GPIO_INTSTAT +#xA0 + 4 x group; writing the bit acknowledges it).  The
;;;; driver polls that bit, then reads the frame: command #xEA and 74 more bytes, one byte a
;;;; transfer, 75 in all -- a 16-byte length packet, a 5-byte packet header, the 24-byte frame
;;;; header and the first finger's 28 bytes at 45: its event at +1 (3 down, 4 moved, 7 lifted,
;;;; 0 the end), x at +4 and y at +6 (16-bit little-endian) on a 4602 x 7306 surface, y from the
;;;; bottom.  IPHONE-TOUCH-POLL answers (values EVENT X Y) in screen pixels, or NIL.
;;;;
;;;; THE REAL PHONE'S Zephyr2 needs its firmware uploaded first (openiBoot's multitouch driver:
;;;; the HBPP packets, the A-speed and main firmware from iOS); this is the emulator's half.
;;;;
;;;; The SPI controller (SPI2, #x3D200000, Apple's): CFG +4 (8-bit words, polled), TXDATA +#x10,
;;;; RXDATA +#x20, RXCNT +#x34, CTRL +0 (RUN bit 0, TX/RX resets bits 2/3), STATUS +8.  An exchange
;;;; pushes the bytes, sets RXCNT and RUN, and reads RXDATA once a byte.  Registers are written whole
;;;; (%IP-OUT32): a :U32 MEM-REF store is two halves.  Both blocks are mapped low (:LOW-MAPS).

(defconstant +ip-touch-bit+ #x08000000 "GPIO interrupt group 4, bit 27: a touch frame waits.")
(defconstant +ip-touch-frame-bytes+ 75)

(defvar *ip-touch-buf* nil)

(defun %ip-spi-exchange (bytes n)
  "Send the first byte of BYTES (a vector) and N-1 fillers on SPI2; BYTES holds what came back."
  (%ip-out32 +ip-touch-spi+ #xC)                               ; CTRL: reset both FIFOs
  (%ip-out32 (+ +ip-touch-spi+ 4) 0)                           ; CFG: 8-bit words, polled
  (dotimes (i n)
    (%ip-out32 (+ +ip-touch-spi+ #x10) (if (zerop i) (aref bytes 0) 0)))
  (%ip-out32 (+ +ip-touch-spi+ #x34) n)                        ; RXCNT
  (%ip-out32 +ip-touch-spi+ 1)                                 ; CTRL: RUN
  (dotimes (i n bytes)
    (setf (aref bytes i) (logand (%ip-in32 (+ +ip-touch-spi+ #x20)) #xFF))))

(defun %ip-s16 (v i)
  (let ((u (logior (aref v i) (ash (aref v (+ i 1)) 8))))
    (if (>= u #x8000) (- u #x10000) u)))

(defun iphone-touch-poll ()
  "A touch frame, if one waits: (values EVENT X Y), EVENT :DOWN :MOVE or :UP, X and Y screen
   pixels; else NIL."
  (let ((st (%ip-in32 (+ +ip-touch-intc+ #xA0 (* 4 4)))))
    (when (logtest st +ip-touch-bit+)
      (%ip-out32 (+ +ip-touch-intc+ #xA0 (* 4 4)) +ip-touch-bit+)   ; acknowledge
      (let ((b (or *ip-touch-buf*
                   (setq *ip-touch-buf* (make-array +ip-touch-frame-bytes+ :initial-element 0)))))
        (setf (aref b 0) #xEA)
        (%ip-spi-exchange b +ip-touch-frame-bytes+)
        (let* ((f 45) (ev (aref b (+ f 1)))
               (x (%ip-s16 b (+ f 4))) (y (%ip-s16 b (+ f 6))))
          (values (case ev (3 :down) (4 :move) (t :up))
                  (max 0 (min (- +ip-w+ 1) (floor (* x +ip-w+) 4602)))
                  (max 0 (min (- +ip-h+ 1) (- (- +ip-h+ 1) (floor (* y +ip-h+) 7306))))))))))
