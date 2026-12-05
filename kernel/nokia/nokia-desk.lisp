;;;; nokia-desk.lisp -- a small desk on the Nokia 105's 128 x 160 screen (board nokia105), around
;;;; the REPL:
;;;;     y   2..106  glass's railway station clock, 104 pixels square
;;;;       108..124  the time, the 8x8 font doubled
;;;;       126..134  the date
;;;;       142..158  the REPL's last two lines (16 columns)
;;;;
;;;; OUTPUT: the build sets the compiler's write-char-serial hook, so every WRITE-CHAR-SERIAL reaches
;;;; %CONSOLE-WRITE-CHAR: the console always, and the REPL strip once the desk is up.  "Up" is a magic
;;;; word in internal SRAM, not a variable, because the hook runs from the first line of boot, before
;;;; any DEFVAR's initform (the ROM's pre-stub clears it: tools/nokia/).
;;;; INPUT: lib/serial-repl.lisp reads through %CONSOLE-READ-CHAR, which takes a key from the phone's
;;;; keypad or a byte from the console, and while neither waits runs the desk: a clock frame (its
;;;; damage boxes converted to RGB565), the time once a second, then one LCD refresh if anything
;;;; changed.  Nothing runs while a form evaluates.
;;;; THE KEYPAD as a Lisp calculator: digits, * = space, # = ".", left/right soft keys = ( ),
;;;; up/down/left/right = + - * /, select = Enter, call = backspace.  The controller latches a press
;;;; in one of four slots (INT_RAW bit n, KEY_STATUS byte n = the matrix index); the desk reads and
;;;; clears them between frames, so no press is lost to a slow frame.
;;;; The console is the harness's (vessel tools/nokia/modus-nokia.py, PL011-style at #x81004000:
;;;; the phone has none), mapped low beside the SC6531E's millisecond counter.
;;;; The build defines NKDESK-FONT-BYTES (95 glyphs x 8 rows, MSB leftmost).

(defconstant +nk-sys+ #x0E500000 "VA of PA #x81000000: the counter page (+#x3000), the console (+#x4000).")

(defvar *nkdesk-on* nil)    (defvar *nkdesk-font* nil)   (defvar *nkdesk-fb* nil)
(defvar *nkdesk-clock* nil) (defvar *nkdesk-boxes* nil)  (defvar *nkdesk-last-ut* 0)
(defvar *nkdesk-frames* 0) (defvar *nkdesk-dirty* nil) (defvar *nkdesk-queue* '())

(defconstant +nkdesk-on-addr+ (+ +nk-fb+ #xC000) "u16 #x5A5A once the desk is up (SRAM PA #x4000C000).")
(defconstant +nkdesk-strip-y+ 142)
(defconstant +nkdesk-cols+ 16)
;;; the strip's state lives in SRAM too (the hook runs before DEFVARs): +0 column, then 2 x 16 codes
(defconstant +nkdesk-strip+ (+ +nk-fb+ #xC010))

(defun nkdesk-on-p () (= (mem-ref +nkdesk-on-addr+ :u16) #x5A5A))

(defun nkdesk-text (x y string fg bg &optional (scale 1))
  "STRING at (X, Y) in the 8x8 font, each glyph pixel SCALE x SCALE, RGB565 FG on BG."
  (let ((font *nkdesk-font*))
    (dotimes (ci (length string))
      (let* ((code (char-code (char string ci)))
             (g (* 8 (if (and (>= code 32) (<= code 126)) (- code 32) 0)))
             (gx (+ x (* ci 8 scale))))
        (dotimes (r 8)
          (let ((bits (aref font (+ g r))))
            (dotimes (b 8)
              (let ((v (if (logbitp (- 7 b) bits) fg bg)))
                (dotimes (sy scale)
                  (let ((a (+ +nk-fb+ (* 2 (+ (* (+ y (* r scale) sy) +nk-w+) gx (* b scale))))))
                    (dotimes (sx scale) (setf (mem-ref (+ a (* 2 sx)) :u16) v))))))))))))

(defun %nkdesk-2 (n) (if (< n 10) (format nil "0~D" n) (format nil "~D" n)))

(defun nkdesk-seconds ()
  "Once a second: the time and the date.  True if it drew."
  (let ((ut (get-universal-time)))
    (unless (eql ut *nkdesk-last-ut*)
      (setq *nkdesk-last-ut* ut)
      (multiple-value-bind (s m h d mo y dow) (decode-universal-time ut 0)
        (nkdesk-text 0 108 (format nil "~A:~A:~A" (%nkdesk-2 h) (%nkdesk-2 m) (%nkdesk-2 s))
                     #xFFFF 0 2)
        (let ((txt (format nil "~A ~D ~A ~D"
                           (nth dow '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) d
                           (nth (- mo 1) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug"
                                           "Sep" "Oct" "Nov" "Dec"))
                           y)))
          (nkdesk-text (* 4 (- 16 (length txt))) 126 txt #xC618 0)))
      t)))

(defun nkdesk-tick ()
  "One step of the desk while the REPL waits: a clock frame, the time once a second, one refresh."
  (setq *nkdesk-boxes* '())
  (let ((drew nil))
    (when (funcall *nkdesk-clock*)
      (setq *nkdesk-frames* (+ *nkdesk-frames* 1) drew t)
      (dolist (b *nkdesk-boxes*)
        (nokia-lcd-blit *nkdesk-fb* 12 2 (first b) (second b) (third b) (fourth b))))
    (when (nkdesk-seconds) (setq drew t))
    (when (or drew *nkdesk-dirty*) (setq *nkdesk-dirty* nil) (nokia-lcd-refresh))))

;;; --- the REPL strip --------------------------------------------------------------------------------

(defun %nkdesk-strip-row (row)
  (let ((y (+ +nkdesk-strip-y+ (* row 8))) (base (+ +nkdesk-strip+ 2 (* row +nkdesk-cols+))))
    (dotimes (c +nkdesk-cols+)
      (let ((code (mem-ref (+ base c) :u8)))
        (nkdesk-glyph (* c 8) y (if (< code 32) 32 code) (if (= row 1) #xFFFF #x8410) 0)))))

(defun nkdesk-glyph (x y code fg bg)
  (let ((g (* 8 (if (and (>= code 32) (<= code 126)) (- code 32) 0))) (font *nkdesk-font*))
    (dotimes (r 8)
      (let ((bits (aref font (+ g r)))
            (a (+ +nk-fb+ (* 2 (+ (* (+ y r) +nk-w+) x)))))
        (dotimes (b 8)
          (setf (mem-ref (+ a (* 2 b)) :u16) (if (logbitp (- 7 b) bits) fg bg)))))))

(defun %nkdesk-newline ()
  (let ((s +nkdesk-strip+))
    (dotimes (c +nkdesk-cols+)
      (setf (mem-ref (+ s 2 c) :u8) (mem-ref (+ s 2 +nkdesk-cols+ c) :u8)
            (mem-ref (+ s 2 +nkdesk-cols+ c) :u8) 32))
    (setf (mem-ref s :u8) 0)
    (%nkdesk-strip-row 0) (%nkdesk-strip-row 1)))

(defun nkdesk-strip-char (code)
  "CODE onto the strip's bottom line, as a terminal would: newline, return, backspace, wrap."
  (let* ((s +nkdesk-strip+) (col (mem-ref s :u8)))
    (cond ((= code 10) (%nkdesk-newline))
          ((= code 13) (setf (mem-ref s :u8) 0))
          ((= code 8) (when (> col 0) (setf (mem-ref s :u8) (- col 1))))
          ((>= code 32)
           (when (>= col +nkdesk-cols+) (%nkdesk-newline) (setq col 0))
           (setf (mem-ref (+ s 2 +nkdesk-cols+ col) :u8) code (mem-ref s :u8) (+ col 1))
           (nkdesk-glyph (* col 8) (+ +nkdesk-strip-y+ 8) code #xFFFF 0)))
    (setq *nkdesk-dirty* t)))

;;; --- the keypad ------------------------------------------------------------------------------------

(defparameter +nkdesk-keymap+
  '(#x2a #x36 #x39 #x23 0 #x32 #x35 #x38 #x30 0 #x31 #x34 #x37 #x33 0 #x01 #x08 #x06 #x04 0
    #x0d #x05 #x07 #x09)
  "The TA-1423's matrix: index column * 5 + row -> fpdoom's key code (the emulator's keypad.py).")

(defun %nkdesk-key-char (code)
  (cond ((<= #x30 code #x39) code)
        ((= code #x2a) 32) ((= code #x23) 46)              ; * space, # .
        ((= code #x08) 40) ((= code #x09) 41)              ; soft keys ( )
        ((= code #x04) 43) ((= code #x05) 45)              ; up +, down -
        ((= code #x06) 42) ((= code #x07) 47)              ; left *, right /
        ((= code #x0d) 10) ((= code #x01) 8)               ; select Enter, call backspace
        (t nil)))

(defun nkdesk-scan-keys ()
  "Each latched key-down, in slot order, queued as its character; every latched event cleared."
  (let ((raw (logand (mem-ref (+ +nk-kpd+ 8) :u16) #xFF)))
    (unless (zerop raw)
      (dotimes (slot 4)
        (when (logbitp slot raw)
          (let* ((b (mem-ref (+ +nk-kpd+ #x2C slot) :u8))
                 (i (+ (* 5 (logand b 7)) (logand (ash b -4) 7)))
                 (ch (and (< i 24) (%nkdesk-key-char (nth i +nkdesk-keymap+)))))
            (when ch (setq *nkdesk-queue* (append *nkdesk-queue* (list ch)))))))
      (setf (mem-ref (+ +nk-kpd+ #x10) :u16) raw))))

(defun %console-init ()
  "The desk: the screen on, the time from the RTC, the clock started."
  (nokia-lcd-init)
  (nokia-set-time-from-rtc)
  (setq *nkdesk-font* (coerce (nkdesk-font-bytes) 'simple-vector))
  (setq *nkdesk-fb* (psfb-make 104 104 0) *nkdesk-last-ut* 0 *nkdesk-frames* 0
        *nkdesk-queue* '() *nkdesk-dirty* nil)
  (setf (mem-ref +nkdesk-strip+ :u8) 0)
  (dotimes (i (* 2 +nkdesk-cols+)) (setf (mem-ref (+ +nkdesk-strip+ 2 i) :u8) 32))
  (nokia-lcd-fill 0 138 +nk-w+ 1 #x4208)
  (setq *nkdesk-clock*
        (third (multiple-value-list
                (station-clock-app *nkdesk-fb* :zone 0
                                   :damage (lambda (x0 y0 x1 y1)
                                             (push (list x0 y0 x1 y1) *nkdesk-boxes*))))))
  (setq *nkdesk-on* t)
  (setf (mem-ref +nkdesk-on-addr+ :u16) #x5A5A)
  (nkdesk-tick)
  t)

(defun %console-write-char (code)
  "The write-char-serial hook: the console always, the REPL strip once the desk is up."
  (write-char-serial code)
  (when (nkdesk-on-p) (nkdesk-strip-char code)))

(defun %console-read-char ()
  "A key from the keypad or a byte from the console (flag register +#x18, RXFE bit 4), the desk
   ticking while neither waits.
   Return arrives as 13, which the REPL's line reader wants as 10."
  (loop
    (when *nkdesk-on*
      (nkdesk-scan-keys)
      (when *nkdesk-queue* (return (pop *nkdesk-queue*))))
    (when (zerop (logand (mem-ref (+ +nk-sys+ #x4018) :u8) #x10))
      (let ((c (mem-ref (+ +nk-sys+ #x4000) :u8)))
        (return (if (= c 13) 10 c))))
    (when *nkdesk-on* (nkdesk-tick))))
