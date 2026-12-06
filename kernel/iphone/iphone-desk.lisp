;;;; iphone-desk.lisp -- a small desk on the iPhone 3G's 320 x 480 screen (board iphone3g), around
;;;; the REPL:
;;;;     y   0..21   the title bar
;;;;        26..265  glass's railway station clock, 240 pixels square
;;;;       272..287  the time, the 8x8 font doubled
;;;;       292..307  the date; the status (up, clock fps, gc)
;;;;       318       a rule
;;;;       324..475  the REPL, 40 x 19 characters
;;;;
;;;; OUTPUT: the build sets the compiler's write-char-serial hook, so every WRITE-CHAR-SERIAL reaches
;;;; %CONSOLE-WRITE-CHAR: UART0 always, and the REPL panel once the desk is up.  "Up" is a magic word
;;;; in the frame buffer's megabyte, not a variable, because the hook runs from the first line of
;;;; boot, before any DEFVAR's initform.
;;;; INPUT: lib/serial-repl.lisp reads through %CONSOLE-READ-CHAR, which takes a byte from UART0 (the
;;;; dock connector's serial pins on the phone) and while none waits runs the desk: a clock frame
;;;; (its damage boxes blitted) and, once a second, the time, the date and the status.  Nothing runs
;;;; while a form evaluates: one thread.  (Touch comes later.)
;;;; THE TIME: no RTC driver yet (the PMU's, over I2C).  Under qemu-ios the harness writes the host's
;;;; universal time into the word at +IPDESK-HOSTTIME+ with QEMU's generic loader before the reset;
;;;; a nonzero word sets the clock at init.
;;;; Pixels are words (#x00RRGGBB): a glyph row or a fill row is made in a small vector and copied
;;;; with BULK-MOVE kind 2, as the clock's blit is (a :U32 store a pixel is two generic halves).
;;;; The build defines IPDESK-FONT-BYTES (95 glyphs x 8 rows, MSB leftmost).

(defconstant +ip-uart+ #x0E200000 "VA of UART0, PA #x3CC00000 (UTRSTAT +#x10, URXH +#x24).")
(defconstant +ipdesk-on-addr+ (+ +ip-fb+ #xA0000) "u16 #x5A5A once the desk is up (beyond the 600 KB of pixels).")
(defconstant +ipdesk-hosttime+ (+ +ip-fb+ #xA0010)
  "u32: the universal time the emulator's harness put there (two u16 halves), or 0.")

(defvar *ipdesk-font* nil) (defvar *ipdesk-row* nil)   (defvar *ipdesk-line* nil)
(defvar *ipdesk-repl* nil) (defvar *ipdesk-clock* nil) (defvar *ipdesk-clock-fb* nil)
(defvar *ipdesk-boxes* nil) (defvar *ipdesk-frames* 0) (defvar *ipdesk-fps* 0)
(defvar *ipdesk-last-ut* 0) (defvar *ipdesk-boot-ut* 0)

(defconstant +ipdesk-paper+ #x10141A "glass's *STATION-CLOCK-BG*, so the clock has no box round it")
(defconstant +ipdesk-ink+   #xD8DEE9)
(defconstant +ipdesk-bar+   #x1F2633)
(defconstant +ipdesk-dim+   #x7A8394)
(defconstant +ipdesk-accent+ #xE0B040)
(defconstant +ipdesk-clock-x+ 40)
(defconstant +ipdesk-clock-y+ 26)
(defconstant +ipdesk-clock-size+ 240)

(defun ipdesk-on-p () (= (mem-ref +ipdesk-on-addr+ :u16) #x5A5A))

;;; --- pixels ----------------------------------------------------------------------------------------

(defun ipdesk-fill (x y w h rgb)
  "The screen's pixels X..X+W-1 x Y..Y+H-1 to RGB, a row at a time."
  (let ((line *ipdesk-line*))
    (fill line rgb :end w)
    (dotimes (r h)
      (%bulk-move (+ +ip-fb+ (* 4 (+ (* (+ y r) +ip-w+) x))) 0 line 0 w 2))))

(defun ipdesk-text (x y string ink paper &optional (scale 1))
  "STRING at (X, Y) in the 8x8 font, each glyph pixel SCALE x SCALE (1 or 2)."
  (let ((font *ipdesk-font*) (row *ipdesk-row*) (gw (* 8 scale)))
    (declare (fixnum gw))
    (dotimes (ci (length string))
      (let* ((code (char-code (char string ci)))
             (g (* 8 (if (and (>= code 32) (<= code 126)) (- code 32) 0)))
             (gx (+ x (* ci gw))))
        (declare (fixnum g gx))
        (dotimes (r 8)
          (let ((bits (aref font (+ g r))))
            (declare (fixnum bits))
            (dotimes (b gw)
              (setf (aref row b) (if (logbitp (- 7 (floor b scale)) bits) ink paper)))
            (dotimes (sy scale)
              (%bulk-move (+ +ip-fb+ (* 4 (+ (* (+ y (* r scale) sy) +ip-w+) gx))) 0 row 0 gw 2))))))))

;;; --- the REPL panel: a character grid, drawn a cell at a time -------------------------------------
;;; #(X0 Y0 COLS ROWS CURSOR-X CURSOR-Y GRID), GRID the characters, so a scroll redraws from it.

(defun ipdesk-make-panel (x0 y0 cols rows)
  (vector x0 y0 cols rows 0 0 (make-array (* cols rows) :initial-element 32)))

(defun ipdesk-cell (p col row code)
  (setf (aref (svref p 6) (+ (* row (svref p 2)) col)) code)
  (ipdesk-text (+ (svref p 0) (* col 8)) (+ (svref p 1) (* row 8)) (string (code-char code))
               +ipdesk-ink+ +ipdesk-paper+))

(defun ipdesk-scroll (p)
  "PANEL's text up a row, redrawn from its grid (a cell only where it changed)."
  (let* ((cols (svref p 2)) (rows (svref p 3)) (g (svref p 6)))
    (dotimes (r (- rows 1))
      (dotimes (c cols)
        (let ((new (aref g (+ (* (+ r 1) cols) c))))
          (unless (eql new (aref g (+ (* r cols) c)))
            (ipdesk-cell p c r new)))))
    (dotimes (c cols)
      (unless (eql (aref g (+ (* (- rows 1) cols) c)) 32)
        (ipdesk-cell p c (- rows 1) 32)))))

(defun ipdesk-newline (p)
  (setf (svref p 4) 0)
  (if (< (svref p 5) (- (svref p 3) 1))
      (setf (svref p 5) (+ (svref p 5) 1))
      (ipdesk-scroll p)))

(defun ipdesk-write-char (p code)
  "CODE onto PANEL at its cursor, as a terminal would: newline, return, backspace, wrap, scroll."
  (cond ((= code 10) (ipdesk-newline p))
        ((= code 13) (setf (svref p 4) 0))
        ((= code 8) (when (> (svref p 4) 0)
                      (setf (svref p 4) (- (svref p 4) 1))
                      (ipdesk-cell p (svref p 4) (svref p 5) 32)))
        ((>= code 32)
         (ipdesk-cell p (svref p 4) (svref p 5) code)
         (setf (svref p 4) (+ (svref p 4) 1))
         (when (>= (svref p 4) (svref p 2)) (ipdesk-newline p)))))

;;; --- once a second -----------------------------------------------------------------------------------

(defun %ipdesk-2 (n) (if (< n 10) (format nil "0~D" n) (format nil "~D" n)))

(defun %ipdesk-pad (s n)
  (if (< (length s) n) (concatenate 'string s (make-string (- n (length s)) :initial-element #\Space)) s))

(defun ipdesk-seconds ()
  "Once a second (when the universal time has turned): the time, the date, the status."
  (let ((ut (get-universal-time)))
    (unless (eql ut *ipdesk-last-ut*)
      (setq *ipdesk-last-ut* ut)
      (multiple-value-bind (s m h d mo y dow) (decode-universal-time ut 0)
        (ipdesk-text 96 272 (format nil "~A:~A:~A" (%ipdesk-2 h) (%ipdesk-2 m) (%ipdesk-2 s))
                     +ipdesk-ink+ +ipdesk-paper+ 2)
        (ipdesk-text 8 294 (%ipdesk-pad (format nil "~A ~D ~A ~D UTC"
                                                (nth dow '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) d
                                                (nth (- mo 1) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul"
                                                                "Aug" "Sep" "Oct" "Nov" "Dec"))
                                                y)
                                        19)
                     +ipdesk-dim+ +ipdesk-paper+))
      (let ((up (- ut *ipdesk-boot-ut*)))
        (setq *ipdesk-fps* *ipdesk-frames* *ipdesk-frames* 0)
        (ipdesk-text 168 294 (%ipdesk-pad (format nil "up ~D:~A:~A" (floor up 3600)
                                                  (%ipdesk-2 (mod (floor up 60) 60)) (%ipdesk-2 (mod up 60)))
                                          18)
                     +ipdesk-dim+ +ipdesk-paper+)
        (ipdesk-text 168 304 (%ipdesk-pad (format nil "~D fps  gc ~D" *ipdesk-fps* (%gc-count)) 18)
                     +ipdesk-dim+ +ipdesk-paper+)))))

(defun ipdesk-tick ()
  "One step of the desk while the REPL waits: a clock frame (its damage blitted), and the panels
   once a second."
  (setq *ipdesk-boxes* '())
  (when (funcall *ipdesk-clock*)
    (setq *ipdesk-frames* (+ *ipdesk-frames* 1))
    (dolist (b *ipdesk-boxes*)
      (iphone-lcd-blit *ipdesk-clock-fb* +ipdesk-clock-x+ +ipdesk-clock-y+
                       (first b) (second b) (third b) (fourth b))))
  (ipdesk-seconds))

;;; --- the console seams ------------------------------------------------------------------------------

(defun %ipdesk-host-time ()
  (+ (* 65536 (mem-ref (+ +ipdesk-hosttime+ 2) :u16)) (mem-ref +ipdesk-hosttime+ :u16)))

(defun %console-init ()
  "The desk: the screen on, the panels laid out, the clock started; then the REPL's output lands here."
  (%ip-out32 (+ +ip-lcd+ #x60) +ip-fb-pa+)
  (setq *ipdesk-font* (coerce (ipdesk-font-bytes) '(simple-array (unsigned-byte 8) (*)))
        *ipdesk-row* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0)
        *ipdesk-line* (make-array +ip-w+ :element-type '(unsigned-byte 32) :initial-element 0))
  (let ((ht (%ipdesk-host-time)))
    (when (> ht 0) (set-universal-time ht)))
  (ipdesk-fill 0 0 +ip-w+ +ip-h+ +ipdesk-paper+)
  (ipdesk-fill 0 0 +ip-w+ 22 +ipdesk-bar+)
  (ipdesk-text 8 7 "Modus" +ipdesk-accent+ +ipdesk-bar+)
  (ipdesk-text 56 7 "on iPhone 3G   ARM1176  128 MB" +ipdesk-dim+ +ipdesk-bar+)
  (ipdesk-fill 8 318 304 1 +ipdesk-bar+)
  (setq *ipdesk-repl* (ipdesk-make-panel 0 324 40 19))
  (setq *ipdesk-boot-ut* (get-universal-time) *ipdesk-last-ut* 0 *ipdesk-frames* 0)
  (setq *ipdesk-clock-fb* (psfb-make +ipdesk-clock-size+ +ipdesk-clock-size+ 0))
  (setq *ipdesk-clock*
        (third (multiple-value-list
                (station-clock-app *ipdesk-clock-fb* :zone 0
                                   :damage (lambda (x0 y0 x1 y1) (push (list x0 y0 x1 y1) *ipdesk-boxes*))))))
  (setf (mem-ref +ipdesk-on-addr+ :u16) #x5A5A)
  (ipdesk-tick)
  t)

(defun %console-write-char (code)
  "The write-char-serial hook: UART0 always, and the REPL panel once the desk is up."
  (write-char-serial code)
  (when (ipdesk-on-p) (ipdesk-write-char *ipdesk-repl* code)))

(defun %console-read-char ()
  "A byte from UART0 (UTRSTAT bit 0, polled here), the desk ticking while none waits.  Return
   arrives as 13, which the REPL's line reader wants as 10."
  (loop
    (unless (zerop (logand (mem-ref (+ +ip-uart+ #x10) :u8) 1))
      (let ((c (mem-ref (+ +ip-uart+ #x24) :u8)))
        (return (if (= c 13) 10 c))))
    (when (ipdesk-on-p) (ipdesk-tick))))
