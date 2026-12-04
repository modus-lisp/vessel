;;;; psion-desk.lisp -- a small desktop on the Psion 5mx's LCD (board psion5mxp), around the REPL.
;;;;
;;;;   0          160                         480          640
;;;;   +-----------+---------------------------+-------------+  0
;;;;   |  station  | NOTES   (NOTE "...")      | MODUS       |
;;;;   |  clock    |                           | up, fps, gc |
;;;;   |  160x160  +---------------------------+-------------+  80
;;;;   |           |  the REPL: 60 x 20 characters            |
;;;;   +-----------+                                          |  160
;;;;   | time/date |                                          |
;;;;   +-----------+------------------------------------------+  240
;;;;
;;;; Output: the build sets the compiler's write-char-serial hook (as the Mac's and the PC's
;;;; console builds do), so every WRITE-CHAR-SERIAL reaches %CONSOLE-WRITE-CHAR, which sends it to
;;;; UART1 -- the harness's console -- and draws it in the REPL panel in the 8x8 font.
;;;; Input: lib/serial-repl.lisp reads through %CONSOLE-READ-CHAR, which here polls UART1's flag
;;;; register itself and, while no character is waiting, runs the desk: a station-clock frame (glass's
;;;; clock in a 160x160 framebuffer, its damage boxes blitted natively) and, once a second, the time,
;;;; date and status panels.  Nothing runs while a form evaluates: one thread, cooperative.
;;;;
;;;; Text panels draw straight into the LCD's 4-bit frame buffer (psion-lcd.lisp): a glyph row is 8
;;;; pixels = 4 bytes, each byte two pixels (the even one low), looked up from the panel's 4-entry
;;;; table of pixel pairs.  The LCD is the panel's only store: scrolling moves its bytes up a row.
;;;; The desk is on once %CONSOLE-INIT has run: a magic word in the LCD's megabyte, not a Lisp
;;;; variable, because WRITE-CHAR-SERIAL is called from the first line of boot, before any DEFVAR's
;;;; initform has run.  The build defines PSDESK-FONT-BYTES (95 glyphs x 8 rows, MSB leftmost).

(defconstant +psdesk-on-addr+ #x0E041000 "u16 #x5A5A once the desk is drawn (in the LCD's megabyte).")
(defconstant +psdesk-font+ #x0E041100 "The font, 760 bytes, copied here at init.")
(defconstant +psdesk-row+ 320 "LCD bytes a pixel row (640 pixels, 4 bits each).")

(defvar *psdesk-repl* nil)  (defvar *psdesk-notes* nil)  (defvar *psdesk-status* nil)
(defvar *psdesk-date* nil)  (defvar *psdesk-clock* nil)  (defvar *psdesk-clock-fb* nil)
(defvar *psdesk-boxes* nil) (defvar *psdesk-frames* 0)   (defvar *psdesk-fps* 0)
(defvar *psdesk-last-ut* 0) (defvar *psdesk-boot-ut* 0)

(defun psdesk-on-p () (= (mem-ref +psdesk-on-addr+ :u16) #x5A5A))

;;; --- text panels -----------------------------------------------------------------------------------
;;; A panel: #(X0 Y0 COLS ROWS CURSOR-X CURSOR-Y PAPER INK LUT), X0 a multiple of 2 pixels; LUT the
;;; four bytes a pair of pixels can be (paper/ink each).

(defun psdesk-make-panel (x0 y0 cols rows paper ink)
  (let ((lut (make-array 4)))
    (dotimes (pair 4)
      ;; PAIR's high bit is the left (even) pixel, the byte's low nibble
      (setf (svref lut pair) (logior (if (logbitp 1 pair) ink paper) (ash (if (logbitp 0 pair) ink paper) 4))))
    (vector x0 y0 cols rows 0 0 paper ink lut)))

(defun %psdesk-addr (p col row)
  "LCD byte address of PANEL's cell (COL, ROW), its top pixel row."
  (+ +psion-fb+ 32 (* (+ (svref p 1) (* row 8)) +psdesk-row+) (ash (+ (svref p 0) (* col 8)) -1)))

(defun psdesk-glyph (p col row code)
  "CODE's glyph in PANEL's cell (COL, ROW)."
  (let* ((g (if (and (>= code 32) (<= code 126)) (- code 32) 0))
         (font (+ +psdesk-font+ (* g 8)))
         (lut (svref p 8))
         (a (%psdesk-addr p col row)))
    (declare (fixnum g font a))
    (dotimes (r 8)
      (let ((bits (mem-ref (+ font r) :u8)))
        (declare (fixnum bits))
        (setf (mem-ref a :u8) (svref lut (logand (ash bits -6) 3))
              (mem-ref (+ a 1) :u8) (svref lut (logand (ash bits -4) 3))
              (mem-ref (+ a 2) :u8) (svref lut (logand (ash bits -2) 3))
              (mem-ref (+ a 3) :u8) (svref lut (logand bits 3)))
        (setq a (+ a +psdesk-row+))))))

(defun psdesk-clear-rows (p row0 nrows)
  "PANEL's text rows ROW0 .. ROW0+NROWS-1 to paper."
  (let ((v (* (svref p 6) #x1111)) (n (* 2 (svref p 2))))   ; u16s a pixel row: COLS*8 px / 4 px
    (declare (fixnum v n))
    (dotimes (r (* 8 nrows))
      (let ((a (+ +psion-fb+ 32 (* (+ (svref p 1) (* row0 8) r) +psdesk-row+) (ash (svref p 0) -1))))
        (declare (fixnum a))
        (dotimes (i n) (setf (mem-ref (+ a (* 2 i)) :u16) v))))))

(defun psdesk-scroll (p)
  "PANEL's text up a row: its pixel rows moved up 8, the last text row cleared."
  (let ((n (* 2 (svref p 2))) (base (+ +psion-fb+ 32 (* (svref p 1) +psdesk-row+) (ash (svref p 0) -1))))
    (declare (fixnum n base))
    (dotimes (r (* 8 (- (svref p 3) 1)))
      (let ((dst (+ base (* r +psdesk-row+))) (src (+ base (* (+ r 8) +psdesk-row+))))
        (declare (fixnum dst src))
        (dotimes (i n) (setf (mem-ref (+ dst (* 2 i)) :u16) (mem-ref (+ src (* 2 i)) :u16)))))
    (psdesk-clear-rows p (- (svref p 3) 1) 1)))

(defun psdesk-newline (p)
  (setf (svref p 4) 0)
  (if (< (svref p 5) (- (svref p 3) 1))
      (setf (svref p 5) (+ (svref p 5) 1))
      (psdesk-scroll p)))

(defun psdesk-write-char (p code)
  "CODE onto PANEL at its cursor, as a terminal would: newline, return, backspace, wrap, scroll."
  (cond ((= code 10) (psdesk-newline p))
        ((= code 13) (setf (svref p 4) 0))
        ((= code 8) (when (> (svref p 4) 0)
                      (setf (svref p 4) (- (svref p 4) 1))
                      (psdesk-glyph p (svref p 4) (svref p 5) 32)))
        ((>= code 32)
         (psdesk-glyph p (svref p 4) (svref p 5) code)
         (setf (svref p 4) (+ (svref p 4) 1))
         (when (>= (svref p 4) (svref p 2)) (psdesk-newline p)))))

(defun psdesk-line (p row string)
  "STRING on PANEL's text row ROW, the rest of the row cleared."
  (let ((n (min (length string) (svref p 2))))
    (dotimes (i (svref p 2))
      (psdesk-glyph p i row (if (< i n) (char-code (char string i)) 32)))))

;;; --- the widgets -----------------------------------------------------------------------------------

(defun psdesk-note (string)
  "STRING (or anything, printed) as a line in the notes box, under its title."
  (let ((p *psdesk-notes*) (s (if (stringp string) string (princ-to-string string))))
    (when p
      (dotimes (i (length s)) (psdesk-write-char p (char-code (char s i))))
      (psdesk-newline p))
    s))

(defun psdesk-notes-clear ()
  (let ((p *psdesk-notes*))
    (when p (psdesk-clear-rows p 0 (svref p 3)) (setf (svref p 4) 0 (svref p 5) 0)))
  nil)

(defun %psdesk-2 (n) (if (< n 10) (format nil "0~D" n) (format nil "~D" n)))

(defun psdesk-seconds ()
  "Once a second (when the universal time has turned): the time and date, the status panel."
  (let ((ut (get-universal-time)))
    (unless (eql ut *psdesk-last-ut*)
      (setq *psdesk-last-ut* ut)
      (multiple-value-bind (s m h d mo y dow) (decode-universal-time ut 0)
        (let ((p *psdesk-date*))
          (psdesk-line p 1 (format nil "  ~A:~A:~A UTC" (%psdesk-2 h) (%psdesk-2 m) (%psdesk-2 s)))
          (psdesk-line p 3 (format nil "  ~A ~D ~A ~D"
                                   (nth dow '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) d
                                   (nth (- mo 1) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug"
                                                   "Sep" "Oct" "Nov" "Dec"))
                                   y))))
      (let ((p *psdesk-status*) (up (- ut *psdesk-boot-ut*)))
        (setq *psdesk-fps* *psdesk-frames* *psdesk-frames* 0)
        (psdesk-line p 2 (format nil " up ~D:~A:~A" (floor up 3600) (%psdesk-2 (mod (floor up 60) 60))
                                 (%psdesk-2 (mod up 60))))
        (psdesk-line p 3 (format nil " clock ~D fps" *psdesk-fps*))
        (psdesk-line p 4 (format nil " gc ~D" (%gc-count)))))))

(defun psdesk-tick ()
  "One step of the desk while the REPL waits: a clock frame (its damage blitted), and the panels
   once a second."
  (setq *psdesk-boxes* '())
  (when (funcall *psdesk-clock*)
    (setq *psdesk-frames* (+ *psdesk-frames* 1))
    (dolist (b *psdesk-boxes*)
      (psion-lcd-blit *psdesk-clock-fb* 0 0 (first b) (second b) (third b) (fourth b))))
  (psdesk-seconds))

;;; --- the console seams ------------------------------------------------------------------------------

(defun %console-init ()
  "The desk: the LCD on, the panels laid out, the clock started; then the REPL's output lands here."
  (psion-lcd-init)
  (psion-set-time-from-rtc)
  (let ((a +psdesk-font+))
    (dolist (b (psdesk-font-bytes)) (setf (mem-ref a :u8) b) (setq a (+ a 1))))
  (setq *psdesk-repl*   (psdesk-make-panel 160 80 60 20 0 15)
        *psdesk-notes*  (psdesk-make-panel 160 8 40 9 1 15)
        *psdesk-status* (psdesk-make-panel 480 0 20 10 3 15)
        *psdesk-date*   (psdesk-make-panel 0 160 20 10 3 15))
  (let ((title (psdesk-make-panel 160 0 40 1 15 0)))      ; the notes' title bar, white on black
    (psdesk-line title 0 " NOTES  (note \"...\")"))
  (psdesk-clear-rows *psdesk-notes* 0 9)
  (psdesk-clear-rows *psdesk-status* 0 10)
  (psdesk-clear-rows *psdesk-date* 0 10)
  (psdesk-clear-rows *psdesk-repl* 0 20)
  (psdesk-line *psdesk-status* 0 " MODUS  Psion 5mx")
  (psdesk-line *psdesk-status* 6 " ARM710T  32 MB")
  (psdesk-line *psdesk-status* 7 " bare-metal Lisp")
  (setq *psdesk-boot-ut* (get-universal-time) *psdesk-last-ut* 0 *psdesk-frames* 0)
  (setq *psdesk-clock-fb* (psfb-make 160 160 0))
  (setq *psdesk-clock*
        (third (multiple-value-list
                (station-clock-app *psdesk-clock-fb* :zone 0
                                   :damage (lambda (x0 y0 x1 y1) (push (list x0 y0 x1 y1) *psdesk-boxes*))))))
  ;; NOTE and NOTES-CLEAR at the REPL, unprefixed
  (ignore-errors
   (setf (symbol-function (intern "NOTE" "COMMON-LISP-USER")) #'psdesk-note
         (symbol-function (intern "NOTES-CLEAR" "COMMON-LISP-USER")) #'psdesk-notes-clear))
  (setf (mem-ref +psdesk-on-addr+ :u16) #x5A5A)
  (psdesk-tick)
  t)

(defun %console-write-char (code)
  "The write-char-serial hook: UART1 (the harness's console) always, and the REPL panel once the desk
   is up."
  (write-char-serial code)
  (when (psdesk-on-p) (psdesk-write-char *psdesk-repl* code)))

(defun %console-read-char ()
  "A character from UART1 -- its flag register (#x18, RXFE bit 4) polled here, the desk ticking
   while none waits.  Return arrives as 13, which the REPL's line reader wants as 10."
  (loop
    (when (zerop (logand (mem-ref (+ +psion-wm+ #x618) :u8) #x10))
      (let ((c (mem-ref (+ +psion-wm+ #x600) :u8)))
        (return (if (= c 13) 10 c))))
    (when (psdesk-on-p) (psdesk-tick))))
