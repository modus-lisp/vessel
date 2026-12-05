;;;; psion-desk.lisp -- a small desktop on the Psion 5mx's LCD (board psion5mxp), around the REPL.
;;;;
;;;;   0               160|162                                                     640
;;;;   +-----------------+|  +--[ Notes ]-----------------+   +--[ Modus ]---------+
;;;;   |  +-----------+  ||  | (note "...") lines          |   | up, clock fps, gc  |
;;;;   |  |   clock   |  ||  +-----------------------------+   +--------------------+
;;;;   |  |  144x144  |  ||  ------------------------------------------------------  86
;;;;   |  +-----------+  ||  > the REPL, 58 x 18 characters
;;;;   |    23:29:44     ||
;;;;   |  Fri 4 Dec 2026 ||
;;;;   +-----------------+|
;;;;
;;;; Output: the build sets the compiler's write-char-serial hook (as the Mac's and the PC's
;;;; console builds do), so every WRITE-CHAR-SERIAL reaches %CONSOLE-WRITE-CHAR, which sends it to
;;;; UART1 -- the harness's console -- and draws it in the REPL panel in the 8x8 font.
;;;; Input: lib/serial-repl.lisp reads through %CONSOLE-READ-CHAR, which here takes a key from the
;;;; Psion's own keyboard or a byte from UART1, whichever comes first, and while neither waits runs
;;;; the desk: a station-clock frame (glass's clock, its damage boxes blitted natively) and, once a
;;;; second, the time, date and status.  Nothing runs while a form evaluates: one thread.
;;;;
;;;; THE KEYBOARD is the Windermere's scan: KSCAN (#xE28) = 8 | column drives one of 8 columns, and
;;;; port A (#xE00) reads its keys, active high.  A key's three characters (plain, Shift, Fn) are
;;;; +PSDESK-KEYS+, made from MAME's matrix for the 5mx; Shift is column 7 bit 6 (left) or 6/6
;;;; (right), Fn 5/6, Ctrl 4/6.  A key counts when it goes down (no auto-repeat); the desk scans
;;;; between clock frames, so a key held under ~80 ms can be missed.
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

;;; --- rectangles and big text ---------------------------------------------------------------------

(defun psdesk-fill (x y w h shade)
  "The LCD's pixels X..X+W-1 x Y..Y+H-1 to SHADE (0 white .. 15 black); X and W even."
  (let ((v (* shade 17)) (n (ash w -1)))
    (declare (fixnum v n))
    (dotimes (r h)
      (let ((a (+ +psion-fb+ 32 (* (+ y r) +psdesk-row+) (ash x -1))))
        (declare (fixnum a))
        (dotimes (i n) (setf (mem-ref (+ a i) :u8) v))))))

(defun psdesk-big-text (x y string ink paper)
  "STRING at (X, Y) in the 8x8 font doubled: 16 x 16 a character, each glyph pixel a 2x2 square."
  (let ((ib (* ink 17)) (pb (* paper 17)))
    (dotimes (ci (length string))
      (let* ((code (char-code (char string ci)))
             (font (+ +psdesk-font+ (* 8 (if (and (>= code 32) (<= code 126)) (- code 32) 0))))
             (a (+ +psion-fb+ 32 (* y +psdesk-row+) (ash (+ x (* ci 16)) -1))))
        (declare (fixnum font a))
        (dotimes (r 8)
          (let ((bits (mem-ref (+ font r) :u8)))
            (declare (fixnum bits))
            (dotimes (b 8)
              (let ((v (if (logbitp (- 7 b) bits) ib pb)))
                (setf (mem-ref (+ a b) :u8) v (mem-ref (+ a b +psdesk-row+) :u8) v)))
            (setq a (+ a (* 2 +psdesk-row+)))))))))

(defun psdesk-card (x y w h title)
  "A card: a dark title bar (TITLE in light text) over a light body.  Its body's text panel at
   X+4, Y+14, as many cells as fit."
  (psdesk-fill x y w 12 12)
  (psdesk-fill x (+ y 12) w (- h 12) 1)
  (let ((tp (psdesk-make-panel (+ x 4) (+ y 2) (floor (- w 8) 8) 1 12 0)))
    (psdesk-line tp 0 title))
  (psdesk-make-panel (+ x 4) (+ y 15) (floor (- w 8) 8) (floor (- h 17) 8) 1 15))

;;; --- the keyboard ----------------------------------------------------------------------------------

(defparameter +psdesk-keys+
  '(54 94 62 53 37 60 52 36 64 51 163 92 50 34 35 49 33 95 0 0 0 0 0 0 39 126 58 8 0 0 48 41 125 57 40 123 56 42 93 55 38 91 0 0 0 0 0 0 121 89 0 116 84 0 114 82 0 101 69 128 119 87 0 113 81 0 27 0 0 0 0 0 13 0 0 108 76 59 112 80 61 111 79 45 105 73 43 117 85 0 0 0 0 0 0 0 103 71 0 102 70 0 100 68 0 115 83 0 97 65 0 9 0 0 0 0 0 0 0 0 0 0 0 46 63 0 109 77 0 107 75 0 106 74 0 104 72 0 0 0 0 0 0 0 110 78 0 98 66 0 118 86 0 99 67 0 120 88 0 122 90 0 0 0 0 0 0 0 0 0 0 0 0 0 44 47 0 0 0 0 32 0 0 0 0 0 0 0 0 0 0 0)
  "Index 3 * (8 * column + bit): the key's character, then with Shift, then with Fn; 0 none.")
(defvar *psdesk-keyvec* nil)
(defvar *psdesk-prev* nil "Each column's keys at the last scan.")
(defvar *psdesk-queue* '() "Characters typed and not yet read, oldest first.")

(defun psdesk-scan-keys ()
  "Every column; each key that went down since the last scan queued as its character."
  (let ((kv *psdesk-keyvec*) (prev *psdesk-prev*) (cols (make-array 8)))
    (dotimes (c 8)
      (%psion-reg-set #xE28 (logior 8 c))
      (setf (svref cols c) (mem-ref (+ +psion-wm+ #xE00) :u8)))
    (let ((shift (or (logbitp 6 (svref cols 7)) (logbitp 6 (svref cols 6))))
          (fn (logbitp 6 (svref cols 5)))
          (ctrl (logbitp 6 (svref cols 4))))
      (dotimes (c 8)
        (let ((down (logand (svref cols c) (lognot (svref prev c)) #x3F)))
          (dotimes (b 6)
            (when (logbitp b down)
              (let* ((i (* 3 (+ (* 8 c) b)))
                     (ch (or (and fn (plusp (svref kv (+ i 2))) (svref kv (+ i 2)))
                             (and shift (plusp (svref kv (+ i 1))) (svref kv (+ i 1)))
                             (svref kv i))))
                (when (plusp ch)
                  (when (and ctrl (<= 97 ch 122)) (setq ch (- ch 96)))
                  (setq *psdesk-queue* (append *psdesk-queue* (list (if (= ch 13) 10 ch))))))))))
      (dotimes (c 8) (setf (svref prev c) (svref cols c))))))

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
  "Once a second (when the universal time has turned): the time, the date, the status card."
  (let ((ut (get-universal-time)))
    (unless (eql ut *psdesk-last-ut*)
      (setq *psdesk-last-ut* ut)
      (multiple-value-bind (s m h d mo y dow) (decode-universal-time ut 0)
        (psdesk-big-text 16 164 (format nil "~A:~A:~A" (%psdesk-2 h) (%psdesk-2 m) (%psdesk-2 s)) 15 2)
        (psdesk-line *psdesk-date* 0
                     (let ((txt (format nil "~A ~D ~A ~D"
                                        (nth dow '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) d
                                        (nth (- mo 1) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug"
                                                        "Sep" "Oct" "Nov" "Dec"))
                                        y)))
                       ;; centred in the column's 18 cells
                       (concatenate 'string (make-string (floor (- 18 (length txt)) 2) :initial-element #\Space)
                                    txt)))
        (psdesk-line *psdesk-date* 2 "   universal time"))
      (let ((p *psdesk-status*) (up (- ut *psdesk-boot-ut*)))
        (setq *psdesk-fps* *psdesk-frames* *psdesk-frames* 0)
        (psdesk-line p 0 (format nil "up    ~D:~A:~A" (floor up 3600) (%psdesk-2 (mod (floor up 60) 60))
                                 (%psdesk-2 (mod up 60))))
        (psdesk-line p 1 (format nil "clock ~D fps" *psdesk-fps*))
        (psdesk-line p 2 (format nil "gc    ~D" (%gc-count)))
        (psdesk-line p 4 "ARM710T  32 MB")
        (psdesk-line p 5 "bare-metal Lisp")))))

(defun psdesk-tick ()
  "One step of the desk while the REPL waits: a clock frame (its damage blitted), and the panels
   once a second."
  (setq *psdesk-boxes* '())
  (when (funcall *psdesk-clock*)
    (setq *psdesk-frames* (+ *psdesk-frames* 1))
    (dolist (b *psdesk-boxes*)
      (psion-lcd-blit *psdesk-clock-fb* 8 8 (first b) (second b) (third b) (fourth b))))
  (psdesk-seconds))

;;; --- the console seams ------------------------------------------------------------------------------

(defun %console-init ()
  "The desk: the LCD on, the panels laid out, the clock started; then the REPL's output lands here."
  (psion-lcd-init)
  (psion-set-time-from-rtc)
  (let ((a +psdesk-font+))
    (dolist (b (psdesk-font-bytes)) (setf (mem-ref a :u8) b) (setq a (+ a 1))))
  (setq *psdesk-keyvec* (coerce +psdesk-keys+ 'simple-vector)
        *psdesk-prev* (make-array 8 :initial-element 0)
        *psdesk-queue* '())
  ;; the left column, its rule, the rule over the REPL
  (psdesk-fill 0 0 160 240 2)
  (psdesk-fill 160 0 2 240 9)
  (psdesk-fill 168 86 464 2 5)
  ;; the cards and the panels
  (setq *psdesk-notes*  (psdesk-card 168 6 248 74 "Notes")
        *psdesk-status* (psdesk-card 424 6 208 74 "Modus on Psion 5mx")
        *psdesk-date*   (psdesk-make-panel 8 190 18 3 2 15)
        *psdesk-repl*   (psdesk-make-panel 168 94 58 18 0 15))
  (setq *psdesk-boot-ut* (get-universal-time) *psdesk-last-ut* 0 *psdesk-frames* 0)
  (setq *psdesk-clock-fb* (psfb-make 144 144 0))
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
  "A key from the Psion's keyboard or a byte from UART1 (its flag register, #x18 RXFE bit 4, polled
   here), the desk ticking while neither waits.  Return arrives as 13, which the REPL's line reader
   wants as 10."
  (loop
    (when (psdesk-on-p)
      (psdesk-scan-keys)
      (when *psdesk-queue* (return (pop *psdesk-queue*))))
    (when (zerop (logand (mem-ref (+ +psion-wm+ #x618) :u8) #x10))
      (let ((c (mem-ref (+ +psion-wm+ #x600) :u8)))
        (return (if (= c 13) 10 c))))
    (when (psdesk-on-p) (psdesk-tick))))
