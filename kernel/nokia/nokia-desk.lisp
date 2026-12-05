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
;;;; THE KEYPAD types Lisp by T9, its dictionary COMMON-LISP's external symbols (NKDESK-CL-WORDS,
;;;; written by the build) and every word you spell in abc mode, lower case.  Key 1 is punctuation and the hyphen, as on
;;;; a phone: - + * / ' " = < > all spell 1, so MULTIPLE-VALUE-BIND and 1+ are digit strings too.
;;;;   T9   2-9 a word, its best candidate in the line; * or right: the next, left or down: the one
;;;;        before; 0 space; call deletes a digit (or a character)
;;;;   abc  multi-tap, for a name the dictionary lacks: a key again is its next letter, another key
;;;;        or right takes the letter; 1 cycles the punctuation; 0 space
;;;;   123  digits; * space; up "."; down "-"
;;;;   any  # the next mode; left soft key "(", right soft key ")"; select Enter
;;;; The word being composed is in the REPL's own line: a new candidate is sent as backspaces and
;;;; letters, which the line editor takes like any typing.  The mode and the candidate count are
;;;; drawn beside the date.  The controller latches a press in one of four slots (INT_RAW bit n,
;;;; KEY_STATUS byte n = the matrix index); the desk reads and clears them between frames.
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
        (declare (ignore y))
        ;; the date at the left, the keypad's mode at the right (NKDESK-MODE-LINE)
        (nkdesk-text 0 126 (format nil "~A ~D ~A" (nth dow '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) d
                                   (nth (- mo 1) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug"
                                                   "Sep" "Oct" "Nov" "Dec")))
                     #xC618 0))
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

;;; --- T9 ---------------------------------------------------------------------------------------------

(defvar *t9-dict* nil "Simple-vector of (NAME . DIGITS), best first.")
(defvar *t9-mode* 0 "0 T9, 1 abc (multi-tap), 2 123.")
(defvar *t9-seq* "")     (defvar *t9-cands* nil) (defvar *t9-i* 0)
(defvar *t9-shown* "")   (defvar *mt-key* nil)   (defvar *mt-i* 0)
(defvar *mt-word* "" "The word being spelt in abc mode: learnt when it ends.")

(defparameter +t9-letters+ "22233344455566677778889999")
(defparameter +t9-punct+ "-+*/'\"=<>.")
(defparameter +t9-common+
  '("defun" "let" "list" "car" "cdr" "cons" "lambda" "format" "print" "length" "mapcar" "setq"
    "setf" "if" "when" "unless" "loop" "dotimes" "dolist" "expt" "append" "reverse" "nil" "t"
    "quote" "function" "funcall" "apply" "first" "second" "rest" "nth" "and" "or" "not" "cond"
    "progn" "let*" "defvar" "defparameter" "sqrt" "max" "min" "abs" "mod" "floor" "round" "string"
    "char" "make-list" "make-array" "aref" "push" "pop" "sort" "remove" "find" "member" "assoc"
    "eq" "eql" "equal" "zerop" "1+" "1-" "+" "-" "*" "/" "=" "<" ">" "<=" ">=" "'" "\""
    "x" "y" "n" "i" "a" "b" "lst")
  "Ranked first, in this order; then shorter before longer.")

(defun %t9-char-digit (ch)
  (let ((c (char-downcase ch)))
    (cond ((char<= #\a c #\z) (char +t9-letters+ (- (char-code c) 97)))
          ((char<= #\0 c #\9) c)
          ((find c +t9-punct+) #\1)
          (t nil))))

(defun %t9-digits (name)
  (let ((d (make-string (length name))))
    (dotimes (i (length name) d)
      (let ((x (%t9-char-digit (char name i))))
        (unless x (return nil))
        (setf (char d i) x)))))

(defvar *t9-ranks* nil "+T9-COMMON+'s words -> their place.")
(defvar *t9-names* nil "Every word in the dictionary -> T.")

(defun %t9-rank (name)
  (or (gethash name *t9-ranks*) (+ 1000 (length name))))

(defun t9-add-words (names)
  "NAMES (strings) into the dictionary, kept in rank order; returns the dictionary's size.  Linear
   but for one sort: hash tables for the duplicates and the ranks, each rank computed once (a
   quadratic first cut took 50 emulated seconds for COMMON-LISP's 978 names)."
  (let ((new '()))
    (dolist (n names)
      (let ((name (string-downcase n)))
        (unless (gethash name *t9-names*)
          (let ((d (%t9-digits name)))
            (when (and d (plusp (length d)))
              (setf (gethash name *t9-names*) t)
              (push (cons (%t9-rank name) (cons name d)) new))))))
    (when new
      (let ((all (nconc (map 'list (lambda (e) (cons (%t9-rank (car e)) e)) *t9-dict*) new)))
        (setq *t9-dict* (map 'simple-vector #'cdr (sort all #'< :key #'car)))))
    (length *t9-dict*)))

(defun t9-init ()
  (setq *t9-ranks* (make-hash-table :test #'equal) *t9-names* (make-hash-table :test #'equal))
  (let ((i 0)) (dolist (w +t9-common+) (unless (gethash w *t9-ranks*) (setf (gethash w *t9-ranks*) i)) (incf i)))
  (setq *t9-dict* (vector) *t9-mode* 0 *t9-seq* "" *t9-cands* nil *t9-i* 0 *t9-shown* ""
        *mt-key* nil *mt-i* 0 *mt-word* "")
  (t9-add-words (append +t9-common+ (nkdesk-cl-words))))

(defun %t9-candidates (seq)
  "Words spelt by SEQ, best first; failing any, the starts of longer ones."
  (let ((exact '()) (longer '()) (n (length seq)))
    (loop for e across *t9-dict*
          do (let ((d (cdr e)))
               (cond ((string= d seq) (push (car e) exact))
                     ((and (> (length d) n) (string= d seq :end1 n))
                      (let ((pre (subseq (car e) 0 n)))
                        (unless (member pre longer :test #'string=) (push pre longer)))))))
    (or (nreverse exact) (nreverse longer))))

(defun %t9-emit (string)
  (dotimes (i (length string))
    (setq *nkdesk-queue* (append *nkdesk-queue* (list (char-code (char string i)))))))

(defun %t9-show (new)
  "The composed word in the line becomes NEW: backspaces over the old one, then NEW."
  (dotimes (i (length *t9-shown*)) (setq *nkdesk-queue* (append *nkdesk-queue* (list 8))))
  (%t9-emit new)
  (setq *t9-shown* new))

(defun %t9-commit ()
  (setq *t9-seq* "" *t9-cands* nil *t9-i* 0 *t9-shown* "" *mt-key* nil *mt-i* 0))

(defun %mt-take ()
  "abc mode: the letter on show is kept, and joins the word being spelt."
  (setq *mt-word* (concatenate 'string *mt-word* *t9-shown*))
  (%t9-commit))

(defun %mt-word-end ()
  "abc mode: the word spelt so far goes into the dictionary."
  (when *mt-key* (%mt-take))
  (when (plusp (length *mt-word*)) (t9-add-words (list *mt-word*)))
  (setq *mt-word* ""))

(defun %t9-show-candidate ()
  (%t9-show (if *t9-cands* (nth *t9-i* *t9-cands*) *t9-seq*)))

(defun %mt-letters (d)
  (if (char= d #\1)
      +t9-punct+
      (let ((out '()))
        (dotimes (i 26) (when (char= (char +t9-letters+ i) d) (push (code-char (+ 97 i)) out)))
        (coerce (nreverse out) 'string))))

(defun nkdesk-key (code)
  "One key's effect: characters into the REPL's queue, the T9 state, the mode."
  (when (and (= *t9-mode* 1) (not (and (<= #x31 code #x39))) (not (member code '(#x07 #x2a #x01))))
    (%mt-word-end))                                      ; anything but a letter key ends the word
  (let ((d (and (<= #x30 code #x39) (code-char code))))
    (cond
      ((= code #x08) (%t9-commit) (%t9-emit "("))
      ((= code #x09) (%t9-commit) (%t9-emit ")"))
      ((= code #x0d) (%t9-commit) (%t9-emit (string (code-char 10))))
      ((= code #x23) (%t9-commit) (setq *t9-mode* (mod (+ *t9-mode* 1) 3)))
      ((= code #x01)                                     ; call: delete
       (cond ((and (= *t9-mode* 0) (plusp (length *t9-seq*)))
              (setq *t9-seq* (subseq *t9-seq* 0 (- (length *t9-seq*) 1))
                    *t9-cands* (and (plusp (length *t9-seq*)) (%t9-candidates *t9-seq*)) *t9-i* 0)
              (%t9-show (if (plusp (length *t9-seq*)) (or (first *t9-cands*) *t9-seq*) ""))
              (when (zerop (length *t9-seq*)) (%t9-commit)))
             (t (%t9-commit) (setq *nkdesk-queue* (append *nkdesk-queue* (list 8))))))
      ((= *t9-mode* 0)                                   ; T9
       (cond ((and d (char/= d #\0))
              (setq *t9-seq* (concatenate 'string *t9-seq* (string d))
                    *t9-cands* (%t9-candidates *t9-seq*) *t9-i* 0)
              (%t9-show-candidate))
             ((eql d #\0) (%t9-commit) (%t9-emit " "))
             ((and (member code '(#x2a #x07 #x04)) *t9-cands*)       ; * right up: next
              (setq *t9-i* (mod (+ *t9-i* 1) (length *t9-cands*))) (%t9-show-candidate))
             ((and (member code '(#x06 #x05)) *t9-cands*)            ; left down: before
              (setq *t9-i* (mod (- *t9-i* 1) (length *t9-cands*))) (%t9-show-candidate))))
      ((= *t9-mode* 1)                                   ; abc, multi-tap
       (cond ((and d (char/= d #\0))
              (if (eql d *mt-key*)
                  (let ((letters (%mt-letters d)))
                    (setq *mt-i* (mod (+ *mt-i* 1) (length letters)))
                    (%t9-show (string (char letters *mt-i*))))
                  (progn (when *mt-key* (%mt-take))
                         (setq *t9-shown* "" *mt-key* d *mt-i* 0)
                         (%t9-show (string (char (%mt-letters d) 0))))))
             ((eql d #\0) (%t9-commit) (%t9-emit " "))
             ((member code '(#x07 #x2a)) (when *mt-key* (%mt-take)))))  ; right *: take the letter
      (t                                                 ; 123
       (cond (d (%t9-emit (string d)))
             ((= code #x2a) (%t9-emit " "))
             ((= code #x04) (%t9-emit "."))
             ((= code #x05) (%t9-emit "-"))))))
  (nkdesk-mode-line))

(defun nkdesk-mode-line ()
  "Beside the date: the mode, and in T9 which candidate of how many."
  (let ((txt (case *t9-mode*
               (0 (if *t9-cands* (format nil "T9 ~D/~D" (+ *t9-i* 1) (length *t9-cands*)) "    T9"))
               (1 "   abc")
               (t "   123"))))
    (nkdesk-text (* 8 (- 16 (max 6 (length txt)))) 126
                 (concatenate 'string (make-string (max 0 (- 6 (length txt))) :initial-element #\Space) txt)
                 #xFFE0 0)
    (setq *nkdesk-dirty* t)))

(defun nkdesk-scan-keys ()
  "Each latched key-down, in slot order, queued as its character; every latched event cleared."
  (let ((raw (logand (mem-ref (+ +nk-kpd+ 8) :u16) #xFF)))
    (unless (zerop raw)
      (dotimes (slot 4)
        (when (logbitp slot raw)
          (let* ((b (mem-ref (+ +nk-kpd+ #x2C slot) :u8))
                 (i (+ (* 5 (logand b 7)) (logand (ash b -4) 7)))
                 (code (and (< i 24) (nth i +nkdesk-keymap+))))
            (when (and code (plusp code)) (nkdesk-key code)))))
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
  (t9-init)
  (nkdesk-mode-line)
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
      (when *nkdesk-queue*
        (let ((c (pop *nkdesk-queue*)))
          (return c))))
    (when (zerop (logand (mem-ref (+ +nk-sys+ #x4018) :u8) #x10))
      (let ((c (mem-ref (+ +nk-sys+ #x4000) :u8)))
        (return (if (= c 13) 10 c))))
    (when *nkdesk-on* (nkdesk-tick))))
