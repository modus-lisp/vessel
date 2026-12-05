;;;; nokia-desk.lisp -- a small desk on the Nokia 105's 128 x 160 screen (board nokia105), around
;;;; the REPL: glass's railway station clock, 120 pixels square at the top, the time under it in
;;;; the 8x8 font doubled, and the date.  The REPL itself stays on the console: sixteen columns
;;;; are too few for it.
;;;;
;;;; lib/serial-repl.lisp reads through %CONSOLE-READ-CHAR, which here polls the console and, while
;;;; nothing waits, runs the desk: a clock frame (its damage boxes converted to RGB565), the time
;;;; once a second, then one LCD refresh if anything changed.  Nothing runs while a form evaluates.
;;;; The console is the harness's (vessel tools/nokia/modus-nokia.py, PL011-style at #x81004000:
;;;; the phone has none), mapped low beside the SC6531E's millisecond counter.
;;;; The build defines NKDESK-FONT-BYTES (95 glyphs x 8 rows, MSB leftmost).

(defconstant +nk-sys+ #x0E500000 "VA of PA #x81000000: the counter page (+#x3000), the console (+#x4000).")

(defvar *nkdesk-on* nil)    (defvar *nkdesk-font* nil)   (defvar *nkdesk-fb* nil)
(defvar *nkdesk-clock* nil) (defvar *nkdesk-boxes* nil)  (defvar *nkdesk-last-ut* 0)
(defvar *nkdesk-frames* 0)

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
        (nkdesk-text 0 128 (format nil "~A:~A:~A" (%nkdesk-2 h) (%nkdesk-2 m) (%nkdesk-2 s))
                     #xFFFF 0 2)
        (let ((txt (format nil "~A ~D ~A ~D"
                           (nth dow '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")) d
                           (nth (- mo 1) '("Jan" "Feb" "Mar" "Apr" "May" "Jun" "Jul" "Aug"
                                           "Sep" "Oct" "Nov" "Dec"))
                           y)))
          (nkdesk-text (* 4 (- 16 (length txt))) 150 txt #xC618 0)))
      t)))

(defun nkdesk-tick ()
  "One step of the desk while the REPL waits: a clock frame, the time once a second, one refresh."
  (setq *nkdesk-boxes* '())
  (let ((drew nil))
    (when (funcall *nkdesk-clock*)
      (setq *nkdesk-frames* (+ *nkdesk-frames* 1) drew t)
      (dolist (b *nkdesk-boxes*)
        (nokia-lcd-blit *nkdesk-fb* 4 4 (first b) (second b) (third b) (fourth b))))
    (when (nkdesk-seconds) (setq drew t))
    (when drew (nokia-lcd-refresh))))

(defun %console-init ()
  "The desk: the screen on, the time from the RTC, the clock started."
  (nokia-lcd-init)
  (nokia-set-time-from-rtc)
  (setq *nkdesk-font* (coerce (nkdesk-font-bytes) 'simple-vector))
  (setq *nkdesk-fb* (psfb-make 120 120 0) *nkdesk-last-ut* 0 *nkdesk-frames* 0)
  (setq *nkdesk-clock*
        (third (multiple-value-list
                (station-clock-app *nkdesk-fb* :zone 0
                                   :damage (lambda (x0 y0 x1 y1)
                                             (push (list x0 y0 x1 y1) *nkdesk-boxes*))))))
  (setq *nkdesk-on* t)
  (nkdesk-tick)
  t)

(defun %console-read-char ()
  "A byte from the console (flag register +#x18, RXFE bit 4), the desk ticking while none waits.
   Return arrives as 13, which the REPL's line reader wants as 10."
  (loop
    (when (zerop (logand (mem-ref (+ +nk-sys+ #x4018) :u8) #x10))
      (let ((c (mem-ref (+ +nk-sys+ #x4000) :u8)))
        (return (if (= c 13) 10 c))))
    (when *nkdesk-on* (nkdesk-tick))))
