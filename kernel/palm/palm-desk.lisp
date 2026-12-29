;;;; palm-desk.lisp -- a handheld's desk on the Palm Tungsten|E2 (board palmte2): a launcher and
;;;; small applications under the pen, around the serial REPL.
;;;;
;;;;   y  0..21   the title: the application's name on a tab (tap it: home), the time at the right
;;;;      22..319 the application
;;;;
;;;; Home is a grid of icons; the pen opens one, so does the 5-way (move, centre).  The application
;;;; buttons open Date (calendar), Memo (notes), Calc (tasks) and Lisp (contacts).
;;;;   Clock      glass's railway station clock, the time and the date
;;;;   Date       the month, today marked; the arrows or the 5-way turn it
;;;;   Memo       notes, typed on the pop-up keyboard (in RAM: gone at a reset)
;;;;   Calc       a four-function calculator in exact rationals
;;;;   Sketch     ink under the pen
;;;;   Lisp       a REPL: the transcript, the line, the keyboard with a symbol layer
;;;;   Prefs      the date and the time, set by hand; when to turn itself off; the pen's calibration; back to Palm OS
;;;;   Info       the machine: RAM, the pen's chip, the battery, the uptime
;;;;   Digitizer  two targets to tap: the pen's calibration (kernel/palm/palm-input.lisp PM-CAL)
;;;;
;;;; THE SCREEN is drawn where the LCD controller reads it (kernel/palm/palm-screen.lisp): no second
;;;; buffer, so a picture is drawn once and then only what changes.  Text is IosevkaTerm (glass's
;;;; face), rasterised on the build machine into two KFNT atlases (vessel host/kindle/make-font.lisp:
;;;; a cell a glyph, 0..255 coverage), blended between ink and paper through a 16-step palette.
;;;; THE REPL: the build sets the compiler's write-char-serial hook, so every WRITE-CHAR-SERIAL
;;;; reaches %CONSOLE-WRITE-CHAR -- the serial port always, the Lisp application's transcript too
;;;; while it is open; lib/serial-repl.lisp reads through %CONSOLE-READ-CHAR, which runs the desk
;;;; (the buttons, the pen, the application's tick) while no byte waits on FFUART.  Nothing runs
;;;; while a form evaluates.  The build defines PD-FONT-HEX and PD-BIG-FONT-HEX.

(defstruct (pd-font (:constructor %make-pd-font)) cw ch data)
(defstruct (pd-app (:constructor make-pd-app (name icon open &key event tick close)))
  name icon open event tick close)

(defvar *pd-on* nil)        (defvar *pd-font* nil)     (defvar *pd-big* nil)
(defvar *pd-app* nil)       (defvar *pd-apps* '())     (defvar *pd-buttons* '())
(defvar *pd-pressed* nil)   (defvar *pd-pen* nil)      (defvar *pd-keys* 0)
(defvar *pd-last-ut* -1)    (defvar *pd-pals* '())     (defvar *pd-tab-w* 0)
(defvar *pd-home-sel* 0)    (defvar *pd-boot-ut* 0)    (defvar *pd-ticks* 0)
(defvar *pd-home* nil)      (defvar *pd-minute* -1) (defvar *pd-second* -1)
(defvar *pd-pad* nil)          ; the pad rather than the keyboard
(defvar *pd-pad-shown* nil)    ; on the screen now (PD-OPEN forgets it): the writing pad's state
(defvar *pd-pad-box* nil)      ; :letters or :digits while a stroke is being written
(defvar *pd-pad-pts* '())      ; that stroke, newest first
(defvar *pd-pad-shift* nil)    ; the next letter upper case
(defvar *pd-pad-help* nil)     ; the alphabet shown over the text
(defvar *pd-text-redraw* nil)  ; the application's text, drawn again (after the alphabet)
;; colours, RGB565 (PD-INIT sets them: a DEFVAR's initform is not run before the desk may be)
(defvar *pd-paper* 0) (defvar *pd-ink* 0) (defvar *pd-accent* 0) (defvar *pd-red* 0)
(defvar *pd-grey* 0)  (defvar *pd-light* 0) (defvar *pd-white* 0)

;;; ---- drawing ---------------------------------------------------------------------------------

(defun pd-fill (x y w h c)
  "The rectangle X Y W H in RGB565 C, clipped to the screen."
  (let ((x0 (max 0 x)) (y0 (max 0 y)) (x1 (min +ip-w+ (+ x w))) (y1 (min +ip-h+ (+ y h))))
    (declare (fixnum x0 y0 x1 y1))
    (loop for yy fixnum from y0 below y1
          do (let ((a (+ +ip-fb+ (* 2 (+ (* yy +ip-w+) x0)))))
               (declare (fixnum a))
               (loop repeat (- x1 x0) do (setf (mem-ref a :u16) c) (incf a 2))))))

(defun pd-px (x y c)
  (when (and (>= x 0) (>= y 0) (< x +ip-w+) (< y +ip-h+))
    (setf (mem-ref (+ +ip-fb+ (* 2 (+ (* y +ip-w+) x))) :u16) c)))

(defun pd-frame (x y w h c &optional (th 1))
  (pd-fill x y w th c) (pd-fill x (- (+ y h) th) w th c)
  (pd-fill x y th h c) (pd-fill (- (+ x w) th) y th h c))

(defun pd-rrect (x y w h c)
  "A filled rectangle, its corners rounded by 2 pixels."
  (pd-fill (+ x 2) y (- w 4) 1 c) (pd-fill (+ x 1) (+ y 1) (- w 2) 1 c)
  (pd-fill x (+ y 2) w (- h 4) c)
  (pd-fill (+ x 1) (- (+ y h) 2) (- w 2) 1 c) (pd-fill (+ x 2) (- (+ y h) 1) (- w 4) 1 c))

(defun pd-isqrt (n)
  (if (<= n 0) 0
      (let ((x n))
        (loop (let ((y (floor (+ x (floor n x)) 2)))
                (when (>= y x) (return x))
                (setq x y))))))

(defun pd-disc (cx cy r c)
  (loop for dy from (- r) to r
        do (let ((dx (pd-isqrt (- (* r r) (* dy dy)))))
             (pd-fill (- cx dx) (+ cy dy) (+ 1 (* 2 dx)) 1 c))))

(defun pd-line (x0 y0 x1 y1 c &optional (th 2))
  "From X0 Y0 to X1 Y1, TH pixels thick (Bresenham, a TH-square a step)."
  (let* ((dx (abs (- x1 x0))) (dy (- (abs (- y1 y0))))
         (sx (if (< x0 x1) 1 -1)) (sy (if (< y0 y1) 1 -1))
         (err (+ dx dy)) (x x0) (y y0) (h (floor th 2)))
    (loop
      (pd-fill (- x h) (- y h) th th c)
      (when (and (= x x1) (= y y1)) (return))
      (let ((e2 (* 2 err)))
        (when (>= e2 dy) (incf err dy) (incf x sx))
        (when (<= e2 dx) (incf err dx) (incf y sy))))))

;;; ---- text ------------------------------------------------------------------------------------

(defun pd-hex-bytes (hex)
  (let ((v (make-array (floor (length hex) 2) :element-type '(unsigned-byte 8))))
    (flet ((nib (c) (let ((k (char-code c))) (if (< k 65) (- k 48) (- k 55)))))
      (dotimes (i (length v) v)
        (setf (aref v i) (+ (* 16 (nib (char hex (* 2 i)))) (nib (char hex (1+ (* 2 i))))))))))

(defun pd-make-font (hex)
  "A KFNT atlas from its bytes as hex: cell W H, then 95 cells of coverage from code 32."
  (let ((v (pd-hex-bytes hex)))
    (%make-pd-font :cw (+ (aref v 4) (* 256 (aref v 5))) :ch (+ (aref v 6) (* 256 (aref v 7)))
                   :data v)))

(defun pd-mix (bg fg k)
  "RGB565 BG to FG by K sixteenths... K of 15."
  (flet ((ch (shift bits)
           (let ((a (logand (ash bg (- shift)) bits)) (b (logand (ash fg (- shift)) bits)))
             (ash (+ a (floor (* (- b a) k) 15)) shift))))
    (logior (ch 11 31) (ch 5 63) (ch 0 31))))

(defun pd-pal (fg bg)
  "Sixteen RGB565 steps from BG to FG, made once a pair."
  (let ((row (assoc fg *pd-pals*)))
    (unless row (setq row (list fg)) (push row *pd-pals*))
    (or (cdr (assoc bg (cdr row)))
        (let ((v (make-array 16)))
          (dotimes (k 16) (setf (svref v k) (pd-mix bg fg k)))
          (push (cons bg v) (cdr row))
          v))))

(defun pd-glyph (f x y code pal)
  (let* ((cw (pd-font-cw f)) (ch (pd-font-ch f)) (data (pd-font-data f))
         (i (- code 32)) (i (if (and (>= i 0) (< i 95)) i 0))
         (off (+ 14 (* i cw ch))))
    (declare (fixnum cw ch off))
    (when (and (>= x 0) (>= y 0) (<= (+ x cw) +ip-w+) (<= (+ y ch) +ip-h+))
      (dotimes (r ch)
        (let ((a (+ +ip-fb+ (* 2 (+ (* (+ y r) +ip-w+) x)))) (s (+ off (* r cw))))
          (declare (fixnum a s))
          (dotimes (c cw)
            (setf (mem-ref a :u16) (svref pal (ash (aref data s) -4)))
            (incf a 2) (incf s)))))))

(defun pd-text (x y string &key (fg *pd-ink*) (bg *pd-paper*) big)
  "STRING with its cells' top left at X Y; the X past it."
  (let ((f (if big *pd-big* *pd-font*)) (pal (pd-pal fg bg)))
    (dotimes (i (length string))
      (pd-glyph f x y (char-code (char string i)) pal)
      (incf x (pd-font-cw f)))
    x))

(defun pd-text-w (string &optional big) (* (length string) (pd-font-cw (if big *pd-big* *pd-font*))))
(defun pd-line-h (&optional big) (pd-font-ch (if big *pd-big* *pd-font*)))

(defun pd-text-c (x w y string &rest keys)
  "STRING centred in the W pixels from X."
  (apply #'pd-text (+ x (floor (- w (pd-text-w string (getf keys :big))) 2)) y string keys))

(defun %pd-2 (n) (if (< n 10) (format nil "0~D" n) (format nil "~D" n)))

;;; ---- buttons ---------------------------------------------------------------------------------

(defun pd-draw-button (b &optional pressed)
  (destructuring-bind (x y w h label fn &optional style kind) b
    (declare (ignore fn kind))
    (let ((solid (or pressed (eq style :solid))))
      (if (eq style :flat)
          (pd-fill x y w h (if pressed *pd-light* *pd-paper*))
          (progn (pd-rrect x y w h (if solid *pd-accent* *pd-ink*))
                 (unless solid (pd-rrect (+ x 1) (+ y 1) (- w 2) (- h 2) *pd-white*))))
      (when (plusp (length label))
        (let ((ty (+ y (floor (- h (pd-line-h)) 2)))
              (fg (if solid *pd-white* *pd-ink*))
              (bg (cond (solid *pd-accent*) ((eq style :flat) (if pressed *pd-light* *pd-paper*))
                        (t *pd-white*))))
          (if (eq style :flat)                     ; a list's row: its text from the left
              (pd-text (+ x 6) ty label :fg fg :bg bg)
              (pd-text-c x w ty label :fg fg :bg bg)))))))

(defun pd-button (x y w h label fn &optional style)
  "A button, drawn and registered: FN when the pen lifts inside it."
  (let ((b (list x y w h label fn style)))
    (push b *pd-buttons*)
    (pd-draw-button b)
    b))

(defun pd-in (b x y)
  (destructuring-bind (bx by bw bh &rest r) b
    (declare (ignore r))
    (and (>= x bx) (< x (+ bx bw)) (>= y by) (< y (+ by bh)))))

;;; ---- the title, the screen -------------------------------------------------------------------

(defun pd-clear () (pd-fill 0 22 +ip-w+ (- +ip-h+ 22) *pd-paper*))

(defun pd-title-time ()
  (multiple-value-bind (s m h) (decode-universal-time (get-universal-time) 0)
    (declare (ignore s))
    (let ((txt (format nil "~A:~A" (%pd-2 h) (%pd-2 m))))
      (pd-text (- +ip-w+ (pd-text-w txt) 4) 0 txt))))

(defun pd-title (name)
  (pd-fill 0 0 +ip-w+ 22 *pd-paper*)
  (setq *pd-tab-w* (+ 16 (pd-text-w name)))
  (pd-rrect 0 0 *pd-tab-w* 24 *pd-accent*)
  (pd-fill 0 20 +ip-w+ 2 *pd-accent*)
  (pd-text 8 0 name :fg *pd-white* :bg *pd-accent*)
  (pd-title-time))

(defun pd-open (app)
  "APP on the screen: the last one closed, the buttons dropped, the title, APP's own picture."
  (when (and *pd-app* (pd-app-close *pd-app*)) (funcall (pd-app-close *pd-app*)))
  (setq *pd-app* app *pd-buttons* '() *pd-pressed* nil *pd-pad-shown* nil *pd-pad-box* nil
        *pd-pad-help* nil *pd-text-redraw* nil *pd-kbd-sink* nil)
  (pd-title (pd-app-name app))
  (pd-clear)
  (funcall (pd-app-open app)))

(defun pd-find-app (name)
  (if (member name '("Home" "Modus") :test #'string=) *pd-home* (find name *pd-apps* :key #'pd-app-name :test #'string=)))
(defun pd-go (name) (pd-open (pd-find-app name)))

;;; ---- home ------------------------------------------------------------------------------------

(defun pd-home-cell (i) (values (* 80 (mod i 4)) (+ 26 (* 98 (floor i 4)))))

(defun pd-home-draw-cell (i)
  (multiple-value-bind (x y) (pd-home-cell i)
    (let ((app (nth i *pd-apps*)) (bg (if (= i *pd-home-sel*) *pd-light* *pd-paper*)))
      (pd-fill (+ x 2) y 76 94 bg)
      (funcall (pd-app-icon app) (+ x 16) (+ y 8))
      (pd-text-c x 80 (+ y 64) (pd-app-name app) :bg bg))))

(defun pd-home-open ()
  (dotimes (i (length *pd-apps*))
    (pd-home-draw-cell i)
    (let ((i i))
      (multiple-value-bind (x y) (pd-home-cell i)
        (push (list x y 80 96 "" (lambda () (pd-open (nth i *pd-apps*))) :invisible) *pd-buttons*)))))

(defun pd-home-event (ev)
  (when (eq (first ev) :key)
    (let ((old *pd-home-sel*) (n (length *pd-apps*)))
      (case (second ev)
        (19 (setq *pd-home-sel* (mod (1- old) n)))          ; the 5-way (palm-input.lisp's bits)
        (20 (setq *pd-home-sel* (mod (1+ old) n)))
        (22 (setq *pd-home-sel* (mod (- old 4) n)))
        (21 (setq *pd-home-sel* (mod (+ old 4) n)))
        (14 (pd-open (nth old *pd-apps*)) (return-from pd-home-event t)))
      (unless (= old *pd-home-sel*) (pd-home-draw-cell old) (pd-home-draw-cell *pd-home-sel*))
      t)))

;;; ---- icons: 48 x 48 at X Y -------------------------------------------------------------------

(defun pd-icon-clock (x y)
  (pd-disc (+ x 24) (+ y 24) 23 *pd-ink*) (pd-disc (+ x 24) (+ y 24) 20 *pd-white*)
  (dotimes (k 12)
    (let ((dx (svref #(0 9 16 18 16 9 0 -9 -16 -18 -16 -9) k))
          (dy (svref #(-18 -16 -9 0 9 16 18 16 9 0 -9 -16) k)))
      (pd-fill (+ x 23 dx) (+ y 23 dy) 2 2 *pd-ink*)))
  (pd-line (+ x 24) (+ y 24) (+ x 24) (+ y 10) *pd-ink* 3)
  (pd-line (+ x 24) (+ y 24) (+ x 34) (+ y 28) *pd-ink* 3)
  (pd-line (+ x 24) (+ y 30) (+ x 24) (+ y 8) *pd-red* 1)
  (pd-disc (+ x 24) (+ y 8) 3 *pd-red*))

(defun pd-icon-date (x y)
  (pd-rrect (+ x 4) (+ y 4) 40 40 *pd-ink*) (pd-fill (+ x 5) (+ y 15) 38 28 *pd-white*)
  (pd-fill (+ x 5) (+ y 5) 38 10 *pd-red*)
  (pd-text-c (+ x 4) 40 (+ y 19) "31" :bg *pd-white*))

(defun pd-icon-memo (x y)
  (pd-fill (+ x 8) (+ y 2) 32 44 *pd-ink*) (pd-fill (+ x 9) (+ y 3) 30 42 #xFFF0)
  (dotimes (k 6) (pd-fill (+ x 13) (+ y 10 (* 6 k)) 22 1 *pd-grey*))
  (pd-line (+ x 30) (+ y 38) (+ x 44) (+ y 14) *pd-accent* 3))

(defun pd-icon-calc (x y)
  (pd-rrect (+ x 8) (+ y 2) 32 44 *pd-ink*) (pd-fill (+ x 12) (+ y 6) 24 9 #x9F33)
  (dotimes (r 3) (dotimes (c 3) (pd-fill (+ x 12 (* 9 c)) (+ y 19 (* 8 r)) 6 5 *pd-white*)))
  nil)

(defun pd-icon-sketch (x y)
  (pd-frame (+ x 4) (+ y 6) 40 36 *pd-ink*) (pd-fill (+ x 5) (+ y 7) 38 34 *pd-white*)
  (pd-line (+ x 9) (+ y 34) (+ x 18) (+ y 14) *pd-red* 2)
  (pd-line (+ x 18) (+ y 14) (+ x 26) (+ y 30) *pd-red* 2)
  (pd-line (+ x 26) (+ y 30) (+ x 38) (+ y 12) *pd-red* 2))

(defun pd-icon-lisp (x y)
  (pd-rrect (+ x 2) (+ y 4) 44 40 *pd-accent*)
  (pd-text-c (+ x 2) 44 (+ y 6) "()" :fg *pd-white* :bg *pd-accent* :big t))

(defun pd-icon-prefs (x y)
  (dotimes (k 3)
    (pd-fill (+ x 6) (+ y 10 (* 14 k)) 36 3 *pd-grey*)
    (pd-disc (+ x (svref #(14 32 22) k)) (+ y 11 (* 14 k)) 5 *pd-accent*)))

(defun pd-icon-info (x y)
  (pd-disc (+ x 24) (+ y 24) 21 *pd-accent*)
  (pd-fill (+ x 22) (+ y 21) 5 15 *pd-white*) (pd-fill (+ x 22) (+ y 12) 5 5 *pd-white*))

(defun pd-icon-digitizer (x y)
  (pd-disc (+ x 24) (+ y 24) 18 *pd-red*) (pd-disc (+ x 24) (+ y 24) 15 *pd-white*)
  (pd-disc (+ x 24) (+ y 24) 9 *pd-red*) (pd-disc (+ x 24) (+ y 24) 6 *pd-white*)
  (pd-fill (+ x 4) (+ y 23) 40 2 *pd-ink*) (pd-fill (+ x 23) (+ y 4) 2 40 *pd-ink*))

(defun pd-icon-usb (x y)
  (pd-fill (+ x 22) (+ y 8) 4 34 *pd-ink*)
  (pd-disc (+ x 24) (+ y 40) 5 *pd-ink*)
  (pd-line (+ x 24) (+ y 30) (+ x 12) (+ y 20) *pd-ink* 3) (pd-fill (+ x 9) (+ y 15) 7 7 *pd-accent*)
  (pd-line (+ x 24) (+ y 24) (+ x 36) (+ y 16) *pd-ink* 3) (pd-disc (+ x 36) (+ y 15) 4 *pd-accent*)
  (pd-fill (+ x 19) (+ y 3) 10 6 *pd-ink*))

;;; ---- Clock -----------------------------------------------------------------------------------

(defvar *pd-clock* nil) (defvar *pd-clock-fb* nil) (defvar *pd-clock-boxes* '())
(defconstant +pd-clock-size+ 220 "The clock's side when the heap has room for it.")
(defvar *pd-clock-at* '(50 28) "Where the clock's frame buffer goes on the screen: X Y.")
(defvar *pd-clock-free* nil "What PD-HEAP-FREE said when the Clock last opened (for the REPL).")
(defconstant +pd-clock-reserve+ 32768 "Heap the Clock leaves for its drawing, beyond its buffers.")
(defvar *pd-heap-sink* nil)

(defun pd-clock-side ()
  "The clock's side in pixels: +PD-CLOCK-SIZE+, or less when the heap is small.  The station clock
keeps two frame buffers of the side squared, 4 bytes a pixel (its own and BASE), and with a payload
loaded (the Signer's crypto) a semispace is a few hundred KB -- 220 px is 387 KB, which never fit:
the Clock stopped the Palm with \"heap exhausted\".  So the side is what the heap has free once
collected (PD-HEAP-FREE), not what the semispace is: what is live differs by card and by app."
  (let ((free (pd-heap-free)))
    (setq *pd-clock-free* free)
    (if (and (integerp free) (plusp free))
        ;; both buffers (8 bytes a pixel) and +PD-CLOCK-RESERVE+ for the drawing; the semispace
        ;; alone was not enough to go on: a card's sketch (live from boot) left the Palm 15 KB
        ;; short of what QEMU's blank card had, and 142 px hung there
        (max 64 (min +pd-clock-size+
                     (* 2 (floor (isqrt (floor (max 0 (- free +pd-clock-reserve+)) 8)) 2))))
        96)))

(defun pd-heap-free ()
  "Bytes free in the heap just after a collection: small vectors made (at most a semispace's worth)
   until the collection count moves, then the allocation limit less the pointer.  NIL if no
   collection came."
  (let ((g0 (mem-ref #x10000060 :u16)))
    (dotimes (i 4000 nil)
      (setq *pd-heap-sink* (make-array 248 :element-type '(unsigned-byte 8)))
      (unless (= g0 (mem-ref #x10000060 :u16))
        (setq *pd-heap-sink* nil)
        (return (- (get-alloc-limit) (get-alloc-ptr)))))))

(defun pd-clock-open ()
  (setq *station-clock-bg* #xF7F5F0)
  (let* ((side (pd-clock-side)) (pad (floor (- +pd-clock-size+ side) 2)))
    (setq *pd-clock-at* (list (+ 50 pad) (+ 28 pad))
          *pd-clock-fb* (psfb-make side side #xF7F5F0) *pd-clock-boxes* '()))
  (setq *pd-clock*
        (third (multiple-value-list
                (station-clock-app *pd-clock-fb* :zone 0 :lean t
                                   :damage (lambda (x0 y0 x1 y1)
                                             (push (list x0 y0 x1 y1) *pd-clock-boxes*))))))
  (setq *pd-last-ut* -1))

(defun pd-clock-tick ()
  (setq *pd-clock-boxes* '())
  (when (funcall *pd-clock*)
    (dolist (b *pd-clock-boxes*)
      (iphone-lcd-blit *pd-clock-fb* (first *pd-clock-at*) (second *pd-clock-at*) (first b) (second b) (third b) (fourth b))))
  (let ((ut (get-universal-time)))
    (unless (eql ut *pd-last-ut*)
      (setq *pd-last-ut* ut)
      (multiple-value-bind (s m h d mo y dow) (decode-universal-time ut 0)
        (pd-text-c 0 +ip-w+ 252 (format nil "~A:~A:~A" (%pd-2 h) (%pd-2 m) (%pd-2 s)) :big t)
        (pd-text-c 0 +ip-w+ 292 (format nil "~A ~D ~A ~D"
                                        (svref #("Monday" "Tuesday" "Wednesday" "Thursday" "Friday"
                                                 "Saturday" "Sunday") dow)
                                        d (pd-month-name mo) y))))))

(defun pd-clock-close () (setq *pd-clock* nil *pd-clock-fb* nil))

;;; ---- Date ------------------------------------------------------------------------------------

(defvar *pd-date-y* 2026) (defvar *pd-date-m* 1)

(defun pd-month-name (m)
  (svref #("January" "February" "March" "April" "May" "June" "July" "August" "September"
           "October" "November" "December") (1- m)))

(defun pd-month-days (m y)
  (if (= m 2)
      (if (and (zerop (mod y 4)) (or (plusp (mod y 100)) (zerop (mod y 400)))) 29 28)
      (svref #(31 28 31 30 31 30 31 31 30 31 30 31) (1- m))))

(defun pd-date-open ()
  (multiple-value-bind (s mi h d mo y) (decode-universal-time (get-universal-time) 0)
    (declare (ignore s mi h d))
    (setq *pd-date-y* y *pd-date-m* mo))
  (pd-button 4 26 40 30 "<" (lambda () (pd-date-turn -1)))
  (pd-button 276 26 40 30 ">" (lambda () (pd-date-turn 1)))
  (pd-date-draw))

(defun pd-date-turn (k)
  (let ((m (+ *pd-date-m* k)))
    (cond ((< m 1) (setq m 12) (decf *pd-date-y*))
          ((> m 12) (setq m 1) (incf *pd-date-y*)))
    (setq *pd-date-m* m))
  (pd-date-draw))

(defun pd-date-draw ()
  (pd-fill 46 26 228 30 *pd-paper*)
  (pd-text-c 0 +ip-w+ 30 (format nil "~A ~D" (pd-month-name *pd-date-m*) *pd-date-y*))
  (pd-fill 0 60 +ip-w+ 260 *pd-paper*)
  (dotimes (k 7) (pd-text-c (+ 6 (* 44 k)) 44 64 (svref #("Mo" "Tu" "We" "Th" "Fr" "Sa" "Su") k)
                            :fg (if (>= k 5) *pd-red* *pd-ink*)))
  (pd-fill 6 86 308 1 *pd-grey*)
  (multiple-value-bind (s mi h today tm ty) (decode-universal-time (get-universal-time) 0)
    (declare (ignore s mi h))
    (let ((first-dow (nth 6 (multiple-value-list
                             (decode-universal-time
                              (encode-universal-time 0 0 12 1 *pd-date-m* *pd-date-y* 0) 0)))))
      (dotimes (d (pd-month-days *pd-date-m* *pd-date-y*))
        (let* ((cell (+ d first-dow)) (x (+ 6 (* 44 (mod cell 7)))) (y (+ 92 (* 36 (floor cell 7))))
               (now (and (= (1+ d) today) (= tm *pd-date-m*) (= ty *pd-date-y*))))
          (when now (pd-rrect (+ x 4) (+ y 2) 36 28 *pd-accent*))
          (pd-text-c x 44 (+ y 6) (format nil "~D" (1+ d))
                     :fg (if now *pd-white* *pd-ink*) :bg (if now *pd-accent* *pd-paper*)))))))

(defun pd-date-event (ev)
  (when (eq (first ev) :key)
    (case (second ev)
      ((19 22) (pd-date-turn -1) t)                       ; left, up
      ((20 21) (pd-date-turn 1) t))))

;;; ---- the keyboard ----------------------------------------------------------------------------

(defvar *pd-kbd-layer* 0)   ; 0 lower, 1 upper, 2 symbols
(defvar *pd-kbd-sink* nil)  ; (lambda (char-or-keyword))
(defconstant +pd-kbd-y+ 190)

(defparameter +pd-kbd-rows+
  #(#("1234567890" "qwertyuiop" "asdfghjkl'" "^zxcvbnm.<")
    #("1234567890" "QWERTYUIOP" "ASDFGHJKL\"" "^ZXCVBNM,<")
    #("!@#$%&*+-=" "()[]{}<>/\\" "'\"`,;:?|~_" "^.:;#'`!?<"))
  "Each layer's four rows of ten: ^ shifts, < deletes (the last row's ends).")

(defun pd-kbd-key (ch)
  (cond ((and (eql ch #\^)) (setq *pd-kbd-layer* (if (= *pd-kbd-layer* 0) 1 0)) (pd-kbd-draw))
        (t (funcall *pd-kbd-sink* ch)
           (when (= *pd-kbd-layer* 1) (setq *pd-kbd-layer* 0) (pd-kbd-draw)))))

(defun pd-kbd-draw ()
  "The keyboard at the screen's foot, its keys registered (the old ones dropped)."
  (setq *pd-buttons* (remove :key *pd-buttons* :key (lambda (b) (nth 7 b))))
  (pd-fill 0 (- +pd-kbd-y+ 2) +ip-w+ (- +ip-h+ +pd-kbd-y+ -2) *pd-grey*)
  (let ((rows (svref +pd-kbd-rows+ *pd-kbd-layer*)))
    (flet ((key (x y w label action)
             (let ((b (list x y w 25 label action nil :key)))
               (push b *pd-buttons*) (pd-draw-button b))))
      (dotimes (r 4)
        (let ((row (svref rows r)))
          (dotimes (c 10)
            (let* ((ch (char row c))
                   (special (and (= r 3) (or (= c 0) (= c 9))))
                   (label (cond ((not special) (string ch)) ((= c 0) "Sh") (t "Del")))
                   (ch ch))
              (key (+ 1 (* 32 c)) (+ +pd-kbd-y+ (* 26 r)) 30 label
                   (if (and special (= c 9))
                       (lambda () (funcall *pd-kbd-sink* :delete))
                       (lambda () (pd-kbd-key ch))))))))
      (let ((y (+ +pd-kbd-y+ 104)))
        (key 1 y 62 (if (= *pd-kbd-layer* 2) "abc" "sym")
             (lambda () (setq *pd-kbd-layer* (if (= *pd-kbd-layer* 2) 0 2)) (pd-kbd-draw)))
        (key 65 y 30 "(" (lambda () (funcall *pd-kbd-sink* #\()))
        (key 97 y 30 ")" (lambda () (funcall *pd-kbd-sink* #\))))
        (key 129 y 40 "Pen" (lambda () (setq *pd-pad* t) (pd-pad-draw)))
        (key 171 y 84 "space" (lambda () (funcall *pd-kbd-sink* #\Space)))
        (key 257 y 62 "Enter" (lambda () (funcall *pd-kbd-sink* :enter)))))))

;;; ---- the writing pad (palm-ink.lisp) --------------------------------------------------------
;;; In place of the keyboard: two boxes, letters on the left and digits on the right, one stroke a
;;; character.  The keyboard's Pen key brings it; its Keys button goes back.  *PD-PAD* remembers the
;;; choice.

(defconstant +pd-pad-y+ 190)
(defconstant +pd-pad-h+ 100)
(defconstant +pd-pad-split+ 206)

(defun pd-pad-box-at (x y)
  (when (and (>= y +pd-pad-y+) (< y (+ +pd-pad-y+ +pd-pad-h+)))
    (if (< x +pd-pad-split+) :letters :digits)))

(defun pd-pad-clear-box (box)
  (multiple-value-bind (x w) (if (eq box :letters)
                                 (values 2 (- +pd-pad-split+ 4))
                                 (values (+ +pd-pad-split+ 1) (- +ip-w+ +pd-pad-split+ 3)))
    (pd-fill x +pd-pad-y+ w +pd-pad-h+ *pd-white*)
    (pd-fill (+ x 6) (+ +pd-pad-y+ (- +pd-pad-h+ 26)) (- w 12) 1 *pd-light*)   ; the writing line
    (pd-text (+ x 4) +pd-pad-y+ (if (eq box :letters) (if *pd-pad-shift* "ABC" "abc") "123")
             :fg *pd-grey* :bg *pd-white*)))

(defun pd-pad-said (what)
  "WHAT (the last character or gesture) in the pad's foot."
  (pd-fill 166 (+ +pd-pad-y+ +pd-pad-h+ 4) 44 24 *pd-grey*)
  (pd-text-c 166 44 (+ +pd-pad-y+ +pd-pad-h+ 6) what :fg *pd-white* :bg *pd-grey*))

(defun pd-pad-draw ()
  (setq *pd-buttons* (remove :key *pd-buttons* :key (lambda (b) (nth 7 b))))
  (pd-fill 0 (- +pd-pad-y+ 2) +ip-w+ (- +ip-h+ +pd-pad-y+ -2) *pd-grey*)
  (pd-pad-clear-box :letters) (pd-pad-clear-box :digits)
  (setq *pd-pad-shown* t *pd-pad-box* nil *pd-pad-pts* '())
  (flet ((key (x w label action)
           (let ((b (list x (+ +pd-pad-y+ +pd-pad-h+ 3) w 26 label action nil :key)))
             (push b *pd-buttons*) (pd-draw-button b))))
    (key 1 62 "Keys" (lambda () (setq *pd-pad* nil *pd-pad-shown* nil) (pd-kbd-draw)))
    (key 65 30 "(" (lambda () (funcall *pd-kbd-sink* #\()))
    (key 97 30 ")" (lambda () (funcall *pd-kbd-sink* #\))))
    (key 129 36 "'" (lambda () (funcall *pd-kbd-sink* #\')))
    (key 211 44 "?" #'pd-pad-help)
    (key 257 62 "Enter" (lambda () (funcall *pd-kbd-sink* :enter))))
  (pd-pad-said ""))

(defparameter +pd-pad-gestures+
  '(("spc" (0 5) (10 5)) ("del" (10 5) (0 5)) ("sh" (5 10) (5 0)) ("tap" (5 5))))

(defun pd-pad-help ()
  "The alphabet over the text: each character's stroke, a red dot where the pen goes down; any tap
puts the text back."
  (setq *pd-pad-help* t)
  (pd-fill 0 22 +ip-w+ (- +pd-pad-y+ 24) *pd-white*)
  (let ((i 0))
    (flet ((cell (label path)
             (let* ((x (+ 1 (* 29 (mod i 11)))) (y (+ 23 (* 41 (floor i 11))))
                    (pts (mapcar (lambda (p) (cons (+ x 6 (floor (* 16 (first p)) 10))
                                                   (+ y 22 (floor (* 16 (second p)) 10))))
                                 path)))
               (pd-text-c x 29 y label :fg *pd-accent* :bg *pd-white*)
               (loop for (a b) on pts while b do (pd-line (car a) (cdr a) (car b) (cdr b) *pd-ink* 1))
               (pd-fill (1- (car (first pts))) (1- (cdr (first pts))) 3 3 *pd-red*)
               (incf i))))
      (dolist (e +ink-letters+) (cell (if (eq (car e) :enter) "ret" (string (car e))) (cdr e)))
      (dolist (e +ink-digits+)
        (unless (eq (car e) :enter) (cell (if (eql (car e) #\.) "+" (string (car e))) (cdr e))))
      (dolist (g +pd-pad-gestures+) (cell (car g) (cdr g))))))

(defun pd-pad-help-close ()
  (setq *pd-pad-help* nil)
  (pd-fill 0 22 +ip-w+ (- +pd-pad-y+ 24) *pd-paper*)
  (dolist (b *pd-buttons*) (unless (or (eq (nth 7 b) :key) (eq (nth 6 b) :invisible)) (pd-draw-button b)))
  (when *pd-text-redraw* (funcall *pd-text-redraw*)))

(defun pd-input-draw ()
  "The keyboard or the pad, whichever was last chosen."
  (if *pd-pad* (pd-pad-draw) (progn (setq *pd-pad-shown* nil) (pd-kbd-draw))))

(defun pd-pad-event (ev)
  "A pen event for the pad, if it is one: the stroke drawn, and when the pen lifts, recognised and
given to the keyboard's sink."
  (when (and *pd-pad-help* (member (first ev) '(:down :move :up)))
    (when (eq (first ev) :up) (pd-pad-help-close))
    (return-from pd-pad-event t))
  (when *pd-pad-shown*
    (destructuring-bind (kind &optional x y &rest r) ev
      (declare (ignore r))
      (case kind
        (:down (let ((box (pd-pad-box-at x y)))
                 (when box
                   (setq *pd-pad-box* box *pd-pad-pts* (list (cons x y)))
                   (pd-fill (- x 1) (- y 1) 2 2 *pd-ink*)
                   t)))
        (:move (when *pd-pad-box*
                 (let ((last (first *pd-pad-pts*))
                       (x (max 2 (min x (- +ip-w+ 3)))) (y (max +pd-pad-y+ (min y (+ +pd-pad-y+ +pd-pad-h+ -1)))))
                   (pd-line (car last) (cdr last) x y *pd-ink* 2)
                   (push (cons x y) *pd-pad-pts*))
                 t))
        (:up (when *pd-pad-box*
               (let* ((box *pd-pad-box*)
                      (got (ink-recognize (reverse *pd-pad-pts*) :digits (eq box :digits))))
                 (setq *pd-pad-box* nil *pd-pad-pts* '())
                 (pd-pad-clear-box :letters) (pd-pad-clear-box box)
                 (pd-ink-deliver got))
               t))))))

(defun pd-ink-deliver (got)
  "GOT, what INK-RECOGNIZE made of a stroke (the pad's or the silk-screen's), to the keyboard's sink:
the shift kept, and what it was said in the pad's foot if the pad is up."
  (let ((out (case got
               (:tap #\.) (:space #\Space) (:delete :delete) (:enter :enter)
               (:shift (setq *pd-pad-shift* (not *pd-pad-shift*)) nil)
               (t (when (characterp got)
                    (if *pd-pad-shift*
                        (progn (setq *pd-pad-shift* nil) (char-upcase got))
                        got))))))
    (when *pd-pad-shown*
      (pd-pad-said (cond ((characterp out) (if (char= out #\Space) "space" (string out)))
                         ((eq out :delete) "Del") ((eq out :enter) "Enter")
                         ((eq got :shift) (if *pd-pad-shift* "Shift" ""))
                         (t "?"))))
    (when out (funcall *pd-kbd-sink* out))))

;;; ---- the silk-screen ---------------------------------------------------------------------------
;;; The panel goes on below the screen (palm-input.lisp's *PM-CAL*): rows 320 .. 447 are the printed
;;; silk-screen.  Home and Menu on the left, Favourites and Find on the right, and between them the
;;; Graffiti area -- letters left of its divider, digits right, the clock icon at its top left, ABC
;;; and 123 at its foot.  A stroke that starts there is the silk-screen's to its end: a tap on a
;;; button does what the button says (Menu, Favourites and Find go to the application as (:SILK
;;; :MENU) and so on); a stroke in the Graffiti area is a character, as on the writing pad, while
;;; there is text to type into.

(defconstant +pd-silk-y+ 320)
(defvar *pd-silk* nil "The silk-screen stroke's points, newest first, while one is under way.")

(defun pd-typing-p ()
  "True while the keyboard or the writing pad is up."
  (and *pd-kbd-sink* (some (lambda (b) (eq (nth 7 b) :key)) *pd-buttons*)))

(defun pd-silk-region (x y)
  (cond ((< x 48) (if (< y 384) :home :menu))
        ((>= x 272) (if (< y 384) :favorites :find))
        ((and (< x 84) (< y 352)) :clock)
        ((and (< x 84) (>= y 420)) :abc)
        ((and (>= x 236) (>= y 420)) :123)
        ((< x 176) :letters)
        (t :digits)))

(defun pd-silk-event (ev)
  "A pen event for the silk-screen, if it is one (a stroke that started below the screen)."
  (case (first ev)
    (:down (when (>= (third ev) +pd-silk-y+)
             (setq *pd-silk* (list (cons (second ev) (third ev))))
             t))
    (:move (when *pd-silk* (push (cons (second ev) (third ev)) *pd-silk*) t))
    (:up (when *pd-silk*
           (let* ((pts (reverse *pd-silk*)) (x0 (car (first pts))) (y0 (cdr (first pts)))
                  (tap (every (lambda (p) (and (< (abs (- (car p) x0)) 8) (< (abs (- (cdr p) y0)) 8))) pts))
                  (region (pd-silk-region x0 y0)))
             (setq *pd-silk* nil)
             (cond ((and tap (eq region :home)) (pd-go "Home"))
                   ((and tap (eq region :clock)) (pd-go "Clock"))
                   ((and tap (member region '(:abc :123)))
                    (when (pd-typing-p)
                      (setq *pd-pad* nil *pd-pad-shown* nil *pd-kbd-layer* (if (eq region :abc) 0 2))
                      (pd-kbd-draw)))
                   ((member region '(:menu :favorites :find))
                    (when tap
                      (let ((app *pd-app*))
                        (when (and app (pd-app-event app)) (funcall (pd-app-event app) (list :silk region))))))
                   ((pd-typing-p)
                    (pd-ink-deliver (ink-recognize pts :digits (eq region :digits))))))
           t))))

;;; ---- a text area;;; ---- a text area -----------------------------------------------------------------------------

(defun pd-wrap (string cols)
  "STRING as lines of at most COLS characters: its newlines, and long lines broken."
  (let ((lines '()) (start 0))
    (loop
      (let* ((nl (position #\Newline string :start start))
             (end (or nl (length string))))
        (loop while (> (- end start) cols)
              do (push (subseq string start (+ start cols)) lines) (incf start cols))
        (push (subseq string start end) lines)
        (if nl (setq start (1+ nl)) (return))))
    (nreverse lines)))

(defun pd-text-area (x y cols rows string &key cursor (bg *pd-paper*))
  "The last ROWS lines of STRING wrapped at COLS, from X Y; a cursor bar after it if CURSOR."
  (let* ((lines (pd-wrap string cols)) (n (length lines))
         (shown (nthcdr (max 0 (- n rows)) lines)) (lh (pd-line-h)))
    (pd-fill x y (* cols (pd-font-cw *pd-font*)) (* rows lh) bg)
    (let ((yy y) (last nil))
      (dolist (l shown) (setq last (pd-text x yy l :bg bg)) (incf yy lh))
      (when (and cursor last) (pd-fill last (- yy lh -3) 2 (- lh 6) *pd-accent*)))))

;;; ---- Memo ------------------------------------------------------------------------------------

(defvar *pd-memos* '()) (defvar *pd-memo* nil) (defvar *pd-memo-text* "")

(defun pd-memo-open ()
  (setq *pd-memo* nil)
  (pd-memo-list))

(defun pd-memo-list ()
  (setq *pd-buttons* '()) (pd-clear)
  (let ((y 28) (i 0))
    (dolist (m *pd-memos*)
      (let ((i i) (title (let ((l (first (pd-wrap m 34)))) (if (plusp (length l)) l "(empty)"))))
        (pd-button 4 y 312 24 (format nil "~D. ~A" (1+ i) title) (lambda () (pd-memo-edit i)) :flat))
      (incf y 26) (incf i)
      (when (> y 250) (return))))
  (when (null *pd-memos*) (pd-text-c 0 +ip-w+ 120 "No memos yet." :fg *pd-grey*))
  (pd-button 4 286 70 28 "New" (lambda () (push "" *pd-memos*) (pd-memo-edit 0)) :solid))

(defun pd-memo-edit (i)
  (setq *pd-memo* i *pd-memo-text* (nth i *pd-memos*) *pd-buttons* '() *pd-kbd-layer* 0)
  (pd-clear)
  (pd-button 250 26 66 26 "Done" (lambda ()
                                   (setf (nth *pd-memo* *pd-memos*) *pd-memo-text*)
                                   (unless (plusp (length *pd-memo-text*))
                                     (setq *pd-memos* (remove "" *pd-memos* :test #'string= :count 1)))
                                   (setq *pd-memo* nil) (pd-memo-list) (pd-store-save))
             :solid)
  (setq *pd-kbd-sink*
        (lambda (k)
          (setq *pd-memo-text*
                (cond ((eq k :delete) (subseq *pd-memo-text* 0 (max 0 (1- (length *pd-memo-text*)))))
                      ((eq k :enter) (concatenate 'string *pd-memo-text* (string #\Newline)))
                      (t (concatenate 'string *pd-memo-text* (string k)))))
          (pd-memo-draw)))
  (setq *pd-text-redraw* #'pd-memo-draw)
  (pd-memo-draw)
  (pd-input-draw))

(defun pd-memo-draw () (pd-text-area 4 56 38 6 *pd-memo-text* :cursor t))

;;; ---- Calc ------------------------------------------------------------------------------------

(defvar *pd-calc-acc* 0) (defvar *pd-calc-op* nil) (defvar *pd-calc-entry* "")
(defvar *pd-calc-shown* "0")

(defun pd-calc-format (q)
  "Q, a rational, in at most 16 characters: an integer as itself, otherwise decimals."
  (if (integerp q)
      (let ((s (format nil "~D" q))) (if (> (length s) 16) "Too big" s))
      (let* ((neg (minusp q)) (q (abs q)) (ip (floor q)) (frac (- q ip))
             (head (format nil "~A~D." (if neg "-" "") ip))
             (room (max 1 (- 16 (length head)))) (digits '()))
        (if (> (length head) 16) "Too big"
            (progn
              (dotimes (k room)
                (setq frac (* frac 10))
                (push (floor frac) digits)
                (setq frac (- frac (floor frac))))
              (let* ((dl (nreverse digits))
                     (n (let ((k (length dl))) (loop while (and (> k 0) (zerop (nth (1- k) dl))) do (decf k)) k))
                     (ds (make-string n)))
                (dotimes (i n) (setf (char ds i) (code-char (+ 48 (nth i dl)))))
                (concatenate 'string head (if (plusp (length ds)) ds "0"))))))))

(defun pd-calc-parse (s)
  (let ((dot (position #\. s)))
    (if (null dot)
        (if (plusp (length s)) (parse-integer s) 0)
        (let ((ip (subseq s 0 dot)) (fp (subseq s (1+ dot))))
          (+ (if (plusp (length ip)) (parse-integer ip) 0)
             (if (plusp (length fp)) (/ (parse-integer fp) (expt 10 (length fp))) 0))))))

(defun pd-calc-show (s)
  (setq *pd-calc-shown* s)
  (pd-fill 8 30 304 44 *pd-white*)
  (pd-text (- 308 (pd-text-w s t)) 34 s :big t :bg *pd-white*)
  (pd-text 12 32 (if *pd-calc-op* (string *pd-calc-op*) " ") :fg *pd-accent* :bg *pd-white*))

(defun pd-calc-apply (a op b)
  (case op (#\+ (+ a b)) (#\- (- a b)) (#\* (* a b)) (#\/ (if (zerop b) :error (/ a b))) (t b)))

(defun pd-calc-key (k)
  (cond ((digit-char-p k)
         (when (< (length *pd-calc-entry*) 15)
           (setq *pd-calc-entry* (concatenate 'string (if (string= *pd-calc-entry* "0") "" *pd-calc-entry*)
                                              (string k))))
         (pd-calc-show *pd-calc-entry*))
        ((char= k #\.)
         (unless (position #\. *pd-calc-entry*)
           (setq *pd-calc-entry* (concatenate 'string (if (plusp (length *pd-calc-entry*)) *pd-calc-entry* "0") ".")))
         (pd-calc-show *pd-calc-entry*))
        ((char= k #\<)
         (setq *pd-calc-entry* (subseq *pd-calc-entry* 0 (max 0 (1- (length *pd-calc-entry*)))))
         (pd-calc-show (if (plusp (length *pd-calc-entry*)) *pd-calc-entry* "0")))
        ((char= k #\C)
         (setq *pd-calc-acc* 0 *pd-calc-op* nil *pd-calc-entry* "") (pd-calc-show "0"))
        ((char= k #\~)
         (if (plusp (length *pd-calc-entry*))
             (setq *pd-calc-entry* (if (char= (char *pd-calc-entry* 0) #\-) (subseq *pd-calc-entry* 1)
                                       (concatenate 'string "-" *pd-calc-entry*)))
             (setq *pd-calc-acc* (- *pd-calc-acc*)))
         (pd-calc-show (if (plusp (length *pd-calc-entry*)) *pd-calc-entry* (pd-calc-format *pd-calc-acc*))))
        ((char= k #\%)
         (let ((v (/ (pd-calc-parse *pd-calc-entry*) 100)))
           (setq *pd-calc-entry* "")
           (setq *pd-calc-acc* (if *pd-calc-op* (pd-calc-apply *pd-calc-acc* *pd-calc-op* (* *pd-calc-acc* v)) v)
                 *pd-calc-op* nil)
           (pd-calc-show (pd-calc-format *pd-calc-acc*))))
        (t                                      ; + - * / =
         (let ((r (if (plusp (length *pd-calc-entry*))
                      (pd-calc-apply *pd-calc-acc* *pd-calc-op* (pd-calc-parse *pd-calc-entry*))
                      *pd-calc-acc*)))
           (setq *pd-calc-entry* "")
           (if (eq r :error)
               (progn (setq *pd-calc-acc* 0 *pd-calc-op* nil) (pd-calc-show "Error"))
               (progn (setq *pd-calc-acc* r *pd-calc-op* (if (char= k #\=) nil k))
                      (pd-calc-show (pd-calc-format r))))))))

(defun pd-calc-open ()
  (pd-frame 6 28 308 48 *pd-ink*) (pd-fill 7 29 306 46 *pd-white*)
  (pd-calc-show *pd-calc-shown*)
  (let ((keys "C~%/789*456-123+0.<="))
    (dotimes (i 20)
      (let* ((k (char keys i)) (x (+ 6 (* 78 (mod i 4)))) (y (+ 84 (* 46 (floor i 4))))
             (label (case k (#\~ "+/-") (#\< "Del") (#\* "x") (t (string k)))))
        (pd-button x y 74 42 label (lambda () (pd-calc-key k))
                   (if (or (find k "+-*/=") (char= k #\C)) :solid nil))))))

;;; ---- Sketch ----------------------------------------------------------------------------------

(defvar *pd-sketch-last* nil)

(defun pd-sketch-open ()
  (pd-fill 0 22 +ip-w+ (- +ip-h+ 22) *pd-white*)
  (setq *pd-sketch-last* nil)
  (when *pd-sketch-bits*                         ; the last sketch, kept (and on the card)
    (dotimes (y +pd-sketch-h+)
      (dotimes (xb 40)
        (let ((v (aref *pd-sketch-bits* (+ (* y 40) xb))))
          (unless (zerop v)
            (dotimes (k 8) (when (logbitp (- 7 k) v) (pd-px (+ (* xb 8) k) (+ y 22) *pd-ink*))))))))
  (pd-button 200 1 64 19 "Clear" (lambda () (pd-fill 0 22 +ip-w+ (- +ip-h+ 22) *pd-white*)) :solid))

(defun pd-sketch-close ()
  "The canvas as bits, kept and written to the card."
  (let ((bits (make-array (* 40 +pd-sketch-h+) :element-type '(unsigned-byte 8) :initial-element 0))
        (ink *pd-ink*))
    (dotimes (y +pd-sketch-h+)
      (let ((a (+ +ip-fb+ (* 2 (* (+ y 22) +ip-w+)))))
        (dotimes (xb 40)
          (let ((v 0))
            (dotimes (k 8) (setq v (+ v v (if (= (mem-ref a :u16) ink) 1 0))) (incf a 2))
            (setf (aref bits (+ (* y 40) xb)) v)))))
    (setq *pd-sketch-bits* bits)
    (pd-store-save)))

(defun pd-sketch-event (ev)
  (destructuring-bind (kind &optional x y &rest r) ev
    (declare (ignore r))
    (when (and (member kind '(:down :move)) (> y 23))
      (if (and (eq kind :move) *pd-sketch-last*)
          (pd-line (car *pd-sketch-last*) (cdr *pd-sketch-last*) x y *pd-ink* 3)
          (pd-fill (- x 1) (- y 1) 3 3 *pd-ink*))
      (setq *pd-sketch-last* (cons x y))
      t)))

;;; ---- Lisp ------------------------------------------------------------------------------------

(defvar *pd-lisp-out* "") (defvar *pd-lisp-line* "") (defvar *pd-lisp-dirty* nil)

(defun pd-lisp-open ()
  (setq *pd-kbd-layer* 0)
  (when (zerop (length *pd-lisp-out*))
    (setq *pd-lisp-out* (format nil "Modus Common Lisp~%")))
  (setq *pd-kbd-sink*
        (lambda (k)
          (cond ((eq k :delete)
                 (setq *pd-lisp-line* (subseq *pd-lisp-line* 0 (max 0 (1- (length *pd-lisp-line*))))))
                ((eq k :enter) (pd-lisp-eval))
                (t (setq *pd-lisp-line* (concatenate 'string *pd-lisp-line* (string k)))))
          (pd-lisp-draw-line)))
  (setq *pd-text-redraw* (lambda () (pd-lisp-draw-out) (pd-lisp-draw-line)))
  (pd-lisp-draw-out) (pd-lisp-draw-line) (pd-input-draw))

(defun pd-lisp-draw-out ()
  (let ((n (length *pd-lisp-out*)))
    (when (> n 2000) (setq *pd-lisp-out* (subseq *pd-lisp-out* (- n 1500)))))
  (pd-text-area 2 24 39 6 *pd-lisp-out* :bg *pd-white*)
  (setq *pd-lisp-dirty* nil))

(defun pd-lisp-draw-line ()
  (pd-fill 0 146 +ip-w+ 40 *pd-paper*)
  (pd-text-area 2 146 39 2 (concatenate 'string "> " *pd-lisp-line*) :cursor t))

(defun pd-lisp-eval ()
  (let ((line *pd-lisp-line*))
    (setq *pd-lisp-line* "")
    (pd-lisp-add (format nil "> ~A~%" line))
    (handler-case
        (let ((form (read-from-string line)))
          (pd-lisp-add (format nil "~A~%" (prin1-to-string (eval form)))))
      (t (c) (pd-lisp-add (format nil "error: ~A~%" (handler-case (princ-to-string c)
                                                          (t () "(unprintable)"))))))
    (pd-lisp-draw-out)))

(defun pd-lisp-add (s) (setq *pd-lisp-out* (concatenate 'string *pd-lisp-out* s) *pd-lisp-dirty* t))

(defun pd-lisp-tick () (when *pd-lisp-dirty* (pd-lisp-draw-out)))

;;; ---- Prefs -----------------------------------------------------------------------------------

(defvar *pd-set* nil "Second minute hour day month year, as being set.")

(defun pd-prefs-open ()
  (multiple-value-bind (s mi h d mo y) (decode-universal-time (get-universal-time) 0)
    (declare (ignore s))
    (setq *pd-set* (list 0 mi h d mo y)))
  (pd-text 8 28 "Date and time")
  (pd-fill 8 48 304 1 *pd-grey*)
  (let ((fields '(("Hour" 2 0 23) ("Minute" 1 0 59) ("Day" 3 1 31) ("Month" 4 1 12) ("Year" 5 2000 2099)))
        (y 54))
    (dolist (f fields)
      (let ((f f) (y y))
        (pd-text 12 (+ y 3) (first f))
        (pd-button 150 y 40 26 "-" (lambda () (pd-prefs-step f -1)) nil)
        (pd-button 270 y 40 26 "+" (lambda () (pd-prefs-step f 1)) nil)
        (pd-prefs-field f y))
      (incf y 29))
    (pd-text 12 (+ y 3) "Auto-off")
    (pd-button 150 y 40 26 "-" (lambda () (pd-auto-off-step -1)) nil)
    (pd-button 270 y 40 26 "+" (lambda () (pd-auto-off-step 1)) nil)
    (pd-auto-off-field))
  (pd-button 8 230 100 30 "Set" #'pd-prefs-set :solid)
  (pd-button 160 230 152 30 "Calibrate pen" (lambda () (pd-go "Digitizer")) nil)
  (pd-button 8 266 304 30 "Back to Palm OS" #'pd-palm-os-ask nil)
  (pd-text 8 300 (format nil "Pen: ~A" *pm-touch-why*)
           :fg *pd-grey*))

;;; BACK TO PALM OS: the boot stub's routine (modus boot-arm32-cl.lisp, :PALM-RETURN) zeroes the
;;; RAM Modus was given and lets the watchdog reset the Palm, which then starts as after a flat
;;; battery -- its data is in flash.  Asked twice; MODUS.DAT written first.

(defun pd-palm-os-ask ()
  (setq *pd-buttons* (remove-if (lambda (b) (eq (sixth b) #'pd-palm-os-ask)) *pd-buttons*))
  (pd-button 8 266 304 30 "Tap again: restart into Palm OS" #'pd-palm-os :solid))

(defun pd-palm-os ()
  (pd-fill 0 20 320 300 *pd-paper*)
  (pd-text-c 0 320 140 "Back to Palm OS ...")
  (handler-case (pd-store-save) (t () nil))
  ;; the mark MODUS.PRC looks for (modus boot-arm32-palm-prc.lisp, +PALM-PRC-MARK+): without it,
  ;; the reset starts Modus again (a warm reset, Up held and the reset button, does not)
  (unless (handler-case (sd-make-empty "MODUS   PLM") (t () nil))
    (pd-text-c 0 320 170 "If Modus comes back: hold Up")
    (pd-text-c 0 320 190 "and press the reset button.")
    (sleep 4))
  (palm-os))

(defun palm-os ()
  "Leave Modus for Palm OS: the RAM zeroed and the Palm reset (the boot stub's :PALM-RETURN
   routine, its VA at the stub's variables + 228).  Does not return."
  (let ((at (+ (* 65536 (mem-ref #x10E6 :u16)) (mem-ref #x10E4 :u16))))
    (if (< 0 at #x100000)
        (jump-to-address at)
        (pd-text 8 300 "No way back: an older boot stub" :fg *pd-accent*))))

(defun pd-prefs-field (f y)
  (pd-fill 194 y 72 26 *pd-paper*)
  (pd-text-c 194 72 (+ y 3) (format nil "~D" (nth (second f) *pd-set*))))

(defvar *pd-auto-off* 3 "Minutes without a touch after which the Palm turns itself off (PD-IDLE-SECOND), or NIL: never.")

(defun pd-auto-off-field ()
  (pd-fill 194 199 72 26 *pd-paper*)
  (pd-text-c 194 72 202 (if *pd-auto-off* (format nil "~D min" *pd-auto-off*) "never")))

(defun pd-auto-off-step (k)
  "Set at once, not by the Set button, which is the clock's."
  (let ((all '(1 2 3 5 10 nil)))
    (setq *pd-auto-off* (nth (mod (+ k (or (position *pd-auto-off* all) 2)) 6) all)))
  (pd-auto-off-field)
  (handler-case (pd-store-save) (t () nil)))

(defun pd-prefs-step (f k)
  (destructuring-bind (name i lo hi) f
    (let ((v (+ k (nth i *pd-set*))))
      (setf (nth i *pd-set*) (cond ((< v lo) hi) ((> v hi) lo) (t v))))
    (pd-prefs-field f (+ 54 (* 29 (position name '("Hour" "Minute" "Day" "Month" "Year")
                                              :test #'string=))))))

(defun pd-prefs-set ()
  (destructuring-bind (s mi h d mo y) *pd-set*
    (let ((d (min d (pd-month-days mo y))))
      (set-universal-time (encode-universal-time s mi h d mo y 0))))
  (pd-title-time)
  (pd-fill 120 236 30 20 *pd-paper*)
  (pd-text 116 236 "set" :fg *pd-accent*))

;;; ---- Info ------------------------------------------------------------------------------------

(defun pd-battery-mv ()
  "The battery, mV: the WM9712's AUX input 3 (Linux palmte2: x 1000 / 414), or NIL."
  (when *pm-touch-ok*
    (pm-codec-write #x76 (logior #x6000 #x8000 #x30))
    (dotimes (i 40) (let ((d (pm-codec-read #x76))) (when (and d (not (logtest d #x8000))) (return))))
    (let ((d (pm-codec-read #x7A)))
      (when (and d (= (logand d #x7000) #x6000)) (floor (* (logand d #xFFF) 1000) 414)))))

(defvar *pd-info-y* 0)

(defvar *pd-sleep-mv* nil "The battery, mV, before and after the last sleep, or NIL: not slept yet.")

(defun pd-info-open ()
  (let ((y 28) (lh 22))
    (flet ((line (s &optional (fg *pd-ink*)) (pd-text 8 y s :fg fg) (incf y lh)))
      (line "Modus on the Palm Tungsten|E2" *pd-accent*)
      (line "Intel PXA255 (XScale, ARMv5TE)")
      (line (format nil "RAM: ~D MB, 1 MB of it the screen"
                    (floor (+ (* 65536 (mem-ref #x101E :u16)) (mem-ref #x101C :u16) #x100000) #x100000)))
      (line (format nil "Garbage collections: ~D" (mem-ref #x10000060 :u16)))
      (line (format nil "Pen: ~A" *pm-touch-why*))
      (line (format nil "Pen cal: ~{#x~3,'0X~^ ~}" *pm-cal*))
      (let ((mv (pd-battery-mv))) (line (if mv (format nil "Battery: ~D mV" mv) "Battery: unknown")))
      (line (format nil "Card: ~A" *sd-why*))
      (when *pd-saved*
        (multiple-value-bind (s m h) (decode-universal-time *pd-saved* 0)
          (declare (ignore s))
          (line (format nil "Saved at ~A:~A" (%pd-2 h) (%pd-2 m)))))
      (when *pd-sleep-mv*
        (line (format nil "Slept ~D:~A, ~D to ~D mV" (floor *pm-slept* 3600) (%pd-2 (mod (floor *pm-slept* 60) 60))
                      (or (first *pd-sleep-mv*) "?") (or (second *pd-sleep-mv*) "?"))))
      (incf y 8)
      (setq *pd-info-y* y)
      (line "Up:") (line "GPIO:"))))

(defun pd-info-tick ()
  "Up (and the desk's ticks) each second; every GPIO's level each tick, so a button held shows."
  (let ((ut (get-universal-time)))
    (unless (eql ut *pd-last-ut*)
      (setq *pd-last-ut* ut)
      (let ((up (- ut *pd-boot-ut*)))
        (pd-text 56 *pd-info-y*
                 (format nil "~D:~A:~A, ~D ticks   " (floor up 3600) (%pd-2 (mod (floor up 60) 60))
                         (%pd-2 (mod up 60)) *pd-ticks*)))))
  (multiple-value-bind (g0 g1) (pm-gpio-levels)
    (pd-text 64 (+ *pd-info-y* 22) (format nil "#x~8,'0X #x~8,'0X" g0 g1))))

;;; ---- Digitizer -------------------------------------------------------------------------------

(defvar *pd-cal-step* 0) (defvar *pd-cal-a* nil)

(defun pd-target (x y c)
  (pd-disc x y 12 c) (pd-disc x y 9 *pd-paper*) (pd-disc x y 4 c)
  (pd-fill (- x 16) y 33 1 *pd-ink*) (pd-fill x (- y 16) 1 33 *pd-ink*))

(defun pd-cal-open ()
  (setq *pd-cal-step* 0 *pd-cal-a* nil)
  (pd-text-c 0 +ip-w+ 140 "Tap the centre of the target")
  (pd-target 32 32 *pd-red*))

(defun pd-cal-event (ev)
  "The pen's lifts, while a target is up: its raw reading there."
  (when (< *pd-cal-step* 2)
    (when (eq (first ev) :up)
      (destructuring-bind (kind x y rx ry) ev
        (declare (ignore kind x y))
        (if (= *pd-cal-step* 0)
            (progn (setq *pd-cal-a* (cons rx ry) *pd-cal-step* 1)
                   (pd-fill 0 22 70 50 *pd-paper*) (pd-target 288 288 *pd-red*))
            (let* ((ax (car *pd-cal-a*)) (ay (cdr *pd-cal-a*))
                   (sx (/ (- rx ax) 256)) (sy (/ (- ry ay) 256))
                   (cal (list (round (- ax (* sx 32))) (round (+ rx (* sx 32)))
                              (round (- ay (* sy 32))) (round (+ ry (* sy 32))))))
              (pd-clear)
              (unless (pm-cal-ok-p cal)          ; not the targets: what there was stays, and again
                (pd-cal-open)
                (pd-text-c 0 +ip-w+ 170 "Those were not the targets. Again." :fg *pd-grey*)
                (return-from pd-cal-event t))
              (setq *pm-cal* cal *pd-cal-step* 2)
              (pd-store-save)
              (pd-text-c 0 +ip-w+ 120 "Done.")
              (pd-text-c 0 +ip-w+ 200 (format nil "~{#x~3,'0X~^ ~}" *pm-cal*) :fg *pd-grey*)
              (pd-button 110 160 100 30 "Modus" (lambda () (pd-go "Home")) :solid)))))
    t))

;;; ---- the card: MODUS.DAT (kernel/palm/palm-sd.lisp) -------------------------------------------
;;; Sector 0: "MODUSDAT", version 1 (u32), the text's bytes (u32), a sketch (u32: 1 if sectors 64..87
;;; hold one).  Sectors 1..63: the text, a plist PRIN1'd -- :MEMOS, :CAL.  Sectors 64..87: the sketch,
;;; 320 x 298 bits (row-major, MSB first), a bit for an ink pixel of the canvas below the title.

(defvar *pd-sketch-bits* nil) (defvar *pd-saved* nil "When MODUS.DAT was last written (universal time).")
(defvar *pd-console-at-boot* t
  "The Lisp console on USB from boot (MODUS.DAT's :CONSOLE; the USB screen turns it off): a soft
   reset then always comes back to a REPL a computer on the cable can use.")
(defconstant +pd-sketch-h+ 298)

(defun %pd-zero-p (b) (dotimes (i 512 t) (unless (zerop (aref b i)) (return nil))))
(defun %pd-magic-p (b) (dotimes (i 8 t) (unless (= (aref b i) (char-code (char "MODUSDAT" i))) (return nil))))
(defun %pd-put32 (b at v) (dotimes (i 4) (setf (aref b (+ at i)) (logand (ash v (* -8 i)) #xFF))))

(defun pd-store-load ()
  "MODUS.DAT's memos, calibration and sketch, if the card has it and it is ours (or blank)."
  (handler-case
      (when (and (sd-open-file) (>= (length *sd-file*) 88))
        (let ((b (sd-read (first *sd-file*))))
          (cond ((null b) (setq *sd-file* nil *sd-why* "MODUS.DAT unreadable"))
                ((%pd-zero-p b) (setq *sd-why* "MODUS.DAT blank"))
                ((not (%pd-magic-p b))
                 (setq *sd-file* nil *sd-why* "MODUS.DAT holds something else: not written"))
                (t
                 (let* ((n (%le b 12 4)) (sketch (= (%le b 16 4) 1)) (text (make-string n)) (at 0))
                   (loop for s in (subseq *sd-file* 1 64) while (< at n)
                         do (let ((d (sd-read s)))
                              (dotimes (i 512) (when (< at n) (setf (char text at) (code-char (aref d i))) (incf at)))))
                   (let ((pl (read-from-string text)))
                     (setq *pd-memos* (getf pl :memos))
                     (when (pm-cal-ok-p (getf pl :cal)) (setq *pm-cal* (getf pl :cal)))
                     (let ((c (getf pl :console :absent)))
                       (unless (eq c :absent) (setq *pd-console-at-boot* (and c t))))
                     (let ((m (getf pl :auto-off :absent)))
                       (when (or (null m) (and (integerp m) (<= 1 m 60))) (setq *pd-auto-off* m)))
                     (let ((bt (getf pl :bt)))
                       (when bt (setq *bt-paired* (first bt) *pd-bt-kind* (second bt) *bt-own-addr* (third bt)))))
                   (when sketch
                     (setq *pd-sketch-bits* (make-array (* 40 +pd-sketch-h+) :element-type '(unsigned-byte 8)))
                     (let ((at 0))
                       (loop for s in (subseq *sd-file* 64 88)
                             do (let ((d (sd-read s)))
                                  (dotimes (i 512)
                                    (when (< at (length *pd-sketch-bits*))
                                      (setf (aref *pd-sketch-bits* at) (aref d i)) (incf at)))))))
                   (setq *sd-why* "MODUS.DAT read"))))))
    (t () (setq *sd-file* nil *sd-why* "card error while reading"))))

(defun pd-store-save ()
  "The memos, the calibration and the sketch to MODUS.DAT: true if it was written."
  (when *sd-file*
    (handler-case
        (let* ((text (prin1-to-string (list :memos *pd-memos* :cal *pm-cal* :bt (list *bt-paired* *pd-bt-kind* *bt-own-addr*)
                                      :console *pd-console-at-boot* :auto-off *pd-auto-off*)))
               (n (min (length text) (* 63 512)))
               (b (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)))
          (dotimes (i 8) (setf (aref b i) (char-code (char "MODUSDAT" i))))
          (%pd-put32 b 8 1) (%pd-put32 b 12 n) (%pd-put32 b 16 (if *pd-sketch-bits* 1 0))
          (unless (sd-write (first *sd-file*) b) (error "header"))
          (let ((at 0))
            (loop for s in (subseq *sd-file* 1 64) while (< at n)
                  do (fill b 0)
                     (dotimes (i 512) (when (< at n) (setf (aref b i) (logand (char-code (char text at)) #xFF)) (incf at)))
                     (unless (sd-write s b) (error "text"))))
          (when *pd-sketch-bits*
            (let ((at 0) (len (length *pd-sketch-bits*)))
              (loop for s in (subseq *sd-file* 64 88)
                    do (fill b 0)
                       (dotimes (i 512) (when (< at len) (setf (aref b i) (aref *pd-sketch-bits* at)) (incf at)))
                       (unless (sd-write s b) (error "sketch")))))
          (setq *pd-saved* (get-universal-time) *sd-why* "MODUS.DAT written")
          t)
      (t () (setq *sd-why* "card error while writing") nil))))

;;; ---- USB: the card as a USB disk, or the REPL as a USB serial port (palm-usb.lisp) -------------
;;; Disk: MODUS.DAT is written first; while the host has the card the desk waits, and after it the
;;; card's volume is read again -- the host may have moved MODUS.DAT.  Console: on until turned off;
;;; the desk runs on meanwhile, and the REPL reads and writes over USB as over FFUART.

(defvar *pd-usb-shown* nil)
(defvar *pd-usb-result* nil "What the last disk session did, for the USB screen.")

(defun pd-usb-open ()
  (pd-text 8 28 "USB")
  (pd-fill 8 48 304 1 *pd-grey*)
  (pd-text 8 56 "Disk: the SD card to a computer")
  (pd-text 8 76 "on the HotSync cable. Eject it")
  (pd-text 8 96 "there, then press any button.")
  (pd-text 8 122 "Console: the Lisp REPL as a")
  (pd-text 8 142 "serial port (Linux: ttyACM0).")
  (pd-text 8 168 (or *pd-usb-result* (format nil "Card: ~A" *sd-why*)) :fg *pd-grey*)
  (pd-button 8 190 304 30 "Start disk" #'pd-usb-start :solid)
  (pd-button 8 226 304 30 (if *usb-console* "Lisp console: on" "Lisp console: off") #'pd-usb-console
             (if *usb-console* :solid nil))
  (pd-button 8 262 304 26 (if *pd-console-at-boot* "At boot: console on" "At boot: console off")
             #'pd-usb-console-at-boot nil)
  (setq *pd-usb-shown* nil)
  (pd-usb-tick))

(defun pd-usb-tick ()
  "The console's state line, when it changed."
  (let ((now (list *usb-console* *usb-state*)))
    (unless (equal now *pd-usb-shown*)
      (setq *pd-usb-shown* now)
      (pd-fill 0 294 320 22 *pd-paper*)
      (when *usb-console* (pd-text 8 294 (format nil "USB: ~A" *usb-state*) :fg *pd-grey*)))))

(defun pd-usb-console-at-boot ()
  (setq *pd-console-at-boot* (not *pd-console-at-boot*))
  (handler-case (pd-store-save) (t () nil))
  (pd-go "USB"))

(defun pd-usb-console ()
  (if *usb-console* (usb-console-off) (usb-console-on))
  (pd-go "USB"))

(defun pd-usb-status ()
  "The disk screen's lines, drawn again only when one of them changed."
  (let ((now (list *usb-state* (usb-cable-p) *usb-reads* *usb-writes*)))
    (unless (equal now *pd-usb-shown*)
      (setq *pd-usb-shown* now)
      (pd-fill 0 150 320 140 *pd-paper*)
      (pd-text 8 158 (format nil "USB disk: ~A" *usb-state*))
      (pd-text 8 180 (format nil "Cable: ~A" (if (usb-cable-p) "in" "out")) :fg *pd-grey*)
      (pd-text 8 202 (format nil "Read ~D, written ~D sectors" *usb-reads* *usb-writes*) :fg *pd-grey*)
      (pd-text 8 246 "Any button: stop" :fg *pd-accent*))))

;;; ---- Bluetooth: keyboards and the network (kernel/palm/palm-bt.lisp, kernel/palm/palm-net.lisp) ----

(defvar *pd-bt-found* '() "The last Find's devices: (ADDRESS-STRING NAME CLASS ADDRESS-BYTES) each.")
(defvar *pd-bt-status* nil)
(defvar *pd-bt-kind* '() "(ADDRESS-BYTES . :NET or :KEYS): what a paired device was used as, kept in the store.")
(defvar *pd-bt-link* nil "(NAME KIND) while connected.")

(defun pd-icon-bt (x y)
  (pd-rrect (+ x 10) (+ y 2) 28 44 *pd-accent*)
  (pd-line (+ x 24) (+ y 8) (+ x 24) (+ y 40) *pd-white* 3)
  (pd-line (+ x 24) (+ y 8) (+ x 32) (+ y 16) *pd-white* 3)
  (pd-line (+ x 32) (+ y 16) (+ x 16) (+ y 32) *pd-white* 3)
  (pd-line (+ x 24) (+ y 40) (+ x 32) (+ y 32) *pd-white* 3)
  (pd-line (+ x 32) (+ y 32) (+ x 16) (+ y 16) *pd-white* 3))

(defun pd-bt-class-kind (class)
  "A device class's use here: a peripheral (major class 5: keyboards) types, anything else is
   tried as a network access point."
  (if (= (logand (ash class -8) #x1F) 5) :keys :net))

(defun pd-bt-rows ()
  "The device list: the paired ones (ADDRESS-BYTES NAME KIND T), then those the last Find saw that
   are not paired (ADDRESS-BYTES NAME KIND NIL)."
  (append (mapcar (lambda (p) (list (first p) (third p)
                                    (or (cdr (assoc (first p) *pd-bt-kind* :test #'equal)) :net) t))
                  *bt-paired*)
          (loop for f in *pd-bt-found*
                unless (assoc (fourth f) *bt-paired* :test #'equal)
                  collect (list (fourth f) (or (second f) (first f)) (pd-bt-class-kind (third f)) nil))))

(defun pd-bt-net-ip ()
  (and *bt-net-fns* (eq *bt-bnep-state* :up) (funcall (second *bt-net-fns*))))

(defun pd-bt-open ()
  (unless *bt-handle* (setq *pd-bt-link* nil))
  (pd-text 8 28 "Bluetooth")
  (pd-text 200 28 (cond ((null *bt-on*) "radio off") (*bt-handle* "linked") (t "radio on"))
           :fg *pd-grey*)
  (pd-fill 8 48 304 1 *pd-grey*)
  (pd-text 8 54 (or *pd-bt-status* "Find: nearby devices; tap one.") :fg *pd-grey*)
  (cond (*pd-bt-link*
         (let ((ip (pd-bt-net-ip)))
           (pd-text 8 76 (if (eq (second *pd-bt-link*) :keys)
                             (format nil "Typing from ~A" (first *pd-bt-link*))
                             (format nil "~A via ~A" (or ip "no address") (first *pd-bt-link*)))
                    :fg *pd-accent*))
         (if (and (eq (second *pd-bt-link*) :net) (pd-bt-net-ip))
             (pd-button 8 100 148 34 "Ping" #'pd-bt-ping)
             (pd-button 8 100 148 34 "Find" #'pd-bt-find :solid))
         (pd-button 164 100 148 34 "Disconnect" #'pd-bt-disconnect))
        (t (pd-text 8 76 (format nil "PIN for pairing: ~A" *bt-pin*))
           (pd-button 8 100 304 34 "Find devices" #'pd-bt-find :solid)))
  (pd-fill 8 144 304 1 *pd-grey*)
  (let ((rows (pd-bt-rows)))
    (if (null rows)
        (pd-text 8 152 "No devices yet." :fg *pd-grey*)
        (loop for r in rows for y from 150 by 40 repeat 4
              do (let ((r r))
                   (pd-button 8 y (if (fourth r) 256 304) 34
                              (format nil "~A ~A" (if (eq (third r) :keys) "kbd" "net") (second r))
                              (lambda () (pd-bt-use r)))
                   (when (fourth r)
                     (pd-button 268 y 44 34 "X" (lambda () (pd-bt-forget r)))))))))

(defun pd-bt-say (s)
  "A status line now, before a wait (the screen is redrawn after)."
  (pd-fill 0 52 320 22 *pd-paper*)
  (pd-text 8 54 s :fg *pd-grey*))

(defun pd-bt-radio ()
  "The radio started if it is not: its address string, or NIL."
  (or (and *bt-on* *bt-local* (not *bt-lost*))
      (handler-case (bt-init) (t () nil))))

(defun pd-bt-find ()
  (pd-bt-say "Looking (5 seconds)...")
  (let ((addr (pd-bt-radio)))
    (setq *pd-bt-found* (and addr (handler-case (bt-inquiry 4) (t () nil)))
          *pd-bt-status* (cond ((null addr) "The radio does not answer.")
                               (*pd-bt-found* (format nil "Found ~D." (length *pd-bt-found*)))
                               (t "Nothing found."))))
  (pd-go "Bluetooth"))

(defun pd-bt-dial (addr name kind)
  (handler-case
      (if (eq kind :keys)
          (bt-connect-keyboard addr name)
          (if *bt-net-fns*
              (funcall (first *bt-net-fns*) addr name)
              (bt-connect-network addr name)))
    (t () nil)))

(defun pd-bt-use (r)
  "Connect to row R's device: a keyboard types into the screen's text field, an access point
   brings the network up."
  (let ((addr (first r)) (name (second r)) (kind (third r)) (paired (fourth r)))
    (cond ((null (pd-bt-radio)) (setq *pd-bt-status* "The radio does not answer."))
          ((and *bt-handle* (not (equal addr *bt-peer*))) (setq *pd-bt-status* "Disconnect first."))
          (t
           (pd-bt-say (format nil "~A ~A..." (if paired "Connecting to" "Pairing with") name))
           (let ((ok (pd-bt-dial addr name kind)))
             ;; the device forgot us: the old key is no use, so pair anew -- only here, where someone
             ;; tapped its name; a dial the Signer makes by itself never pairs
             (when (and (not ok) *bt-key-refused*)
               (setq *bt-key-refused* nil)
               (handler-case (bt-disconnect) (t () nil))
               (bt-forget addr)
               (pd-bt-say (format nil "Pairing again with ~A..." name))
               (setq ok (pd-bt-dial addr name kind)))
             (cond (ok
                    (setq *pd-bt-kind* (cons (cons addr kind) (remove addr *pd-bt-kind* :key #'car :test #'equal))
                          *pd-bt-link* (list name kind)
                          *pd-bt-status* (cond ((eq kind :keys) "Connected.")
                                               (*bt-net-fns* "Online.")
                                               (t "Linked (no IP stack in this image).")))
                    (handler-case (pd-store-save) (t () nil)))
                   ((and *bt-handle* (eq kind :net) (eq *bt-bnep-state* :up))
                    (setq *pd-bt-link* (list name kind)
                          *pd-bt-status* "Linked, but DHCP gave no address."))
                   (t (setq *pd-bt-status* (format nil "Failed: ~A" (or (first *bt-log*) "?")))))))))
  (pd-go "Bluetooth"))

(defun pd-bt-ping ()
  (pd-bt-say "Ping the gateway...")
  (let ((ms (handler-case (funcall (third *bt-net-fns*)) (t () nil))))
    (setq *pd-bt-status* (if ms (format nil "Gateway answered in ~D ms." ms) "No answer from the gateway.")))
  (pd-go "Bluetooth"))

(defun pd-bt-disconnect ()
  (handler-case (bt-disconnect) (t () nil))
  (setq *pd-bt-link* nil *bt-bnep* nil *bt-bnep-state* nil *pd-bt-status* "Disconnected.")
  (pd-go "Bluetooth"))

(defun pd-bt-forget (r)
  (bt-forget (first r))
  (setq *pd-bt-kind* (remove (first r) *pd-bt-kind* :key #'car :test #'equal)
        *pd-bt-status* (format nil "Forgot ~A." (second r)))
  (handler-case (pd-store-save) (t () nil))
  (pd-go "Bluetooth"))

(defun pd-bt-paired ()
  "A new pairing: kept on the card."
  (handler-case (pd-store-save) (t () nil)))

(defun pd-bt-key (k)
  "A Bluetooth keyboard's key: to the text field on the screen, if there is one."
  (pd-active)
  (when *pd-kbd-sink* (funcall *pd-kbd-sink* k)))

(defun pd-usb-start ()
  (setq *pd-buttons* '())
  (pd-fill 0 116 320 204 *pd-paper*)
  (handler-case (pd-store-save) (t () nil))
  (setq *pd-usb-shown* nil)
  (let ((ok (handler-case (palm-usb-serve #'pd-usb-status) (t () nil))))
    (handler-case (sd-open-file) (t () (setq *sd-file* nil)))
    (setq *pd-usb-result* (if ok (format nil "Disk: read ~D, wrote ~D sectors" *usb-reads* *usb-writes*)
                              (format nil "No USB disk: ~A" *sd-why*)))
    ;; ejected after writes: a new MODUS.BIN, most likely (tools/palm cardput.sh ejects when it has
    ;; read its copy back) -- started at once, with no one at the Palm to press reset
    (when (and ok *usb-ejected* (plusp *usb-writes*))
      (pd-fill 0 116 320 204 *pd-paper*)
      (pd-text-c 0 320 140 "Card written: restarting...")
      (palm-restart))
    (pd-go "USB")))

(defun palm-restart ()
  "Reset the Palm by its watchdog, about a second from now; Modus starts again from the card.
   Does not return.  (OSMR3 = OSCR + 1 s of the 3.6864 MHz count, then OWER: a nearer match can
   pass before OWER is set, and the count then has to go round, 19 minutes.)"
  (%ip-out32 #x0E80000C (logand (+ (%ip-in32 #x0E800010) 3686400) #xFFFFFFFF))
  (%ip-out32 #x0E800018 1)
  (loop))

;;; ---- the loop --------------------------------------------------------------------------------

(defvar *pd-extra-apps* '()
  "Applications a boot payload adds (PD-APPS appends them): a saved core's libraries bring their own,
the Signer of vessel tools/palm/signer.  The grid holds 12.")

(defun pd-add-app (name icon open &key event tick close)
  "An application for the grid, from a boot payload: NAME's earlier one replaced.  (A payload cannot
call MAKE-PD-APP or PD-APP-NAME itself: the small image inlines a structure's functions and keeps
none of them by name.)"
  (setq *pd-extra-apps*
        (append (remove name *pd-extra-apps* :key #'pd-app-name :test #'string=)
                (list (make-pd-app name icon open :event event :tick tick :close close))))
  name)

(defparameter *pd-payload-entry-points*
  '(pd-add-app pd-go pd-fill pd-text pd-button pd-disc pd-wrap sd-read sd-write sd-open-file %le
    usb-console-on usb-console-off usb-console-read usb-console-write usb-console-flush)
  "Named here so MODUS_SHAKE keeps them: nothing in the image calls them, a boot payload does.")

(defvar *pd-usb-owner* nil
  "An application that has the USB serial port to itself (the Signer's link to its bridge): while it
is set, the REPL's console neither reads from USB nor writes to it.")

(defun pd-apps ()
  (append
   (list (make-pd-app "Clock" #'pd-icon-clock #'pd-clock-open :tick #'pd-clock-tick :close #'pd-clock-close)
         (make-pd-app "Date" #'pd-icon-date #'pd-date-open :event #'pd-date-event)
         (make-pd-app "Memo" #'pd-icon-memo #'pd-memo-open)
         (make-pd-app "Calc" #'pd-icon-calc #'pd-calc-open)
         (make-pd-app "Sketch" #'pd-icon-sketch #'pd-sketch-open :event #'pd-sketch-event :close #'pd-sketch-close)
         (make-pd-app "Lisp" #'pd-icon-lisp #'pd-lisp-open :tick #'pd-lisp-tick)
         (make-pd-app "Prefs" #'pd-icon-prefs #'pd-prefs-open)
         (make-pd-app "Info" #'pd-icon-info #'pd-info-open :tick #'pd-info-tick)
         (make-pd-app "Digitizer" #'pd-icon-digitizer #'pd-cal-open :event #'pd-cal-event)
         (make-pd-app "USB" #'pd-icon-usb #'pd-usb-open :tick #'pd-usb-tick)
         (make-pd-app "Bluetooth" #'pd-icon-bt #'pd-bt-open))
   *pd-extra-apps*))

(defparameter +pd-app-keys+
  '((11 . "Date") (5 . "Memo") (7 . "Calc") (13 . "Lisp") (4 . "Home"))
  "The application buttons (calendar, notes, tasks, contacts) and HotSync: GPIO bits.")

(defun pd-dispatch (ev)
  (let ((app *pd-app*))
    (cond
      ;; the application buttons, everywhere
      ((and (eq (first ev) :key) (assoc (second ev) +pd-app-keys+))
       (pd-go (cdr (assoc (second ev) +pd-app-keys+))))
      ;; the silk-screen below the screen
      ((pd-silk-event ev))
      ;; the writing pad, where it is shown
      ((pd-pad-event ev))
      ;; the application's own handling first
      ((and (pd-app-event app) (funcall (pd-app-event app) ev)))
      ((eq (first ev) :down)
       (let ((x (second ev)) (y (third ev)))
         (if (and (< y 22) (< x *pd-tab-w*))
             (setq *pd-pressed* :title)
             (let ((b (find-if (lambda (b) (pd-in b x y)) *pd-buttons*)))
               (setq *pd-pressed* b)
               (when (and b (not (eq (nth 6 b) :invisible))) (pd-draw-button b t))))))
      ((eq (first ev) :up)
       (let ((b *pd-pressed*) (x (second ev)) (y (third ev)))
         (setq *pd-pressed* nil)
         (cond ((eq b :title) (when (< y 30) (pd-go "Home")))
               (b (unless (eq (nth 6 b) :invisible) (pd-draw-button b))
                  (when (pd-in b x y) (funcall (nth 5 b))))))))))

(defvar *pd-pen-ups* 0)
(defvar *pd-asleep* nil) (defvar *pd-pwr-idle* 0) (defvar *pd-pwr-last* 0) (defvar *pd-pwr-at* 0)

(defun pd-power-pressed-p ()
  "True once a press of the power button: its level left the idle one, and a quarter second has gone
by since the last press (the button bounces)."
  (let ((l (pm-power-level)))
    (prog1 (and (/= l *pd-pwr-idle*) (= *pd-pwr-last* *pd-pwr-idle*)
                (> (- (get-internal-real-time) *pd-pwr-at*) (floor internal-time-units-per-second 4))
                (setq *pd-pwr-at* (get-internal-real-time)))
      (setq *pd-pwr-last* l))))

(defvar *pd-deep-sleep* t "Asleep is the PXA's sleep mode (PM-SLEEP); NIL: the core idling, the screen dark.")

(defvar *pd-idle-s* 0 "Seconds since its user touched the Palm: a button, the pen, a keyboard, the console.")
(defvar *pd-lit-s* 0 "What *PD-IDLE-S* was when a request last had the screen on.")
(defvar *pd-dark* nil "The screen turned off by itself, everything else running on.")
(defvar *pd-stay* nil "True while an application works without its user (the Signer): it gets *PD-STAY-MINUTES* more.")
(defvar *pd-stay-minutes* 10 "From the screen's going dark to sleep, for *PD-STAY*, whatever is asked of it meanwhile.")
(defvar *pd-low-mv* 3500 "The battery, mV, under which nothing but the cable keeps the Palm on.")

(defun pd-light ()
  (when *pd-dark* (setq *pd-dark* nil) (pm-display-on)))

(defun pd-active ()
  "Its user is here: the auto-off begins again, a dark screen comes back."
  (setq *pd-idle-s* 0)
  (pd-light))

(defun pd-wanted ()
  "Something asks for its user: the screen comes back, but sleep is no further off -- others' requests
   are not to run the battery down."
  (setq *pd-lit-s* *pd-idle-s*)
  (pd-light))
(defvar *pd-wanted* 'pd-wanted "Named at top level: kept through MODUS_SHAKE for the Signer, its only caller.")

(defun pd-idle-second (n)
  "Once a second (N of them, after something that held the desk up): after *PD-AUTO-OFF* minutes alone the Palm turns itself off; with a cable in (whose console
   would go) only its screen, and with the Signer waiting for requests over the radio the screen first, the
   rest *PD-STAY-MINUTES* later.  A low battery, looked at once a minute, ends it all (*PD-AUTO-OFF*'s
   \"never\" too): asleep, what is in RAM lasts for days yet."
  (incf *pd-idle-s* n)
  (when (> *pd-lit-s* *pd-idle-s*) (setq *pd-lit-s* 0))      ; touched since
  (let* ((cable (usb-cable-p)) (stay (and *pd-stay* *bt-on*)) (off (and *pd-auto-off* (* 60 *pd-auto-off*))))
    (cond ((and (not cable) (< (mod *pd-idle-s* 60) n)
                (let ((mv (pd-battery-mv))) (and mv (< mv *pd-low-mv*))))
           (pd-sleep))
          ((or (null off) (< *pd-idle-s* off)))
          ((not (or cable (and stay (< *pd-idle-s* (+ off (* 60 *pd-stay-minutes*))))))
           (pd-sleep))
          ((and (not *pd-dark*) (>= (- *pd-idle-s* *pd-lit-s*) off))
           (setq *pd-dark* t *pd-pen* nil *pd-pressed* nil *pd-silk* nil)
           (pm-display-off)))))

(defun pd-released ()
  "Once the power button has been up for a twentieth of a second (ten seconds at most): its bounce would
   wake the Palm again at once."
  (let* ((unit internal-time-units-per-second) (end (+ (get-internal-real-time) (* 10 unit)))
         (up (get-internal-real-time)))
    (loop
      (let ((now (get-internal-real-time)))
        (unless (= (pm-power-level) *pd-pwr-idle*) (setq up now))
        (when (or (> (- now up) (floor unit 20)) (> now end)) (return))))))

(defun pd-sleep (&optional seconds)
  "The Palm off until a button is pressed (or, asleep in earnest, SECONDS have gone): the memos on the
   card, the radio, USB and the screen off, then PM-SLEEP, which returns once it is awake again."
  (setq *pd-asleep* t *pd-dark* nil *pd-pen* nil *pd-pressed* nil *pd-silk* nil)
  (pm-display-off)
  (when *pd-deep-sleep*
    (let ((usb *usb-console*) (card *sd-file*) (mv (pd-battery-mv)))
      (handler-case (pd-store-save) (t () nil))
      (bt-power nil)
      (when *bt-on* (%bt-lost) (setq *bt-on* nil))
      (usb-console-off)
      (pd-released)
      (when (pm-sleep seconds)
        ;; the card was without power, and may be another one now: found again from the start
        (setq *sd-ok* nil *sd-vol* nil)
        (handler-case (pm-touch-init) (t () (setq *pm-touch-ok* nil)))
        (setq *pd-sleep-mv* (list mv (pd-battery-mv)))
        (pd-wake)
        (when card (handler-case (sd-open-file) (t () (setq *sd-file* nil)))))
      (when usb (handler-case (usb-console-on) (t () nil))))))

(defun pd-wake ()
  (setq *pd-asleep* nil *pd-idle-s* 0 *pd-keys* (pm-keys)
        ;; the press that woke it is not another one
        *pd-pwr-last* (pm-power-level) *pd-pwr-at* (get-internal-real-time))
  (pm-display-on))

(defun pd-poll ()
  "The power button, then the buttons pressed since the last look, then the pen: each an event,
dispatched.  Asleep (the display off), only the power button or an application button wakes it."
  (let ((power (pd-power-pressed-p)))
    (when *pd-asleep*
      (let ((k (pm-keys)))
        (when (or power (logtest (logand k (lognot *pd-keys*))
                                 (reduce #'logior (mapcar (lambda (e) (ash 1 (car e))) +pd-app-keys+))))
          (pd-wake))
        (setq *pd-keys* k))
      (return-from pd-poll))
    ;; dark, a button only brings the screen back, and the pen does nothing (a pocket's touch)
    (when *pd-dark*
      (let ((k (pm-keys)))
        (when (or power (logtest k (lognot *pd-keys*))) (pd-active))
        (setq *pd-keys* k))
      (return-from pd-poll))
    (when power (pd-sleep) (return-from pd-poll)))
  (let* ((k (pm-keys)) (new (logand k (lognot *pd-keys*))))
    ;; (a change, not a button down: one stuck, or QEMU's GPIO 15, would keep the Palm on for ever)
    (unless (= k *pd-keys*) (setq *pd-idle-s* 0))
    (setq *pd-keys* k)
    (unless (zerop new)
      (dotimes (bit 23) (when (logbitp bit new) (pd-dispatch (list :key bit))))))
  ;; the pen: a point, or :UNSURE (down, no point -- nothing happens), or up; up only at its second
  ;; look in a row, so one light reading does not cut a stroke in two
  (multiple-value-bind (rx ry) (pm-pen-raw)
    (cond ((eq rx :unsure) (setq *pd-pen-ups* 0))
          (rx
           (setq *pd-pen-ups* 0 *pd-idle-s* 0)
           (destructuring-bind (x0 x1 y0 y1) *pm-cal*
             (let ((x (pm-cal-map rx x0 x1 +ip-w+)) (y (pm-cal-map ry y0 y1 +ip-h+)))
               (cond ((null *pd-pen*) (setq *pd-pen* (list x y rx ry)) (pd-dispatch (list :down x y rx ry)))
                     ((or (/= x (first *pd-pen*)) (/= y (second *pd-pen*)))
                      (setq *pd-pen* (list x y rx ry)) (pd-dispatch (list :move x y rx ry)))))))
          (*pd-pen*
           (when (>= (incf *pd-pen-ups*) 2)
             (let ((p *pd-pen*)) (setq *pd-pen* nil *pd-pen-ups* 0) (pd-dispatch (list* :up p))))))))

(defun pd-tick ()
  "One step of the desk while the REPL waits."
  (incf *pd-ticks*)
  (pd-poll)
  ;; asleep, the core stops between looks at the buttons: a twentieth of a second at a time
  (when *pd-asleep* (pm-idle 184320) (return-from pd-tick))
  (when *bt-on* (handler-case (bt-poll) (t () (setq *bt-on* nil))))
  (when (and *pd-app* (pd-app-tick *pd-app*)) (funcall (pd-app-tick *pd-app*)))
  ;; the title's clock, looked at once a second of the board's counter: the date is a bignum on a
  ;; 32-bit board, and its FLOOR every tick was the idle loop's largest cost after paging (measured)
  (let ((s (let ((hz (cntfrq))) (if (and (integerp hz) (> hz 0)) (floor (rdtsc) hz) -1))))
    (unless (and (eql s *pd-second*) (>= s 0))
      (let ((was *pd-second*))
        (setq *pd-second* s)
        (pd-idle-second (if (< was 0) 1 (max 1 (min 60 (- s was))))))
      (let ((m (floor (get-universal-time) 60)))
        (unless (eql m *pd-minute*) (setq *pd-minute* m) (pd-title-time))))))

(defun palm-desk-start ()
  "The desk up: the colours, the fonts, the pen, the applications, home."
  (iphone-lcd-init #xF7F5F0)
  (setq *pd-paper* (%pm-565 #xF7F5F0) *pd-ink* (%pm-565 #x1B1B1F) *pd-accent* (%pm-565 #x1F4E8C)
        *pd-red* (%pm-565 #xC8102E) *pd-grey* (%pm-565 #xA8A49A) *pd-light* (%pm-565 #xDDE6F2)
        *pd-white* (%pm-565 #xFFFFFF) *pd-pals* '())
  (setq *pd-font* (pd-make-font (pd-font-hex)) *pd-big* (pd-make-font (pd-big-font-hex)))
  (handler-case (pm-touch-init)
    (t (e) (setq *pm-touch-ok* nil *pm-touch-why* (format nil "error: ~A" e))))
  (pd-store-load)
  (when *pd-console-at-boot* (handler-case (usb-console-on) (t () nil)))
  (ink-init)
  (setq *pd-pad* nil *pd-pad-shown* nil *pd-pad-box* nil *pd-pad-pts* '() *pd-pad-shift* nil *pd-silk* nil
        *pd-pad-help* nil *pd-text-redraw* nil)
  (setq *bt-key-hook* #'pd-bt-key *bt-paired-hook* #'pd-bt-paired)
  (setq *pd-pen-ups* 0 *pd-asleep* nil *pd-dark* nil *pd-stay* nil *pd-idle-s* 0 *pd-pwr-idle* (pm-power-level) *pd-pwr-last* (pm-power-level) *pd-pwr-at* 0)
  (setq *pd-apps* (pd-apps) *pd-app* nil *pd-keys* (pm-keys) *pd-pen* nil *pd-minute* -1 *pd-second* -1
        *pd-boot-ut* (get-universal-time) *pd-ticks* 0 *pd-home-sel* 0
        ;; Home is reached by name (PD-FIND-APP), not in its own grid
        *pd-home* (make-pd-app "Modus" #'pd-icon-info #'pd-home-open :event #'pd-home-event))
  (pd-open *pd-home*)
  (setq *pd-on* t))

(defun pd-payload-p ()
  "A boot payload in flash (QEMU's glass.wm): then not this desk."
  (and (= (mem-ref #x0C000000 :u16) #x444D) (= (mem-ref #x0C000002 :u16) #x4C50)))

(defun %console-init ()
  (unless (pd-payload-p)
    (let ((ut (board-universal-time))) (when ut (set-universal-time ut)))
    (palm-desk-start))
  t)

(defun %console-write-char (code)
  "The write-char-serial hook: the serial port always, the Lisp application's transcript too."
  (write-char-serial code)
  (when (and *usb-console* (not *pd-usb-owner*)) (usb-console-write code))
  (when (and *pd-on* *pd-app* (string= (pd-app-name *pd-app*) "Lisp"))
    (pd-lisp-add (string (code-char code)))))

(defun %console-read-char ()
  "A byte from FFUART (LSR +#x14, DR bit 0) or, with the console on USB, from the host there; the
   desk running while none waits.  Return arrives as 13, which the REPL's line reader wants as 10."
  (loop
    (when (logtest (%ip-in32 (+ +ip-uart+ #x14)) 1)
      (let ((c (logand (%ip-in32 +ip-uart+) #xFF)))
        (setq *pd-idle-s* 0)
        (return (if (= c 13) 10 c))))
    (when (and *usb-console* (not *pd-usb-owner*))
      (let ((c (handler-case (usb-console-read) (t () nil))))
        (when c (setq *pd-idle-s* 0) (return (if (= c 13) 10 c)))))
    (when *pd-on* (handler-case (pd-tick) (t () nil)))))
