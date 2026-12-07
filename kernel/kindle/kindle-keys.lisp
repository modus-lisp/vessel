;;;; kindle-keys.lisp -- the Kindle desks' on-screen keyboard: layers, layout, drawing, the key under
;;;; a tap, and press and release.  What a key DOES is the desk's: each defines
;;;;   (KD-KEY-TYPED KEY)   a typed key -- a string (its characters), :SPACE, :DEL or :ENTER
;;;;     host/kindle/kindle-desk.lisp    edits the desk's input line; :ENTER evaluates it
;;;;     kernel/kindle/kindle-bare.lisp  queues the characters for the serial REPL's line editor
;;;; The layer keys (:SHIFT, :SYM, :ABC) are handled here.  *KD-KEY-REPORT*, when set, is called with
;;;; the drawn keys -- ((x y w h key) ...) -- each time the keyboard is laid out, for a harness to
;;;; know where to tap.  Built after kindle-draw.lisp (its layout variables, KD-UPDATE).

(defvar *kd-layer* :abc)
(defvar *kd-shift* nil)
(defvar *kd-keys* '() "The drawn keys: (x y w h key).")
(defvar *kd-pressed* nil "The key held down: (x y w h key).")
(defvar *kd-key-report* nil "NIL, or a function of the drawn keys, called after each layout.")

;;; A key is a string (typed as it is) or a keyword.  Units: 1 for a character.
(defparameter +kd-rows-abc+
  '(("1" "2" "3" "4" "5" "6" "7" "8" "9" "0")
    ("q" "w" "e" "r" "t" "y" "u" "i" "o" "p")
    ("a" "s" "d" "f" "g" "h" "j" "k" "l" "-")
    (:shift "z" "x" "c" "v" "b" "n" "m" "'" :del)
    (:sym "(" :space ")" :enter)))
(defparameter +kd-rows-shift+
  '(("!" "@" "#" "$" "%" "^" "&" "*" "_" "=")
    ("Q" "W" "E" "R" "T" "Y" "U" "I" "O" "P")
    ("A" "S" "D" "F" "G" "H" "J" "K" "L" "+")
    (:shift "Z" "X" "C" "V" "B" "N" "M" "\"" :del)
    (:sym "(" :space ")" :enter)))
(defparameter +kd-rows-sym+
  '(("+" "-" "*" "/" "=" "<" ">" "%" "&" "|")
    ("#" ":" ";" "," "." "?" "!" "`" "\\" "~")
    ("[" "]" "{" "}" "@" "$" "^" "_" "\"" "'")
    (:shift "#'" "#\\" "0" "1" "2" "3" "." "/" :del)
    (:abc "(" :space ")" :enter)))

(defun kd-key-units (k)
  (case k ((:shift :del :sym :abc) 3/2) (:space 4) (:enter 2) (t 1)))

(defun kd-key-label (k)
  (case k (:shift (if *kd-shift* "SHIFT" "shift")) (:del "del") (:sym "?#+") (:abc "abc")
        (:enter "enter") (:space "space") (t k)))

(defun kd-rows ()
  (cond ((eq *kd-layer* :sym) +kd-rows-sym+) (*kd-shift* +kd-rows-shift+) (t +kd-rows-abc+)))

(defun kd-keyboard-top () (- *kd-kb-top* 8))

(defun kd-draw-key (x y w h k pressed)
  (let ((g 4))
    (kd-fill (+ x g) (+ y g) (- w g g) (- h g g) (if pressed 0 255))
    (kd-frame (+ x g) (+ y g) (- w g g) (- h g g) 3 (if pressed 0 96))
    (let* ((label (kd-key-label k))
           (tw (kd-text-width label))
           (ch (kfont-ch *kd-font*)))
      (kd-text (+ x (floor (- w tw) 2)) (+ y (floor (- h ch) 2)) label pressed))))

(defun kd-draw-keyboard ()
  (kd-fill 0 (kd-keyboard-top) *kd-w* (- *kd-h* (kd-keyboard-top)) 255)
  (kd-fill 0 (kd-keyboard-top) *kd-w* 2 128)
  (setq *kd-keys* '())
  (let ((y *kd-kb-top*) (avail (- *kd-w* (* 2 *kd-margin*))))
    (dolist (row (kd-rows))
      (let* ((units (reduce #'+ (mapcar #'kd-key-units row)))
             (x *kd-margin*) (acc 0))
        (dolist (k row)
          (incf acc (kd-key-units k))
          (let* ((x1 (+ *kd-margin* (round (* avail acc) units)))
                 (w (- x1 x)))
            (kd-draw-key x y w *kd-key-h* k nil)
            (push (list x y w *kd-key-h* k) *kd-keys*)
            (setq x x1))))
      (incf y *kd-key-h*)))
  (when *kd-key-report* (funcall *kd-key-report* (reverse *kd-keys*))))

(defun kd-update-keyboard ()
  (kd-update 0 (kd-keyboard-top) *kd-w* (- *kd-h* (kd-keyboard-top)) :wf +kd-wf-du+))

(defun kd-key-at (px py)
  (dolist (e *kd-keys* nil)
    (destructuring-bind (x y w h k) e
      (when (and (<= x px) (< px (+ x w)) (<= y py) (< py (+ y h)))
        (return e)))))

(defun kd-press-key (e)
  "A key goes down: drawn inverted (DU, fast)."
  (destructuring-bind (x y w h k) e
    (setq *kd-pressed* e)
    (kd-draw-key x y w h k t)
    (kd-update x y w h :wf +kd-wf-du+)))

(defun kd-release-key ()
  "The key held comes up: a layer key changes the layout, any other is typed (KD-KEY-TYPED); a
   shifted character drops the shift."
  (let ((e *kd-pressed*))
    (setq *kd-pressed* nil)
    (when e
      (destructuring-bind (x y w h k) e
        (let ((relayout nil))
          (cond ((stringp k) (when *kd-shift* (setq *kd-shift* nil relayout t)))
                ((eq k :shift) (setq *kd-shift* (not *kd-shift*) relayout t))
                ((eq k :sym) (setq *kd-layer* :sym *kd-shift* nil relayout t))
                ((eq k :abc) (setq *kd-layer* :abc *kd-shift* nil relayout t)))
          (if relayout
              (progn (kd-draw-keyboard) (kd-update-keyboard))
              (progn (kd-draw-key x y w h k nil) (kd-update x y w h :wf +kd-wf-du+)))
          (unless (member k '(:shift :sym :abc))
            (kd-key-typed k)))))))
