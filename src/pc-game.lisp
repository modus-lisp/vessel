;;;; pc-game.lisp -- the bare desk's keyboard, pointer and speaker as a game wants them: every key pressed and let go
;;;; (not what is typed), a pointer held so that only its motion counts, and the packages a game's platform names
;;;; elsewhere.  stage's kiln/desk.lisp uses it.  With pc-kepler-gpu.lisp, which draws.

(in-package :cl-user)

(defvar *t4-held-at* nil "While a game holds the pointer: where it was last (x y buttons).")
(defvar *t4-game-events* '() "Events for the game before the queue's own.")

(defvar *t4-game-buttons* 0 "The buttons as the last event had them.")

(defun %t4-game-hold (on)
  "The pointer held (ON): from here its motion comes as events 13, whatever the screen's edges; or free again."
  (setf *t4-held-at* (and on (list *t4-px* *t4-py* *t4-game-buttons*))))

(defun %t4-game-event ()
  "The next event (T420.LISP's numbers), or 0."
  (when *t4-game-events* (return-from %t4-game-event (pop *t4-game-events*)))
  ;; nothing waits: the pointer goes back to the middle, so the next motion has room
  (when (and *t4-held-at* (null *t4-events*))
    (setf *t4-px* (floor *t4-w* 2) *t4-py* (floor *t4-h* 2) (first *t4-held-at*) *t4-px* (second *t4-held-at*) *t4-py*))
  (let ((e (%t4-next-event)))
    (when (= 12 (ldb (byte 8 40) e)) (setf *t4-game-buttons* (logand 7 (ldb (byte 8 48) e))))
    (if (and *t4-held-at* (= 12 (ldb (byte 8 40) e)))
        (destructuring-bind (px py mask) *t4-held-at*
          (let* ((x (ldb (byte 20 0) e)) (y (ldb (byte 20 20) e)) (m (ldb (byte 8 48) e)) (dx (- x px)) (dy (- y py))
                 (moved (unless (= 0 dx dy) (+ (ash 13 40) (ash (logand dy #xFFFFF) 20) (logand dx #xFFFFF))))
                 (pressed (unless (= m mask) (+ (ash 12 40) (ash m 48) (ash (floor *t4-h* 2) 20) (floor *t4-w* 2)))))
            (setf *t4-held-at* (list x y m))
            (cond (moved (when pressed (push pressed *t4-game-events*)) moved)
                  (pressed pressed)
                  (t (%t4-game-event)))))
        e)))

(defun %t4-game-keys (on)
  "The keyboards report keys pressed and let go (ON), or what is typed."
  (setf *t4-raw-keys* on *t4-game-events* '() *t4-game-buttons* 0 *t4u-repeat* nil)
  (unless on (%t4-game-hold nil)))

;;; No controllers and no native controls here; the speaker is sound.lisp's
(unless (find-package '#:kiln-pad)
  (defpackage #:kiln-pad (:use #:cl) (:export #:pad-count #:pad-read #:pad-axis #:pad-button)))
(unless (find-package '#:kiln-swift)
  (defpackage #:kiln-swift (:use #:cl) (:export #:swift-pump #:swift-call)))

(in-package #:kiln-pad)
(defun pad-count () 0)
(defun pad-read (i &optional state) (declare (ignore i state)) nil)
(defun pad-axis (state axis) (declare (ignore state axis)) 0.0)
(defun pad-button (state button) (declare (ignore state button)) nil)

(in-package #:kiln-swift)
(defun swift-pump () nil)
(defun swift-call (name &rest args) (declare (ignore args)) (error "~A: not on the bare desk" name))

(in-package :cl-user)
