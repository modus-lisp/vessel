;;;; life.lisp -- Conway's Life in a window: the smallest app to put on the desk from a pea.
;;;;
;;;; An app is a function of a framebuffer that returns its handlers: keys, the pointer, and a
;;;; tick, called every frame, true when it drew.  It gets on the menu by a desk setup hook.

(defpackage :life (:use :cl) (:export #:life-app))
(in-package :life)

(defconstant +cell+ 6)

(defun seed (g seed)
  (dotimes (i (length g) g)
    (setf seed (logand (+ (* seed 1103515245) 12345) #x7FFFFFFF)
          (aref g i) (if (zerop (logand (ash seed -16) 3)) 1 0))))

(defun evolve (a b w h)
  "The generation after A into B, both W x H, the edges joined."
  (dotimes (y h b)
    (let ((up (* w (mod (- y 1) h))) (at (* w y)) (down (* w (mod (+ y 1) h))))
      (dotimes (x w)
        (let* ((l (if (zerop x) (- w 1) (- x 1))) (r (if (= x (- w 1)) 0 (+ x 1)))
               (n (+ (aref a (+ up l)) (aref a (+ up x)) (aref a (+ up r))
                     (aref a (+ at l)) (aref a (+ at r))
                     (aref a (+ down l)) (aref a (+ down x)) (aref a (+ down r)))))
          (setf (aref b (+ at x)) (if (or (= n 3) (and (= n 2) (= 1 (aref a (+ at x))))) 1 0)))))))

(defun life-app (fb)
  (let* ((w (floor (glass:fb-width fb) +cell+)) (h (floor (glass:fb-height fb) +cell+))
         (a (make-array (* w h) :element-type '(unsigned-byte 8)))
         (b (make-array (* w h) :element-type '(unsigned-byte 8)))
         (at 0) (gen 0))
    (flet ((start () (seed a (logand (get-internal-real-time) #xFFFFFF)) (setf gen 0)))
      (start)
      (values (lambda (down key) (when (and down (eql key 32)) (start)))        ; space: again
              nil
              (lambda ()
                (let ((now (get-internal-real-time)))
                  (when (> (- now at) (floor internal-time-units-per-second 12))
                    (setf at now)
                    (glass:fb-fill fb #x10141a)
                    (dotimes (y h)
                      (dotimes (x w)
                        (when (= 1 (aref a (+ x (* y w))))
                          (glass:fb-rect fb (* x +cell+) (* y +cell+) (- +cell+ 1) (- +cell+ 1) #x5fd38a))))
                    (evolve a b w h)
                    (rotatef a b)
                    (when (> (incf gen) 1500) (start))
                    t)))))))

(defun on-desk (desk dw dh)
  (cl-user::%kiln-desk-register-app desk "Life" #'life-app :width (min dw 480) :height (min dh 360)))

(pushnew 'on-desk cl-user::*kiln-desk-setup-hooks*)
