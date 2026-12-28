;;;; falcon-test.lisp -- the assembler and compiler for the engine's own processors (src/pc-kepler-falcon.lisp), and the
;;;; programs that switch its channels (src/pc-kepler-switch.lisp) beside nouveau's.
;;;;   sbcl --script test/falcon-test.lisp        (from vessel's root; Modus runs it too)

(in-package :cl-user)
(dolist (f '("src/pc-kepler-gr-data" "src/pc-kepler-falcon" "src/pc-kepler-switch" "test/nouveau-falcons" "test/falcon-machine" "test/falcon-rig"))
  (load (format nil "~A.lisp" f)))
(defvar *wrong* 0)
(defun check (name ok) (unless ok (incf *wrong*) (format t "WRONG: ~A~%" name)))

;;; the assembler: nouveau's programs read back and assembled again are nouveau's programs
(dolist (w (list *nouveau-hub-code* *nouveau-cluster-code*))
  (let* ((read (fm-decode w)) (again (nvf-assemble (fm-again read))))
    (check "nouveau's code again" (and (> (length read) 500) (not (mismatch again (subseq w 0 (length again)))) (every #'zerop (subseq w (length again)))))))

;;; the compiler: a function, its arguments, and what it gives
(defparameter *cases*
  '((((defun f (a b) (- (+ (* a 8) (ash b -3)) 5))) (100 80) 805)
    (((defun f (a b) (* a b))) (300 700) 210000)
    (((defun f (a b) (logior (logand a #xFFFFFF00) (logxor b #x12345678) #x80000000))) (#x1234567 #xFF) #x93375787)
    (((defun f (a b) (ldb (byte 11 5) (lognot (+ a b))))) (12345 678) #.(ldb (byte 11 5) (lognot (+ 12345 678))))
    (((defun f (a b) (let ((n 0)) (dotimes (i a) (loop for k from i below b by 3 do (when (or (= k 7) (and (> k i) (not (logbitp 0 k)))) (incf n k)))) n))) (9 20)
     #.(let ((n 0)) (dotimes (i 9) (loop for k from i below 20 by 3 do (when (or (= k 7) (and (> k i) (not (logbitp 0 k)))) (incf n k)))) n))
    (((defun f (a b) (case a ((1 2) 10) (3 (setq b (+ b 1)) b) (t 30)))) (3 7) 8)
    (((defun f (a b) (case a ((1 2) 10) (3 (setq b (+ b 1)) b) (t 30)))) (2 7) 10)
    (((defun f (a b) (case a ((1 2) 10) (3 (setq b (+ b 1)) b) (t 30)))) (9 7) 30)
    (((defun f (a b) (+ (if (<= a b) 1 0) (if (< a b) 2 0) (if (>= a b) 4 0) (if (/= a b) 8 0) (if (zerop a) 16 0) (if (plusp a) 32 0)))) (5 5) 37)
    (((defun f (a b) (+ (if (<= a b) 1 0) (if (< a b) 2 0) (if (>= a b) 4 0) (if (/= a b) 8 0) (if (zerop a) 16 0) (if (plusp a) 32 0)))) (0 5) 27)
    (((defun f (a b) (list-of b a 3 4)) (defun list-of (p q r s) (+ (* 1000 p) (* 100 q) (* 10 r) s))) (1 2) 2134)       ; arguments change places
    ;; what F keeps while G runs is where G does not go
    (((defun g (x) (let ((a (+ x 1)) (b (+ x 2)) (c (+ x 3)) (d (+ x 4))) (+ (* a b) (* c d))))
      (defun f (a b) (let ((c (+ a b)) (d (- a b)) (e (* a b)) (h (+ a 9))) (+ (g a) (* 2 (g b)) c d e h))))
     (20 3) #.(flet ((g (x) (+ (* (+ x 1) (+ x 2)) (* (+ x 3) (+ x 4))))) (+ (g 20) (* 2 (g 3)) 23 17 60 29)))
    (((defvar v 5) (defbuffer room 64) (defun f (a b) (dotimes (i 16) (setf (mem (+ room (* 4 i))) (+ v i))) (setq v (mem (+ room 4 (* 4 a)))) (+ v b))) (3 100) 109)
    (((defun f (a b) (let ((n 0) (x a)) (loop until (zerop x) do (setq x (ash x -1)) (incf n)) (loop repeat b do (setq n (* n 2))) (loop while (> n 1000) do (decf n 1000)) n))) (77777 9) 704)))
(loop for (program args value) in *cases* for i from 0
      do (let ((got (handler-case
                        (destructuring-bind (code data &rest rest)
                            (multiple-value-list (nvf-compile (append `((defbuffer io 16) (defun start () (setf (mem io) (f ,@args)))) program)))
                          (declare (ignore rest))
                          (svref (fm-run code data nil nil) 0))
                      (error (e) (princ-to-string e)))))
           (check (format nil "case ~D: ~A, not ~A" i got value) (eql got value))))

;;; the programs: what they do to the engine is what nouveau's do
(defun with-lists (data lists)
  "DATA as nouveau leaves it: each list's words after the last, and at AT where they are."
  (let ((d (coerce data 'list)))
    (loop for (at words) in lists
          do (let ((star (max (elt d (/ at 4)) (elt d (+ 1 (/ at 4))))))
               (setq d (append (subseq d 0 (/ star 4)) words))
               (setf (elt d (+ 1 (/ at 4))) (+ star (* 4 (length words))))))
    (coerce d 'vector)))
(defvar *ours* (nvf-programs (list *nvk-gr-hub*) (list *nvk-gr-gpc0* *nvk-gr-gpc1*) (list *nvk-gr-tpc*) (list *nvk-gr-ppc*)))
(defvar *theirs*
  (list (list *nouveau-hub-code* (with-lists *nouveau-hub-data* (list (list 0 (nvf-registers (list *nvk-gr-hub*) 0)))))
        (list *nouveau-cluster-code* (with-lists *nouveau-cluster-data*
                                       (list (list 0 (nvf-registers (list *nvk-gr-gpc0* *nvk-gr-gpc1*) #x418000)) (list 4 (nvf-registers (list *nvk-gr-tpc*) #x419800))
                                             (list 8 (nvf-registers (list *nvk-gr-ppc*) #x41BE00)))))))
(defun same (name which events &rest more)
  (flet ((run (programs) (destructuring-bind (code data &rest rest) (nth which programs) (declare (ignore rest)) (multiple-value-list (apply #'rig-run code data events more)))))
    (destructuring-bind ((a ma) (b mb)) (list (run *theirs*) (run *ours*))
      (check (format nil "~A: ~D and ~D events done" name (length a) (length b)) (= (length a) (length b) (+ 1 (length events))))
      (loop for x in a for y in b for i from 0
            ;; nouveau's cluster program writes 700h to the routes of the interrupts where it means 0: a register used twice
            do (check (format nil "~A, event ~D: ~S and ~S" name i (set-difference x y :test #'equal) (set-difference y x :test #'equal))
                      (equal (substitute '(#x1C 0 0) '(#x1C 0 #x700) x :test #'equal) y)))
      (maphash (lambda (k v) (check (format nil "~A: memory at ~S" name k) (eql v (gethash k mb 0)))) ma))))

(defvar *channels*                              ; two of them, the second with registers to write the first time
  (append (loop for (channel context) in '((#x123000 #x7100000) (#x456000 #x107200000))
                append (list (cons (cons #x80000002 (+ channel #x210)) (logior 4 (logand context #xFFFFFFFF))) (cons (cons #x80000002 (+ channel #x214)) (ash context -32))))
          (list (cons '(1 . #x107200000) 70) (cons '(1 . #x107200004) #x72001))
          (loop for i below 70 append (list (cons (cons 1 (+ #x7200100 (* 8 i))) (+ #x400000 (* 4 i))) (cons (cons 1 (+ #x7200104 (* 8 i))) (* i i))))))
(let ((a #x80000123) (b #x80000456))
  (same "the hub" 0 (list (list :order 1 a) (list :switch a 0) (list :switch 0 a) (list :switch a b) (list :switch b a) (list :switch a b) (list :switch b 0)
                          '(:order 7 5) '(:switch 0 0) '(:interrupt #x8200))
        :memory *channels* :bus '((#x409604 . #x30003))))
(dolist (primitives '(3 0))
  (dotimes (g 3)
    (same (format nil "cluster ~D" g) 1 '((:order 0 #x71000) (:order 1 #x71000) (:order 2 #x71000) (:order 3 #x72000) (:order 9 1))
          :bus (list (cons (+ #x500C30 (* g #x8000)) primitives)) :own (list (cons #x608 (+ 2 (logand g 1))) (cons #x618 g) (cons #x804 #x4300)))))
;;; a method that firmware is to do: nouveau's program forgets which interrupt it is in, and is in it for ever
(check "a firmware method"
       (equal (car (last (rig-run (first (first *ours*)) (second (first *ours*)) '((:interrupt #x400)) :bus '((#x409604 . #x30003) (#x400704 . #x51234) (#x400708 . 77) (#x400714 . #xA097)))))
              '((#x810 0 77) (#x80C 0 #x51234) (#x808 0 #xA097) (#x814 0 3) (#xC1C 0 1) (:bus #x400144 #x100))))
(format t "falcon-test: ~A; the hub's program is ~D words, nouveau's ~D; a cluster's ~D, nouveau's ~D~%" (if (zerop *wrong*) "ok" (format nil "~D wrong" *wrong*))
        (length (first (first *ours*))) (+ 1 (position 0 *nouveau-hub-code* :test-not #'eql :from-end t)) (length (first (second *ours*))) (+ 1 (position 0 *nouveau-cluster-code* :test-not #'eql :from-end t)))
