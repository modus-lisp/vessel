;;; Threads that compile at once, and what leaves a thread's function, one form per line:
;;;   MEM=2048 scripts/run-uefi-cl.sh X.efi "$(cat lock.l)"   (from modus)
;;; Main and 8 slots evaluate at once, so most of them wait for the compiler's lock
;;; (modus %EVAL-LOCK-WAIT): (:LOCK 2130 (2130 ...)), nine times the same number.  Waiting with
;;; Linux's sched_yield made that an illegal instruction: 7 of the 8 were :ERROR.
;;; Then a condition that is no error and a THROW to nowhere: each ends its thread,
;;; (:ESCAPES (:ERROR :ERROR) 3), and not the machine.
(in-package "MODUS-INT")
(%bt-init)
(defun %bt-quantum () (floor (%pc-tsc-hz) 5000))
(defvar *lc* (make-array 128 :initial-element 0))
(defun lc-form (n) (list 'let (list (list 'a n)) (list 'dolist (list 'x (list 'quote (list 1 2 3))) (list 'incf 'a 'x)) (list 'handler-case (list 'unwind-protect 'a (list '+ 1 2)) (list 'error nil 0))))
(defun lc () (let ((s 0)) (dotimes (n 60) (incf s (eval (lc-form n)))) s))
(eval (lc-form 1))
(defvar *lcs* (loop for k below 8 collect (bt-spawn (function lc))))
(defvar *lcm* (lc))
(print (list :lock *lcm* (mapcar (function bt-join) *lcs*)))
(print (list :escapes (mapcar (function bt-join) (list (bt-spawn (lambda () (error (quote storage-condition)))) (bt-spawn (lambda () (throw (quote nowhere) 1))))) (+ 1 2)))
