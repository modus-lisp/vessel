;;; A slot is not preempted while it leaves (%BT-HOLD), one form per line:
;;;   MEM=2048 scripts/run-uefi-cl.sh X.efi "$(cat leave.l)"   (from modus)
;;; The slice is made shorter than a timer tick, and %BT-REC, which the way out and the switch
;;; ask, conses in a loop, as code does that is not native yet: slices end right there.
;;; :LEAVE (3000 ...) when each of 8 slots yielded and slept to its end.  Without %BT-HOLD the
;;; machine died or stopped within the first rounds.
(in-package "MODUS-INT")
(%bt-init)
(defvar *lv* (make-array 128 :initial-element 0))
(defvar *lv-on* nil)
(defvar *lv-junk* nil)
(defun %bt-quantum () (floor (%pc-tsc-hz) 20000))
(defun %bt-rec (i) (when *lv-on* (dotimes (k 40) (setq *lv-junk* (make-list 40)))) (+ (%bt-table) 256 (* i 128)))
(defun lv () (let ((me (percpu-ref 16))) (dotimes (n 3000) (setf (svref *lv* me) (+ n 1)) (if (= 0 (mod n 50)) (%sleep-ms 1) (bt-yield))) (svref *lv* me)))
(setq *lv-on* t)
(defvar *lvs* (loop for k below 8 collect (bt-spawn (function lv))))
(defvar *lvr* (mapcar (function bt-join) *lvs*))
(setq *lv-on* nil)
(print (list :leave *lvr*))
