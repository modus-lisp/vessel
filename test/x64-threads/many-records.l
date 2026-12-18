;;; Threads in records 16 and up are collector roots (MODUS_X64_THREADS=1 image, an
;;; overflow region or a JIT arena with room for 8 blocks), one form per line:
;;;   MEM=2048 scripts/run-uefi-cl.sh X.efi "$(cat many-records.l)"   (from modus)
;;; 20 threads take records 4..23.  Each holds a list on its own stack only and notes
;;; its address before and after main's collections: :MOVED is all 1 (every stack was
;;; scanned and its slot updated) and :RES the record numbers (every list intact).
;;; With the collector's record walk stopped at 16, records 16..23 showed 0.
(in-package "MODUS-INT")
(%bt-init)
(defvar *q* 0)
(defvar *w0* (make-array 64 :initial-element 0))
(defvar *w1* (make-array 64 :initial-element 0))
(defun tw5 (k)
  (let ((l (loop for j below 64 collect (+ (* k 1000) j))))
    (setf (svref *w0* k) (%val->word l))
    (loop (when (= *q* 1) (return nil)) (make-list 300) (%sleep-ms 1))
    (setf (svref *w1* k) (%val->word l))
    (let ((ok t)) (loop for j below 64 for x in l do (unless (eql x (+ (* k 1000) j)) (setq ok nil)))
      (if (and ok (= (length l) 64)) k (- -1 k)))))
(defun tw5s () (tw5 (percpu-ref 16)))
(defvar *ths* (loop for k below 20 collect (bt-spawn (function tw5s))))
(print (list :spawned (length *ths*) :last (car (last *ths*)) :nrecs (%bt-nrecs)))
(%sleep-ms 200)
(dotimes (r 8) (%gc-collect-region-0) (dotimes (z 20) (make-list 20000)) (%sleep-ms 20))
(setq *q* 1)
(let ((vs (mapcar (function bt-join) *ths*)))
  (print (list :res vs))
  (print (list :moved (loop for i in *ths* collect (if (= (svref *w0* i) (svref *w1* i)) 0 1)))))
(print :many-records-done)
