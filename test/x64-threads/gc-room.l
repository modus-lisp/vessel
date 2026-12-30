;;; NO LOCK ARENA ON BARE x64, so a collection copies nothing but region 0 and cannot run past
;;; what it copies into, full as it may be (modus docs/x64-bare-threads.md, The heap).
;;; MODUS_X64_THREADS=1 image, one form per line, last line (:GC-ROOM :PASS):
;;;   MEM=2048 scripts/run-uefi-cl.sh X.efi "$(cat gc-room.l)" "$(cat gc-room-2.l)"   (from modus)
;;; Any image, any heap: MEM=1100 gives a sized-heap image the fixed layout.
(in-package "MODUS-INT")
(defvar *x* (cons 1 2))
(defvar *pg* (%mmap-exec-page 4096))
(dotimes (i 64) (%gc-write64 (+ *pg* (* 8 i)) (%val->word *x*)))
(defvar *w* (%gc-read64 *pg*))
(%gc-write64 #xBC00 *pg*)
(%gc-write64 #xBC08 (+ *pg* 512))
(%bt-init)
(defvar *bad* 0)
(defvar *q* 0)
(defvar *keep* nil)
(defvar *v* (make-array 10 :initial-element nil))
(defvar *n* (make-array 4 :initial-element 0))
(defun say (ok what &rest more) (unless ok (setq *bad* (+ *bad* 1))) (format t "~&~:[FAIL~;ok  ~] ~a ~s~%" ok what more))
(defun rw (o) (%gc-read64 (+ (%gc-region-0) o)))
(defun in0 (x) (<= (rw 0) (logand (%val->word x) -16) (+ (rw 0) (rw 16) -1)))
(defun vec (k) (make-array 10000 :initial-element k))
(defun vok (x k) (let ((ok (= (length x) 10000))) (dotimes (i (length x)) (unless (eql (svref x i) k) (setq ok nil))) ok))
(defun intact () (and (loop for l across *v* for k from 0 always (loop for x in l always (vok x k))) (loop for x in *keep* always (vok x 77))))
;; a thread makes 4 MB and 50 symbols under the runtime lock, then sleeps on
(defun tw (k) (%rt-enter) (let ((l nil)) (dotimes (i 50) (push (vec k) l) (intern (format nil "GCR-~d-~d" k i))) (setf (svref *v* k) l)) (%rt-leave) (loop (when (= *q* 1) (return k)) (%sleep-ms 2)))
(defun paint (a) (dotimes (i 1000000) (setf (mem-ref (+ a (* 8 i)) :u64) 12345)))
(defun hurt (a) (let ((d 0)) (dotimes (i 1000000) (unless (eql (mem-ref (+ a (* 8 i)) :u64) 12345) (setq d (+ d 1)))) d))
;; region 0 full of live data, to 200 KB of its end; no allocation from here to the collection
(defun fill-up () (setq *keep* nil) (%gc-collect-region-0) (let ((end (+ (rw 0) (rw 16)))) (set-alloc-limit (- end 4096)) (loop (when (> (+ (get-alloc-ptr) 200000) end) (return nil)) (setq *keep* (cons (vec 77) *keep*)))))
;; PAINTED: the bytes after the upper semispace are the guard's, free: paint and compare them
(defun full (what painted) (fill-up) (let* ((end (+ (rw 8) (rw 16))) (p (and painted (> (rw 8) (rw 0))))) (when p (paint end)) (setf (svref *n* 0) (- (get-alloc-ptr) (rw 0))) (%gc-collect-region-0) (setf (svref *n* 1) (- (get-alloc-ptr) (rw 0)) (svref *n* 2) (if p (hurt end) 0) (svref *n* 3) (if (intact) 1 0)) (setq *keep* nil) (say (and (> (svref *n* 0) (- (rw 16) 300000)) (<= 0 (svref *n* 1) (rw 16)) (= 0 (svref *n* 2)) (= 1 (svref *n* 3))) what :live (svref *n* 0) :copied (svref *n* 1) :of (rw 16) :guard p (svref *n* 2))))
