;;;; pc-kepler-compute.lisp -- programs on the shader processors of a GK104, GK106 or GK107 without a picture
;;;; (class A0C0): a kernel run by every thread of a grid of groups, reading and writing memory by address.
;;;; As Mesa's nve4_compute.c does it.  After NVG-UP.

(in-package :cl-user)

(defvar *nvx* nil "What compute needs: a plist.")

(defun nvx-m (method &rest data) (apply #'nv-mthd 1 method data))

(defun nvx-up ()
  "The compute class on the graphics channel."
  (when *nvq* (return-from nvx-up (setq *nvx* (list :job 0 :jobs (getf *nvq* :jobs)))))      ; there since NVR-GR-UP
  (let* ((code (nv3-memory #x40000 :small t)) (temp (nv3-memory #x100000)) (jobs (nv3-memory #x10000 :sysmem t))
         (hi (%nv3-hi (second temp))) (lo (%nv3-lo (second temp))) (each (logand (floor #x100000 (getf (getf *nvg* :units) :total)) (lognot #x7FFF))))
    (setq *nvx* (list :code code :base (second code) :next 0 :jobs jobs :job 0))
    (nvg-submit
     (append (nvx-m 0 #xA0C0) (nvx-m #x0790 hi lo) (nvx-m #x02E4 0 each #xFF) (nvx-m #x02F0 0 each #xFF)
             (nvx-m #x077C #xFF000000) (nvx-m #x0214 #xFE000000)
             (nvx-m #x1608 (%nv3-hi (second code)) (%nv3-lo (second code))) (nvx-m #x0310 #x300) (nvx-m #x2608 7)
             (nvx-m #x1698 #x1011)))
    (nvg-sync)))

(defun nvx-kernel (program &key (registers 32))
  "The program (pc-kepler-asm.lisp's) in the card: (start registers)."
  (when *nvq* (return-from nvx-kernel (nvr-kernel program :registers registers)))
  (let* ((v (nvk-asm program)) (at (getf *nvx* :next)) (code (getf *nvx* :code)) (pa 0))
    (when (> (+ at (* 4 (length v)) 256) #x40000)                                           ; full: another block, further on
      (setq code (nv3-memory (max #x40000 (+ 256 (* 4 (length v)))) :small t) at 0)
      (when (< (second code) (getf *nvx* :base)) (error "nv: no room for more programs"))
      (setf (getf *nvx* :code) code))
    (setq pa (+ (first code) at))
    (dotimes (i (length v)) (nv-vram-w32 (+ pa (* 4 i)) (svref v i)))
    (nv-vram-r32 pa)
    (setf (getf *nvx* :next) (* 128 (ceiling (+ at (* 4 (length v)) 128) 128)))
    (list (+ at (- (second code) (getf *nvx* :base))) registers)))                          ; it is started by where it is from the first

(defun nvx-job (at kernel groups threads buffers &optional (shared 0))
  "KERNEL by GROUPS (x y z) of THREADS (x y z) each, with the constant BUFFERS, (index address bytes) each, and SHARED
   bytes of memory a group: its 64 words at AT."
  (when *nvq* (return-from nvx-job (nvr-job at kernel groups threads buffers shared)))
  (let ((q (make-array 64 :initial-element 0)))
    (flet ((put (lo size v) (let ((i (ash lo -5))) (setf (svref q i) (logior (svref q i) (ash (ldb (byte size 0) v) (logand lo 31)))))))
      (dolist (b '(250 251 252 253 254 255 366 368 378)) (put b 1 1))           ; caches emptied before, writes seen after
      (put 1528 8 #x30) (put 576 4 6) (put 256 32 (first kernel)) (put 1496 8 (second kernel))
      (put 384 32 (first groups)) (put 416 16 (second groups)) (put 432 16 (third groups))
      (put 592 16 (first threads)) (put 608 16 (second threads)) (put 624 16 (third threads))
      (put 1504 24 #x800) (put 669 3 (cond ((<= shared #x4000) 1) ((<= shared #x8000) 2) (t 3)))
      (put 544 18 (* 256 (ceiling shared 256))) (put 1467 5 1)                   ; one barrier
      (loop for (i va bytes) in buffers
            do (put (+ 640 i) 1 1) (put (+ 928 (* 64 i)) 32 (%nv3-lo va)) (put (+ 960 (* 64 i)) 8 (%nv3-hi va)) (put (+ 975 (* 64 i)) 17 bytes)))
    (dotimes (i 64) (%nvg-w32 (+ at (* 4 i)) (svref q i)))))

(defun nvx-wait () "What to submit to wait until every job is done." (nvx-m #x0110 0))
(defun nvx-start (va &optional (wait t))
  "What to submit to run the job whose words are at VA; WAIT: and that nothing after it starts before it is done."
  (when *nvq* (return-from nvx-start (nvr-start va wait)))
  (append (nvx-m #x02B4 (ash va -8)) (nvx-m #x02BC 3) (when wait (nvx-wait))))

(defun nvx-run (kernel groups threads buffers)
  "A job in one of 256 slots: what to submit."
  (let* ((n (getf *nvx* :job)) (jobs (getf *nvx* :jobs)))
    (when (zerop n) (nvg-sync))                             ; the slots go round: what they said is done
    (setf (getf *nvx* :job) (mod (+ n 1) 256))
    (nvx-job (+ (first jobs) (* 256 n)) kernel groups threads buffers)
    (nvx-start (+ (second jobs) (* 256 n)))))

(defparameter *nvx-squares*
  '((:sreg 0 #x21) (:sreg 1 #x25) (:imad 0 1 (:i 64) 0) (:shl 2 0 (:i 2)) (:iadd 4 2 (:c 0 0)) (:mov 5 (:c 0 4))
    (:imul 3 0 0) (:iadd 3 3 (:i 7)) (:store 3 4 0) (:exit)))

(defun nvx-test (&optional (n 65536))
  "Word I of N := I*I+7, by the card: how many are wrong, the first of them, and the time."
  (unless *nvx* (nvx-up))
  (let* ((b (nv3-memory (* 4 n) :sysmem t)) (k (nvx-kernel *nvx-squares*)) (c (nv3-memory 4096 :sysmem t)) (t0 (get-internal-real-time)))
    (%nvg-w32 (first c) (%nv3-lo (second b))) (%nvg-w32 (+ 4 (first c)) (%nv3-hi (second b)))
    (dotimes (i n) (%nvg-w32 (+ (first b) (* 4 i)) #xDEADBEEF))
    (setq t0 (get-internal-real-time))
    (nvg-submit (nvx-run k (list (floor n 64) 1 1) '(64 1 1) (list (list 0 (second c) 256)))) (nvg-sync)
    (let ((us (floor (* 1000000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
      (loop with first = nil for i below n for w = (%nvg-r32 (+ (first b) (* 4 i)))
            count (unless (= w (logand (+ 7 (* i i)) #xFFFFFFFF)) (unless first (setq first (list i (format nil "~X" w)))) t) into bad
            finally (return (list :wrong bad :first first :us us))))))
