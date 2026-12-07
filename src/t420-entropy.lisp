;;;; t420-entropy.lisp -- randomness on a PC with no hardware generator: the T420's.
;;;;
;;;; natrium (keys, nonces: the SSH client's identity and every key exchange) takes its entropy
;;;; from CL-USER::%MODUS-HARDWARE-ENTROPY when an image has one (natrium entropy.lisp), and the
;;;; x64 image's is RDRAND.  The T420's Core i5-2520M is a Sandy Bridge: RDRAND came a generation
;;;; later, and on bare metal there is no /dev/urandom to fall back on.  So the desk keeps its own
;;;; pool, from two sources:
;;;;
;;;;  - A SEED ON THE DISK.  `kiln t420' writes 64 bytes from the build machine's /dev/urandom to
;;;;    the sector *T4-SEED-LBA* names (in the log's region, past the log and the command channel).
;;;;    Each boot reads it into the pool and writes a new one, derived from the pool, back: a boot
;;;;    never starts from where another did, and the disk never holds the pool itself.
;;;;  - TIMING JITTER.  The TSC around a walk through memory varies with the caches, the memory
;;;;    controller's refreshes and the SMIs the firmware takes: the low bits of 2048 such
;;;;    measurements at boot, and 64 more at every draw.  On its own this is the weak part (QEMU's
;;;;    TCG makes it nearly regular), so it is mixed in, never relied on.
;;;;
;;;; Everything goes through SHA-512 (natrium's, which is loaded after this file and asked for at
;;;; run time).  A draw is SHA-512(pool, a counter, fresh jitter); the pool then moves on by a
;;;; hash, so an output never reveals the pool that made it.
;;;;
;;;; THE SAME SECTOR keeps a second seed that does not change: the desk's SSH identity (an Ed25519
;;;; key, kiln-zero-ssh's *SSH-IDENTITY*), so the public key to authorize is the same every boot of
;;;; one disk.  `(kiln-zero-ssh:ssh-pubkey)' prints it.
;;;;
;;;; Sector layout: "T4SEED" 0 0, the pool seed (64 bytes, rewritten each boot), the identity
;;;; seed (32 bytes, never rewritten).

(in-package :cl-user)

;; zero-ssh.lisp (the SSH client's transport, loaded next) puts the Zero's USB Ethernet ring in
;; front of the NIC unless told not to: this machine's NIC is its E1000, used as it is
(defvar *kz-leave-nic* t)

(defvar *t4-seed-lba* nil "The seed's sector: NIL for *T4-LOG-LBA* + 4032.")
(defvar *t4e-pool* nil "The pool: 64 bytes, or NIL before this boot's T4-ENTROPY-BOOT.")
(defvar *t4e-count* 0)
(defvar *t4e-identity* nil "The identity seed from the disk (32 bytes), or NIL.")
(defvar *t4e-from* nil "What the pool was made from this boot: :DISK+JITTER or :JITTER-ONLY.")
(defvar *t4e-scratch* (make-array 8192 :element-type '(unsigned-byte 8)))

(defun %t4e-seed-lba () (or *t4-seed-lba* (+ *t4-log-lba* 4032)))

(defun %t4e-sha512 (bytes)
  (funcall (symbol-function (find-symbol "SHA512" "NATRIUM")) bytes))

(defun %t4e-jitter (n)
  "2N bytes: the low 16 bits of the TSC's count across N short walks of *T4E-SCRATCH*."
  (let ((out (make-array (* 2 n) :element-type '(unsigned-byte 8)))
        (m *t4e-scratch*) (k 0))
    (dotimes (i n out)
      (let ((t0 (modus-int::rdtsc)))
        (dotimes (j 64)
          (setq k (logand (+ k 4099 (aref m k)) 8191))
          (setf (aref m k) (logand (+ (aref m k) j 1) 255)))
        (let ((d (logand (- (modus-int::rdtsc) t0) #xFFFF)))
          (setf (aref out (* 2 i)) (logand d 255)
                (aref out (+ (* 2 i) 1)) (ash d -8)))))))

(defun %t4e-cat (&rest parts)
  (let* ((n (reduce #'+ parts :key #'length))
         (v (make-array n :element-type '(unsigned-byte 8))) (p 0))
    (dolist (x parts v)
      (replace v x :start1 p)
      (incf p (length x)))))

(defun %t4e-tag (string) (map '(vector (unsigned-byte 8)) #'char-code string))

(defun %t4e-u64 (n)
  (let ((v (make-array 8 :element-type '(unsigned-byte 8))))
    (dotimes (i 8 v) (setf (aref v i) (ldb (byte 8 (* 8 i)) n)))))

(defun %t4e-read-seed ()
  "The disk's seed sector as (pool-seed identity-seed), or NIL (no disk, or no seed written)."
  (when (and (fboundp '%t4-disk-p) (%t4-disk-p) (%t4-disk-read (%t4e-seed-lba) 1)
             (loop for c across "T4SEED" for i from 0
                   always (= (mem-ref (+ #x30000 i) :u8) (char-code c))))
    (let ((pool (make-array 64 :element-type '(unsigned-byte 8)))
          (id (make-array 32 :element-type '(unsigned-byte 8))))
      (dotimes (i 64) (setf (aref pool i) (mem-ref (+ #x30008 i) :u8)))
      (dotimes (i 32) (setf (aref id i) (mem-ref (+ #x30048 i) :u8)))
      (list pool (and (find-if #'plusp id) id)))))

(defun %t4e-write-seed (next)
  "Write NEXT (64 bytes) as the disk's pool seed, keeping the identity seed.  T when it went."
  (when (and (%t4-disk-p) (%t4-disk-read (%t4e-seed-lba) 1))
    (dotimes (i 64) (setf (mem-ref (+ #x30008 i) :u8) (aref next i)))
    (%t4-disk-write (%t4e-seed-lba) 1)))

(defun t4-entropy-boot ()
  "Make this boot's pool (the disk's seed, timing jitter, the TSC), write the disk a new seed,
   and give natrium a fresh generator and kiln-zero-ssh the disk's identity.  At the desk's
   start: the core was saved at build time, and whatever pool or generator it held then is the
   same in every boot of it."
  (setq *t4e-pool* nil *t4e-count* 0 *t4e-identity* nil)
  (let ((s (find-symbol "*DEFAULT-DRBG*" "NATRIUM")))      ; natrium's, if one survived the save
    (when (and s (boundp s)) (setf (symbol-value s) nil)))
  (unless (find-package "NATRIUM")
    (return-from t4-entropy-boot :no-natrium))
  (let* ((seed (ignore-errors (%t4e-read-seed)))
         (pool (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 pool") (if seed (first seed) #())
                                      (%t4e-u64 (modus-int::rdtsc)) (%t4e-jitter 2048)
                                      (%t4e-u64 (get-universal-time)) (%t4e-u64 (modus-int::rdtsc))))))
    (setq *t4e-pool* pool
          *t4e-from* (if seed :disk+jitter :jitter-only)
          *t4e-identity* (and seed (second seed)))
    (when seed
      (unless (ignore-errors (%t4e-write-seed (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 next seed") pool))))
        (t4-log "entropy: the new seed was not written")))
    (when (and *t4e-identity* (find-package "KILN-ZERO-SSH"))
      (let ((sk *t4e-identity*))
        (setf (symbol-value (find-symbol "*SSH-IDENTITY*" "KILN-ZERO-SSH"))
              (list sk (funcall (symbol-function (find-symbol "ED25519-PUBLIC-KEY" "NATRIUM")) sk)))))
    (t4-log "entropy: pool from ~(~A~)~:[~;, the SSH identity from the disk~]" *t4e-from* *t4e-identity*)
    *t4e-from*))

(defun %modus-hardware-entropy (n)
  "N bytes for natrium (its *OS-ENTROPY*): SHA-512 of the pool, a counter and fresh jitter."
  (unless *t4e-pool* (t4-entropy-boot))
  (unless *t4e-pool* (error "t420: no entropy pool (natrium is not loaded)"))
  (let ((out (make-array n :element-type '(unsigned-byte 8))) (p 0))
    (loop while (< p n)
          do (let ((block (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 draw") *t4e-pool*
                                                 (%t4e-u64 (incf *t4e-count*))
                                                 (%t4e-u64 (modus-int::rdtsc)) (%t4e-jitter 64)))))
               (replace out block :start1 p)
               (incf p (length block))
               (setq *t4e-pool* (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 step") *t4e-pool* block)))))
    out))
