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
;;;;  - RDRAND, on a machine that has it (modus boot-x64.lisp leaves its routine's address at
;;;;    #x1D100): 32 bytes at boot and 8 at every draw.
;;;;  - WHAT THE PERSON DOES.  The TSC's low 16 bits at every key and pointer movement made on
;;;;    this machine (not a remote viewer's: that one could choose its moments).
;;;;
;;;; IS IT ENOUGH?  A disk with a seed, or a machine with RDRAND, is from the start.  A copy of a
;;;; public image on an older machine has only the jitter, until *T4E-EVENTS-ENOUGH* movements
;;;; have gone in: T4-ENTROPY-READY says so, and nothing makes a lasting key before it does
;;;; (t420-remote.lisp).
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

(defvar *t4e-ring* (make-array 512 :element-type '(unsigned-byte 8)) "The last 256 events' TSC, 16 bits each.")
(defvar *t4e-events* 0 "Events counted this boot.")
(defvar *t4e-mixed* 0 "...of which the pool has had these.")
(defvar *t4e-last* nil "The last event: the same one again (a key held down) is the clock's, not a person's.")
(defparameter *t4e-events-enough* 256 "Events that make a pool by themselves, at a bit each.")

(defun t4-entropy-event (e)
  "The desk read E from this machine's keyboard or pointer."
  (unless (equal e *t4e-last*)
    (let ((c (logand (modus-int::rdtsc) #xFFFF)) (k (* 2 (logand *t4e-events* 255))))
      (setf (aref *t4e-ring* k) (logand c 255) (aref *t4e-ring* (+ k 1)) (ash c -8)
            *t4e-last* e *t4e-events* (+ 1 *t4e-events*)))))

(defun %t4e-random32 ()
  "32 bits from RDRAND, or NIL: none here, or it failed ten times in a row.  Boot leaves a routine for it and
   its tagged address at #x1D100, 0 where the processor has none (modus boot-x64.lisp).  Called directly:
   modus' own %HW-RANDOM32 is only in an image built with modus' SSH, which a desk's is not."
  (when (= (logand (mem-ref #x1D100 :u32) 15) 3)
    (funcall (mem-ref #x1D100 :u64))))

(defun %t4e-rdrand (n)
  "4N bytes from RDRAND, or none: no RDRAND here, or it failed."
  (let ((out (make-array (* 4 n) :element-type '(unsigned-byte 8))))
    (if (dotimes (i n t)
          (let ((w (%t4e-random32)))
            (unless w (return nil))
            (dotimes (k 4) (setf (aref out (+ (* 4 i) k)) (logand (ash w (* -8 k)) 255)))))
        out
        #())))

(defvar *t4e-rdrand* nil "T when this boot's pool had RDRAND's bytes.")

(defun t4-entropy-ready ()
  "100 when the pool is fit to make a lasting key from; else how far along it is, in percent."
  (if (or *t4e-rdrand* (eq *t4e-from* :disk+jitter)) 100
      (min 100 (floor (* 100 *t4e-events*) *t4e-events-enough*))))

(defun t4-entropy-renew ()
  "Have natrium seed its generator again, from the pool as it is now: one seeded at the desk's
   start, by a page Web fetched say, would otherwise go on as it began."
  (let ((s (and (find-package "NATRIUM") (find-symbol "*DEFAULT-DRBG*" "NATRIUM"))))
    (when (and s (boundp s)) (setf (symbol-value s) nil))))

(defun %t4e-seed-lba ()
  "The seed's sector, or NIL: the desk's log is a file (pc-files.lisp) and no seed is beside it."
  (or *t4-seed-lba* (and (not *t4-log-text*) (+ *t4-log-lba* 4032))))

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
  (when (and (fboundp '%t4-disk-p) (%t4-disk-p) (%t4e-seed-lba) (%t4-disk-read (%t4e-seed-lba) 1)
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
  (setq *t4e-pool* nil *t4e-count* 0 *t4e-identity* nil *t4e-events* 0 *t4e-mixed* 0)
  (let ((s (find-symbol "*DEFAULT-DRBG*" "NATRIUM")))      ; natrium's, if one survived the save
    (when (and s (boundp s)) (setf (symbol-value s) nil)))
  (unless (find-package "NATRIUM")
    (return-from t4-entropy-boot :no-natrium))
  (let* ((seed (ignore-errors (%t4e-read-seed)))
         (hw (%t4e-rdrand 8))
         (pool (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 pool") hw (if seed (first seed) #())
                                      (%t4e-u64 (modus-int::rdtsc)) (%t4e-jitter 2048)
                                      (%t4e-u64 (get-universal-time)) (%t4e-u64 (modus-int::rdtsc))))))
    (setq *t4e-pool* pool
          ;; (the same word over and over is a broken one's answer)
          *t4e-rdrand* (and (plusp (length hw)) (find-if (lambda (b) (/= b (aref hw 0))) hw) t)
          *t4e-from* (if seed :disk+jitter :jitter-only)
          *t4e-identity* (and seed (second seed)))
    (when seed
      (unless (ignore-errors (%t4e-write-seed (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 next seed") pool))))
        (t4-log "entropy: the new seed was not written")))
    (when (and *t4e-identity* (find-package "KILN-ZERO-SSH"))
      (let ((sk *t4e-identity*))
        (setf (symbol-value (find-symbol "*SSH-IDENTITY*" "KILN-ZERO-SSH"))
              (list sk (funcall (symbol-function (find-symbol "ED25519-PUBLIC-KEY" "NATRIUM")) sk)))))
    (t4-log "entropy: pool from ~(~A~)~:[~;, rdrand~]~:[~;, the SSH identity from the disk~]" *t4e-from* *t4e-rdrand* *t4e-identity*)
    *t4e-from*))

(defun %modus-hardware-entropy (n)
  "N bytes for natrium (its *OS-ENTROPY*): SHA-512 of the pool, a counter and fresh jitter."
  (unless *t4e-pool* (t4-entropy-boot))
  (unless *t4e-pool* (error "t420: no entropy pool (natrium is not loaded)"))
  (let ((events *t4e-events*))
    (unless (= events *t4e-mixed*)
      (setq *t4e-pool* (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 events") *t4e-pool* *t4e-ring*))
            *t4e-mixed* events)))
  (let ((out (make-array n :element-type '(unsigned-byte 8))) (p 0))
    (loop while (< p n)
          do (let ((block (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 draw") *t4e-pool*
                                                 (%t4e-u64 (incf *t4e-count*))
                                                 (%t4e-u64 (modus-int::rdtsc)) (%t4e-jitter 64) (%t4e-rdrand 2)))))
               (replace out block :start1 p)
               (incf p (length block))
               (setq *t4e-pool* (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 step") *t4e-pool* block)))))
    out))
