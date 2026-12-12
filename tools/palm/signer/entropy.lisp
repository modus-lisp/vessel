;;;; tools/palm/signer/entropy.lisp -- the Palm Tungsten|E2's entropy for natrium (a boot payload's
;;;; --pre file: natrium looks for CL-USER::%MODUS-HARDWARE-ENTROPY as it loads).  The PXA255 has no
;;;; RNG, and bare Modus has no /dev/urandom, so without this natrium's DRBG cannot seed at all.
;;;;
;;;; As modus net/jitter-ppcmac.lisp: timing jitter, health-tested, conditioned with SHA-512.  One
;;;; sample: how many reads of RAM (at addresses from an LCG over up to 1 MB of the semispaces, so
;;;; that some miss the PXA255's 32 KB data cache) fit between two edges 64 ticks apart of the OS
;;;; timer (OSCR, 3.6864 MHz: 17 us, about 3500 core cycles; *PALM-JITTER-TICKS*, now 128).  The count moves with cache misses,
;;;; SDRAM refresh and the bus; its low byte is the sample.
;;;;
;;;; NOT YET MEASURED ON THE DEVICE.  Credited half a bit a sample (H = 0.5, half what the Mac's
;;;; source is credited): 2048 samples for each 64-byte SHA-512 output.  Under QEMU, whose timing is
;;;; the emulator's, a sample's commonest value was 46-60% of them, with runs of up to 37, which the
;;;; tests for H = 1 refused on most boots; H = 0.5 is what that much bunching still carries.  Health
;;;; tests on each sample (SP 800-90B 4.4, H = 0.5, alpha = 2^-20): a run of 41 equal values fails
;;;; (the Repetition Count Test), as do 410 of a 512-sample window equal to its first (the Adaptive
;;;; Proportion Test); eight failed collections in a row are an error -- natrium then refuses to make
;;;; a key or a nonce, rather than make a weak one.  PALM-JITTER-STATS sums a run up, for measuring.
;;;;
;;;; The stub's variables (modus boot/boot-arm32-cl.lisp, VA #x1000): +16 the semispace's bytes,
;;;; +44 B, the semispaces' base.  The OS timer is mapped at VA #x0E800000 (OSCR at +#x10).

(in-package :cl-user)

(defvar *palm-jitter-calls* 0)
(defvar *palm-jitter-ticks* 128
  "A sample's window, in OS timer ticks (3.6864 MHz).  Under QEMU 64 left about 19 reads a window,
bunched in a few values; 128 gives twice the reads.  The device's number is to be measured (PALM-JITTER-STATS).")

(defun %palm-oscr () (modus-int::mem-ref #x0E800010 :u16))

(defun %palm-jitter-collect (buf n)
  "N samples into BUF (at least 2N+8 long), two bytes each: 1 if every health test passed, else 0."
  (let* ((base (modus-int::mem-ref #x102C :u32))
         (span (min #x100000 (* 2 (modus-int::mem-ref #x1010 :u32))))
         (mask (1- (ash 1 (1- (integer-length span)))))
         (x 12345) (acc 0) (prev -1) (run 0) (first 0) (count 0) (ok 1))
    (setq *palm-jitter-calls* (logand (+ *palm-jitter-calls* 1) #xFFFFFF))
    (dotimes (i n)
      (let ((t0 (%palm-oscr)))
        (loop while (= (%palm-oscr) t0))
        (let ((start (%palm-oscr)) (k 0))
          (loop while (< (logand (- (%palm-oscr) start) #xFFFF) *palm-jitter-ticks*)
                do (setq x (logand (+ (* x 5) 40961) mask))
                   (setq acc (logxor acc (modus-int::mem-ref (+ base (logand x -4)) :u8)))
                   (setq k (+ k 1)))
          (let ((s (logand k 255)))
            (setf (aref buf (* 2 i)) s)
            (setf (aref buf (+ 1 (* 2 i))) (logand (ash k -8) 255))
            (if (= s prev)
                (progn (setq run (+ run 1)) (when (>= run 41) (setq ok 0)))
                (progn (setq prev s) (setq run 1)))
            (if (zerop (logand i 511))
                (progn (setq first s) (setq count 1))
                (when (= s first)
                  (setq count (+ count 1))
                  (when (>= count 410) (setq ok 0))))))))
    ;; the reads' XOR, the call count and the timer now: in the hash, credited nothing
    (setf (aref buf (* 2 n)) (logand acc 255))
    (setf (aref buf (+ 1 (* 2 n))) (logand *palm-jitter-calls* 255))
    (setf (aref buf (+ 2 (* 2 n))) (logand (ash *palm-jitter-calls* -8) 255))
    (setf (aref buf (+ 3 (* 2 n))) (logand (%palm-oscr) 255))
    ok))

(defun %palm-jitter-block ()
  "64 conditioned bytes (SHA-512 of 2048 health-tested samples), or NIL after eight failed tries.
A failed collection is thrown away whole; what is kept passed every test on its own samples.  (QEMU
on a loaded host stops the emulated CPU now and then, which reads as a stuck run: three tries
were not always enough there.  A source that is really stuck fails all eight.)"
  (let ((buf (make-array 4104 :element-type '(unsigned-byte 8) :initial-element 0)) (tries 0) (h nil))
    (loop
      (when (or h (>= tries 8)) (return h))
      (setq tries (+ tries 1))
      (when (= (%palm-jitter-collect buf 2048) 1)
        ;; natrium loads after this file: its SHA-512 named when called
        (setq h (funcall (find-symbol "SHA512" "NATRIUM") buf))))))

(defun %modus-hardware-entropy (n)
  "natrium's *OS-ENTROPY*: N bytes, or an error when the source fails its health tests."
  (let ((out (make-array n :element-type '(unsigned-byte 8) :initial-element 0)) (i 0))
    (loop
      (when (>= i n) (return out))
      (let ((h (%palm-jitter-block)))
        (unless h (error "the Palm's jitter entropy failed its health tests"))
        (dotimes (k 64) (when (< (+ i k) n) (setf (aref out (+ i k)) (aref h k)))))
      (setq i (+ i 64)))))

(defun palm-jitter-samples (n)
  "N raw samples' low bytes, for measuring the source (not conditioned, not for use)."
  (let ((buf (make-array (+ 8 (* 2 n)) :element-type '(unsigned-byte 8) :initial-element 0))
        (out (make-array n :element-type '(unsigned-byte 8))))
    (%palm-jitter-collect buf n)
    (dotimes (i n out) (setf (aref out i) (aref buf (* 2 i))))))

(defun palm-jitter-stats (&optional (n 4096))
  "N raw samples, summed up for measuring the source: (:min :max :distinct :mode-count
:longest-run :health) -- HEALTH 1 if they passed the tests as a collection does."
  (let* ((buf (make-array (+ 8 (* 2 n)) :element-type '(unsigned-byte 8) :initial-element 0))
         (ok (%palm-jitter-collect buf n))
         (counts (make-array 256 :initial-element 0)) (lo 255) (hi 0) (run 0) (best 0) (prev -1))
    (dotimes (i n)
      (let ((s (aref buf (* 2 i))))
        (incf (aref counts s)) (setq lo (min lo s) hi (max hi s))
        (if (= s prev) (incf run) (setq prev s run 1))
        (setq best (max best run))))
    (list :min lo :max hi :distinct (count-if #'plusp counts) :mode-count (reduce #'max counts)
          :longest-run best :health ok)))

(dolist (f '(%palm-oscr %palm-jitter-collect %palm-jitter-block %modus-hardware-entropy
             palm-jitter-samples palm-jitter-stats))
  (compile f))
