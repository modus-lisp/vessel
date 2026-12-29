;;;; nv-machine.lisp -- programs for NVIDIA cards from Turing on (src/pc-nv-asm.lisp) run from their 128-bit words, by
;;;; a machine that keeps the card's time: a register read before its value is there, or overwritten while still being
;;;; read, is an error here, where on a card it is a wrong number now and then.  After kernel-machine.lisp, whose
;;;; RUN-THREAD it replaces when *NV-WORDS* is true.  The times are NVIDIA's for Ampere and Ada (Mesa's
;;;; sm80_instr_latencies.rs).

(in-package :cl-user)

(defvar *nv-cycles* 0 "The clocks the last thread took.")

(defun nv-run-thread (words thread group &optional (row 0))
  "A closure that runs WORDS for the thread to its next barrier: true while there is more to do."
  (let ((r (make-array 256 :initial-element #x5EAD0003)) (p (make-array 8 :initial-element (oddp thread))) (pc 0) (now 0) (steps 0)
        (ready (make-array 264 :initial-element nil))       ; (when . kind) a value of a known time is there
        (writes (make-array 6 :initial-element nil)) (reads (make-array 6 :initial-element nil)) (raised (make-array 6 :initial-element 0)) (exposed nil))      ; EXPOSED: read by who knows when, no flag says; and the flag of what the reader writes
    (setf (aref p 7) t)
    (labels
        ((wrong (what &rest more) (error "nv-machine: ~A at ~X~{ ~A~}" what (* 16 (- pc 1)) more))
         (one ()                                            ; :EXIT, :BARRIER or NIL
           (let* ((w (loop for k below 4 sum (ash (aref words (+ (* 4 pc) k)) (* 32 k)))) (op12 (ldb (byte 12 0) w)) (op (ldb (byte 9 0) w)) (form (ldb (byte 3 9) w))
                  (hold (ldb (byte 4 105) w)) (put-flag (ldb (byte 3 110) w)) (read-flag (ldb (byte 3 113) w)) (waits (ldb (byte 6 116) w))
                  (kind nil) (wrote nil) (read nil))
             (labels
                 ((bits (n at) (ldb (byte n at) w)) (bit-p (at) (logbitp at w))
                  (check-read (x)
                    (dotimes (f 6) (when (member x (aref writes f)) (wrong "a register read before its flag" x f)))
                    (let ((m (aref ready x)))
                      (when (and m (< now (+ (car m) (cond ((eq kind :guard) 13) ((eq kind :flag) 5) ((>= x 256) 4) ((eq kind (cdr m)) 4) (t 5)))))
                        (wrong "a register read too early" x now m))))
                  (reg (x) (if (= x 255) 0 (progn (check-read x) (push x read) (aref r x))))
                  (test (at) (let ((k (bits 3 at)) (no (bit-p (+ at 3)))) (unless (= k 7) (check-read (+ 256 k)) (push (+ 256 k) read)) (if no (not (aref p k)) (aref p k))))
                  (note (x)
                    (dotimes (f 6) (when (member x (aref writes f)) (wrong "a register written before its flag" x f))
                      (when (member x (aref reads f)) (wrong "a register written while it is read" x f)))
                    (when (assoc x exposed) (wrong "a register written that may still be read" x))
                    (push x wrote))
                  (put (v &optional (x (bits 8 16))) (unless (= x 255) (note x) (setf (aref r x) (number-bits v))))
                  (put-test (v at) (let ((k (bits 3 at))) (unless (= k 7) (note (+ 256 k)) (setf (aref p k) (and v t)))))
                  (signed-by (v neg abs float)
                    (if float (progn (when abs (setq v (logand v #x7FFFFFFF))) (if neg (logxor v #x80000000) v)) (if neg (logand (- v) #xFFFFFFFF) v)))
                  (wide (float)
                    (ecase form
                      (1 (signed-by (reg (bits 8 32)) (bit-p 63) (bit-p 62) float)) ((2 4) (bits 32 32))
                      ((3 5) (let ((v (bits 16 38)) (buffer (bits 5 54)))
                               (signed-by (if (= buffer 1) (number-bits (nth (floor v 4) *words*))
                                              (multiple-value-bind (b high) (floor (- v +nvs-bases+) 8) (if (zerop high) (ash b 24) 77)))
                                          (bit-p 63) (bit-p 62) float)))))
                  (sources (float &optional (third t))      ; the three, as bits, their signs done
                    (let ((a (signed-by (reg (bits 8 24)) (bit-p 72) (and float (bit-p 73)) float)))
                      (if (member form '(2 3)) (let ((c (wide float))) (values a (signed-by (reg (bits 8 64)) (bit-p 75) (and float (bit-p 74)) float) c))
                          (values a (wide float) (if third (signed-by (reg (bits 8 64)) (bit-p 75) (and float (bit-p 74)) float) 0)))))
                  (result (v) (let ((v (if (bit-p 77) (max 0.0 (min 1.0 v)) v))) (put (float v 1.0))))
                  (cell (at-high)                           ; a place in a buffer
                    (let ((at (bits 8 24))) (unless (= 77 (reg (+ at 1))) (wrong "an address that is none" at)) (unless at-high (wrong "a short address"))
                      (floor (floor (+ (reg at) (signed-24 (bits 24 40))) 4) (ash 1 22))))
                  (own () (floor (+ (reg (bits 8 24)) (signed-24 (bits 24 40))) 4))
                  (signed-24 (n) (if (logbitp 23 n) (- n (ash 1 24)) n))
                  (words-of () (ecase (bits 3 73) (4 1) (5 2) (6 4)))
                  (compare (how a b) (ecase how (1 (< a b)) (2 (= a b)) (3 (<= a b)) (4 (> a b)) ((5 13) (/= a b)) (6 (>= a b))))
                  (jump (size at) (let ((d (bits size at))) (setq pc (+ pc (floor (if (logbitp (- size 1) d) (- d (ash 1 size)) d) 4)))))
                  (decoupled () (setq kind :flag)))
               (incf pc)
               ;; what it waits for
               (dotimes (f 6) (when (logbitp f waits)
                                (when (and (or (aref writes f) (aref reads f)) (< now (+ (aref raised f) 2))) (wrong "a flag waited for too soon" f))
                                (setf (aref writes f) nil (aref reads f) nil exposed (delete f exposed :key #'cdr))))
               (setq kind :guard)
               (let ((go (test 12)) (end nil))
                 (setq read nil kind (case op ((#x21 #x20 #x23 #x24 #x26) :float) (t :whole)))
                 (when go
                   (setq end
                         (case op12
                           (#x94D :exit)
                           (#xB1D (when (some #'identity writes) (wrong "a barrier before its flags")) :barrier)
                           ((#x918 #x992 #x945 #x941) nil)
                           (#x947 (dotimes (f 6) (when (or (aref writes f) (aref reads f)) (wrong "a jump before its flags" f))) (jump 48 34) nil)
                           (#x919 (decoupled) (put (ecase (bits 8 72) (#x21 thread) (#x25 group) (#x26 row))) nil)
                           (#x981 (decoupled) (multiple-value-bind (buffer word) (cell (bit-p 90))
                                                (assert (zerop (mod word (words-of)))) (dotimes (i (words-of)) (put (aref (nth buffer *memory*) (+ word i)) (+ (bits 8 16) i)))) nil)
                           (#x986 (decoupled) (multiple-value-bind (buffer word) (cell (bit-p 90)) (dotimes (i (words-of)) (setf (aref (nth buffer *memory*) (+ word i)) (reg (+ i (bits 8 32)))))) nil)
                           (#x984 (decoupled) (put (aref *shared* (own))) nil)
                           (#x988 (decoupled) (setf (aref *shared* (own)) (reg (bits 8 32))) nil)
                           (t
                            (flet ((f (x) (bits-float x)) (n (x) (signed-32 x)))
                              (ecase op
                                (#x002 (put (wide nil)))
                                (#x021 (multiple-value-bind (a b c) (sources t (member form '(2 3))) (result (+ (f a) (if (member form '(2 3)) (f c) (f b))))))
                                (#x020 (multiple-value-bind (a b) (sources t) (result (* (f a) (f b)))))
                                (#x023 (multiple-value-bind (a b c) (sources t) (result (+ (* (f a) (f b)) (f c)))))
                                (#x009 (multiple-value-bind (a b) (sources t nil) (put (if (test 87) (min (f a) (f b)) (max (f a) (f b))))))
                                (#x00B (multiple-value-bind (a b) (sources t nil) (put-test (compare (bits 4 76) (f a) (f b)) 81)))
                                (#x00C (multiple-value-bind (a b) (sources nil nil) (put-test (compare (bits 3 76) (n a) (n b)) 81)))
                                (#x007 (multiple-value-bind (a b) (sources nil nil) (put (if (test 87) a b))))
                                (#x010 (multiple-value-bind (a b c) (sources nil) (put (+ a b c))))
                                (#x024 (setf w (logandc2 w (ash 3 72))) (multiple-value-bind (a b c) (sources nil) (put (+ (* a b) c))))
                                (#x026 (assert (= 3 (bits 2 73))) (setf w (logandc2 w (ash 3 73)))
                                 (multiple-value-bind (a b c) (sources nil)
                                   (put (+ c (loop for k below 4 sum (flet ((byte-of (v) (let ((v (ldb (byte 8 (* 8 k)) v))) (if (> v 127) (- v 256) v)))) (* (byte-of a) (byte-of b))))))))
                                (#x012 (let ((lut (bits 8 72))) (setf w (logandc2 w (ash #xFF 72)))
                                         (multiple-value-bind (a b c) (sources nil)
                                           (put (loop for i below 32 for k = (+ (* 4 (ldb (byte 1 i) a)) (* 2 (ldb (byte 1 i) b)) (ldb (byte 1 i) c)) sum (ash (ldb (byte 1 k) lut) i))))))
                                (#x019 (let ((right (bit-p 76)) (wrap (bit-p 75)) (high (bit-p 80)) (signed (= 2 (bits 2 73)))) (setf w (logandc2 w (ash 15 72)))
                                         (multiple-value-bind (a b c) (sources nil)
                                           (when wrap (setq b (logand b 31)))
                                           (if right (progn (assert (and high (zerop a))) (put (ash (if signed (n c) c) (- (min b 32))))) (progn (assert (not high)) (put (ash a (min b 32))))))))
                                (#x01A (let ((signed (bit-p 73))) (setf w (logandc2 w (ash 15 72)))
                                         (multiple-value-bind (a b) (sources nil nil) (let ((v (ldb (byte b 0) a))) (put (if (and signed (logbitp (- b 1) v)) (- v (ash 1 b)) v))))))
                                ((#x104 #x105 #x106 #x107 #x108)
                                 (decoupled)
                                 (let ((v (if (eq form 4) (bits 32 32) (wide (/= op #x106)))))
                                   (ecase op
                                     (#x104 (if (= 1 (bits 2 84)) (put (kiln-shader::half-value (logand v #xFFFF))) (put (kiln-shader::half-bits (f v)))))
                                     (#x105 (assert (= 3 (bits 2 78))) (put (truncate (f v)))) (#x106 (put (float (n v) 1.0)))
                                     (#x107 (put (ecase (bits 2 78) (1 (ffloor (f v))) (0 (float (round (f v)) 1.0)))))
                                     (#x108 (let ((x (f v)))
                                              (put (coerce (ecase (bits 6 74)
                                                             (0 (cos (* x 6.2831855))) (1 (sin (* x 6.2831855))) (2 (if (< x -126.0) 0.0 (expt 2.0d0 (min 127.9 x))))
                                                             (3 (if (plusp x) (log x 2.0d0) -3.0e38)) (4 (if (zerop x) 3.0e38 (/ 1.0 x))) (5 (/ 1.0 (sqrt x)))) 'single-float))))))))
                              nil)))))
                 ;; what it raises
                 (if (eq kind :flag)
                     (progn (when (and wrote (= put-flag 7)) (wrong "a result without a flag" wrote))
                            (unless (= put-flag 7) (when (or (aref writes put-flag) (aref reads put-flag)) (wrong "a flag used twice" put-flag)) (setf (aref writes put-flag) wrote (aref raised put-flag) now))
                            (unless (= read-flag 7) (when (or (aref writes read-flag) (aref reads read-flag)) (wrong "a flag used twice" read-flag)) (setf (aref reads read-flag) read (aref raised read-flag) now))
                            (when (= read-flag 7) (dolist (x read) (unless (member x wrote) (push (cons x put-flag) exposed))))
                            (dolist (x wrote) (setf (aref ready x) nil)))
                     (dolist (x wrote) (setf (aref ready x) (cons now kind))))
                 (when (zerop hold) (wrong "no time given"))
                 (incf now (if (member op12 '(#xB1D #x992)) (max hold 6) hold))
                 end)))))
      (lambda ()
        (loop
          (when (> (incf steps) 200000) (error "it goes on for ever"))
          (case (one) (:exit (setq *nv-cycles* now) (return nil)) (:barrier (return t))))))))
