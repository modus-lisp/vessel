;;;; sprd-lzma.lisp -- an LZMA encoder for Spreadtrum's variant, which the SC6531E's hardware
;;;; decompressor (#x20E00000) reads: the Nokia 105's firmware keeps its demand-paged code in
;;;; these streams, and so do Modus's paged images (tools/nokia/).
;;;;
;;;; The variant is LZMA with every literal coded PLAINLY: no "matched literal" after a match
;;;; (fphelper's lzmadec_sprd; the emulator's lzma_sprd.c).  A stream is the usual 13-byte header
;;;; (properties lc=3 lp=0 pb=2, dictionary size, uncompressed size) and the range-coded body,
;;;; with no end marker: the decoder stops at the size.  This encoder emits only literals and
;;;; plain matches (no rep matches, no short reps), which any LZMA decoder reads; it finds matches
;;;; with 3-byte hash chains and one step of lazy evaluation.
;;;;
;;;;   (sprd-lzma-compress octets) -> octets
;;;;   sbcl --script tools/nokia/sprd-lzma.lisp FILE CHUNK  -- the total of FILE in CHUNK-byte streams

(defpackage :sprd-lzma (:use :cl) (:export #:sprd-lzma-compress))
(in-package :sprd-lzma)

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

;;; --- the range encoder ------------------------------------------------------------------------------

(defstruct (rc (:constructor make-rc ()))
  (low 0 :type (unsigned-byte 64))
  (range #xFFFFFFFF :type (unsigned-byte 32))
  (cache 0 :type (unsigned-byte 8))
  (cache-size 1 :type fixnum)
  (out (make-array 4096 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))

(defun rc-shift-low (rc)
  (let ((low (rc-low rc)))
    (when (or (< low #xFF000000) (>= low #x100000000))
      (let ((carry (ash low -32)) (temp (rc-cache rc)))
        (loop (vector-push-extend (logand (+ temp carry) #xFF) (rc-out rc))
              (setq temp #xFF)
              (when (zerop (decf (rc-cache-size rc))) (return)))
        (setf (rc-cache rc) (logand (ash low -24) #xFF))))
    (incf (rc-cache-size rc))
    (setf (rc-low rc) (ash (logand low #x00FFFFFF) 8))))

(defun rc-normalize (rc)
  (loop while (< (rc-range rc) #x1000000)
        do (setf (rc-range rc) (logand (ash (rc-range rc) 8) #xFFFFFFFF))
           (rc-shift-low rc)))

(declaim (inline rc-bit))
(defun rc-bit (rc probs i bit)
  (let* ((p (aref probs i)) (bound (* (ash (rc-range rc) -11) p)))
    (if (zerop bit)
        (setf (rc-range rc) bound (aref probs i) (+ p (ash (- 2048 p) -5)))
        (setf (rc-low rc) (+ (rc-low rc) bound) (rc-range rc) (- (rc-range rc) bound)
              (aref probs i) (- p (ash p -5))))
    (rc-normalize rc)))

(defun rc-direct (rc value nbits)
  (loop for i from (1- nbits) downto 0
        do (setf (rc-range rc) (ash (rc-range rc) -1))
           (when (logbitp i value) (setf (rc-low rc) (+ (rc-low rc) (rc-range rc))))
           (rc-normalize rc)))

(defun rc-flush (rc) (dotimes (i 5) (rc-shift-low rc)))

(defun probs (n) (make-array n :element-type '(unsigned-byte 16) :initial-element 1024))

(defun tree (rc probs base nbits value)
  "VALUE's NBITS, most significant first, through the bit tree at BASE."
  (let ((m 1))
    (loop for i from (1- nbits) downto 0
          do (let ((b (ldb (byte 1 i) value))) (rc-bit rc probs (+ base m) b) (setq m (logior (ash m 1) b))))))

(defun tree-reverse (rc probs base nbits value)
  (let ((m 1))
    (dotimes (i nbits)
      (let ((b (ldb (byte 1 i) value))) (rc-bit rc probs (+ base m) b) (setq m (logior (ash m 1) b))))))

;;; --- the model (lc 3, lp 0, pb 2) -------------------------------------------------------------------

(defconstant +lc+ 3) (defconstant +pb+ 2)

(defstruct (model (:constructor make-model ()))
  (is-match (probs (* 12 16))) (is-rep (probs 12))
  (literal (probs (* #x300 (ash 1 +lc+))))
  (len-choice (probs 2)) (len-low (probs (* 16 8))) (len-mid (probs (* 16 8))) (len-high (probs 256))
  (pos-slot (probs (* 4 64))) (spec-pos (probs 115)) (align (probs 16))
  (state 0 :type fixnum))

(defun encode-literal (rc m byte prev pos)
  (let ((ps (logand pos (1- (ash 1 +pb+)))) (st (model-state m)))
    (rc-bit rc (model-is-match m) (+ (* st 16) ps) 0)
    ;; Spreadtrum's variant: always the plain literal coder, whatever the state
    (tree rc (model-literal m) (* #x300 (ash prev (- +lc+ 8))) 8 byte)
    (setf (model-state m) (cond ((< st 4) 0) ((< st 10) (- st 3)) (t (- st 6))))))

(defun encode-length (rc m len ps)
  "LEN - 2 (0 .. 271) for a match at pos-state PS."
  (let ((l (- len 2)) (c (model-len-choice m)))
    (cond ((< l 8) (rc-bit rc c 0 0) (tree rc (model-len-low m) (* ps 8) 3 l))
          ((< l 16) (rc-bit rc c 0 1) (rc-bit rc c 1 0) (tree rc (model-len-mid m) (* ps 8) 3 (- l 8)))
          (t (rc-bit rc c 0 1) (rc-bit rc c 1 1) (tree rc (model-len-high m) 0 8 (- l 16))))))

(defun pos-slot-of (dist)
  (if (< dist 4) dist
      (let ((n (integer-length dist)))          ; dist's top bit is bit n-1
        (+ (* 2 (1- n)) (ldb (byte 1 (- n 2)) dist)))))

(defun encode-match (rc m dist len pos)
  "A match of LEN (2 .. 273) at DIST (1 = the byte before)."
  (let ((ps (logand pos (1- (ash 1 +pb+)))) (st (model-state m)) (d (1- dist)))
    (rc-bit rc (model-is-match m) (+ (* st 16) ps) 1)
    (rc-bit rc (model-is-rep m) st 0)
    (encode-length rc m len ps)
    (let ((slot (pos-slot-of d)) (lstate (min (- len 2) 3)))
      (tree rc (model-pos-slot m) (* lstate 64) 6 slot)
      (when (>= slot 4)
        (let* ((footer (1- (ash slot -1)))
               (base (ash (logior 2 (logand slot 1)) footer))
               (reduced (- d base)))
          (if (< slot 14)
              (tree-reverse rc (model-spec-pos m) (- base slot 1) footer reduced)
              (progn (rc-direct rc (ash reduced -4) (- footer 4))
                     (tree-reverse rc (model-align m) 0 4 (logand reduced 15)))))))
    (setf (model-state m) (if (< st 7) 7 10))))

;;; --- match finding ----------------------------------------------------------------------------------

(defconstant +max-len+ 273)
(defconstant +chain+ 48 "Candidates tried at each position.")

(defun find-match (data pos end head prev)
  "The longest earlier match at POS: (values length distance), length 0 if none of 3 or more."
  (declare (type octets data) (fixnum pos end) (type (simple-array fixnum (*)) head prev))
  (if (> (+ pos 3) end)
      (values 0 0)
      (let* ((h (logand (logxor (aref data pos) (ash (aref data (+ pos 1)) 5) (ash (aref data (+ pos 2)) 10)) #xFFFF))
             (cand (aref head h)) (best 0) (bestd 0) (limit (min +max-len+ (- end pos))))
        (declare (fixnum h cand best bestd limit))
        (loop repeat +chain+
              while (>= cand 0)
              do (when (= (aref data (+ cand best)) (aref data (+ pos best)))
                   (let ((l 0))
                     (declare (fixnum l))
                     (loop while (and (< l limit) (= (aref data (+ cand l)) (aref data (+ pos l)))) do (incf l))
                     (when (> l best) (setq best l bestd (- pos cand)))))
                 (when (>= best limit) (return))
                 (setq cand (aref prev cand)))
        (if (>= best 3) (values best bestd) (values 0 0)))))

(defun insert (data pos end head prev)
  (declare (type octets data) (fixnum pos end) (type (simple-array fixnum (*)) head prev))
  (when (<= (+ pos 3) end)
    (let ((h (logand (logxor (aref data pos) (ash (aref data (+ pos 1)) 5) (ash (aref data (+ pos 2)) 10)) #xFFFF)))
      (setf (aref prev pos) (aref head h) (aref head h) pos))))

;;; --- a stream ---------------------------------------------------------------------------------------

(defun sprd-lzma-compress (data &key (dict (max 4096 (length data))))
  "DATA (octets) as one Spreadtrum-variant LZMA stream, header included."
  (let* ((data (coerce data 'octets)) (n (length data))
         (rc (make-rc)) (m (make-model))
         (head (make-array 65536 :element-type 'fixnum :initial-element -1))
         (prev (make-array (max 1 n) :element-type 'fixnum :initial-element -1))
         (pos 0))
    (loop while (< pos n)
          do (multiple-value-bind (len dist) (find-match data pos n head prev)
               (insert data pos n head prev)          ; POS joins its chain once, after its own search
               ;; one step of laziness: a longer match at the next byte wins over this one
               (when (and (> len 0) (< (+ pos 1) n))
                 (when (> (find-match data (+ pos 1) n head prev) (+ len 1)) (setq len 0)))
               (if (zerop len)
                   (progn (encode-literal rc m (aref data pos) (if (zerop pos) 0 (aref data (1- pos))) pos)
                          (incf pos))
                   (progn (encode-match rc m dist len pos)
                          (loop for i from (+ pos 1) below (+ pos len) do (insert data i n head prev))
                          (incf pos len)))))
    (rc-flush rc)
    (let* ((body (rc-out rc))
           (out (make-array (+ 13 (length body)) :element-type '(unsigned-byte 8))))
      (setf (aref out 0) (+ (* (+ (* +pb+ 5) 0) 9) +lc+))
      (dotimes (i 4) (setf (aref out (+ 1 i)) (ldb (byte 8 (* 8 i)) dict)))
      (dotimes (i 8) (setf (aref out (+ 5 i)) (ldb (byte 8 (* 8 i)) n)))
      (replace out body :start1 13)
      out)))

;;; --- command line: measure a file in chunks ---------------------------------------------------------

(let ((args (cdr sb-ext:*posix-argv*)))
  ;; run as a script, not loaded as a library (nokia-pack.lisp binds CL-USER::*SPRD-LZMA-LIBRARY*)
  (when (and args (not (boundp 'cl-user::*sprd-lzma-library*)) (>= (length args) 2))
    (let* ((file (first args)) (chunk (parse-integer (second args)))
           (data (with-open-file (s file :element-type '(unsigned-byte 8))
                   (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
           (total 0) (out (third args)))
      (with-open-stream (o (if out (open out :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
                               (make-broadcast-stream)))
        (loop for i from 0 below (length data) by chunk
              do (let ((c (sprd-lzma-compress (subseq data i (min (length data) (+ i chunk))) :dict chunk)))
                   (incf total (length c))
                   (when out
                     (write-sequence (let ((len (length c))) (coerce (loop for k below 4 collect (ldb (byte 8 (* 8 k)) len)) 'octets)) o)
                     (write-sequence c o)))))
      (format t "~A: ~D bytes in ~D-byte streams -> ~D bytes~%" file (length data) chunk total))))
