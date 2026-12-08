;;;; qr.lisp -- QR codes (ISO/IEC 18004), drawn by us where the platform draws none: on Windows, an invoice's code.
;;;;
;;;;   (vessel-qr:qr-matrix "LIGHTNING:LNBC1..." :ecc :m)  -> a 2D array of bits (1: dark), SIZE x SIZE, no quiet zone
;;;;
;;;; One segment, in the densest mode its text allows: numeric (digits), alphanumeric (digits, capitals and
;;;; " $%*+-./:" -- an upper-cased bolt11 is), or bytes (UTF-8).  The smallest version (1 to 40) that holds it at the
;;;; error correction level ECC (:l :m :q :h), and the mask with the least penalty, as the standard scores them.
;;;; MASK forces one (0 to 7), VERSION a version at least as large as the text needs.

(defpackage #:vessel-qr
  (:use #:cl)
  (:export #:qr-matrix))
(in-package #:vessel-qr)

;;; ---- the tables: per level, per version (index 0 unused) -------------------------------------------------------------

(defparameter +ecc-per-block+
  '((:l -1 7 10 15 20 26 18 20 24 30 18 20 24 26 30 22 24 28 30 28 28 28 28 30 30 26 28 30 30 30 30 30 30 30 30 30 30 30 30 30 30)
    (:m -1 10 16 26 18 24 16 18 22 22 26 30 22 22 24 24 28 28 26 26 26 26 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28 28)
    (:q -1 13 22 18 26 18 24 18 22 20 24 28 26 24 20 30 24 28 28 26 30 28 30 30 30 30 28 30 30 30 30 30 30 30 30 30 30 30 30 30 30)
    (:h -1 17 28 22 16 22 28 26 26 24 28 24 28 22 24 24 30 28 28 26 28 30 24 30 30 30 30 30 30 30 30 30 30 30 30 30 30 30 30 30 30)))

(defparameter +blocks+
  '((:l -1 1 1 1 1 1 2 2 2 2 4 4 4 4 4 6 6 6 6 7 8 8 9 9 10 12 12 12 13 14 15 16 17 18 19 19 20 21 22 24 25)
    (:m -1 1 1 1 2 2 4 4 4 5 5 5 8 9 9 10 10 11 13 14 16 17 17 18 20 21 23 25 26 28 29 31 33 35 37 38 40 43 45 47 49)
    (:q -1 1 1 2 2 4 4 6 6 8 8 8 10 12 16 12 17 16 18 21 20 23 23 25 27 29 34 34 35 38 40 43 45 48 51 53 56 59 62 65 68)
    (:h -1 1 1 2 4 4 4 5 6 8 8 11 11 16 16 18 16 19 21 25 25 25 34 30 32 35 37 40 42 45 48 51 54 57 60 63 66 70 74 77 81)))

(defun table (tab ecc version) (nth version (cdr (assoc ecc tab))))
(defun format-level (ecc) (ecase ecc (:l 1) (:m 0) (:q 3) (:h 2)))

(defun raw-modules (version)
  "The modules of VERSION that hold data and error correction (all but the function patterns)."
  (let ((n (+ (* (+ (* 16 version) 128) version) 64)))
    (when (>= version 2)
      (let ((align (+ (floor version 7) 2)))
        (decf n (- (* (- (* 25 align) 10) align) 55))
        (when (>= version 7) (decf n 36))))
    n))

(defun data-codewords (version ecc)
  (- (floor (raw-modules version) 8) (* (table +ecc-per-block+ ecc version) (table +blocks+ ecc version))))

;;; ---- the text, as bits ---------------------------------------------------------------------------------------------------

(defparameter +alphanumeric+ "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ $%*+-./:")

(defun utf8 (text)
  (let ((out '()))
    (loop for ch across text
          do (let ((c (char-code ch)))
               (cond ((< c #x80) (push c out))
                     ((< c #x800) (push (logior #xC0 (ash c -6)) out) (push (logior #x80 (logand c #x3F)) out))
                     ((< c #x10000) (push (logior #xE0 (ash c -12)) out) (push (logior #x80 (logand (ash c -6) #x3F)) out)
                      (push (logior #x80 (logand c #x3F)) out))
                     (t (push (logior #xF0 (ash c -18)) out) (push (logior #x80 (logand (ash c -12) #x3F)) out)
                        (push (logior #x80 (logand (ash c -6) #x3F)) out) (push (logior #x80 (logand c #x3F)) out)))))
    (nreverse out)))

(defun text-mode (text)
  (cond ((every #'digit-char-p text) :numeric)
        ((every (lambda (c) (find c +alphanumeric+)) text) :alphanumeric)
        (t :byte)))

(defun count-bits (mode version)
  (let ((band (cond ((<= version 9) 0) ((<= version 26) 1) (t 2))))
    (nth band (ecase mode (:numeric '(10 12 14)) (:alphanumeric '(9 11 13)) (:byte '(8 16 16))))))

(defun segment-bits (text mode)
  "(values BITS COUNT): TEXT's data bits (a list of (VALUE . WIDTH)) and its character count, MODE's."
  (let ((out '()))
    (flet ((put (v w) (push (cons v w) out)))
      (ecase mode
        (:numeric
         (loop for i from 0 below (length text) by 3
               do (let ((group (subseq text i (min (length text) (+ i 3)))))
                    (put (parse-integer group) (1+ (* 3 (length group)))))))
        (:alphanumeric
         (loop for i from 0 below (length text) by 2
               do (let ((a (position (char text i) +alphanumeric+)))
                    (if (< (1+ i) (length text))
                        (put (+ (* 45 a) (position (char text (1+ i)) +alphanumeric+)) 11)
                        (put a 6)))))
        (:byte (dolist (b (utf8 text)) (put b 8))))
      (values (nreverse out) (if (eq mode :byte) (length (utf8 text)) (length text))))))

(defun codewords (text ecc version)
  "TEXT's data codewords for VERSION at ECC, padded to the full count; NIL if it does not fit."
  (let ((mode (text-mode text)))
    (multiple-value-bind (bits count) (segment-bits text mode)
      (let ((capacity (* 8 (data-codewords version ecc)))
            (stream '()) (n 0))
        (flet ((put (v w) (dotimes (i w) (push (ldb (byte 1 (- w 1 i)) v) stream)) (incf n w)))
          (put (ecase mode (:numeric 1) (:alphanumeric 2) (:byte 4)) 4)
          (when (>= count (ash 1 (count-bits mode version))) (return-from codewords nil))
          (put count (count-bits mode version))
          (dolist (b bits) (put (car b) (cdr b)))
          (when (> n capacity) (return-from codewords nil))
          (put 0 (min 4 (- capacity n)))                          ; the terminator
          (put 0 (mod (- 8 (mod n 8)) 8))                         ; to a whole byte
          (loop for k from 0 while (< n capacity) do (put (if (evenp k) #xEC #x11) 8)))      ; the pad codewords
        (let ((bits (coerce (nreverse stream) 'vector)))
          (coerce (loop for i from 0 below (length bits) by 8
                        collect (loop for k below 8 sum (ash (aref bits (+ i k)) (- 7 k))))
                  'vector))))))

;;; ---- Reed-Solomon over GF(256), x^8+x^4+x^3+x^2+1 ------------------------------------------------------------------

(defun gf* (x y)
  (let ((z 0))
    (loop for i from 7 downto 0
          do (setf z (logxor (logand (ash z 1) #xFF) (if (logbitp 7 z) #x1D 0)))
             (when (logbitp i y) (setf z (logxor z x))))
    z))

(defun rs-divisor (degree)
  (let ((d (make-array degree :initial-element 0)) (root 1))
    (setf (aref d (1- degree)) 1)
    (dotimes (i degree d)
      (dotimes (j degree)
        (setf (aref d j) (gf* (aref d j) root))
        (when (< (1+ j) degree) (setf (aref d j) (logxor (aref d j) (aref d (1+ j))))))
      (setf root (gf* root 2)))))

(defun rs-remainder (data divisor)
  (let* ((n (length divisor)) (r (make-array n :initial-element 0)))
    (loop for b across data
          do (let ((factor (logxor b (aref r 0))))
               (replace r r :start2 1) (setf (aref r (1- n)) 0)
               (dotimes (i n) (setf (aref r i) (logxor (aref r i) (gf* (aref divisor i) factor))))))
    r))

(defun interleaved (data ecc version)
  "DATA's blocks with their error correction, interleaved, as the symbol holds them."
  (let* ((nblocks (table +blocks+ ecc version)) (eccn (table +ecc-per-block+ ecc version))
         (raw (floor (raw-modules version) 8))
         (nshort (- nblocks (mod raw nblocks))) (short-len (floor raw nblocks))
         (divisor (rs-divisor eccn)) (blocks '()) (k 0))
    (dotimes (i nblocks)
      (let* ((len (+ (- short-len eccn) (if (< i nshort) 0 1)))
             (dat (subseq data k (+ k len))))
        (incf k len)
        ;; a short block gets a placeholder where a long one has its last data byte, skipped below
        (push (concatenate 'vector dat (if (< i nshort) #(0) #()) (rs-remainder dat divisor)) blocks)))
    (setf blocks (nreverse blocks))
    (let ((out '()))
      (dotimes (i (1+ short-len))
        (loop for b in blocks for j from 0
              do (unless (and (= i (- short-len eccn)) (< j nshort))
                   (push (aref b i) out))))
      (coerce (nreverse out) 'vector))))

;;; ---- the symbol ----------------------------------------------------------------------------------------------------------

(defun alignment-positions (version)
  (if (= version 1)
      '()
      (let* ((n (+ (floor version 7) 2)) (size (+ 17 (* 4 version)))
             (step (if (= version 32) 26 (* 2 (floor (+ (* version 4) (* n 2) 1) (- (* n 2) 2)))))
             (out (make-list n)))
        (setf (first out) 6)
        (loop for i from (1- n) downto 1 for pos downfrom (- size 7) by step
              do (setf (nth i out) pos))
        out)))

(defun matrix (text ecc version mask)
  (let* ((size (+ 17 (* 4 version)))
         (m (make-array (list size size) :element-type 'bit :initial-element 0))      ; (y x)
         (fn (make-array (list size size) :element-type 'bit :initial-element 0)))
    (labels ((set-fn (x y dark &optional (into m)) (setf (aref into y x) (if dark 1 0) (aref fn y x) 1))
             (format-bits (mask &optional (into m))
               (let* ((data (logior (ash (format-level ecc) 3) mask)) (rem data))
                 (dotimes (i 10) (setf rem (logxor (ash rem 1) (if (logbitp 9 rem) #x537 0))))
                 (let ((bits (logxor (logior (ash data 10) rem) #x5412)))
                   (flet ((b (i) (logbitp i bits)) (put (x y dark) (set-fn x y dark into)))
                     (loop for i from 0 to 5 do (put 8 i (b i)))
                     (put 8 7 (b 6)) (put 8 8 (b 7)) (put 7 8 (b 8))
                     (loop for i from 9 below 15 do (put (- 14 i) 8 (b i)))
                     (loop for i from 0 below 8 do (put (- size 1 i) 8 (b i)))
                     (loop for i from 8 below 15 do (put 8 (+ (- size 15) i) (b i)))
                     (put 8 (- size 8) t))))))
      ;; the function patterns: timing, finders, alignment, format (for now, blank), version
      (dotimes (i size) (set-fn 6 i (evenp i)) (set-fn i 6 (evenp i)))
      (dolist (c (list (list 3 3) (list (- size 4) 3) (list 3 (- size 4))))
        (loop for dy from -4 to 4
              do (loop for dx from -4 to 4
                       do (let ((x (+ (first c) dx)) (y (+ (second c) dy)) (d (max (abs dx) (abs dy))))
                            (when (and (< -1 x size) (< -1 y size)) (set-fn x y (and (/= d 2) (/= d 4))))))))
      (let* ((pos (alignment-positions version)) (n (length pos)))
        (loop for i below n
              do (loop for j below n
                       do (unless (or (and (= i 0) (= j 0)) (and (= i 0) (= j (1- n))) (and (= i (1- n)) (= j 0)))
                            (loop for dy from -2 to 2
                                  do (loop for dx from -2 to 2
                                           do (set-fn (+ (nth i pos) dx) (+ (nth j pos) dy)
                                                      (/= 1 (max (abs dx) (abs dy))))))))))
      (format-bits 0)
      (when (>= version 7)
        (let ((rem version))
          (dotimes (i 12) (setf rem (logxor (ash rem 1) (if (logbitp 11 rem) #x1F25 0))))
          (let ((bits (logior (ash version 12) rem)))
            (dotimes (i 18)
              (let ((a (+ (- size 11) (mod i 3))) (b (floor i 3)) (bit (logbitp i bits)))
                (set-fn a b bit) (set-fn b a bit))))))
      ;; the codewords, in the zigzag
      (let* ((data (interleaved (codewords text ecc version) ecc version)) (nbits (* 8 (length data))) (i 0))
        (loop for right downfrom (1- size) to 1 by 2
              do (when (= right 6) (setf right 5))
                 (dotimes (vert size)
                   (dotimes (j 2)
                     (let* ((x (- right j)) (up (zerop (logand (1+ right) 2))) (y (if up (- size 1 vert) vert)))
                       (when (and (zerop (aref fn y x)) (< i nbits))
                         (setf (aref m y x) (ldb (byte 1 (- 7 (logand i 7))) (aref data (ash i -3))))
                         (incf i)))))))
      ;; the mask: as asked, or the one with the least penalty; its format bits drawn
      (let ((best nil) (best-score nil))
        (dolist (k (if mask (list mask) '(0 1 2 3 4 5 6 7)) best)
          (let ((c (make-array (list size size) :element-type 'bit)))
            (dotimes (y size)
              (dotimes (x size)
                (setf (aref c y x) (if (and (zerop (aref fn y x)) (mask-p k x y)) (- 1 (aref m y x)) (aref m y x)))))
            (format-bits k c)
            (let ((score (if mask 0 (penalty c size))))
              (when (or (null best-score) (< score best-score)) (setf best c best-score score)))))))))

(defun mask-p (k x y)
  (zerop (ecase k
           (0 (mod (+ x y) 2))
           (1 (mod y 2))
           (2 (mod x 3))
           (3 (mod (+ x y) 3))
           (4 (mod (+ (floor x 3) (floor y 2)) 2))
           (5 (+ (mod (* x y) 2) (mod (* x y) 3)))
           (6 (mod (+ (mod (* x y) 2) (mod (* x y) 3)) 2))
           (7 (mod (+ (mod (+ x y) 2) (mod (* x y) 3)) 2)))))

(defun penalty (m size)
  "The standard's score of the symbol M: runs, 2x2 blocks, finder-like patterns, and the dark share."
  (let ((score 0) (dark 0))
    (flet ((line (get)
             ;; runs of five or more, and 1:1:3:1:1 with four light on a side (outside the symbol is light)
             (let ((run 0) (color -1))
               (dotimes (i size)
                 (let ((c (funcall get i)))
                   (if (= c color) (incf run) (setf color c run 1))
                   (cond ((= run 5) (incf score 3)) ((> run 5) (incf score 1))))))
             (loop for i from -4 below size
                   do (flet ((at (k) (let ((p (+ i k))) (if (< -1 p size) (funcall get p) 0))))
                        (when (and (= 1 (at 4)) (= 0 (at 5)) (= 1 (at 6)) (= 1 (at 7)) (= 1 (at 8)) (= 0 (at 9)) (= 1 (at 10)))
                          (when (or (every (lambda (k) (= 0 (at k))) '(0 1 2 3))
                                    (every (lambda (k) (= 0 (at k))) '(11 12 13 14)))
                            (incf score 40)))))))
      (dotimes (y size) (line (lambda (x) (aref m y x))))
      (dotimes (x size) (line (lambda (y) (aref m y x)))))
    (dotimes (y (1- size))
      (dotimes (x (1- size))
        (let ((c (aref m y x)))
          (when (and (= c (aref m y (1+ x))) (= c (aref m (1+ y) x)) (= c (aref m (1+ y) (1+ x))))
            (incf score 3)))))
    (dotimes (y size) (dotimes (x size) (incf dark (aref m y x))))
    (let* ((total (* size size)) (k (1- (ceiling (abs (- (* dark 20) (* total 10))) total))))
      (incf score (* 10 (max 0 k))))
    score))

(defun qr-matrix (text &key (ecc :m) mask version)
  "TEXT's QR code: a SIZE x SIZE array of bits, (y x), 1 dark -- the smallest version at least VERSION that holds it
   at ECC; MASK forced, if given.  NIL if no version holds it."
  (loop for v from (or version 1) to 40
        when (codewords text ecc v)
          return (matrix text ecc v mask)))
