;;;; palm-pack.lisp IMAGE CORE-IMAGE SYMMAP OUT [CACHE-KB [DEMAND-KB]] -- a PAGED Palm Tungsten|E2
;;;; MODUS.BIN: a Modus image (board palmte2) whose code stays LZ4-compressed in RAM and is decoded,
;;;; 8 KB at a time, into a page cache on demand (modus boot/boot-arm32-cl.lisp, :PAGED :LZ4).
;;;;
;;;;   sbcl --script tools/palm/palm-pack.lisp palm-desk.bin palm-desk-core.bin palm-desk.symmap MODUS.BIN
;;;;
;;;; IMAGE is the build's output (build-desk.sh), CORE-IMAGE the same with its saved core appended
;;;; (modus scripts/arm32-core.py), SYMMAP the build's MODUS_SYMMAP (its first function says where
;;;; the boot stub ends).  The Nokia 105's packer (tools/nokia/nokia-pack.lisp) with RAM for flash:
;;;; the loader reads the whole file to R + #x10000, so there is no pre-stub and nothing to
;;;; decompress up front.  The file:
;;;;
;;;;   0       the head: IMAGE [0, H) (the stub and its pager, to 8 KB), its word 1 now H + the core
;;;;           + 16 -- what the stub takes for the image, a core image's own shape
;;;;   H       the core and its trailer ("MCOR", H, its length, 0), raw, transformed as the Nokia's:
;;;;           its boot-only code fields zeroed, the low block's zero pages and the kind bytes' zero
;;;;           gap cut out (the stub's paged core boot puts them back)
;;;;   ..      from the next 4 KB, THE BLOB, every offset in it from its start:
;;;;   +#x200  the descriptor: "MPAG", H, the code's end VA, the index's offset, the page cache's
;;;;           bytes, the paged native code's bytes (0: none), the dictionary's end, 0, the core's bytes, 0 x 5, the demand-zero pool's bytes, 0 x 2, the
;;;;           blob's bytes (+#x44)
;;;;   +#x400  the index: per 8 KB page of IMAGE a u32 offset of its stream, and one more; the head's
;;;;           pages and the boot-only code's (IMAGE.tail: a core boot never runs it) have none
;;;;   ..      the dictionary, 56 KB every page's stream may refer to (below)
;;;;   ..      the streams: LZ4 blocks (LZ4-COMPRESS below), each 8 KB raw
;;;;   ..      from the next 4 KB, the native tier's code (MODUS_ARM32_JIT=1), as the core image
;;;;           carried it, the core trailer's last word its length: the stub maps it at its area --
;;;;           unless the save ended it on an 8 KB page, when its pages are paged ones at their VAs
;;;;           instead and the descriptor's word 5 says how many bytes (the stub maps the slack only)
;;;;   The blob's pages run past the image when the save moved interpreted modules' bytecode to
;;;;   the native area's top (the core header's +52/+56, modus jit-arm32-native
;;;;   %JIT-PAGE-OUT-BYTECODE): those pages are paged too, at their VAs, the ones between absent

(defconstant +page+ 8192)

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
(defun u32 (v i) (logior (aref v i) (ash (aref v (+ i 1)) 8) (ash (aref v (+ i 2)) 16) (ash (aref v (+ i 3)) 24)))
(defun put32 (v i x) (dotimes (k 4) (setf (aref v (+ i k)) (ldb (byte 8 (* 8 k)) x))))
(defun up (x n) (* n (ceiling x n)))
(defun octets (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))

;;; LZ4 BLOCKS, as the stub's decoder (boot-arm32-cl.lisp ARM32-LZ4-DECODER-WORDS) reads them:
;;; sequences of a token (the literals' count in its high nibble, the match's length - 4 in its low,
;;; 15 meaning more bytes follow, each added, until one is not 255), the literals, a 16-bit little-
;;; endian offset back; the last sequence literals alone (perhaps none).  Matches may overlap their
;;; output (the decoder copies a byte at a time).
;;;
;;; THE DICTIONARY: every page is decoded alone, so none can refer to another; each may refer to 56 KB
;;; they share, as if it came right before the page -- the furthest an offset reaches from a page's
;;; last byte.  A match does not run from it into the page.  9.3 MB of code became 7.0.

(declaim (sb-ext:muffle-conditions sb-ext:compiler-note))
(defconstant +dict+ (- 65536 +page+))
(deftype bytes () '(simple-array (unsigned-byte 8) (*)))
(deftype ints () '(simple-array (signed-byte 32) (*)))
(defun ints (n &optional (x -1)) (make-array n :element-type '(signed-byte 32) :initial-element x))
(declaim (inline hash4 gram8))
(defun hash4 (v i)
  (declare (type bytes v) (type (unsigned-byte 32) i) (optimize speed))
  (let ((x (logior (aref v i) (ash (aref v (+ i 1)) 8) (ash (aref v (+ i 2)) 16) (ash (aref v (+ i 3)) 24))))
    (ash (ldb (byte 32 0) (* x 2654435761)) -16)))
(defun gram8 (v i)
  (declare (type bytes v) (type (unsigned-byte 32) i) (optimize speed))
  (let ((h 0))
    (declare (type (unsigned-byte 64) h))
    (dotimes (k 8 (ash h -42)) (setq h (ldb (byte 64 0) (* (logxor h (aref v (+ i k))) #x9E3779B97F4A7C15))))))

(defun make-dictionary (pages)
  "The 48-byte pieces of PAGES (a list of 8 KB vectors) whose 8-byte strings are in the most pages: the
best piece of each equal part of them all, a string counted once."
  (let* ((all (octets (* +page+ (length pages)))) (total (length all))
         (seg 48) (parts (floor +dict+ seg)) (part (floor total parts))
         (count (make-array (ash 1 22) :element-type '(unsigned-byte 32) :initial-element 0))
         (seen (ints (ash 1 22))) (grams (ints total 0)) (dict (octets +dict+)) (at +dict+))
    (declare (type bytes all dict) (type ints seen grams) (type fixnum total seg part at)
             (type (simple-array (unsigned-byte 32) (*)) count) (optimize speed))
    (loop for p of-type fixnum from 0 for page of-type bytes in pages
          do (replace all page :start1 (* p +page+)))
    (dotimes (i (- total 8))
      (let ((g (gram8 all i)) (p (floor i +page+)))
        (setf (aref grams i) g)
        (when (and (<= (+ (mod i +page+) 8) +page+) (/= (aref seen g) p))
          (setf (aref seen g) p) (incf (aref count g)))))
    (dotimes (e (the fixnum parts) dict)
      (let ((best -1) (from 0))
        (declare (type fixnum best from))
        (loop for i of-type fixnum from (* e part) below (min (* (1+ e) part) (- total seg 8)) by 4
              do (let ((s 0))
                   (declare (type fixnum s))
                   (dotimes (k seg)
                     (let ((c (aref count (aref grams (+ i k))))) (when (> c 1) (incf s c))))
                   (when (> s best) (setq best s from i))))
        (decf at seg)
        (replace dict all :start1 at :start2 from :end2 (+ from seg))
        (dotimes (k seg) (setf (aref count (aref grams (+ from k))) 0))))))

(defun dictionary-chains (dict)
  "DICT's hash chains, which every page's compression starts from: heads, links."
  (declare (type bytes dict))
  (let ((head (ints 65536)) (next (ints 65536)))
    (loop for i from 0 to (- (length dict) 4)
          do (let ((h (hash4 dict i))) (setf (aref next i) (aref head h) (aref head h) i)))
    (values head next)))

(defun lz4-compress (page dict dict-head dict-next &aux (n (length page)) (d (length dict)))
  "PAGE's smallest LZ4 block: the longest match at every place (any shorter one is one too, an offset
costs the same), then the cheapest way through them, from the end back."
  (declare (type bytes page dict) (type ints dict-head dict-next) (type (integer 0 65536) n d)
           (optimize speed))
  (let ((v (octets (+ d n 4))) (head (copy-seq dict-head)) (next (copy-seq dict-next))
        (mlen (ints n 0)) (moff (ints n 0))           ; the longest match at each place
        (cost (ints (1+ n) 1)) (lits (ints (1+ n) 0)) ; a sequence that starts there: the block's rest
        (mcost (ints n 0)) (mtake (ints n 0))         ; a match that starts there
        (out (make-array (+ n (floor n 128) 16) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (declare (type bytes v))
    (replace v dict) (replace v page :start1 d)
    (flet ((more (x) (declare (type (integer 0 65536) x)) (if (< x 15) 0 (1+ (floor (- x 15) 255)))))
      (declare (inline more))
      (loop for i of-type fixnum from 0 to (- n 4)
            do (let* ((q (+ d i)) (h (hash4 v q)) (bl 3) (bo 0) (room (- n i)) (c (aref head h)))
                 (declare (type (integer 0 65536) q bl bo) (type fixnum room c))
                 (loop while (and (>= c 0) (< bl room))
                       do (when (= (aref v (+ c bl)) (aref v (+ q bl)))
                            (let ((l 0) (lim (if (< c d) (min room (- d c)) room)))
                              (declare (type (integer 0 65536) l) (type fixnum lim))
                              (loop while (and (< l lim) (= (aref v (+ c l)) (aref v (+ q l)))) do (incf l))
                              (when (> l bl) (setq bl l bo (- q c)))))
                          (setq c (aref next c)))
                 (setf (aref next q) (aref head h) (aref head h) q)
                 (when (plusp bo) (setf (aref mlen i) bl (aref moff i) bo))))
      (loop for i of-type fixnum from (1- n) downto 0
            do (let ((best (ash 1 29)) (take 0))
                 (declare (type (signed-byte 32) best take))
                 (loop for l of-type fixnum from 4 to (aref mlen i)
                       do (let ((c (+ 2 (more (- l 4)) (aref cost (+ i l)))))
                            (when (<= c best) (setq best c take l))))
                 (setf (aref mcost i) best (aref mtake i) take))
               (let* ((run (- n i)) (best (+ 1 (more run) run)))
                 (declare (type (integer 0 65536) run) (type (signed-byte 32) best))
                 (loop for l of-type (integer 0 65536) from 0 below (- n i)
                       while (< (1+ l) best)
                       do (let ((c (+ 1 l (more l) (aref mcost (+ i l)))))
                            (when (< c best) (setq best c run l))))
                 (setf (aref cost i) best (aref lits i) run))))
    (flet ((len-bytes (x)
             (declare (type fixnum x))
             (loop while (>= x 255) do (vector-push 255 out) (decf x 255)) (vector-push x out)))
      (let ((i 0))
        (declare (type fixnum i))
        (loop
          (let* ((ll (aref lits i)) (m (+ i ll)) (take (if (< m n) (aref mtake m) 0)) (ml (max 0 (- take 4))))
            (declare (type fixnum m ml))
            (vector-push (logior (ash (min ll 15) 4) (min ml 15)) out)
            (when (>= ll 15) (len-bytes (- ll 15)))
            (loop for k of-type fixnum from i below m do (vector-push (aref page k) out))
            (when (>= m n) (return))
            (vector-push (ldb (byte 8 0) (aref moff m)) out) (vector-push (ldb (byte 8 8) (aref moff m)) out)
            (when (>= ml 15) (len-bytes (- ml 15)))
            (setq i (+ m take))
            (when (>= i n) (vector-push 0 out) (return))))))
    (coerce out 'bytes)))

(defun lz4-decompress (in size dict)
  "The reference decoder: IN's SIZE bytes (an error if they are not that many)."
  (let ((out (octets size)) (i 0) (o 0) (n (length in)) (d (length dict)))
    (flet ((more (x) (loop (let ((b (aref in i))) (incf i) (incf x b) (unless (= b 255) (return x))))))
      (loop
        (let* ((tok (aref in i)) (ll (ash tok -4)))
          (incf i)
          (when (= ll 15) (setq ll (more ll)))
          (replace out in :start1 o :start2 i :end2 (+ i ll)) (incf o ll) (incf i ll)
          (when (>= i n) (return))
          (let ((off (logior (aref in i) (ash (aref in (1+ i)) 8))) (ml (logand tok 15)))
            (incf i 2)
            (when (= ml 15) (setq ml (more ml)))
            (incf ml 4)
            (assert (<= 1 off (+ o d)))
            (assert (or (<= off o) (<= (+ ml (- off)) (- o))) () "a match runs out of the dictionary")
            (if (<= off o)
                (dotimes (k ml) (setf (aref out o) (aref out (- o off))) (incf o))
                (let ((from (- (+ d o) off)))
                  (replace out dict :start1 o :start2 from :end2 (+ from ml)) (incf o ml)))))))
    (assert (= o size) () "LZ4: ~D bytes, not ~D" o size)
    out))

(defun compress-pages (raws dict)
  "The streams of RAWS (NIL for a page not there), each checked, by every processor."
  (let* ((n (length raws)) (out (make-array n :initial-element nil)) (next (list 0)))
    (multiple-value-bind (head links) (dictionary-chains dict)
      (flet ((work ()
               (loop for p = (sb-ext:atomic-incf (car next)) while (< p n)
                     do (let ((raw (aref raws p)))
                          (when raw
                            (let ((z (lz4-compress raw dict head links)))
                              (assert (equalp (lz4-decompress z +page+ dict) raw))
                              (setf (aref out p) z)))))))
        #+sb-thread (mapc #'sb-thread:join-thread
                          (loop repeat 8 collect (sb-thread:make-thread #'work)))
        #-sb-thread (work)))
    out))

(defun first-function-va (symmap)
  (with-open-file (s symmap)
    (loop for line = (read-line s nil) while line
          unless (char= (char line 0) #\#)
            minimize (parse-integer line :end (position #\Tab line) :radix 16))))

(defvar cl-user::*palm-pack-library* nil "Bound true: load the functions, pack nothing.")

(unless cl-user::*palm-pack-library*
  (let* ((args (cdr sb-ext:*posix-argv*))
         (img (read-octets (first args)))
         (full (read-octets (second args)))
         (symmap (third args)) (out (fourth args))
         (cache (* 1024 (if (fifth args) (parse-integer (fifth args)) 3072)))
         (demand (* 1024 (if (sixth args) (parse-integer (sixth args)) 64)))
         (n (length full))
         (core-off (progn (assert (= (u32 full (- n 16)) #x524F434D) () "~A has no saved core" (second args))
                          (u32 full (- n 12))))
         (core-len (u32 full (- n 8)))
         (core (subseq full core-off (+ core-off core-len)))
         ;; the native tier's code (MODUS_ARM32_JIT=1): modus scripts/arm32-core.py wrote it where it
         ;; loads at its area, then +ARM32-NATIVE-SLACK+ (512 KB), then the core; its length the
         ;; trailer's last word
         (native-len (u32 full (- n 4)))
         ;; where: the core header's +60 (the area's VA) when the save wrote it, else as it used to
         ;; be laid out, the slack and the core right after the code
         (native (let ((at (if (plusp (u32 core 60))
                               (- (u32 core 60) #x10000)
                               (- core-off (up native-len 4096) #x80000))))
                   (assert (or (zerop native-len) (>= at (length img)))
                           () "the native code would start at ~D, inside the image" at)
                   (subseq full at (+ at native-len))))
         (stub-end (- (first-function-va symmap) #x10000))
         (h (up stub-end +page+))
         (tail (let ((tf (concatenate 'string (first args) ".tail")))
                 (with-open-file (s tf) (list (read s) (read s)))))
         ;; the cold span (modus jit-arm32-native %JIT-PAGE-OUT-BYTECODE): interpreted modules'
         ;; bytecode a save moved to the native area's top, [cold-lo, + its bytes), 8 KB pages --
         ;; paged code here, as the image's, past it in VA: the pages between are absent (the
         ;; native code's the stub maps in place over them)
         (cold-lo (u32 core 52))
         (cold (if (plusp cold-lo)
                   (subseq full (- cold-lo #x10000) (+ (- cold-lo #x10000) (u32 core 56)))
                   (octets 0)))
         ;; the native code as paged code too, when the save ended it on a page (modus
         ;; jit-arm32-native %JIT-PAGE-OUT-BYTECODE does): written once and holding no heap
         ;; pointers, it is as read-only as the image's; the stub then maps only the slack
         (native-va (u32 core 60))
         (paged-native (and (plusp native-va) (plusp native-len)
                            (zerop (mod native-va +page+)) (zerop (mod native-len +page+))))
         (npages (max (ceiling (length img) +page+)
                      (if (plusp cold-lo) (/ (- (+ cold-lo (length cold)) #x10000) +page+) 0)
                      (if paged-native (/ (- (+ native-va native-len) #x10000) +page+) 0)))
         (code-end (+ #x10000 (* npages +page+))))
    (when (plusp cold-lo)
      (assert (and (zerop (mod cold-lo +page+)) (zerop (mod (length cold) +page+))))
      (format t "cold bytecode: ~D KB at ~X~%" (floor (length cold) 1024) cold-lo))
    ;; the core: as tools/nokia/nokia-pack.lisp
    (put32 core 36 0) (put32 core 40 0)
    (let* ((low-len (u32 core 28)) (npg (floor low-len 4096)) (kept '()))
      (assert (<= (+ 64 npg) 4096))
      (dotimes (i npg)
        (let ((pg (subseq core (+ 4096 (* i 4096)) (+ 4096 (* (1+ i) 4096)))))
          (if (every #'zerop pg)
              (setf (aref core (+ 64 i)) 0)
              (progn (setf (aref core (+ 64 i)) 1) (push pg kept)))))
      (setq core (coerce (concatenate '(vector (unsigned-byte 8)) (subseq core 0 4096)
                                      (apply #'concatenate '(vector (unsigned-byte 8)) (reverse kept))
                                      (subseq core (+ 4096 low-len)))
                         '(simple-array (unsigned-byte 8) (*))))
      (setq core-len (length core))
      (format t "low block: ~D of ~D pages kept~%" (length kept) npg))
    (let* ((kind-len (u32 core 24)) (kinds-at (- (length core) kind-len))
           (glo (up (floor (- (u32 core 12) #x10000000) 16) 4096))
           (ghi (* 4096 (floor (floor (- (u32 core 16) #x10000000) 16) 4096))))
      (if (and (< glo ghi) (<= ghi kind-len) (every #'zerop (subseq core (+ kinds-at glo) (+ kinds-at ghi))))
          (progn (setq core (coerce (concatenate '(vector (unsigned-byte 8)) (subseq core 0 (+ kinds-at glo))
                                                 (subseq core (+ kinds-at ghi)))
                                    '(simple-array (unsigned-byte 8) (*))))
                 (setq core-len (length core))
                 (put32 core 44 glo) (put32 core 48 ghi)
                 (format t "kind bytes: a zero gap of ~D KB cut out (~D..~D)~%" (floor (- ghi glo) 1024) glo ghi))
          (progn (put32 core 44 kind-len) (put32 core 48 kind-len))))
    (let* ((core+ (concatenate '(vector (unsigned-byte 8)) core
                               (let ((v (octets 16)))
                                 (put32 v 0 #x524F434D) (put32 v 4 h) (put32 v 8 core-len)
                                 (put32 v 12 native-len) v)))
           (head (subseq img 0 h))
           (blob-at (up (+ h (length core+)) 4096))
           (streams '()) (index (make-array (1+ npages)))
           (raws (make-array npages :initial-element nil)) (dict nil)
           (index-off #x400)
           (dict-off (+ index-off (* 4 (1+ npages))))
           (pos (+ dict-off +dict+)) (streams-off pos) (absent 0))
      (put32 head 4 (+ h (length core+)))
      (dotimes (p npages)
        (let ((lo (* p +page+)) (va (+ #x10000 (* p +page+))))
          (if (or (< lo h) (and (>= va (first tail)) (<= (+ va +page+) (second tail)))
                  (and (>= lo (length img)) (or (zerop cold-lo) (< va cold-lo))
                       (not (and paged-native (<= native-va va) (< va (+ native-va native-len))))))
              (incf absent)
              (let ((raw (octets +page+)))
                (cond ((and (plusp cold-lo) (>= va cold-lo))
                       (replace raw cold :start2 (- va cold-lo)))
                      ((and paged-native (<= native-va va) (< va (+ native-va native-len)))
                       (replace raw native :start2 (- va native-va)))
                      (t (replace raw img :start2 lo :end2 (min (length img) (+ lo +page+)))))
                (setf (aref raws p) raw)))))
      (setq dict (make-dictionary (coerce (remove nil raws) 'list)))
      (let ((zs (compress-pages raws dict)))
        (dotimes (p npages)
          (setf (aref index p) pos)
          (let ((z (aref zs p))) (when z (push z streams) (incf pos (length z))))))
      (setf (aref index npages) pos)
      (let* ((blob-len (up pos 16))
             (native-at (up (+ blob-at blob-len) 4096))     ; the stub maps it at its area
             (total (if (or paged-native (zerop native-len)) (+ blob-at blob-len) (+ native-at native-len)))
             (file (octets total)))
        (unless (or paged-native (zerop native-len)) (replace file native :start1 native-at))
        (replace file head)
        (replace file core+ :start1 h)
        (loop for x in (list #x4741504D h code-end index-off cache (if paged-native native-len 0) (+ dict-off +dict+) 0 (length core+) 0 0 0 0 0
                             demand 0 0 blob-len)
              for i from 0 do (put32 file (+ blob-at #x200 (* 4 i)) x))
        (dotimes (p (1+ npages)) (put32 file (+ blob-at index-off (* 4 p)) (aref index p)))
        (replace file dict :start1 (+ blob-at dict-off))
        (let ((at (+ blob-at streams-off)))
          (dolist (z (nreverse streams)) (replace file z :start1 at) (incf at (length z))))
        (with-open-file (o out :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
          (write-sequence file o))
        (format t "~A: ~D bytes: head ~D, core ~D at ~D, blob ~D at ~D (~D pages of 8 KB, ~D absent, ~
                   streams ~D: ~,2Fx), native code ~D ~:[at ~D~;paged~*~]; cache ~D KB, demand ~D KB~%"
                out total h (length core+) h blob-len blob-at npages absent (- pos streams-off)
                (/ (* +page+ (- npages absent)) (max 1 (- pos streams-off)))
                native-len paged-native native-at (floor cache 1024) (floor demand 1024))))))
