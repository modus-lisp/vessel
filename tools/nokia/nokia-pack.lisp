;;;; nokia-pack.lisp IMAGE CORE-IMAGE SYMMAP OUT [CACHE-KB [RAM-MB [DEMAND-KB]]] -- a PAGED Nokia 105 flash: a
;;;; Modus image (board nokia105) whose code stays in flash and is paged into RAM on demand.
;;;;
;;;;   sbcl --script tools/nokia/nokia-pack.lisp nokia.bin nokia-core.bin nokia.symmap flash.bin 1024 4
;;;;
;;;; IMAGE is the build's output, CORE-IMAGE the same with its saved core appended (modus
;;;; scripts/arm32-core.py's MAKE-CORE, tools/nokia/modus-nokia.py --save-core), SYMMAP the build's
;;;; MODUS_SYMMAP (its first function says where the boot stub ends).  The flash (at most 4 MB):
;;;;
;;;;   #x0000  the pre-stub: ATAGs (RAM-MB at #x04000000) at #x04000100, the head copied to
;;;;           #x04010000, the core decompressed after it by the SC6531E's LZMA engine, then the head
;;;;   #x0200  the descriptor boot/boot-arm32-cl.lisp's paged mode reads: "MPAG", H (the head's
;;;;           bytes: the stub and its pager, to 8 KB), the code's end VA, the index's offset, the page
;;;;           cache's bytes, the head's offset, the core stream's offset, its length, the core's
;;;;           bytes raw, the RAM's bytes
;;;;   #x1000  the head: IMAGE [0, H), its word 1 now H + the core + 16 (what the stub places after
;;;;           itself), the RAM copy's layout being head, core, trailer -- a core image's own shape
;;;;   ..      the index: per 8 KB page of IMAGE a u32 offset of its stream, and one more; the head's
;;;;           pages and the boot-only code's (IMAGE.tail: a core boot never runs it) have none
;;;;   ..      the streams, Spreadtrum-variant LZMA (sprd-lzma.lisp), each 8 KB raw
;;;;   ..      the core and its trailer ("MCOR", H, its length, 0), one stream; its header's
;;;;           boot-only code fields zeroed (that code is not in RAM to give to the heap)
;;;;   ..      COLD NAMES: IMAGE.cold, when the build wrote it, as is (512-byte pages read in place:
;;;;           vessel kernel/nokia/nokia-cold.lisp); the descriptor's +#x28 / +#x2C say where
;;;;   ..      COLD FUNCTIONS: CORE-IMAGE.fns, the freeze's records (modus-nokia.py --save-core),
;;;;           sorted by hash into 512-byte pages after an index (the Mac's mac68k-core.lisp
;;;;           COLD-FN-PAGES); the descriptor's +#x30 / +#x34 say where
;;;;   ..      COLD SYMBOLS: CORE-IMAGE.syms, the same, records with a 14-byte head; +#x3C / +#x40

(defvar cl-user::*sprd-lzma-library* t)
(load (merge-pathnames "sprd-lzma.lisp" *load-truename*))

(defconstant +ram+ #x04000000)
(defconstant +page+ 8192)
(defconstant +flash-bytes+ (* 4 1024 1024))

(defun read-octets (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
(defun u32 (v i) (logior (aref v i) (ash (aref v (+ i 1)) 8) (ash (aref v (+ i 2)) 16) (ash (aref v (+ i 3)) 24)))
(defun put32 (v i x) (dotimes (k 4) (setf (aref v (+ i k)) (ldb (byte 8 (* 8 k)) x))))
(defun up (x n) (* n (ceiling x n)))

(defun be32 (v i) (logior (ash (aref v i) 24) (ash (aref v (+ i 1)) 16) (ash (aref v (+ i 2)) 8) (aref v (+ i 3))))

(defun cold-fn-pages (recs &optional (head 10))
  "The cold function records (hash.l value.l flags.b len.b name, even; big-endian) as index pages
   and record pages: page 0.. the count of record pages, then each's first hash; a run of one hash
   never straddles two pages (mac68k-core.lisp's COLD-FN-PAGES).  HEAD is a record's bytes before
   its name, the last of them its length: 14 for the cold symbols (hash.l table.l home.l flags.b
   len.b)."
  (let ((rows nil) (i 0))
    (loop while (< i (length recs))
          do (let ((n (+ head (aref recs (+ i (1- head))))))
               (incf n (logand n 1))
               (push (cons (be32 recs i) (subseq recs i (+ i n))) rows)
               (incf i n)))
    (setq rows (coerce (sort (nreverse rows) #'< :key #'car) 'vector))
    (let ((pages nil) (firsts nil) (cur nil) (curlen 0) (k 0))
      (flet ((close-page ()
               (let ((page (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)) (at 0))
                 (dolist (r (reverse cur)) (replace page r :start1 at) (incf at (length r)))
                 (push page pages) (setq cur nil curlen 0))))
        (loop while (< k (length rows))
              do (let* ((h (car (aref rows k)))
                        (run (loop for j from k below (length rows)
                                   while (= (car (aref rows j)) h) collect (cdr (aref rows j))))
                        (size (reduce #'+ run :key #'length)))
                   (assert (<= size 512) () "~D cold functions share hash ~X" (length run) h)
                   (when (> (+ curlen size) 512) (close-page))
                   (unless cur (push h firsts))
                   (dolist (r run) (push r cur) (incf curlen (length r)))
                   (incf k (length run))))
        (when cur (close-page)))
      (let* ((pages (nreverse pages)) (firsts (nreverse firsts))
             (index (make-array (up (* 4 (1+ (length firsts))) 512) :element-type '(unsigned-byte 8) :initial-element 0)))
        (flet ((pbe (v at x) (dotimes (j 4) (setf (aref v (+ at j)) (ldb (byte 8 (* 8 (- 3 j))) x)))))
          (pbe index 0 (length pages))
          (loop for f in firsts for j from 4 by 4 do (pbe index j f)))
        (values (apply #'concatenate '(vector (unsigned-byte 8)) index pages) (length rows) (length pages))))))

(defun first-function-va (symmap)
  (with-open-file (s symmap)
    (loop for line = (read-line s nil) while line
          unless (char= (char line 0) #\#)
            minimize (parse-integer line :end (position #\Tab line) :radix 16))))

(defun pre-stub (lits)
  "The flash's first code: LITS is a list of 32-bit literals, indexed by the :LIT forms below."
  (let* ((code
           '((:lit 0 0)                                    ; r0 = the ATAGs
             #xE3A01005 #xE5801000                         ; ATAG_CORE: 5 words
             (:lit 1 1) #xE5801004
             #xE3A01000 #xE5801008 #xE580100C #xE5801010
             #xE3A01004 #xE5801014                         ; ATAG_MEM: 4 words
             (:lit 1 2) #xE5801018
             (:lit 1 3) #xE580101C                         ; its size
             (:lit 1 4) #xE5801020                         ; its start
             #xE3A01000 #xE5801024 #xE5801028              ; ATAG_NONE
             (:lit 1 5) (:lit 2 6) (:lit 3 7) #xE0813003   ; the head: r1 src, r2 dst, r3 end
             (:label copy)
             #xE4914004 #xE4824004 #xE1510003 (:b #x3 copy)  ; LDR/STR post, CMP, BLO
             (:lit 5 8) (:lit 1 13) #xE5851008             ; the engine; its status cleared
             (:lit 1 9) #xE585100C (:lit 1 10) #xE5851010  ; source, destination (PAs)
             (:lit 1 11) #xE5851014 (:lit 1 12) #xE5851018 ; their lengths
             #xE3A01001 #xE5851000                         ; start
             (:label poll)
             #xE5951008 #xE1A01C21 #xE211101F (:b #x0 poll) ; done or an error?
             #xE3510001
             (:label hang) (:b #x1 hang)                   ; an error: stop here
             #xE3A00000 #xE3A01000 (:lit 2 0)              ; r0 r1 0, r2 the ATAGs
             (:lit 15 6)))                                 ; LDR pc, = the head
         (labels '()) (pc 0))
    (dolist (c code) (if (and (consp c) (eq (first c) :label)) (push (cons (second c) pc) labels) (incf pc 4)))
    (let ((pool pc) (words '()) (pc 0))
      (dolist (c code)
        (cond ((integerp c) (push c words) (incf pc 4))
              ((eq (first c) :label))
              ((eq (first c) :lit)
               (push (logior #xE59F0000 (ash (second c) 12) (- (+ pool (* 4 (third c))) (+ pc 8))) words)
               (incf pc 4))
              (t (push (logior (ash (second c) 28) #x0A000000
                               (ldb (byte 24 0) (floor (- (cdr (assoc (third c) labels)) (+ pc 8)) 4)))
                       words)
                 (incf pc 4))))
      (let ((all (append (nreverse words) lits))
            (out (make-array (* 4 (+ (length code) (length lits))) :element-type '(unsigned-byte 8) :fill-pointer 0)))
        (dolist (w all) (dotimes (k 4) (vector-push (ldb (byte 8 (* 8 k)) w) out)))
        (subseq out 0 (fill-pointer out))))))

(let* ((args (cdr sb-ext:*posix-argv*))
       (img (read-octets (first args)))
       (full (read-octets (second args)))
       (symmap (third args)) (out (fourth args))
       (cache (* 1024 (if (fifth args) (parse-integer (fifth args)) 1024)))
       (ram (* 1024 1024 (if (sixth args) (parse-integer (sixth args)) 4)))
       (demand (* 1024 (if (seventh args) (parse-integer (seventh args)) 64)))
       (n (length full))
       (core-off (progn (assert (= (u32 full (- n 16)) #x524F434D) () "~A has no saved core" (second args))
                        (u32 full (- n 12))))
       (core-len (u32 full (- n 8)))
       (core (subseq full core-off (+ core-off core-len)))
       (stub-end (- (first-function-va symmap) #x10000))
       (h (up stub-end +page+))
       (tail (let ((tf (concatenate 'string (first args) ".tail")))
               (with-open-file (s tf) (list (read s) (read s)))))
       (npages (ceiling (length img) +page+))
       (code-end (+ #x10000 (* npages +page+))))
  ;; the core: its boot-only code fields (+36 / +40) zeroed; its kind bytes' all-zero gap (between
  ;; the object run and the cons run: nothing lives there) cut out, where it was in +44 / +48
  ;; (kind-byte offsets, 4 KB-aligned; the stub maps one zeroed page there); its trailer after it
  (put32 core 36 0) (put32 core 40 0)
  ;; the LOW BLOCK's all-zero pages cut out too: the header's byte map at +64 (one a page, 1: kept)
  ;; says which are left; the stub maps the others to its zero page, read-only, and the pager gives
  ;; a page written there a frame of the demand pool (boot-arm32-cl.lisp DEMAND-ZERO)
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
        (progn (setq core (concatenate '(vector (unsigned-byte 8)) (subseq core 0 (+ kinds-at glo))
                                       (subseq core (+ kinds-at ghi))))
               (setq core (coerce core '(simple-array (unsigned-byte 8) (*))))
               (setq core-len (length core))
               (put32 core 44 glo) (put32 core 48 ghi)
               (format t "kind bytes: a zero gap of ~D KB cut out (~D..~D)~%" (floor (- ghi glo) 1024) glo ghi))
        (progn (put32 core 44 kind-len) (put32 core 48 kind-len))))
  (let* ((core+ (concatenate '(vector (unsigned-byte 8)) core
                             (let ((v (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0)))
                               (put32 v 0 #x524F434D) (put32 v 4 h) (put32 v 8 core-len) v)))
         (core-z (sprd-lzma:sprd-lzma-compress core+))
         (head (subseq img 0 h))
         (streams '()) (index (make-array (1+ npages)))
         (head-off #x1000)
         (index-off (up (+ head-off h) 16))
         (streams-off (+ index-off (* 4 (1+ npages))))
         (pos streams-off) (absent 0))
    (put32 head 4 (+ h (length core+)))
    (dotimes (p npages)
      (setf (aref index p) pos)
      (let ((lo (* p +page+)) (va (+ #x10000 (* p +page+))))
        (if (or (< lo h) (and (>= va (first tail)) (<= (+ va +page+) (second tail))))
            (incf absent)
            (let* ((raw (make-array +page+ :element-type '(unsigned-byte 8) :initial-element 0)))
              (replace raw img :start2 lo :end2 (min (length img) (+ lo +page+)))
              (let ((z (sprd-lzma:sprd-lzma-compress raw :dict +page+)))
                (push z streams) (incf pos (length z)))))))
    (setf (aref index npages) pos)
    (let* ((core-at (up pos 16))
           (cold (let ((cf (concatenate 'string (first args) ".cold")))
                   (and (probe-file cf) (read-octets cf))))
           (cold-at (if cold (up (+ core-at (length core-z)) 512) 0))
           (fns (let ((ff (concatenate 'string (second args) ".fns")))
                  (and (probe-file ff) (cold-fn-pages (read-octets ff)))))
           (end1 (if cold (+ cold-at (length cold)) (+ core-at (length core-z))))
           (fns-at (if fns (up end1 512) 0))
           (end2 (if fns (+ fns-at (length fns)) end1))
           (syms (let ((ff (concatenate 'string (second args) ".syms")))
                   (and (probe-file ff) (cold-fn-pages (read-octets ff) 14))))
           (syms-at (if syms (up end2 512) 0))
           (total (if syms (+ syms-at (length syms)) end2)))
      (when (> total +flash-bytes+)
        (error "the flash would be ~D bytes: more than the phone's ~D" total +flash-bytes+))
      (let ((flash (make-array total :element-type '(unsigned-byte 8) :initial-element #xFF)))
        (replace flash (pre-stub (list (+ +ram+ #x100) #x54410001 #x54410002 ram +ram+
                                       (+ #x10000000 head-off) (+ +ram+ #x10000) h #x20E00000
                                       (+ #x10000000 core-at) (+ +ram+ #x10000 h) (length core-z)
                                       (length core+) #x1F00)))
        (loop for x in (list #x4741504D h code-end index-off cache head-off core-at (length core-z)
                             (length core+) ram cold-at (if cold (length cold) 0)
                             fns-at (if fns (length fns) 0) demand
                             syms-at (if syms (length syms) 0))
              for i from 0 do (put32 flash (+ #x200 (* 4 i)) x))
        (replace flash head :start1 head-off)
        (dotimes (p (1+ npages)) (put32 flash (+ index-off (* 4 p)) (aref index p)))
        (let ((at streams-off)) (dolist (z (nreverse streams)) (replace flash z :start1 at) (incf at (length z))))
        (replace flash core-z :start1 core-at)
        (when cold (replace flash cold :start1 cold-at))
        (when fns (replace flash fns :start1 fns-at))
        (when syms (replace flash syms :start1 syms-at))
        (with-open-file (o out :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
          (write-sequence flash o))
        (format t "~A: ~D bytes of ~D (~,1F%): head ~D, ~D pages of 8 KB (~D absent), streams ~D, core ~D -> ~D, cold names ~D, cold functions ~D, cold symbols ~D; cache ~D KB, RAM ~D MB~%"
                out total +flash-bytes+ (/ (* 100.0 total) +flash-bytes+) h npages absent
                (- pos streams-off) (length core+) (length core-z) (if cold (length cold) 0)
                (if fns (length fns) 0) (if syms (length syms) 0)
                (floor cache 1024) (floor ram (* 1024 1024)))))))
