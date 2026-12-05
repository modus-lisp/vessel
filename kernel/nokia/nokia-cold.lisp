;;;; nokia-cold.lisp -- COLD NAMES on the Nokia 105: symbol names read in place from the flash.
;;;;
;;;; *SYM-NAME-TABLE* maps the hash of every symbol-shaped name in the source (13,000 of them)
;;;; to its string, so SYMBOL-NAME can name a native symbol, which holds only its hash: 260 KB of
;;;; table and most of 535 KB of strings in the Nokia's core, almost none of it read in a session.
;;;; The 68k Mac reads them from its floppy instead (modus mvm/mac68k-cold.lisp); here the build
;;;; writes the same pages (IMAGE.cold: 512-byte pages sorted by hash, each entry the hash,
;;;; big-endian, its length and its bytes; build-cli-common.lisp COLD NAMES), vessel
;;;; tools/nokia/nokia-pack.lisp puts them in the flash uncompressed, its descriptor saying where
;;;; (+#x28 their offset, +#x2C their bytes), and the arm32 freeze before the core is saved drops
;;;; the table (%NOKIA-COLD-NAMES-DROP).  The flash is memory-mapped, so a miss is a binary search
;;;; of the page index in the image (%COLD-NAMES-INDEX) and one page scanned in place; a name read
;;;; once is kept (*COLD-NAMES-MEMO*).

(defconstant +nk-flash-va+ #x0D000000 "The flash (boot/boot-arm32-cl.lisp +ARM32-FLASH-VA+).")
(defvar *cold-names-memo* nil)

(defun %nk-cold-names-at ()
  "The flash VA of the cold name pages, or 0: the packer's descriptor at +#x200 says."
  (let ((d (+ +nk-flash-va+ #x200)))
    (if (and (eql (mem-ref d :u16) #x504D) (eql (mem-ref (+ d 2) :u16) #x4741)   ; "MPAG"
             (> (mem-ref (+ d #x28) :u32) 0))
        (+ +nk-flash-va+ (mem-ref (+ d #x28) :u32))
        0)))

(defun %cold-names-ready-p ()
  "Can names come from the flash?  The packer put them there, and this image hashes a name as
   the build that wrote them did."
  (and (> (%nk-cold-names-at) 0)
       (eql (compute-name-hash "CAR") (%cold-names-check))))

(defun %cold-names-first-le (s page h)
  "Is PAGE's first hash -- its 8 hex digits of S, %COLD-NAMES-INDEX -- <= H?  (mac68k-cold.lisp's.)"
  (let ((i (+ (* page 8) 7)) (x h) (r 0) (k 0))
    (loop
      (when (>= k 8) (return (<= r 0)))
      (let* ((c (char-code (char s i))) (d (if (< c 58) (- c 48) (- c 55))) (e (logand x 15)))
        (cond ((< d e) (setq r -1)) ((> d e) (setq r 1))))
      (setq i (- i 1) x (ash x -4) k (+ k 1)))))

(defun %cold-sym-name (h)
  "The name whose hash is H, from the cold names in the flash; NIL when there is none."
  (when (and (fixnump h) (> h 0) (%cold-names-ready-p))
    (or (and *cold-names-memo* (gethash h *cold-names-memo*))
        (let* ((v (%cold-names-index)) (n (floor (length v) 8)))
          (when (and (> n 0) (%cold-names-first-le v 0 h))
            (let ((lo 0) (hi (- n 1)))
              (loop (when (>= lo hi) (return nil))
                (let ((mid (ash (+ lo hi 1) -1)))
                  (if (%cold-names-first-le v mid h) (setq lo mid) (setq hi (- mid 1)))))
              (let ((buf (+ (%nk-cold-names-at) (* lo 512))) (i 0) (found nil))
                (loop
                  (when (> i 507) (return nil))
                  (let ((k (+ (* (mem-ref (+ buf i) :u8) 16777216)
                              (* (mem-ref (+ buf i 1) :u8) 65536)
                              (* (mem-ref (+ buf i 2) :u8) 256)
                              (mem-ref (+ buf i 3) :u8)))
                        (len (mem-ref (+ buf i 4) :u8)))
                    (when (eql k 0) (return nil))
                    (when (eql k h)
                      (let ((s (%make-base-string len)) (j 0))
                        (loop (when (>= j len) (return nil))
                          (%u8-set s j (mem-ref (+ buf i 5 j) :u8))
                          (setq j (+ j 1)))
                        (setq found s))
                      (return nil))
                    (setq i (+ i 5 len))))
                (when found
                  (unless *cold-names-memo* (setq *cold-names-memo* (make-hash-table)))
                  (puthash h *cold-names-memo* found))
                found)))))))

(defun %static-symbol-tableless-p ()
  "With the table dropped on purpose, every name resolves from the flash (mac68k-cold.lisp's)."
  (%cold-names-ready-p))

(defun %nokia-cold-names-drop ()
  "At the arm32 freeze, before the core is saved: drop *SYM-NAME-TABLE*.  The core is for a
   packed flash, which carries the names (nokia-pack.lisp); the strings something else holds
   (a symbol's cached name, the function table's keys) stay."
  (setq *sym-name-table* nil))

;;; COLD FUNCTIONS (the Mac's, mac68k-cold.lisp): the function table (*SYMBOL-FUNCTION-TABLE*,
;;; name -> function, 5,000 names) and *KERNEL-FN-NAMES* (most of them again) are ~300 KB of the
;;; Nokia's core with their name strings, of which a session asks for a few dozen.  At the arm32
;;; freeze %NOKIA-COLD-FNS-CUT takes out every entry whose function is the image's own (its code
;;; never moves) as a record -- hash.l, the function's word less CAR's.l (big-endian), flags.b
;;; (bit 0: a kernel function name, bit 1: a kernel global's name (*KERNEL-GLOBAL-NAMES*, emptied
;;; too: 47 KB), bit 2: the record holds a function), length.b, the name, even -- and sends them as
;;; "COLD-FNS <hex>" (vessel tools/nokia/modus-nokia.py --save-core keeps them as CORE.fns), so the
;;; core never carries them.  nokia-pack.lisp sorts them by hash into 512-byte pages after an index
;;; (page 0..: the count of record pages, then each's first hash) and puts them in the flash
;;; (descriptor +#x30 / +#x34).  From then on a miss in either table (prelude's GETHASH,
;;; *%HT-COLD-TABLES*) asks %HT-COLD-MISS, which binary-searches the index and scans one page in
;;; place; a name found is entered in the table again, one not found in *COLD-FNS-MISSES*.
;;; Not seen by a walk of the table (MAPHASH, APROPOS): only what a session added or asked for.
(defvar *cold-fns-firsts* nil)
(defvar *cold-fns-misses* nil)

(defun %image-function-p (v)
  "Is V a function of the image itself (not a closure or an interpreted one)?"
  (and (functionp v) (eql (logand (%val->word v) 7) 3)))

(defun %nokia-cold-fns-cut ()
  "At the arm32 freeze: the image's functions out of the function and kernel-name tables, sent as
   records on the console.  Returns how many."
  (when *symbol-function-table*
    (let ((names nil) (vals nil) (kfn *kernel-fn-names*) (kgl *kernel-global-names*) (n 0)
          (seen (make-hash-table :test (function equal))))
      (maphash (lambda (k v)
                 (when (and (stringp k) (< (length k) 256) (%image-function-p v))
                   (puthash k seen t)
                   (setq names (cons k names) vals (cons v vals))))
               *symbol-function-table*)
      ;; the kernel globals' names that name no image function: a record with no function
      (when kgl
        (maphash (lambda (k v)
                   (when (and (stringp k) (< (length k) 256) (not (gethash k seen)))
                     (setq names (cons k names) vals (cons nil vals))))
                 kgl))
      (write-string-serial "COLD-FNS ")
      (flet ((hex2 (b)
               (let ((hi (ash b -4)) (lo (logand b 15)))
                 (write-char-serial (if (< hi 10) (+ hi 48) (+ hi 55)))
                 (write-char-serial (if (< lo 10) (+ lo 48) (+ lo 55))))))
        (flet ((put4 (x)
                 (hex2 (logand (ash x -24) 255)) (hex2 (logand (ash x -16) 255))
                 (hex2 (logand (ash x -8) 255)) (hex2 (logand x 255))))
          (loop
            (when (null names) (return nil))
            (let* ((k (car names)) (len (length k)) (fn (car vals))
                   (kernel (and fn kfn (multiple-value-bind (x present) (gethash k kfn) x present)))
                   (global (and kgl (multiple-value-bind (x present) (gethash k kgl) x present))))
              (put4 (compute-name-hash k))
              (put4 (if fn (logand (- (%val->word fn) (%val->word (function car))) #xFFFFFFFF) 0))
              (hex2 (logior (if kernel 1 0) (if global 2 0) (if fn 4 0))) (hex2 len)
              (let ((j 0))
                (loop (when (>= j len) (return nil))
                  (hex2 (char-code (char k j)))
                  (setq j (+ j 1))))
              (when (oddp len) (hex2 0))
              (when fn (remhash k *symbol-function-table*))
              (when kernel (remhash k kfn))
              (when global (remhash k kgl))
              (setq n (+ n 1)))
            (setq names (cdr names) vals (cdr vals)))))
      (write-char-serial 10)
      (setq *%ht-cold-tables* t)
      n)))

(defun %nk-cold-fns-at ()
  "The flash VA of the cold function pages, or 0 (the descriptor's +#x30)."
  (let ((d (+ +nk-flash-va+ #x200)))
    (if (and (eql (mem-ref d :u16) #x504D) (eql (mem-ref (+ d 2) :u16) #x4741)
             (> (mem-ref (+ d #x30) :u32) 0))
        (+ +nk-flash-va+ (mem-ref (+ d #x30) :u32))
        0)))

(defun %cold-fns-u32 (a)
  (+ (* (mem-ref a :u8) 16777216) (* (mem-ref (+ a 1) :u8) 65536)
     (* (mem-ref (+ a 2) :u8) 256) (mem-ref (+ a 3) :u8)))

(defun %cold-fn-delta (u)
  "A record's 32 bits as the signed distance from CAR's entry they are."
  (if (>= u #x80000000) (- u #x100000000) u))

(defun %cold-fns-firsts ()
  "(index pages . the record pages' first hashes), read once from the flash."
  (or *cold-fns-firsts*
      (let ((at (%nk-cold-fns-at)))
        (when (> at 0)
          (let* ((n (%cold-fns-u32 at)) (v (make-array n)) (i 0))
            (loop (when (>= i n) (return nil))
              (setf (svref v i) (%cold-fns-u32 (+ at 4 (* 4 i))))
              (setq i (+ i 1)))
            (setq *cold-fns-firsts* (cons (floor (+ 4 (* 4 n) 511) 512) v)))))))

(defun %cold-fn-find (key)
  "(VALUE . FLAGS) for the name KEY from the cold functions in the flash, or NIL."
  (when (and (stringp key) (< (length key) 256) (> (%nk-cold-fns-at) 0)
             (not (and *cold-fns-misses* (gethash key *cold-fns-misses*))))
    (let* ((fi (%cold-fns-firsts)) (v (cdr fi)) (n (if fi (length v) 0))
           (h (compute-name-hash key)) (len (length key)) (found nil))
      (when (and (> n 0) (>= h (svref v 0)))
        (let ((lo 0) (hi (- n 1)))
          (loop (when (>= lo hi) (return nil))
            (let ((mid (ash (+ lo hi 1) -1)))
              (if (<= (svref v mid) h) (setq lo mid) (setq hi (- mid 1)))))
          (let ((buf (+ (%nk-cold-fns-at) (* 512 (+ (car fi) lo)))) (i 0))
            (loop
              (when (> i 501) (return nil))
              (let ((k (%cold-fns-u32 (+ buf i))) (l (mem-ref (+ buf i 9) :u8)))
                (when (or (eql k 0) (> k h)) (return nil))
                (when (and (eql k h) (eql l len))
                  (let ((j 0))
                    (loop (when (>= j len) (return nil))
                      (unless (eql (mem-ref (+ buf i 10 j) :u8) (char-code (char key j)))
                        (return nil))
                      (setq j (+ j 1)))
                    (when (>= j len)
                      (setq found (cons (%word->val (+ (%cold-fn-delta (%cold-fns-u32 (+ buf i 4)))
                                                        (%val->word (function car))))
                                        (mem-ref (+ buf i 8) :u8)))
                      (return nil))))
                (setq i (+ i 10 l (logand l 1))))))))
      (unless found
        (unless *cold-fns-misses* (setq *cold-fns-misses* (make-hash-table)))
        (puthash key *cold-fns-misses* t))
      found)))

(defun %ht-cold-miss (key ht)
  (cond ((eq ht *symbol-function-table*)
         (let ((r (%cold-fn-find key)))
           (when (and r (logbitp 2 (cdr r))) (puthash key ht (car r)) (list (car r)))))
        ((eq ht *kernel-fn-names*)
         (let ((r (%cold-fn-find key)))
           (when (and r (logbitp 0 (cdr r))) (puthash key ht t) (list t))))
        ((eq ht *kernel-global-names*)
         (let ((r (%cold-fn-find key)))
           (when (and r (logbitp 1 (cdr r))) (puthash key ht t) (list t))))
        (t nil)))
