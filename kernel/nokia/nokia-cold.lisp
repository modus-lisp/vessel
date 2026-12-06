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
        (*cold-syms-tables* (%cold-sym-table-miss key ht))
        (t nil)))

;;; COLD SYMBOLS.  Of the ~2,300 symbols in the Nokia's core, ~1,400 are held by nothing but the
;;; tables that find them -- the global intern table (#x10000088) and the packages' internal and
;;; external tables -- and carry no property list: COMMON-LISP's and MODUS-INT's names, whole
;;; network packages a phone never loads.  A native symbol is [hash, package, name, plist, memo],
;;; which %INTERN-SYMBOL-PKG makes again, equal in every slot, for the same (name, package): so such
;;; a symbol need not be kept, only the fact that it is present where it was.
;;;
;;; At the arm32 freeze %NOKIA-COLD-SYMS-CUT takes every heap symbol with no plist out of those
;;; tables, keeping only its address as a fixnum (nothing the collector traces), and collects.  THE
;;; COLLECTOR IS THE ORACLE: a symbol anything else holds was copied, and its old header now says
;;; where (the forward, new | 15); it goes back into its tables there, the same object.  One with
;;; no forward is gone, and becomes a record -- name hash.l, the table's package hash.l (0: the
;;; intern table), its home package's hash.l, flags.b (1 internal, 2 external, 4 the intern table),
;;; length.b, the name, even; big-endian -- sent as "COLD-SYMS <hex>" (modus-nokia.py --save-core
;;; keeps CORE.syms), put in the flash by nokia-pack.lisp like the cold functions (descriptor
;;; +#x3C / +#x40).  A miss in a cut table asks %HT-COLD-MISS, which makes the symbol again
;;; (%INTERN-SYMBOL-PKG: one object however many tables ask) and enters it; a walk of a package
;;; (%SYMTAB-ENTRIES: DO-SYMBOLS, APROPOS) first brings all of that table's back
;;; (%SYMTAB-COLD-FILL); FIND-SYMBOL of a symbol only the intern table had asks
;;; %COLD-SYMBOL-BAKED.
(defvar *cold-syms-tables* nil "((table pkg-hash flag . filled) ...): the cut package tables.")
(defvar *cold-syms-firsts* nil)

(defun %cold-sym-cand-p (v)
  "A heap symbol with no plist and a home package: one the cut may drop."
  (and (symbolp v) (not (keywordp v)) (%sym-plist-slot-p v)
       (null (%word-aref v 3)) (symbol-package v)))

(defun %nokia-cold-syms-cut ()
  "At the arm32 freeze, before the names table is dropped: cut the symbols only the tables hold.
   Returns how many records were sent."
  (let ((cands nil) (tabs nil) (n 0) (g (mem-ref #x10000088 :u64)) (sv (mem-ref #x10000FB0 :u64)))
    ;; 0. the static symbol slots (a quoted symbol's, filled at its first use: 0 = empty) let
    ;; go of the candidates, so one only code literals reached can go too; the slot fills again
    ;; through %INTERN-SYMBOL-PKG, which finds a survivor or makes a cut one again
    (when (simple-vector-p sv)
      (let ((i 0) (len (length sv)))
        (loop (when (>= i len) (return nil))
          (when (%cold-sym-cand-p (svref sv i)) (setf (svref sv i) 0))
          (setq i (+ i 1)))))
    ;; 1. take them out, keeping (word home-hash name table-hash flag) -- no symbol object
    ;; the packages that exist: the package-by-hash table, not LIST-ALL-PACKAGES, which makes
    ;; the deferred ones (the SB-* surfaces) -- a megabyte of core.  A package is there under
    ;; each of its names: once each.
    (dolist (p (let ((ps nil) (pt (mem-ref #x10000170 :u64)))
                 (when pt
                   (maphash (lambda (k v) k (when (and (modus.runtime::%pkg-p v) (not (member v ps)))
                                              (setq ps (cons v ps))))
                            pt))
                 ps))
      (let ((ph (modus.runtime::%pkg-name-hash p)))
        (dolist (slot '(2 3))
          (let ((tab (aref (modus.runtime::%pkg-data p) slot)) (keys nil))
            (when (hash-table-p tab)
              (maphash (lambda (k v)
                         (when (and (stringp k) (< (length k) 256) (%cold-sym-cand-p v))
                           (setq keys (cons k keys))
                           (setq cands (cons (list (%val->word v) (modus.runtime::%pkg-name-hash (symbol-package v))
                                                   k ph (if (eql slot 2) 1 2))
                                             cands))))
                       tab)
              (when keys
                (dolist (k keys) (remhash k tab))
                (setq tabs (cons (list* tab ph (if (eql slot 2) 1 2) nil) tabs))))))))
    (when g
      (let ((keys nil) (intable (make-hash-table)))
        ;; the symbols a table of their HOME package records (a record elsewhere -- an import,
        ;; a re-export -- does not answer FIND-SYMBOL in the home)
        (dolist (c cands) (when (eql (nth 1 c) (nth 3 c)) (puthash (car c) intable t)))
        (maphash (lambda (k v)
                   (when (%cold-sym-cand-p v)
                     (let ((nm (symbol-name v)))
                       (when (and (stringp nm) (> (length nm) 0) (< (length nm) 256))
                         (setq keys (cons k keys))
                         ;; flag 4 = the intern table's; 12 = and a package table records it
                         (setq cands (cons (list (%val->word v) (modus.runtime::%pkg-name-hash (symbol-package v))
                                                 nm 0 (if (gethash (%val->word v) intable) 12 4) k)
                                           cands))))))
                 g)
        (dolist (k keys) (remhash k g))))
    ;; 2. one collection: what anything else holds is copied, the rest is not
    (let ((c (mem-ref #x10000060 :u32)))
      (loop (set-alloc-limit (get-alloc-ptr))
            (let ((probe (cons 1 2)))
              (unless (eql c (mem-ref #x10000060 :u32)) (return (car probe))))))
    ;; 3. read every old header before anything allocates: a forward names the copy
    (dolist (c cands)
      (let ((h (mem-ref (- (car c) 9) :u32)))
        (setf (car c) (if (eql (logand h 15) 15) (%word->val (+ (- h 15) 9)) nil))))
    ;; 4. the survivors back where they were; the rest as records
    (write-string-serial "COLD-SYMS ")
    (flet ((hex2 (b)
             (let ((hi (ash b -4)) (lo (logand b 15)))
               (write-char-serial (if (< hi 10) (+ hi 48) (+ hi 55)))
               (write-char-serial (if (< lo 10) (+ lo 48) (+ lo 55))))))
      (flet ((put4 (x)
               (hex2 (logand (ash x -24) 255)) (hex2 (logand (ash x -16) 255))
               (hex2 (logand (ash x -8) 255)) (hex2 (logand x 255))))
        (dolist (c cands)
          (let ((sym (car c)) (home (nth 1 c)) (name (nth 2 c)) (th (nth 3 c))
                (flag (nth 4 c)) (key (nth 5 c)))
            (cond
              ((and (null sym) (eql flag 12)) nil)     ; a package table's record covers it
              (sym (if (>= flag 4)
                       (puthash key (mem-ref #x10000088 :u64) sym)
                       (let ((e (dolist (x tabs nil) (when (and (eql (cadr x) th) (eql (caddr x) flag)) (return x)))))
                         (when e (puthash name (car e) sym)))))
              (t (let ((len (length name)))
                   (put4 (compute-name-hash name)) (put4 th) (put4 home)
                   (hex2 flag) (hex2 len)
                   (let ((j 0))
                     (loop (when (>= j len) (return nil))
                       (hex2 (char-code (char name j)))
                       (setq j (+ j 1))))
                   (when (oddp len) (hex2 0))
                   (setq n (+ n 1)))))))))
    (write-char-serial 10)
    (dolist (x tabs) (%core-right-size (car x) 16))
    (%core-right-size (mem-ref #x10000088 :u64) 64)
    (setq *cold-syms-tables* tabs)
    (setq *%ht-cold-tables* t)
    n))

(defun %nk-cold-syms-at ()
  "The flash VA of the cold symbol pages, or 0 (the descriptor's +#x3C)."
  (let ((d (+ +nk-flash-va+ #x200)))
    (if (and (eql (mem-ref d :u16) #x504D) (eql (mem-ref (+ d 2) :u16) #x4741)
             (> (mem-ref (+ d #x3C) :u32) 0))
        (+ +nk-flash-va+ (mem-ref (+ d #x3C) :u32))
        0)))

(defun %cold-syms-firsts ()
  (or *cold-syms-firsts*
      (let ((at (%nk-cold-syms-at)))
        (when (> at 0)
          (let* ((n (%cold-fns-u32 at)) (v (make-array n)) (i 0))
            (loop (when (>= i n) (return nil))
              (setf (svref v i) (%cold-fns-u32 (+ at 4 (* 4 i))))
              (setq i (+ i 1)))
            (setq *cold-syms-firsts* (cons (floor (+ 4 (* 4 n) 511) 512) v)))))))

(defun %cold-sym-rec-name-p (a name)
  (let ((len (length name)) (j 0))
    (and (eql (mem-ref (+ a 13) :u8) len)
         (loop (when (>= j len) (return t))
           (unless (eql (mem-ref (+ a 14 j) :u8) (char-code (char name j))) (return nil))
           (setq j (+ j 1))))))

(defun %cold-sym-find (name th flag home)
  "The home package hash of NAME's record for table TH (0: the intern table) with FLAG, and HOME
   when given, or NIL."
  (when (and (stringp name) (< (length name) 256) (> (%nk-cold-syms-at) 0))
    (let* ((fi (%cold-syms-firsts)) (v (cdr fi)) (n (if fi (length v) 0))
           (h (compute-name-hash name)))
      (when (and (> n 0) (>= h (svref v 0)))
        (let ((lo 0) (hi (- n 1)))
          (loop (when (>= lo hi) (return nil))
            (let ((mid (ash (+ lo hi 1) -1)))
              (if (<= (svref v mid) h) (setq lo mid) (setq hi (- mid 1)))))
          (let ((buf (+ (%nk-cold-syms-at) (* 512 (+ (car fi) lo)))) (i 0))
            (loop
              (when (> i 497) (return nil))
              (let* ((a (+ buf i)) (k (%cold-fns-u32 a)) (l (mem-ref (+ a 13) :u8)))
                (when (or (eql k 0) (> k h)) (return nil))
                (when (and (eql k h) (eql (%cold-fns-u32 (+ a 4)) th)
                           (not (eql 0 (logand (mem-ref (+ a 12) :u8) flag)))
                           (or (null home) (eql (%cold-fns-u32 (+ a 8)) home))
                           (%cold-sym-rec-name-p a name))
                  (return (%cold-fns-u32 (+ a 8))))
                (setq i (+ i 14 l (logand l 1)))))))))))

(defun %cold-sym-make (name home)
  "The symbol NAME of the package hashed HOME, made again if it is not live: one object."
  (let ((s (%intern-symbol-pkg (compute-name-hash name) home)))
    (when (and (%sym-plist-slot-p s) (eql (length (%word-aref s 2)) 0))
      (aset s 2 (%narrow-copy name)))
    s))

(defun %cold-sym-table-miss (key ht)
  (let ((e (dolist (x *cold-syms-tables* nil) (when (eq (car x) ht) (return x)))))
    (when e
      (let ((home (%cold-sym-find key (cadr e) (caddr e) nil)))
        (when home
          (let ((s (%cold-sym-make key home)))
            (puthash key ht s)
            (list s)))))))

(defun %symtab-cold-fill (table)
  "Before a walk of TABLE: every symbol the cut took from it, back in it."
  (let ((e (dolist (x *cold-syms-tables* nil) (when (eq (car x) table) (return x)))))
    (when (and e (not (cdddr e)) (> (%nk-cold-syms-at) 0))
      (setf (cdddr e) t)
      (let* ((fi (%cold-syms-firsts)) (np (if fi (length (cdr fi)) 0)) (p 0))
        (loop (when (>= p np) (return nil))
          (let ((buf (+ (%nk-cold-syms-at) (* 512 (+ (car fi) p)))) (i 0))
            (loop
              (when (> i 497) (return nil))
              (let* ((a (+ buf i)) (k (%cold-fns-u32 a)) (l (mem-ref (+ a 13) :u8)))
                (when (eql k 0) (return nil))
                (when (and (eql (%cold-fns-u32 (+ a 4)) (cadr e))
                           (not (eql 0 (logand (mem-ref (+ a 12) :u8) (caddr e)))))
                  (let ((nm (%make-base-string l)) (j 0))
                    (loop (when (>= j l) (return nil))
                      (%u8-set nm j (mem-ref (+ a 14 j) :u8))
                      (setq j (+ j 1)))
                    (multiple-value-bind (x present) (gethash nm table)
                      x
                      (unless present
                        (puthash nm table (%cold-sym-make nm (%cold-fns-u32 (+ a 8))))))))
                (setq i (+ i 14 l (logand l 1))))))
          (setq p (+ p 1)))))))

(defun %cold-symbol-baked (pkg name)
  "FIND-SYMBOL's last resort: a symbol only the intern table held, cut at the freeze."
  (let ((home (%cold-sym-find name 0 4 (modus.runtime::%pkg-name-hash pkg))))
    (and home (%cold-sym-make name home))))

;;; THE WARM-UP.  The cut also empties the static symbol slots, and the compiler's own code is full
;;; of quoted symbols: the first form compiled after a restore made ~840 of them again -- in the
;;; copying heap, where a byte costs two of RAM, when the core had held them for one.  So, after
;;; the cut and before the save, the freeze compiles a few forms of the kinds a session types
;;; (none defines anything): the symbols they reach are made again then, and are saved in the core;
;;; the rest stay cold.
(defun %nokia-warm-up ()
  (dolist (f '((let ((x 0)) (when (= x 0) (setq x 5)) (unless nil (incf x)) x)
               (let ((l nil)) (dotimes (i 4) (push i l)) (dolist (e l) e) l)
               (case 3 (1 :one) ((2 3) :two-or-three) (t :other))
               (let ((v (list 1 2 3))) (setf (second v) 20) (decf (third v)) v)
               (loop for i from 1 to 5 collect (* i i))
               (destructuring-bind (a (b c) &rest d) '(1 (2 3) 4 5) (list a b c d))
               (multiple-value-bind (q r) (floor 17 5) (list q r))
               (let ((h (make-hash-table :test 'equal))) (setf (gethash "k" h) 9) (gethash "k" h))
               (handler-case (error "boom ~D" 7) (error (c) (format nil "~A" c)))
               (funcall (lambda (n) (if (< n 2) 1 (* n 2))) 5)
               (sort (list 5 3 9 1 7) (function <))
               (string-upcase "nokia")
               (reduce (function +) (list 1 2 3))
               (macroexpand-1 '(push 1 x))
               (list :foo 'bar (type-of 1.5) (type-of "x"))))
    (handler-case (mvm-eval f) (t (c) c nil))))
