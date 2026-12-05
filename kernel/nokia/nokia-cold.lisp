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
