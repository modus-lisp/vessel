;;;; iphone-payload.lisp -- the iPhone 3G's boot payload (board iphone3g): glass/wm-core, its
;;;; dependencies, the fonts and the device glue, evaluated after boot and before the REPL --
;;;; and before a core save, so a saved core holds glass.wm already (natively, with the
;;;; arm32 tier: MODUS_ARM32_JIT=1).
;;;;
;;;; vessel tools/iphone/iphone-payload.py writes it; QEMU's generic loader puts it at PA
;;;; #x0F600000 (the image is built for 118 MB of RAM, so the heap stays below it), mapped at
;;;; VA #x0C000000 (the board's :LOW-MAPS).  The format is boot-ppcmac's, little-endian:
;;;; "MDPL", a count, then per entry a u32 name length, the name (padded to 4), a u32 data
;;;; length, the data (padded to 4).  A .lisp entry is evaluated as LOAD would
;;;; (%IT-EVAL-SOURCE); any other is kept, an octet vector, in *IPHONE-FILES* by name.
;;;; Read once: a restored core does not look again (the request word is boot's).

(defconstant +ip-payload+ #x0C000000 "VA of the payload, PA #x0F600000.")
(defvar *iphone-files* nil)

(defun %ip-u32 (a) (+ (* 65536 (mem-ref (+ a 2) :u16)) (mem-ref a :u16)))

(defun %ip-octets (a n)
  (let ((v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (mem-ref (+ a i) :u8)))))

(defun iphone-file (name)
  "A payload entry that is not Lisp source (a font), as an octet vector, or NIL."
  (cdr (assoc name *iphone-files* :test #'string=)))

(defun %iphone-boot-payload ()
  (let ((a +ip-payload+))
    (when (and (= (mem-ref a :u16) #x444D) (= (mem-ref (+ a 2) :u16) #x4C50))   ; "MDPL"
      (let ((n (%ip-u32 (+ a 4))) (p (+ a 8)))
        (write-string-serial "payload: ") (print-dec n) (write-string-serial " entries")
        (write-char-serial 10)
        (dotimes (i n)
          (let* ((nl (%ip-u32 p))
                 (name (map 'string #'code-char (%ip-octets (+ p 4) nl)))
                 (q (+ p 4 (* 4 (ceiling nl 4))))
                 (dl (%ip-u32 q))
                 (data (%ip-octets (+ q 4) dl)))
            (setq p (+ q 4 (* 4 (ceiling dl 4))))
            (write-string-serial "  ") (write-string-serial name) (write-char-serial 10)
            (if (and (> (length name) 5) (string= ".lisp" name :start2 (- (length name) 5)))
                (handler-case (%it-eval-source (%it-utf8-bytes-to-string data) name)
                  (t (c) (write-string-serial "  payload error: ")
                         (handler-case (write-object c) (t (c2) c2 nil))
                         (write-char-serial 10)))
                (setq *iphone-files* (cons (cons name data) *iphone-files*)))))
        (write-string-serial "payload: done") (write-char-serial 10)))))

;;; THE SYNCHRONISATION ARENA: glass makes mutexes (bare-sync cells), and the bare default has
;;; none here.  64 KB in the frame buffer's megabyte past its pixels and the desk's words (VA
;;; +IP-SCRATCH+ + #x10000, the board's screen file), cells handed out round-robin as the PC's are: one thread, so a
;;; mutex is a flag store and two objects sharing a cell cannot block each other.
(declaim (overridable %bare-sync-arena))
(defun %bare-sync-arena () (values (+ +ip-scratch+ #x10000) (+ +ip-scratch+ #x20000)))
(declaim (overridable %sync-cell))
(defun %sync-cell ()
  (let* ((n (mem-ref (+ +ip-scratch+ #x10000) :u32))
         (a (+ +ip-scratch+ #x10000 64 (* (mod n 1000) 64))))
    (when (< n 1000) (dotimes (i 16) (setf (mem-ref (+ a (* i 4)) :u32) 0)))
    (setf (mem-ref (+ +ip-scratch+ #x10000) :u32) (+ n 1))
    a))
