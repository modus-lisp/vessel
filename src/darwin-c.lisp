;;;; darwin-c.lisp -- C from Lisp on Apple's systems: any C function of a framework or of libSystem, called by
;;;; name from a modus image, with no glue written per API.  The host's half is two pseudo-syscalls in modus's
;;;; host/macos/modus-shim.c (the Mac and the phone alike): 1041 C-CALL (a record of the function's address and
;;;; its register and stack words) and 1042 C-SYMBOL (dlsym, and the shim's own MODUS_RECORD_CALLBACK).  The
;;;; record's layout is written down there.
;;;;
;;;;   (c-library "/System/Library/Frameworks/VideoToolbox.framework/VideoToolbox")   dlopen, once per process
;;;;   (c-symbol "CFRetain")                          the address, or NIL
;;;;   (c-call "CFDataCreate" :pointer 0 bytes n)     a call by name: the result as RETURN says
;;;;   (c-call addr :s32 ...)                         ...or by address
;;;;
;;;; ARGUMENTS are integers (an address, a count, a flag; a negative one is its two's complement), NIL (0), an
;;;; octet vector (passed as the address of its first byte), (VECTOR . OFFSET) (the address of its byte OFFSET),
;;;; or a DOUBLE-FLOAT / SINGLE-FLOAT (a floating-point register).  Up to eight of each kind go in registers, in order; integers past the eighth go on the stack.
;;;; RETURN is :VOID, :POINTER / :U64, :S64, :S32 (an OSStatus), :U32, :U8 (a Boolean), :BOOL (true or false),
;;;; or :DOUBLE.
;;;;
;;;; AN OCTET VECTOR'S ADDRESS HOLDS FOR THE CALL.  It is taken after the call's own record is made, and nothing
;;;; allocates from there to the call, and a thread inside a C call reaches no safepoint, so no collection moves
;;;; the vector under the callee.  It does NOT hold after: a pointer that C KEEPS (a callback's context, a buffer
;;;; it fills later) must be memory of C's own (C-ALLOC).
;;;;
;;;; A worker thread may call all of this.  A C-CALL by name keeps the address it looked up in a cell of its own,
;;;; made when the macro expands -- two fixnums, the address and which process it was found in -- and a worker may
;;;; store a fixnum there (it is no object of its own).  Not in a table filled when a name is first called: the
;;;; first call is often a worker's, and modus refuses a worker's store into anything shared (LOAD-TIME-VALUE
;;;; does not help, a world runs it at the first call too).
;;;;
;;;; A SAVED WORLD STARTS IN ANOTHER PROCESS, where those addresses mean nothing (the phone's world is built on the
;;;; Mac).  C-LIBRARY, which a program calls before it calls anything else, checks: when dlsym is not where it was,
;;;; this is a new process, and every cell found in another one looks its name up again.
;;;;
;;;; Not variadic functions: Apple passes a variadic function's variable arguments on the stack, which a call here
;;;; does not.

(defpackage #:kiln-c
  (:use #:cl)
  (:export #:c-library #:c-symbol #:c-call #:c-alloc #:c-free #:c-ref #:c-set #:c-ref-u32 #:c-ref-u8
           #:c-copy-out #:c-copy-in #:c-string #:c-variable))

(in-package #:kiln-c)

(defconstant +record-bytes+ 224)

(defun %addr (array)
  (+ (modus-int::%gc-word-of array (modus-int::%conv-addr #x100050A0)) 7))

(defun %put-word (f off w)
  (let ((w (ldb (byte 64 0) w)))
    (dotimes (i 8) (setf (aref f (+ off i)) (ldb (byte 8 (* 8 i)) w)))))

(defun %get-word (f off)
  (let ((w 0))
    (dotimes (i 8 w) (setf w (+ w (ash (aref f (+ off i)) (* 8 i)))))))

(defun %double-bits (x)
  "X's IEEE 754 double bits, as an unsigned 64-bit integer."
  (let ((x (coerce x 'double-float)))
    (if (zerop x)
        (if (minusp (float-sign x)) (ash 1 63) 0)
        (multiple-value-bind (m e s) (integer-decode-float x)
          ;; M has 53 bits with the hidden one; a normal double: biased exponent E + 52 + 1023
          (let ((be (+ e 52 1023)))
            (if (plusp be)
                (logior (if (minusp s) (ash 1 63) 0) (ash be 52) (ldb (byte 52 0) m))
                (logior (if (minusp s) (ash 1 63) 0) (ash m (- be 1)))))))))   ; subnormal

(defun %single-bits (x)
  (let ((x (coerce x 'single-float)))
    (if (zerop x)
        (if (minusp (float-sign x)) (ash 1 31) 0)
        (multiple-value-bind (m e s) (integer-decode-float x)
          (let ((be (+ e 23 127)))
            (if (plusp be)
                (logior (if (minusp s) (ash 1 31) 0) (ash be 23) (ldb (byte 23 0) m))
                (logior (if (minusp s) (ash 1 31) 0) (ash m (- be 1)))))))))

(defun %bits-double (bits)
  (let ((s (ldb (byte 1 63) bits)) (be (ldb (byte 11 52) bits)) (m (ldb (byte 52 0) bits)))
    (let ((v (cond ((zerop be) (scale-float (coerce m 'double-float) -1074))
                   (t (scale-float (coerce (logior m (ash 1 52)) 'double-float) (- be 1075))))))
      (if (= s 1) (- v) v))))

(defun %octets (text)
  "TEXT as UTF-8, NUL-terminated."
  (let* ((u (seal:utf8-encode text))
         (b (make-array (1+ (length u)) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace b u)
    b))

;;; ------------------------------------------------------------------ symbols

(defvar *process* (make-array 1 :initial-element 0) "where dlsym is in this process (C-LIBRARY sets it): a fixnum")

(defun %lookup (name)
  (let ((b (%octets name)))
    (modus-int::syscall6 1042 (%addr b) 0 0 0 0 0)))

(defun %address (name cell)
  "NAME's address, kept in CELL (address, process) while this is the process that found it."
  (let ((here (svref *process* 0)))
    (if (and (plusp (svref cell 0)) (= (svref cell 1) here))
        (svref cell 0)
        (let ((a (%lookup name)))
          (when (plusp a) (setf (svref cell 0) a (svref cell 1) here))   ; fixnums: a worker may store them
          a))))

(defun c-symbol (name)
  "The address of the C symbol NAME, or NIL.  Looked up in the running process every time; C-CALL with a
   literal name keeps it."
  (let ((a (%lookup name))) (and (plusp a) a)))

;;; ------------------------------------------------------------------ the call

(defun %call (fn return args)
  (unless (and (integerp fn) (plusp fn)) (error "c: no function to call (~s)" fn))
  (let ((r (make-array +record-bytes+ :element-type '(unsigned-byte 8) :initial-element 0))
        (xi 0) (di 0) (si 0) (vectors '()))
    (%put-word r 0 fn)
    (dolist (a args)
      (typecase a
        ((or double-float single-float)
         (when (>= di 8) (error "c: more than eight floating-point arguments"))
         (%put-word r (+ 72 (* 8 di)) (if (typep a 'single-float) (%single-bits a) (%double-bits a)))
         (incf di))
        (t
         (let ((w (typecase a
                    (null 0)
                    (integer a)
                    ((or (simple-array (unsigned-byte 8) (*)) (cons (simple-array (unsigned-byte 8) (*)) integer))
                     (push (cons (if (< xi 8) (+ 8 (* 8 xi)) (+ 136 (* 8 si))) a) vectors)
                     0)
                    (t (error "c: an argument C cannot take: ~s" a)))))
           (cond ((< xi 8) (%put-word r (+ 8 (* 8 xi)) w) (incf xi))
                 ((< si 8) (%put-word r (+ 136 (* 8 si)) w) (incf si))
                 (t (error "c: more than sixteen integer arguments")))))))
    (when (eq return :double) (%put-word r 200 1))
    ;; FROM HERE TO THE CALL, NOTHING ALLOCATES: the vectors' addresses hold until C returns
    (dolist (v vectors)
      (let ((a (cdr v)))
        (%put-word r (car v) (if (consp a) (+ (%addr (car a)) (cdr a)) (%addr a)))))
    (modus-int::syscall6 1041 (%addr r) 0 0 0 0 0)
    (let ((w (%get-word r (if (eq return :double) 216 208))))   ; x0, or d0
      (ecase return
        (:void nil)
        ((:pointer :u64) w)
        (:s64 (if (logbitp 63 w) (- w (ash 1 64)) w))
        (:s32 (let ((v (ldb (byte 32 0) w))) (if (logbitp 31 v) (- v (ash 1 32)) v)))
        (:u32 (ldb (byte 32 0) w))
        (:u8 (ldb (byte 8 0) w))
        (:bool (/= 0 (ldb (byte 8 0) w)))
        (:double (%bits-double w))))))

(defun %call-named (name cell return args)
  (let ((fn (%address name cell)))
    (when (zerop fn) (error "c: no C function named ~a" name))
    (%call fn return args)))

(defmacro c-call (fn return &rest args)
  "Call the C function FN (a literal name, or an address) with ARGS; its result as RETURN says."
  (if (stringp fn)
      `(%call-named ,fn ,(make-array 2 :initial-element 0) ,return (list ,@args))
      `(%call ,fn ,return (list ,@args))))

(defun %same-process ()
  "Note where dlsym is: a cell found in another process (a saved world, started) no longer matches."
  (let ((here (%lookup "dlsym")))
    (unless (= here (svref *process* 0))
      (setf (svref *process* 0) here))))

(defun c-library (path)
  "Load the library or framework at PATH (dlopen, RTLD_NOW): its symbols are found from then on.  True if it
   loaded.  A framework the host links already is no cost.  Call it before the first call into a library: it is
   also where a saved world notices it is running somewhere new."
  (%same-process)
  (let ((p (%octets path)))
    (plusp (c-call "dlopen" :pointer p 2))))

;;; ------------------------------------------------------------------ C's memory

(defun c-alloc (n)
  "N bytes of C's memory, zeroed (calloc): an address that does not move, for what C keeps."
  (let ((p (c-call "calloc" :pointer 1 (max n 1))))
    (when (zerop p) (error "c: out of memory (~d bytes)" n))
    p))

(defun c-free (p) (unless (or (null p) (zerop p)) (c-call "free" :void p)))

(defun c-ref (p &optional (off 0))
  "The 64-bit word at P + OFF."
  (let* ((a (+ p off))
         (lo (modus-int::mem-ref a :u32))
         (hi (modus-int::mem-ref (+ a 4) :u32)))
    (+ (ash hi 32) lo)))

(defun c-set (p off w)
  (let ((w (ldb (byte 64 0) w)) (a (+ p off)))
    (setf (modus-int::mem-ref a :u32) (ldb (byte 32 0) w))
    (setf (modus-int::mem-ref (+ a 4) :u32) (ldb (byte 32 32) w))
    w))

(defun c-ref-u32 (p &optional (off 0)) (modus-int::mem-ref (+ p off) :u32))
(defun c-ref-u8 (p &optional (off 0)) (modus-int::mem-ref (+ p off) :u8))

(defun c-variable (name)
  "The word held by the C variable NAME -- a framework's constant key (a CFStringRef), say.  NIL if no such."
  (let ((a (c-symbol name))) (and a (c-ref a))))

(defun c-copy-out (src vector &key (start 0) (end (length vector)))
  "Copy bytes from C's memory at SRC into the octet VECTOR, from START below END (memcpy)."
  (when (> end start) (c-call "memcpy" :pointer (cons vector start) src (- end start)))
  vector)

(defun c-copy-in (vector dst &key (start 0) (end (length vector)))
  "Copy the octet VECTOR's bytes from START below END to C's memory at DST (memcpy)."
  (when (> end start) (c-call "memcpy" :pointer dst (cons vector start) (- end start)))
  dst)

(defun c-string (p)
  "The NUL-terminated UTF-8 string at P, or NIL for 0."
  (unless (zerop p)
    (let* ((n (c-call "strlen" :u64 p))
           (b (make-array n :element-type '(unsigned-byte 8))))
      (c-copy-out p b)
      (seal:utf8-decode b))))
