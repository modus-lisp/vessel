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
;;;; octet, single-float or (unsigned-byte 32) vector (passed as the address of its first element: a single-float
;;;; vector's payload is IEEE singles), (VECTOR . OFFSET) (the address of its byte OFFSET),
;;;; or a DOUBLE-FLOAT / SINGLE-FLOAT (a floating-point register).  Up to eight of each kind go in registers, in order; integers past the eighth go on the stack.
;;;; RETURN is :VOID, :POINTER / :U64, :S64, :S32 (an OSStatus), :U32, :U8 (a Boolean), :BOOL (true or false),
;;;; :DOUBLE, :FLOAT (a C float, in s0), or a struct: :DOUBLES (up to four doubles -- a CGRect, a CLLocationCoordinate2D -- as four values),
;;;; :PAIR (up to 16 bytes of integers, as two values), :RETAINED (an object, retained before anything can let it go
;;;; -- what a getter answers on the main thread goes when that thread's block does; release it when done), or (:STRUCT-DOUBLES N) (a larger struct of N doubles, which
;;;; C returns in memory -- a CMRotationMatrix, a CGAffineTransform -- as a list).
;;;;
;;;;   (c-call-main ...)                              the same, made on the main thread (UIKit, AppKit)
;;;;   (objc-class "CLLocationManager")  (objc-sel "startUpdatingLocation")
;;;;   (objc-send obj "setDesiredAccuracy:" :void 100d0)   a message: objc_msgSend, by C-CALL
;;;;   (objc-send-main ...)  (with-autorelease-pool () ...)
;;;;
;;;; WHAT COMES BACK LATER -- a completion block, a delegate's method -- is recorded by the host into a ring of C
;;;; memory (modus's MODUS_RECORD_BLOCK and MODUS_RECORD_METHOD) and read here when it suits, so no Lisp runs on the
;;;; thread the system calls back on:
;;;;   (c-block 4 :retain '(1))           a block to pass as a completion handler; (c-block-ring b) its ring
;;;;   (objc-define-recorder-class "ModusNotifyDelegate" "UNUserNotificationCenterDelegate"
;;;;                               '(("userNotificationCenter:willPresentNotification:withCompletionHandler:" . "v@:@@@?")))
;;;;   (objc-recorder class 16)            an instance: every method recorded into its ring, its objects kept
;;;;   (objc-release-recorded call)        ...and let go once read
;;;;   (c-ring-take ring reader)          the calls since the reader last looked: lists of x0..x7
;;;;   (c-call-block block :void 26)      call a block the system handed over (a completion handler)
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
  (:export #:c-library #:c-symbol #:c-call #:c-call-main #:c-alloc #:c-free #:c-ref #:c-set #:c-ref-u32 #:c-ref-u8
           #:c-copy-out #:c-copy-in #:c-string #:c-variable
           #:objc-class #:objc-sel #:objc-send #:objc-send-main #:objc-string #:with-autorelease-pool
           #:objc-retain #:objc-release
           #:c-block #:c-block-ring #:c-constant-block #:objc-constant-methods #:c-call-block #:c-block-release #:c-ring-take #:make-ring-reader
           #:ui-root-view #:forget-process #:c-word #:c-ref-ptr #:c-set-ptr #:cgfloat #:c-ref-cgfloat #:c-block-invoke
           #:objc-define-recorder-class #:objc-recorder #:objc-recorder-ring #:objc-recorder-answer #:c-sections #:c-pairs
           #:c-callback #:objc-callback-method #:c-callback-block #:objc-define-class #:objc-send-super #:c-closure-block #:c-closure-free #:serve-callbacks #:wait-frame-serving
           #:objc-release-recorded))

(in-package #:kiln-c)

;; A HOST WITHOUT THE SHIM: Android's.  Its app is the same world (kiln's ios-world.lisp loads this file for both),
;; and there a pseudo-syscall goes to the kernel, whose filter kills the process for a number it does not know --
;; not the ENOSYS a plain Linux answers.  So there the calls below answer ENOSYS here: C-SYMBOL finds nothing, and
;; what calls C does without it.  vessel's android.lisp is loaded before this file.
(defvar *host-c* (not (find-package "VESSEL-ANDROID")) "True where the host answers the pseudo-syscalls below.")

;; :KILN-C, for the files that call C here and are also loaded where this is not (Windows, the watch): their
;; #+kiln-c sections are read only after this file.  Not where the host has no shim: there those files take their
;; other way, SWIFT-CALL, which Android's host answers with its own views and services.
(when *host-c* (pushnew :kiln-c *features*))
(defmacro %sys (n &rest args)
  `(if *host-c* (modus-int::syscall6 ,n ,@args) -38))
(defconstant +record-bytes+ 256)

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

(defun %bits-single (bits)
  (let ((s (ldb (byte 1 31) bits)) (be (ldb (byte 8 23) bits)) (m (ldb (byte 23 0) bits)))
    (let ((v (cond ((zerop be) (scale-float (coerce m 'single-float) -149))
                   (t (scale-float (coerce (logior m (ash 1 23)) 'single-float) (- be 150))))))
      (if (= s 1) (- v) v))))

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

;;; A WATCH (arm64_32) IS 32-BIT TO C: its pointers, longs, NSIntegers and CGFloats are 4 bytes.  The host says which
;;; (pseudo-syscall 1046: modus's shim.lisp answers 4 there, 8 elsewhere; a host without the call, ENOSYS, is 64-bit),
;;; asked once a process -- a world saved on the Mac, which is 64-bit, asks again on the watch.
(defvar *word* (make-array 2 :initial-element 0) "C's pointer size here, and the process that said so (fixnums)")

(defun c-word ()
  "The size of a C pointer (and long, size_t, NSInteger) here: 4 on a watch, else 8."
  (let ((here (svref *process* 0)) (cell *word*))
    (if (and (plusp (svref cell 0)) (= (svref cell 1) here))
        (svref cell 0)
        (let ((w (if (= 4 (%sys 1046 0 0 0 0 0 0)) 4 8)))
          (setf (svref cell 0) w (svref cell 1) here)
          w))))

(declaim (inline %c32-p))
(defun %c32-p () (= (c-word) 4))

(defun %lookup (name)
  (let ((b (%octets name)))
    (%sys 1042 (%addr b) 0 0 0 0 0)))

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

(defun %record (fn return args)
  "A C-CALL record for FN with ARGS: (values record vectors), VECTORS the octet-vector arguments still to be given
   their addresses, as (offset . vector-or-(vector . offset))."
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
                    ((or (simple-array (unsigned-byte 8) (*)) (simple-array single-float (*))
                         (simple-array (unsigned-byte 32) (*))
                         (cons (or (simple-array (unsigned-byte 8) (*)) (simple-array single-float (*))
                                   (simple-array (unsigned-byte 32) (*)))
                               integer))
                     (push (cons (if (< xi 8) (+ 8 (* 8 xi)) (+ 136 (* 8 si))) a) vectors)
                     0)
                    (t (error "c: an argument C cannot take: ~s" a)))))
           (cond ((< xi 8) (%put-word r (+ 8 (* 8 xi)) w) (incf xi))
                 ;; on the stack: 8-byte slots, or 4-byte ones on a watch (each int and pointer there is 4 bytes,
                 ;; packed: arm64_32's DarwinPCS); a vector's address goes where its slot is, as %ADDRESSES puts it
                 ((and (< si 8) (%c32-p))
                  (let ((at (+ 136 (* 4 si))))
                    (dotimes (i 4) (setf (aref r (+ at i)) (ldb (byte 8 (* 8 i)) w))))
                  (incf si))
                 ((< si 8) (%put-word r (+ 136 (* 8 si)) w) (incf si))
                 (t (error "c: more than sixteen integer arguments")))))))
    (when (member return '(:double :doubles :float :cgfloat :cgfloats)) (%put-word r 200 1))
    (when (consp return) (%put-word r 200 2))                 ; (:struct-doubles n): in memory, where +208 says
    (when (eq return :retained) (%put-word r 200 4))          ; an object, retained where it was answered
    (values r vectors)))

(defun %addresses (r vectors)
  "Give R's octet-vector arguments their addresses.  Allocates nothing: call it last before the call."
  (dolist (v vectors)
    (let ((a (cdr v)))
      (%put-word r (car v) (if (consp a) (+ (%addr (car a)) (cdr a)) (%addr a))))))

(defun %result (r return)
  "R's result as RETURN says.  On a watch a pointer, an NSInteger and an NSUInteger are 4 bytes, the rest of x0 not
   theirs: cut there.  :CGFLOAT and :CGFLOATS (a CGFloat, a CGRect) are OBJC-SEND's, where the method's encoding says
   float: a watch's single floats in s0..s3, read back as doubles."
  (let ((w (%get-word r (if (member return '(:double :float :cgfloat)) 216 208))))   ; x0, or d0
    (when (and (%c32-p) (member return '(:pointer :u64 :retained :s64 :pair)))
      (setf w (if (eq return :pair) (ldb (byte 64 0) w) (ldb (byte 32 0) w)))
      (when (eq return :s64) (return-from %result (if (logbitp 31 w) (- w (ash 1 32)) w)))
      (when (eq return :pair) (return-from %result (values (ldb (byte 32 0) w) (ldb (byte 32 32) w)))))
    (ecase return
      (:void nil)
      ((:pointer :u64 :retained) w)
      (:s64 (if (logbitp 63 w) (- w (ash 1 64)) w))
      (:cgfloat (float (%bits-single (ldb (byte 32 0) w)) 1d0))
      (:cgfloats (values (float (%bits-single (ldb (byte 32 0) (%get-word r 216))) 1d0)
                         (float (%bits-single (ldb (byte 32 0) (%get-word r 224))) 1d0)
                         (float (%bits-single (ldb (byte 32 0) (%get-word r 232))) 1d0)
                         (float (%bits-single (ldb (byte 32 0) (%get-word r 240))) 1d0)))
      (:s32 (let ((v (ldb (byte 32 0) w))) (if (logbitp 31 v) (- v (ash 1 32)) v)))
      (:u32 (ldb (byte 32 0) w))
      (:u8 (ldb (byte 8 0) w))
      (:bool (/= 0 (ldb (byte 8 0) w)))
      (:double (%bits-double w))
      (:float (%bits-single (ldb (byte 32 0) w)))                  ; s0: d0's low half
      (:doubles (values (%bits-double (%get-word r 216)) (%bits-double (%get-word r 224))
                        (%bits-double (%get-word r 232)) (%bits-double (%get-word r 240))))
      (:pair (values w (%get-word r 248))))))

(defun %call (fn return args)
  (if (consp return)
      (%call-big fn return args)
      (multiple-value-bind (r vectors) (%record fn return args)
        ;; FROM HERE TO THE CALL, NOTHING ALLOCATES: the vectors' addresses hold until C returns
        (%addresses r vectors)
        (%sys 1041 (%addr r) 0 0 0 0 0)
        (if (eq return :retained)
            (let ((v (%result r return)))
              ;; here nothing drains between this call and the next: retained now, as the main thread's host does
              (when (plusp v) (%call (%lookup "objc_retain") :pointer (list v)))
              v)
            (%result r return)))))                       ; every value: :DOUBLES (a CGRect) is four, :PAIR two

(defun %call-big (fn return args)
  "RETURN (:STRUCT-DOUBLES N): a struct of N doubles returned in memory (more than four: a CMRotationMatrix's
   nine) -- a list of them."
  (let ((place (c-alloc 128)))
    (unwind-protect
         (multiple-value-bind (r vectors) (%record fn return args)
           (%put-word r 208 place)
           (%addresses r vectors)
           (%sys 1041 (%addr r) 0 0 0 0 0)
           (loop for i below (second return) collect (%bits-double (c-ref place (* 8 i)))))
      (c-free place))))

(defun %call-named (name cell return args)
  (let ((fn (%address name cell)))
    (when (zerop fn) (error "c: no C function named ~a" name))
    (%call fn return args)))

(defun %call-named-main (name cell return args)
  (let ((fn (%address name cell)))
    (when (zerop fn) (error "c: no C function named ~a" name))
    (%call-main fn return args)))

(defmacro c-call (fn return &rest args)
  "Call the C function FN (a literal name, or an address) with ARGS; its result as RETURN says."
  (if (stringp fn)
      `(%call-named ,fn ,(make-array 2 :initial-element 0) ,return (list ,@args))
      `(%call ,fn ,return (list ,@args))))

(defmacro c-call-main (fn return &rest args)
  "C-CALL on the main thread (dispatch_sync_f), this one waiting."
  (if (stringp fn)
      `(%call-named-main ,fn ,(make-array 2 :initial-element 0) ,return (list ,@args))
      `(%call-main ,fn ,return (list ,@args))))

;;; ON THE MAIN THREAD.  The host's MODUS_C_CALL is C-CALL as a void (*)(void *); dispatch_sync_f runs it with the
;;; record on the main queue while this thread waits inside that C call -- which reaches no safepoint, so the
;;; records and the vectors stay where they are.  For what must happen there: UIKit and AppKit, an object whose
;;; callbacks come on the thread that made it (a CLLocationManager).  On the main thread already, it is a plain call.

(defvar *main* (make-array 3 :initial-element 0) "dispatch_sync_f, the main queue, MODUS_C_CALL: (fixnums)")

(defun %main-words ()
  (unless (and (plusp (svref *main* 2)) (= (svref *main* 0) (%lookup "dispatch_sync_f")))
    (setf (svref *main* 0) (%lookup "dispatch_sync_f")
          (svref *main* 1) (%lookup "_dispatch_main_q")    ; dispatch_get_main_queue() is its address
          (svref *main* 2) (%lookup "modus_c_call")))
  (values (svref *main* 0) (svref *main* 1) (svref *main* 2)))

(defvar *mailbox* (make-array 2 :initial-element 0) "whether the host has the mailbox (1 or -1), and in which process")

(defun %mailbox-p ()
  (let ((here (svref *process* 0)) (cell *mailbox*))
    (if (and (plusp here) (/= 0 (svref cell 0)) (= (svref cell 1) here))
        (plusp (svref cell 0))
        (let ((yes (plusp (%lookup "modus_main_sync"))))
          (when (plusp here) (setf (svref cell 1) here (svref cell 0) (if yes 1 -1)))
          yes))))

(defun %call-posted (fn return args)
  "FN on the main thread by the mailbox: posted, then waited for -- answering, meanwhile, any callback the call makes
   (a delegate asked, a view laid out).  This thread runs on while it waits, so a collection may move what it holds:
   the record and every vector it points into are copied into C memory first, and back after."
  (multiple-value-bind (r vectors) (%record fn return args)
    (let ((rec (c-alloc +record-bytes+)) (done (c-alloc 8))
          (place (if (consp return) (c-alloc 128) 0)) (copies '()))
      (unwind-protect
           (progn
             ;; in bytes: a vector of (unsigned-byte 32) or single-floats has four to an element (a START given
             ;; with a vector is in bytes, as %ADDRESSES adds it)
             (dolist (v vectors)
               (let* ((a (cdr v)) (vec (if (consp a) (car a) a)) (start (if (consp a) (cdr a) 0))
                      (size (if (typep vec '(simple-array (unsigned-byte 8) (*))) 1 4))
                      (n (- (* size (length vec)) start)) (m (c-alloc (max 1 n))))
                 (when (plusp n) (c-copy-in vec m :start start :end (+ start n)))
                 (push (list m vec start n) copies)
                 (%put-word r (car v) m)))
             (unless (zerop place) (%put-word r 208 place))
             (c-copy-in r rec)
             (c-set done 0 0)
             (%sys 1043 rec done 0 0 0 0)
             (loop (let ((w (%sys 1044 done 1000 (if (%ui-thread-p) 1 0) 0 0 0)))
                     (cond ((or (zerop w) (not *host-c*)) (return))
                           ((plusp w) (%serve w)))))
             (c-copy-out rec r)
             (dolist (c copies)
               (destructuring-bind (m vec start n) c
                 (when (plusp n) (c-copy-out m vec :start start :end (+ start n)))))
             (if (consp return)
                 (loop for i below (second return) collect (%bits-double (c-ref place (* 8 i))))
                 (%result r return)))
        (c-free rec) (c-free done)
        (unless (zerop place) (c-free place))
        (dolist (c copies) (c-free (first c)))))))

;;; CALLBACKS: Lisp asked, synchronously, by C (modus's mailbox, 1043-1045).  A handler is a function of the call's
;;; x0..x7 and d0..d3 (two lists); what it returns is the answer -- an integer (an object, a count, NIL 0, T 1) in x0,
;;; a float in d0, or a list of up to four in d0..d3 (a struct of doubles: a CGSize, a CGRect).  It runs on this
;;; thread, the image's, while the caller waits: keep it short, and never wait on the caller.

(defvar *callbacks* (make-array 1 :initial-element nil) "the handlers, by number: a vector in a cell")
(defvar *ui-thread* (make-array 1 :initial-element 0)
  "the thread that answers callbacks (pthread_self): the one the frame loop runs on, which says so as it waits")

(defun %ui-thread-p ()
  (let ((ui (svref *ui-thread* 0))) (and (plusp ui) (= ui (c-call "pthread_self" :pointer)))))

(defvar *callback-names* (make-hash-table) "a handler's number: what it answers (a selector), for its errors")

(defun c-callback (fn &optional name)
  "FN's number as a handler, for the host to ask.  NAME (a selector, say) is what its errors are reported under."
  (let ((v (svref *callbacks* 0)))
    (unless v (setf v (make-array 16 :adjustable t :fill-pointer 1 :initial-element nil) (svref *callbacks* 0) v))
    (vector-push-extend fn v)
    (when name (setf (gethash (1- (fill-pointer v)) *callback-names*) name))
    (1- (fill-pointer v))))

(defun %serve (cb)
  "Answer the callback CB (the host's record of it): its handler run, its answer written into it, the caller woken."
  (let* ((h (c-ref cb 0)) (v (svref *callbacks* 0)) (fn (and v (< 0 h (fill-pointer v)) (aref v h)))
         (c32 (%c32-p))                                     ; a watch: 4-byte words, CGFloats single in s0..s3
         (xs (loop for i below 8 collect (if c32 (c-ref-u32 cb (+ 8 (* 8 i))) (c-ref cb (+ 8 (* 8 i))))))
         (ds (loop for i below 4 collect (if c32
                                             (float (%bits-single (c-ref-u32 cb (+ 72 (* 8 i)))) 1d0)
                                             (%bits-double (c-ref cb (+ 72 (* 8 i)))))))
         (answer (if fn
                     (handler-case (funcall fn xs ds)
                       (serious-condition (e) (format t "~&callback ~a~@[ (~a)~]: ~a~%" h (gethash h *callback-names*) e) 0))
                     0)))
    (typecase answer
      (float (c-set cb 104 0) (c-set cb 112 (if c32 (%single-bits answer) (%double-bits (float answer 1d0)))))
      ((cons real)                                           ; a struct of up to four doubles: a CGSize, a CGRect
       (c-set cb 104 0)
       (loop for v in answer for i below 4
             do (c-set cb (+ 112 (* 8 i)) (if c32 (%single-bits v) (%double-bits (float v 1d0))))))
      (t (c-set cb 104 (cond ((null answer) 0) ((eq answer t) 1)
                             ((integerp answer) (ldb (byte 64 0) answer)) (t 0)))
         (c-set cb 112 0)))
    (%sys 1045 cb 0 0 0 0 0)))

(defun serve-callbacks ()
  "Answer every callback waiting now (from the frame loop, say), without waiting for one."
  (when (%mailbox-p)
    (setf (svref *ui-thread* 0) (c-call "pthread_self" :pointer))   ; this is the thread that answers
    (loop (let ((w (%sys 1044 0 0 1 0 0 0)))
            (if (plusp w) (%serve w) (return))))))

(defun objc-callback-method (class selector encoding fn &key override)
  "CLASS's SELECTOR (of type ENCODING) answered by FN, synchronously: (FN xs ds) with xs (self selector arg ...).  A
   float return (\"d...\") is answered in d0; a struct of up to four doubles (\"{CGSize=dd}...\"), a list, in d0..d3.
   OVERRIDE: replace the method CLASS inherits (a view's layoutSubviews -- FN calls the superclass's itself, by
   OBJC-SEND-SUPER, if it wants it)."
  (let* ((sel (objc-sel selector)) (h (c-callback fn selector))
         (imp (c-symbol (if (member (char encoding 0) '(#\d #\f #\{)) "modus_callback_method_d" "modus_callback_method"))))
    (when (zerop imp) (error "c: this host has no MODUS_CALLBACK_METHOD"))
    (when (char= (char encoding 0) #\f) (error "c: a float (not double) return is not answered: ~a" selector))
    (if override
        (c-call "class_replaceMethod" :pointer class sel imp (%octets encoding))
        (c-call "class_addMethod" :bool class sel imp (%octets encoding)))
    (c-call "modus_callback_register" :u64 class sel h)
    h))

;;; A CLASS OF LISP'S: a subclass whose methods -- overrides, delegate methods, a data source's questions -- are
;;; answered by Lisp functions (OBJC-CALLBACK-METHOD), each method's handler given xs (self selector arg ...).

;;; CONSTANT ANSWERS WITH NO LISP.  AppKit and UIKit ask a view whether it is flipped, focusable, a first responder (and
;;; the like) constantly, from inside their layout and display; a Lisp method there has the main thread wait for the
;;; image, and run the image's queued calls as it waits -- which change the layout under the layout being done (seen:
;;; a corrupted heap, in NSISEngine, on the Mac; a trap on the main thread, on a TV, for canBecomeFocused).  So these
;;; are answered by methods that answer YES (NSObject's +accessInstanceVariablesDirectly) or NO (-isProxy) whatever
;;; they are sent to.  Lisp methods are kept for events, which the system sends from its event loop.
(defun %yes-imp ()
  (c-call "method_getImplementation" :pointer
          (c-call "class_getClassMethod" :pointer (objc-class "NSObject") (objc-sel "accessInstanceVariablesDirectly"))))

(defun %no-imp ()
  (c-call "method_getImplementation" :pointer
          (c-call "class_getInstanceMethod" :pointer (objc-class "NSObject") (objc-sel "isProxy"))))

(defun objc-constant-methods (class answers)
  "CLASS's methods ANSWERS -- (selector encoding yes) each, a BOOL's -- answering YES (YES true) or NO, with no Lisp."
  (loop for (selector encoding yes) in answers
        do (c-call "class_addMethod" :bool class (objc-sel selector) (if yes (%yes-imp) (%no-imp)) (%octets encoding)))
  class)

(defun objc-define-class (name superclass methods &optional protocols)
  "The class NAME (made once per process), a subclass of SUPERCLASS, conforming to PROTOCOLS (names), whose METHODS
   -- (selector encoding fn) each -- are answered by FN (OBJC-CALLBACK-METHOD).  A method SUPERCLASS has is
   overridden; FN may call the superclass's own (OBJC-SEND-SUPER)."
  (let ((existing (objc-class name)))
    (if (plusp existing)
        existing
        (let ((cls (c-call "objc_allocateClassPair" :pointer (objc-class superclass) (%octets name) 0)))
          (when (zerop cls) (error "c: no class ~a made (is ~a a class?)" name superclass))
          (dolist (p protocols)
            (let ((proto (c-call "objc_getProtocol" :pointer (%octets p))))
              (unless (zerop proto) (c-call "class_addProtocol" :bool cls proto))))
          (dolist (m methods)
            (destructuring-bind (selector encoding fn) m
              (objc-callback-method cls selector encoding fn)))
          (c-call "objc_registerClassPair" :void cls)
          cls))))

(defun %send-super (object class selector return args)
  ;; struct objc_super { id receiver; Class super_class; }: two pointers, 4 bytes each on a watch
  (let ((sup (c-alloc 16)) (sel (objc-sel selector)))
    (when (%c32-p) (multiple-value-setq (args return) (%narrow object sel return args)))
    (unwind-protect
         (progn (c-set-ptr sup 0 object)
                (c-set-ptr sup (c-word) (c-call "class_getSuperclass" :pointer class))
                (%call-main (c-symbol "objc_msgSendSuper") return (list* sup sel args)))
      (c-free sup))))

(defmacro objc-send-super (object class selector return &rest args)
  "OBJECT sent SELECTOR as CLASS's superclass answers it (objc_msgSendSuper), on the main thread: what an override
   of CLASS's does to keep what it overrides -- [super layoutSubviews]."
  `(%send-super ,object ,class ,selector ,return (list ,@args)))

(defun c-callback-block (fn)
  "A block whose call is answered by FN, synchronously: (FN xs ds), xs (the block arg ...).  Global, in C memory."
  (let ((b (c-alloc (+ 32 8 16))) (h (c-callback fn)))
    (%block-header b (c-symbol "modus_callback_block") (+ b 40) 32)
    (c-set b 32 h)
    b))

;;; CLOSURES AS BLOCKS: a block per use (an animation's completion, a menu's provider) without a handler apiece --
;;; one handler answers them all, finding the function by the key the block carries after its handler.  A block
;;; called ONCE goes back to a pool when it has been, for the next to use; another lives until C-CLOSURE-FREE.

(defvar *closures* (make-hash-table) "a closure block's key: (fn . once)")
(defvar *closure-state* (make-array 3 :initial-element nil) "the dispatching handler's number, the free blocks, the next key")

(defun %closure-dispatch (xs ds)
  (let* ((block (first xs)) (key (c-ref block 56)) (entry (gethash key *closures*)))
    (when entry
      (when (cdr entry) (c-closure-free block))
      (funcall (car entry) xs ds))))

(defun c-closure-block (fn &key once)
  "A block whose calls FN answers, synchronously, as C-CALLBACK-BLOCK's do: (FN xs ds), xs (the block arg ...).
   ONCE: called once (a completion), then recycled; otherwise kept until C-CLOSURE-FREE."
  (let ((st *closure-state*))
    (unless (svref st 0) (setf (svref st 0) (c-callback #'%closure-dispatch) (svref st 2) 1))
    (let ((b (or (pop (svref st 1))
                 (let ((b (c-alloc 64)))
                   (%block-header b (c-symbol "modus_callback_block") (+ b 40) 64)   ; its descriptor at +40
                   (c-set b 32 (svref st 0))                                  ; the dispatching handler
                   b)))
          (key (svref st 2)))
      (setf (svref st 2) (1+ key))
      (c-set b 56 key)
      (setf (gethash key *closures*) (cons fn once))
      b)))

(defun c-closure-free (block)
  "BLOCK (C-CLOSURE-BLOCK's) no longer called: its function let go, the block kept for the next."
  (let ((key (c-ref block 56)))
    (when (remhash key *closures*)
      (c-set block 56 0)
      (push block (svref *closure-state* 1))))
  nil)

(defun wait-frame-serving ()
  "Wait for the display's next refresh (pseudo-syscall 1008), answering callbacks as they come: the main thread is
   waiting in each, and a frame's wait must not keep it waiting."
  (setf (svref *ui-thread* 0) (c-call "pthread_self" :pointer))   ; the frame loop's thread answers callbacks, from now
  (loop (let ((r (%sys 1008 34 0 0 0 0 0)))
          (if (= r 2) (serve-callbacks) (return r)))))

(defvar cl-user::*kiln-vsync-wait* nil)
(when *host-c* (setf cl-user::*kiln-vsync-wait* 'wait-frame-serving))   ; the app's frame loop (app.lisp) waits by it

(defun %call-main (fn return args)
  ;; already there (the CLI's image runs on the process's main thread): dispatch_sync onto the queue it is on traps
  (when (= 1 (c-call "pthread_main_np" :s32))
    (return-from %call-main (%call fn return args)))
  ;; the mailbox, where the host has it: a callback during the call is answered
  (when (%mailbox-p)
    (return-from %call-main (%call-posted fn return args)))
  (multiple-value-bind (sync queue c-call) (%main-words)
    (when (zerop c-call) (error "c: this host has no MODUS_C_CALL"))
    (multiple-value-bind (r vectors) (%record fn return args)
      (let ((outer (make-array +record-bytes+ :element-type '(unsigned-byte 8) :initial-element 0))
            (place (if (consp return) (c-alloc 128) 0)))        ; (:struct-doubles n): returned in memory, here
        (unwind-protect
             (progn
               (%put-word outer 0 sync) (%put-word outer 8 queue) (%put-word outer 24 c-call)
               (unless (zerop place) (%put-word r 208 place))
               ;; FROM HERE TO THE CALL, NOTHING ALLOCATES
               (%addresses r vectors)
               (%put-word outer 16 (%addr r))
               (%sys 1041 (%addr outer) 0 0 0 0 0)
               (if (consp return)
                   (loop for i below (second return) collect (%bits-double (c-ref place (* 8 i))))
                   (%result r return)))
          (unless (zerop place) (c-free place)))))))

(defun %same-process ()
  "Note where dlsym is: a cell found in another process (a saved world, started) no longer matches."
  (let ((here (%lookup "dlsym")))
    (unless (= here (svref *process* 0))
      (setf (svref *process* 0) here))))

(defun forget-process ()
  "Before a world is saved: every address, selector and class kept so far is this process's, and the saved world
   starts in another, maybe before anything calls C-LIBRARY (which would notice) -- so each is looked up again at
   its first use there."
  (setf (svref *process* 0) 0 (svref *ui-thread* 0) 0)
  ;; closure blocks are C memory, which a saved world does not carry
  (clrhash *closures*)
  (setf (svref *closure-state* 0) nil (svref *closure-state* 1) nil (svref *closure-state* 2) nil))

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

(defun c-ref-ptr (p &optional (off 0))
  "The pointer (or long, size_t) at P + OFF: 8 bytes, or 4 on a watch."
  (if (%c32-p) (modus-int::mem-ref (+ p off) :u32) (c-ref p off)))

(defun c-set-ptr (p off w)
  "Store the pointer W at P + OFF: 8 bytes, or 4 on a watch."
  (if (%c32-p) (setf (modus-int::mem-ref (+ p off) :u32) (ldb (byte 32 0) w)) (c-set p off w)))

(defun cgfloat (x)
  "X as a CGFloat for a C function's argument (OBJC-SEND finds a method's own): a double, or on a watch a single."
  (if (%c32-p) (coerce x 'single-float) (float x 1d0)))

(defun c-ref-cgfloat (p i)
  "The Ith CGFloat of the array at P (a getter's out-parameters, say), as a double."
  (if (%c32-p)
      (float (%bits-single (modus-int::mem-ref (+ p (* 4 i)) :u32)) 1d0)
      (%bits-double (c-ref p (* 8 i)))))

(defun c-ref-u32 (p &optional (off 0)) (modus-int::mem-ref (+ p off) :u32))
(defun c-ref-u8 (p &optional (off 0)) (modus-int::mem-ref (+ p off) :u8))

(defun c-variable (name)
  "The word held by the C variable NAME -- a framework's constant key (a CFStringRef), say.  NIL if no such."
  (let ((a (c-symbol name))) (and a (c-ref-ptr a))))

(defun c-copy-out (src vector &key (start 0) (end (length vector)))
  "Copy bytes from C's memory at SRC into the octet VECTOR, from START below END (memcpy).  (A vector of four-byte
   elements is copied too, START and END then in bytes.)"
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

;;; ------------------------------------------------------------------ Objective-C, by C-CALL

(defun objc-class (name) "The class NAME, or 0." (c-call "objc_getClass" :pointer (%octets name)))
(defun objc-sel (name) "The selector NAME (\"setDesiredAccuracy:\")." (c-call "sel_registerName" :pointer (%octets name)))

;;; A LITERAL NAME IS LOOKED UP ONCE A PROCESS: its selector or class kept in a cell of its own, as C-CALL keeps an
;;; address (a frame of GPU work sends hundreds of messages; each lookup is a C call and a string).
(defun %cached (cell lookup name)
  (let ((here (svref *process* 0)))
    (if (and (plusp (svref cell 0)) (= (svref cell 1) here))
        (svref cell 0)
        (let ((v (funcall lookup name)))
          (when (plusp v) (setf (svref cell 0) v (svref cell 1) here))
          v))))

(define-compiler-macro objc-class (&whole form name)
  (if (stringp name) `(%cached ,(make-array 2 :initial-element 0) #'%objc-class-uncached ,name) form))
(define-compiler-macro objc-sel (&whole form name)
  (if (stringp name) `(%cached ,(make-array 2 :initial-element 0) #'%objc-sel-uncached ,name) form))
(defun %objc-class-uncached (name) (c-call "objc_getClass" :pointer (%octets name)))
(defun %objc-sel-uncached (name) (c-call "sel_registerName" :pointer (%octets name)))

(defmacro objc-send (object selector return &rest args)
  "Send OBJECT the message SELECTOR (a string) with ARGS: objc_msgSend called as the method's own C function, which
   on arm64 is what it is.  Its result as RETURN says (a C-CALL return kind)."
  `(%objc-send ,object (objc-sel ,selector) ,return (list ,@args) nil))

(defmacro objc-send-main (object selector return &rest args)
  "OBJC-SEND on the main thread."
  `(%objc-send ,object (objc-sel ,selector) ,return (list ,@args) t))

(defvar *msg-send* (make-array 2 :initial-element 0) "objc_msgSend's address, and its process")

(defvar *objc-trace* (make-array 2 :initial-element 0)
  "Whether MODUS_OBJC_TRACE is set (1 yes, 2 no, 0 not yet asked), and the process that said so: each send then
   says its receiver and selector on stderr before it is made -- the last line before a crash names the call.")

(defun %objc-trace-p ()
  (let ((cell *objc-trace*) (here (svref *process* 0)))
    (unless (and (plusp (svref cell 0)) (= (svref cell 1) here))
      (let ((v (modus-int::%cli-getenv "MODUS_OBJC_TRACE")))
        (setf (svref cell 0) (if (and v (plusp (length v))) 1 2) (svref cell 1) here)))
    (= (svref cell 0) 1)))

(defun %objc-send (object sel return args main)
  (when (%objc-trace-p)
    (format *error-output* "~&objc~:[~; main~] ~X ~A~%" main object
            (c-string (c-call "sel_getName" :pointer sel)))
    (finish-output *error-output*))
  ;; on a watch a CGFloat is a single float: the method's own encoding says which arguments are, and its result
  (when (%c32-p) (multiple-value-setq (args return) (%narrow object sel return args)))
  (if main
      (%call-named-main "objc_msgSend" *msg-send* return (list* object sel args))
      (%call-named "objc_msgSend" *msg-send* return (list* object sel args))))

;;; A METHOD'S FLOATS, from its type encoding ("v24@0:4{CGRect={CGPoint=ff}{CGSize=ff}}8"): in order, the floating-
;;; point values its arguments pass (a struct's members each its own, as an HFA's go in s0..s3) and its result's,
;;; each :F or :D.  Kept by class and selector, for this process.
(defvar *encodings* (make-hash-table :test 'equal))
(defvar *encodings-process* (make-array 1 :initial-element 0))

(defun %fp-kinds (enc)
  "(arguments' kinds . result's kinds) of the type encoding ENC."
  (let ((i 0) (n (length enc)))
    (labels ((at () (and (< i n) (char enc i)))
             (skip-digits () (loop while (and (at) (digit-char-p (at))) do (incf i)))
             (close (open shut)                       ; past the matching SHUT, from just after OPEN
               (let ((depth 1))
                 (loop while (and (at) (plusp depth))
                       do (cond ((char= (at) open) (incf depth)) ((char= (at) shut) (decf depth)))
                          (incf i))))
             (one ()
               (loop while (and (at) (find (at) "rnNoORVA")) do (incf i))
               (let ((c (at)))
                 (incf i)
                 (case c
                   (#\f (list :f))
                   (#\d (list :d))
                   (#\{ (loop while (and (at) (not (find (at) "=}"))) do (incf i))
                    (let ((kinds '()))
                      (when (eql (at) #\=)
                        (incf i)
                        (loop while (and (at) (char/= (at) #\})) do (setf kinds (append kinds (one)))))
                      (incf i)
                      kinds))
                   (#\^ (one) nil)                               ; a pointer: what it points at is not passed
                   (#\@ (cond ((eql (at) #\?) (incf i))          ; a block
                              ((eql (at) #\") (incf i)            ; @"NSString"
                               (loop while (and (at) (char/= (at) #\")) do (incf i))
                               (incf i)))
                    nil)
                   (#\[ (close #\[ #\]) nil)
                   (#\( (close #\( #\)) nil)
                   (t nil)))))
      (let ((ret (one)) (args '()))
        (skip-digits)
        (loop while (at) do (setf args (append args (one))) (skip-digits))
        (cons args ret)))))

(defun %method-fp (object sel)
  "OBJECT's method SEL's floats (%FP-KINDS), or NIL when its class has no such method to ask."
  (unless (= (svref *encodings-process* 0) (svref *process* 0))
    (clrhash *encodings*)
    (setf (svref *encodings-process* 0) (svref *process* 0)))
  (if (zerop object)
      nil
      (let* ((cls (c-call "object_getClass" :pointer object)) (key (cons cls sel)))
        (multiple-value-bind (v found) (gethash key *encodings*)
          (if found
              v
              (setf (gethash key *encodings*)
                    (let ((m (c-call "class_getInstanceMethod" :pointer cls sel)))
                      (unless (zerop m)
                        (let ((e (c-call "method_getTypeEncoding" :pointer m)))
                          (unless (zerop e) (%fp-kinds (c-string e))))))))))))

(defun %narrow (object sel return args)
  "ARGS and RETURN for a watch's objc_msgSend: each float argument the method takes as a float (a CGFloat) made one,
   and a float or a struct of floats it answers read so."
  (let ((kinds (%method-fp object sel)))
    (if (null kinds)
        (values args return)
        (let ((fps (car kinds)) (ret (cdr kinds)))
          (values (mapcar (lambda (a) (if (floatp a) (if (eq (pop fps) :f) (coerce a 'single-float) a) a)) args)
                  (case return
                    (:double (if (equal ret '(:f)) :cgfloat :double))
                    (:doubles (if (member :f ret) :cgfloats :doubles))
                    (t return)))))))

(defun objc-string (text)
  "An NSString of TEXT, autoreleased: inside WITH-AUTORELEASE-POOL it goes at the pool's end; retain it to keep it."
  (objc-send (objc-class "NSString") "stringWithUTF8String:" :pointer (%octets text)))

(defmacro with-autorelease-pool (() &body body)
  "BODY inside an autorelease pool: what it gets back autoreleased (most getters' objects) lives until the end, and
   goes then -- off the main thread there is no pool otherwise, and such objects are never freed."
  (let ((pool (gensym "POOL")))
    `(let ((,pool (c-call "objc_autoreleasePoolPush" :pointer)))
       (unwind-protect (progn ,@body)
         (c-call "objc_autoreleasePoolPop" :void ,pool)))))

(defun objc-retain (object) (unless (zerop object) (c-call "objc_retain" :pointer object)) object)
(defun objc-release (object) (unless (zerop object) (c-call "objc_release" :void object)) nil)

;;; ------------------------------------------------------------------ what comes back later

(defun %mask (indexes) (reduce #'logior (mapcar (lambda (i) (ash 1 i)) indexes) :initial-value 0))

(defun %ring-init (ring entries retain &optional blocks)
  "RETAIN: which of x0..x7 the host retains (objc_retain) as it records them; BLOCKS: which are blocks, which it
   copies (_Block_copy: one handed to a delegate may be on the caller's stack) -- the entry holds the copy.  The
   caller releases both (OBJC-RELEASE, C-BLOCK-RELEASE)."
  (c-set ring 0 (if retain (c-symbol "objc_retain") 0))
  (c-set ring 8 (%mask retain))
  (c-set ring 40 (%mask blocks))
  (c-set ring 16 0)
  (c-set ring 24 entries)
  (c-set ring 32 0)                                    ; the lock, unlocked
  ring)

(defun %ring-bytes (entries) (+ 48 (* 64 entries)))   ; the header (and its lock), then the entries

(defun make-ring-reader () "How far a reader has read a ring: a cell of its own." (make-array 1 :initial-element 0))

(defun c-ring-take (ring reader)
  "The calls recorded in RING since READER last looked, oldest first: each a list of its x0..x7.  Calls the ring
   no longer holds (it wraps) are skipped."
  (let* ((n (c-ref ring 16)) (cap (c-ref ring 24)) (from (max (svref reader 0) (- n cap))) (out '()))
    (loop for k from from below n
          do (let ((e (+ ring 48 (* 64 (mod k cap)))))
               ;; on a watch only a register's low half is the argument's (an int, a pointer: 4 bytes)
               (push (loop for i below 8 collect (if (%c32-p) (c-ref-u32 e (* 8 i)) (c-ref e (* 8 i)))) out)))
    (setf (svref reader 0) n)
    (nreverse out)))

;; A BLOCK LITERAL: isa, flags, reserved, invoke, descriptor -- 8, 4, 4, 8, 8 bytes; on a watch each 4 (20 bytes in
;; all) -- and what the host reads of ours after it at +32, as everywhere.  Its descriptor: reserved, size.
(defun %block-header (b invoke desc size)
  (if (%c32-p)
      (progn (c-set-ptr b 0 (c-symbol "_NSConcreteGlobalBlock"))
             (setf (modus-int::mem-ref (+ b 4) :u32) (ash 1 28))           ; flags BLOCK_IS_GLOBAL
             (setf (modus-int::mem-ref (+ b 8) :u32) 0)
             (c-set-ptr b 12 invoke) (c-set-ptr b 16 desc)
             (c-set-ptr desc 0 0) (c-set-ptr desc 4 size))
      (progn (c-set b 0 (c-symbol "_NSConcreteGlobalBlock"))
             (c-set b 8 (ash 1 28))                                         ; flags BLOCK_IS_GLOBAL, reserved 0
             (c-set b 16 invoke) (c-set b 24 desc)
             (c-set desc 0 0) (c-set desc 8 size)))
  b)

(defun c-block (entries &key retain blocks)
  "A block for a completion handler (or any block argument): each call's arguments -- x0 the block, then the
   block's own -- are recorded into its ring, ENTRIES of them before it wraps.  A global block in C memory, so the
   system's copies and releases do nothing to it; C-FREE it when no call can come any more."
  (let* ((b (c-alloc (+ 32 (%ring-bytes entries) 16)))
         (desc (+ b 32 (%ring-bytes entries))))
    (%block-header b (c-symbol "modus_record_block") desc 32)
    (%ring-init (+ b 32) entries retain blocks)
    b))

(defun c-block-release (block) (unless (zerop block) (c-call "_Block_release" :void block)) nil)

(defun c-block-ring (block) (+ block 32))

(defun c-constant-block (value)
  "A block that answers VALUE (a word: an object, an integer) whenever it is called -- for an API that asks a block
   for something the image has already (modus's MODUS_CONSTANT_BLOCK).  Global, in C memory, kept: C-FREE it only
   when nothing can call it any more."
  (let ((b (c-alloc (+ 32 8 16))))
    (%block-header b (c-symbol "modus_constant_block") (+ b 40) 32)   ; its descriptor after the value
    (c-set b 32 value)
    b))

(defun c-block-invoke (block)
  "BLOCK's invoke function (a block the system handed over)."
  (if (%c32-p) (c-ref-ptr block 12) (c-ref block 16)))

(defmacro c-call-block (block return &rest args)
  "Call BLOCK (one the system handed over) with ARGS: its invoke function, the block first."
  (let ((b (gensym "B")))
    `(let ((,b ,block)) (c-call (c-block-invoke ,b) ,return ,b ,@args))))

(defun objc-define-recorder-class (name protocol methods &optional (superclass "NSObject"))
  "The class NAME (made once per process), whose METHODS -- (selector . type-encoding) -- each record their call
   into the instance's ring (modus's MODUS_RECORD_METHOD), and which says it conforms to PROTOCOL (or NIL).  A
   method (selector type-encoding :answer) instead ANSWERS, from the instance's table (OBJC-RECORDER-ANSWER) --
   for a data source UIKit asks while it draws, when the image is not there to be asked."
  (let ((existing (objc-class name)))
    (if (plusp existing)
        existing
        (let ((cls (c-call "objc_allocateClassPair" :pointer (objc-class superclass) (%octets name) 0))
              (imp (c-symbol "modus_record_method"))
              (answer (c-symbol "modus_answer_method")))
          (dolist (m methods)
            (let ((encoding (if (consp (cdr m)) (second m) (cdr m)))
                  (answers (and (consp (cdr m)) (eq (third m) :answer))))
              (when (and answers (zerop answer)) (error "c: this host has no MODUS_ANSWER_METHOD"))
              (c-call "class_addMethod" :bool cls (objc-sel (car m)) (if answers answer imp) (%octets encoding))))
          (when protocol
            (let ((p (c-call "objc_getProtocol" :pointer (%octets protocol))))
              (unless (zerop p) (c-call "class_addProtocol" :bool cls p))))
          (c-call "objc_registerClassPair" :void cls)
          cls))))

(defun objc-recorder (class entries &key (answers 0))
  "An instance of a recorder CLASS (retained, +1) with a ring of ENTRIES calls in its own extra bytes: x0 the
   object, x1 the selector, then the method's arguments.  Each call keeps its object arguments (retained) and its
   blocks (copied) as THAT method's type encoding names them -- release them with OBJC-RELEASE-RECORDED.  ANSWERS:
   room for that many answering selectors' answers, after the ring (OBJC-RECORDER-ANSWER)."
  (let ((o (c-call "class_createInstance" :pointer class (+ (%ring-bytes entries) 8 (* 32 answers)))))
    (setf o (objc-send o "init" :pointer))
    (%ring-init (objc-recorder-ring o) entries nil)
    (c-set (%answers o) 0 0)
    o))

(defun %answers (o)
  (let ((ring (objc-recorder-ring o))) (+ ring (%ring-bytes (c-ref ring 24)))))

(defun c-sections (sections)
  "SECTIONS, a list of lists of words (a table's cells, section by section), laid out in C memory as an answering
   method's kind-2 VALUE wants it: the sections' count, each one's offset, then the words.  (values place count)."
  (let* ((n (length sections)) (total (reduce #'+ sections :key #'length))
         (p (c-alloc (* 8 (+ 1 n (max 1 total))))))
    (c-set p 0 n)
    (let ((offset 0) (w (+ 1 n)))
      (loop for section in sections for i from 1
            do (c-set p (* 8 i) offset)
               (dolist (word section) (c-set p (* 8 w) word) (incf w))
               (incf offset (length section))))
    (values p total)))

(defun c-pairs (pairs)
  "PAIRS, a list of (key . answer) words, laid out in C memory as an answering method's kind-3 VALUE wants it.
   (values place count)."
  (let ((p (c-alloc (* 16 (max 1 (length pairs))))))
    (loop for (key . answer) in pairs for i from 0
          do (c-set p (* 16 i) key) (c-set p (+ 8 (* 16 i)) answer))
    (values p (length pairs))))

(defun objc-recorder-answer (o selector value &key index-arg index-path-arg key-arg (count 0))
  "What O's answering method SELECTOR answers from now on: VALUE (a word -- an object, an integer); or, with
   INDEX-ARG k, the word at x_k of VALUE, an array of COUNT words in C memory (0 past its end) -- a row's title from
   its index; or, with INDEX-PATH-ARG k, x_k an NSIndexPath, the word for its section and row in VALUE as C-SECTIONS
   lays it out (COUNT words) -- a table's cell; or, with KEY-ARG k, the answer paired with x_k in VALUE as C-PAIRS
   lays it out (COUNT pairs) -- the page after this one.  O must have been made with room for it (OBJC-RECORDER's ANSWERS).
   Set an entry before anything can ask for it: the table is read on whatever thread asks."
  (let* ((table (%answers o)) (n (c-ref table 0)) (sel (objc-sel selector))
         (i (or (loop for i below n when (= (c-ref table (+ 8 (* 32 i))) sel) return i) n))
         (e (+ table 8 (* 32 i))))
    (c-set e 24 (let ((k (or index-arg index-path-arg key-arg))) (if k (logior (ash k 32) count) 0)))
    (c-set e 16 value)
    (c-set e 8 (cond (key-arg 3) (index-path-arg 2) (index-arg 1) (t 0)))
    (c-set e 0 sel)
    (when (= i n) (c-set table 0 (1+ n)))
    o))

(defun %arg-kinds (encoding)
  "A method's type ENCODING (\"v@:@q@?\") as the kinds of its x-register arguments, x0 first: :object, :block or
   NIL -- as modus's recorder reads it (floating-point arguments take no x register)."
  (let ((i 0) (n (length encoding)) (kinds '()))
    (labels ((one ()
               (loop while (and (< i n) (find (char encoding i) "rnNoORV")) do (incf i))
               (let ((c (if (< i n) (char encoding i) #\Nul)) (kind nil))
                 (case c
                   (#\@ (if (and (< (1+ i) n) (char= (char encoding (1+ i)) #\?))
                            (setf kind :block i (+ i 2))
                            (progn (setf kind :object i (1+ i))
                                   (when (and (< i n) (char= (char encoding i) #\"))
                                     (setf i (1+ (or (position #\" encoding :start (1+ i)) (1- n))))))))
                   ((#\d #\f) (setf kind :float i (1+ i)))
                   (#\^ (incf i) (one) (setf kind nil))
                   (#\{ (let ((depth 0))
                          (loop do (case (char encoding i) (#\{ (incf depth)) (#\} (decf depth)))
                                   (incf i)
                                while (and (< i n) (plusp depth)))))
                   (t (incf i)))
                 (loop while (and (< i n) (digit-char-p (char encoding i))) do (incf i))
                 kind)))
      (one)                                                     ; the return
      (loop while (< i n)
            do (let ((k (one))) (unless (eq k :float) (push k kinds)))))
    (nreverse kinds)))

(defun objc-release-recorded (call)
  "Let go of what a recorder kept of CALL (a list of x0..x7 from C-RING-TAKE): its object and block arguments, as
   its method's encoding names them."
  (destructuring-bind (self sel &rest args) call
    (let* ((m (c-call "class_getInstanceMethod" :pointer (c-call "object_getClass" :pointer self) sel))
           (kinds (and (plusp m) (cddr (%arg-kinds (c-string (c-call "method_getTypeEncoding" :pointer m)))))))
      (loop for a in args for k in kinds
            do (unless (zerop a)
                 (case k (:object (objc-release a)) (:block (c-block-release a))))))))

(defun objc-recorder-ring (object) (c-call "object_getIndexedIvars" :pointer object))

;;; ------------------------------------------------------------------ the app's views

(defvar *root-view* (make-array 2 :initial-element 0) "UI-ROOT-VIEW's answer and the process it was found in")

(defun ui-root-view ()
  "The view the UI's components go into: the Mac's window view, the phone's key window's root view.  Kept for the
   process (it is the app's for its life): finding it is six calls on the main thread."
  (let ((here (svref *process* 0)) (cell *root-view*))
    (if (and (plusp here) (plusp (svref cell 0)) (= (svref cell 1) here))
        (svref cell 0)
        (let ((root (%find-root-view)))
          (when (and (plusp here) (plusp root)) (setf (svref cell 1) here (svref cell 0) root))
          root))))

(defun %find-root-view ()
  (if (zerop (objc-class "UIApplication"))
      ;; the Mac's window view: the image's own where it made the window (mac-host.lisp), else the host's
      (let ((mine (find-symbol "ROOT-VIEW" "KILN-MAC-HOST")))
        (if (and mine (fboundp mine) (plusp (funcall mine)))
            (funcall mine)
            (c-call "modus_mac_root_view" :pointer)))
      ;; each answer RETAINED where it was given: the main queue lets its autoreleased objects go block by block
      (let* ((app (objc-send-main (objc-class "UIApplication") "sharedApplication" :pointer))
             (scenes (objc-send-main app "connectedScenes" :retained))
             (scene (objc-send-main scenes "anyObject" :retained))
             (windows (if (zerop scene) 0 (objc-send-main scene "windows" :retained)))
             (window (if (zerop windows) 0 (objc-send-main windows "firstObject" :retained)))
             (root (if (zerop window) 0
                       (objc-send-main (objc-send-main window "rootViewController" :pointer) "view" :pointer))))
        (mapc #'objc-release (list window windows scene scenes))
        root)))
