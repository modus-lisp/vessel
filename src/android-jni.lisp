;;;; android-jni.lisp -- Java by name, from the modus image inside vessel's Android app.
;;;;
;;;; On a Mac vessel calls AppKit by name (darwin-c.lisp's OBJC-SEND); on Windows it calls WinRT by name (modus's
;;;; win32-winrt-bridge.lisp).  On Android the image is a child process of the app's launcher
;;;; (host/android/modus-launcher.c), which has the Java VM: so a call is a request on fd 3, the socket to the
;;;; launcher, which makes the JNI call on the app's main thread -- where Android's views must be made and driven --
;;;; and sends back the result.  The requests and their values are described in modus-launcher.c (1030).
;;;;
;;;;   (jnew "android.widget.TextView" "(Landroid/content/Context;)V" +activity+)   => a JREF
;;;;   (jcall view "setText" "(Ljava/lang/CharSequence;)V" "hello")
;;;;   (jcall "android.graphics.Color" "rgb" "(III)I" 255 0 0)                       ; static: a class name
;;;;   (jget lp "width" "I")   (jset lp "width" "I" -1)
;;;;   (jproxy "android.view.View$OnClickListener" 7)   => a listener; each call of it comes back from JPOLL as
;;;;                                                       (7 "onClick" (#<JREF view>))
;;;;
;;;; A Java object is a JREF, a handle to a global reference the launcher keeps until JFREE.  Strings travel as
;;;; Lisp strings both ways (a CharSequence in, a String out); integers, floats, T and NIL (null, or false) as
;;;; themselves; a vector or list as a Java array of the parameter's element type.  NIL and :FALSE are false
;;;; for a boolean parameter, T true.  A Java exception is a JNI-ERROR here.
;;;;
;;;; A listener's calls are queued by the launcher, which answers each at once (a boolean method with the proxy's
;;;; RET); the 1004 event stream carries a type 5 event when one is waiting, and JPOLL takes them.  The handles in
;;;; a callback's arguments are the caller's to JFREE (JPOLL-DISPATCH frees them after the handler runs).

(defpackage #:modus-jni
  (:use #:cl)
  (:export #:jref #:jref-p #:jref-id #:+activity+ #:jcall #:jnew #:jget #:jset #:jfree #:jproxy #:jpoll
           #:jni-error #:jni-error-message #:jstring-of #:*jni-trace*
           #:ui-send #:ui-reply #:ui-write-all #:sys-mmap))

(in-package #:modus-jni)

;;; ---- fd 3 ------------------------------------------------------------------------------------------------------------

(defconstant +mmap+ #+x86-64 9 #-x86-64 222)
(defconstant +read+ #+x86-64 0 #-x86-64 63)
(defconstant +write+ #+x86-64 1 #-x86-64 64)

(defun %sys (n a b c) (modus-int::%gc-safe-block-6 n a b c 0))
(defun sys-mmap (bytes) (modus-int::%gc-safe-block-6 +mmap+ 0 bytes 3 #x22))

(defvar *rec* nil "A raw page: the 16-byte record and an 8-byte reply.")
(defvar *buf* nil "A raw buffer for a request or reply's bytes.")
(defvar *cap* 0)

(defun %rec () (or *rec* (setf *rec* (sys-mmap 4096))))

(defun %buf (n)
  (when (< *cap* n)
    (let ((cap (* 65536 (ceiling n 65536))))
      (setf *buf* (sys-mmap cap) *cap* cap)))
  *buf*)

(defun ui-write-all (addr n)
  "Write N bytes at ADDR to the launcher; a large write can come back short."
  (loop while (> n 0)
        do (let ((k (%sys +write+ 3 addr n)))
             (when (<= k 0) (error "modus-jni: the launcher's socket is gone"))
             (incf addr k) (decf n k))))

(defun %read-all (addr n)
  (loop while (> n 0)
        do (let ((k (%sys +read+ 3 addr n)))
             (when (<= k 0) (error "modus-jni: the launcher's socket is gone"))
             (incf addr k) (decf n k))))

(defun ui-send (op a b c)
  "The record <OP A B C> to the launcher."
  (let ((p (%rec)))
    (setf (mem-ref p :u32) op (mem-ref (+ p 4) :u32) a (mem-ref (+ p 8) :u32) b (mem-ref (+ p 12) :u32) c)
    (ui-write-all p 16)))

(defun %u64-at (p)
  ;; two :u32 halves: a :u64 MEM-REF reads the word as a TAGGED value
  (+ (mem-ref p :u32) (* 4294967296 (mem-ref (+ p 4) :u32))))

(defun ui-reply ()
  "The launcher's 8-byte reply, signed."
  (let ((p (+ (%rec) 16)))
    (%read-all p 8)
    ;; the high half sign-extended, then shifted: a small reply (nearly every one) stays a fixnum all the way.  The
    ;; unsigned u64 compared with (EXPT 2 63) built two bignums per reply -- 3.6% of an in-app stage frame.
    (let ((hi (mem-ref (+ p 4) :u32)))
      (+ (mem-ref p :u32) (ash (if (>= hi #x80000000) (- hi #x100000000) hi) 32)))))

;;; ---- values ----------------------------------------------------------------------------------------------------------

(defstruct (jref (:constructor %jref (id))) (id 0 :type integer))
(defmethod print-object ((j jref) s) (format s "#<JREF ~D>" (jref-id j)))

(defparameter +activity+ (%jref 1) "The app's activity (a NativeActivity): a Context.")

(define-condition jni-error (error)
  ((message :initarg :message :reader jni-error-message))
  (:report (lambda (c s) (format s "Java: ~A" (jni-error-message c)))))

(defvar *jni-trace* nil "True: each request and its result printed.")

(defvar *out* (make-array 1024 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))

(defun %put8 (b) (vector-push-extend b *out*))
(defun %put32 (v) (dotimes (i 4) (%put8 (ldb (byte 8 (* 8 i)) v))))
(defun %put64 (v) (dotimes (i 8) (%put8 (ldb (byte 8 (* 8 i)) v))))

(defun %double-bits (x)
  (let ((x (float x 1d0)))
    (if (zerop x)
        0
        (multiple-value-bind (m e s) (integer-decode-float x)
          (logior (if (minusp s) (ash 1 63) 0) (ash (+ e 1075) 52) (- m (ash 1 52)))))))

(defun %bits-double (b)
  (let ((s (ldb (byte 1 63) b)) (e (ldb (byte 11 52) b)) (m (ldb (byte 52 0) b)))
    (if (and (zerop e) (zerop m))
        0d0
        (let ((v (* (if (zerop e) m (+ m (ash 1 52))) (expt 2 (- (max e 1) 1075)))))
          (float (if (= s 1) (- v) v) 1d0)))))

(defun %put-utf8 (s)
  (let ((start (fill-pointer *out*)))
    (%put32 0)
    (loop for ch across s
          for c = (char-code ch)
          do (cond ((< c #x80) (%put8 c))
                   ((< c #x800) (%put8 (logior #xC0 (ash c -6))) (%put8 (logior #x80 (logand c #x3F))))
                   ((< c #x10000) (%put8 (logior #xE0 (ash c -12))) (%put8 (logior #x80 (logand (ash c -6) #x3F)))
                    (%put8 (logior #x80 (logand c #x3F))))
                   (t (%put8 (logior #xF0 (ash c -18))) (%put8 (logior #x80 (logand (ash c -12) #x3F)))
                      (%put8 (logior #x80 (logand (ash c -6) #x3F))) (%put8 (logior #x80 (logand c #x3F))))))
    (let ((n (- (fill-pointer *out*) start 4)))
      (dotimes (i 4) (setf (aref *out* (+ start i)) (ldb (byte 8 (* 8 i)) n))))))

(defun %put-value (v)
  (typecase v
    (null (%put8 78))                                          ; N
    ((eql t) (%put8 90) (%put8 1))                             ; Z
    ((eql :false) (%put8 90) (%put8 0))
    (jref (%put8 72) (%put32 (jref-id v)))                     ; H
    (integer (%put8 73) (%put64 v))                            ; I
    (real (%put8 68) (%put64 (%double-bits v)))                ; D
    (string (%put8 83) (%put-utf8 v))                          ; S
    (character (%put8 73) (%put64 (char-code v)))
    (sequence (%put8 65) (%put32 (length v)) (map nil #'%put-value v))   ; A
    (t (error "modus-jni: no Java value for ~S" v))))

(defvar *in* 0 "The reply's bytes: the raw address read next.")
(defvar *in-end* 0)

(defun %get8 ()
  (when (>= *in* *in-end*) (error "modus-jni: a short reply"))
  (prog1 (mem-ref *in* :u8) (incf *in*)))
(defun %get32 () (let ((v 0)) (dotimes (i 4 v) (setf v (logior v (ash (%get8) (* 8 i)))))))
(defun %get64 () (let ((v 0)) (dotimes (i 8 v) (setf v (logior v (ash (%get8) (* 8 i)))))))

(defun %get-utf8 (n)
  (let ((end (+ *in* n)))
    (with-output-to-string (s)
      (loop while (< *in* end)
            do (let* ((b (%get8))
                      (more (cond ((>= b #xF0) 3) ((>= b #xE0) 2) ((>= b #xC0) 1) (t 0)))
                      (c (if (zerop more) b (logand b (ash #x3F (- more))))))
                 (dotimes (i more) (when (< *in* end) (setf c (logior (ash c 6) (logand (%get8) #x3F)))))
                 (write-char (code-char c) s))))))

(defun %get-value ()
  (let ((tag (%get8)))
    (case tag
      (78 nil)
      (90 (/= 0 (%get8)))
      (73 (let ((v (%get64))) (if (>= v (expt 2 63)) (- v (expt 2 64)) v)))
      (68 (%bits-double (%get64)))
      (83 (%get-utf8 (%get32)))
      (66 (let ((v (make-array (%get32) :element-type '(unsigned-byte 8))))   ; B: a byte[]
            (dotimes (i (length v) v) (setf (aref v i) (%get8)))))
      (72 (let ((id (%get32))) (if (zerop id) nil (%jref id))))
      (77 (let ((action (%get8)))                              ; M: a MotionEvent
            (list :motion action (%bits-double (%get64)) (%bits-double (%get64))
                  (%bits-double (%get64)) (%bits-double (%get64)))))
      (75 (list :key (%get32) (%get32) (%get32) (%get32)))     ; K: a KeyEvent
      (88 (error 'jni-error :message (%get-value)))            ; X
      (t (error "modus-jni: a reply with tag ~D" tag)))))

(defun %request (op &rest values)
  "Send the request OP VALUES...; the reply's bytes, ready for %GET-VALUE (*IN*); its length."
  (setf (fill-pointer *out*) 0)
  (%put8 (char-code op))
  (dolist (v values) (%put-value v))
  (let* ((n (fill-pointer *out*)) (p (%buf n)))
    (dotimes (i n) (setf (mem-ref (+ p i) :u8) (aref *out* i)))
    (ui-send 1030 n 0 0)
    (ui-write-all p n)
    (let ((len (ui-reply)))
      (let ((q (%buf len)))
        (%read-all q len)
        (setf *in* q *in-end* (+ q len))
        len))))

(defun %result (op &rest values)
  (when *jni-trace* (format t "~&jni ~C ~S~%" op values))
  (apply #'%request op values)
  (let ((r (%get-value)))
    (when *jni-trace* (format t "~&jni   => ~S~%" r))
    r))

(defun %target (x) (if (jref-p x) x (if (stringp x) x (error "modus-jni: not an object or a class name: ~S" x))))

;;; ---- the calls -------------------------------------------------------------------------------------------------------

(defun jcall (target name sig &rest args)
  "Call NAME (JNI signature SIG) on TARGET: a JREF, or a class name for a static method."
  (apply #'%result #\c (%target target) name sig args))

(defun jnew (class sig &rest args)
  "A new CLASS, by its constructor of signature SIG (\"(...)V\")."
  (apply #'%result #\n class sig args))

(defun jget (target name sig)
  "The field NAME (type SIG, \"I\", \"Ljava/lang/String;\" ...) of TARGET, a JREF or a class name (static)."
  (%result #\g (%target target) name sig))

(defun jset (target name sig value)
  (%result #\s (%target target) name sig value)
  value)

(defun jfree (&rest refs)
  "Let the launcher drop these JREFs (NILs ignored)."
  (let ((rs (remove-if-not #'jref-p refs)))
    (when rs (apply #'%result #\F rs)))
  nil)

(defun jproxy (interfaces id &optional (ret nil))
  "A Java object implementing INTERFACES (a name, or names separated by commas) whose every call comes back from
   JPOLL as (ID method-name args).  A method returning boolean returns RET.  ID -1: a touch listener that hands its
   touches to the desk; -2 the same for keys."
  (%result #\p interfaces id (if ret 1 0)))

(defun jpoll ()
  "The oldest listener call waiting: (ID METHOD-NAME ARGS), or NIL."
  (let ((n (%request #\q)))
    (unless (zerop n)
      (let* ((id (%get-value)) (method (%get-value)) (count (%get-value)))
        (list id method (loop repeat count collect (%get-value)))))))

(defun jstring-of (obj)
  "OBJ's toString, or NIL for NIL.  (A String comes back as a Lisp string already: a CharSequence often is one.)"
  (cond ((null obj) nil)
        ((stringp obj) obj)
        (t (jcall obj "toString" "()Ljava/lang/String;"))))
