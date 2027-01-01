;;;; zero-bt.lisp — bordeaux-threads on the bare-metal Pi Zero, over modus's SB-THREAD.
;;;;
;;;; warp and warp-media take a lock around the player's state and, with threads, decode on a
;;;; thread of their own.  Locks are SB-THREAD recursive mutexes on every board (on a board without
;;;; threads modus's single-threaded answers make one a flag).  THREADS exist on a board built
;;;; with `kiln zero --threads' (modus net/bare-threads.lisp: threads on cores 1-3): there
;;;; MAKE-THREAD is SB-THREAD:MAKE-THREAD, and the media decoder ("warp-media-decode") is placed
;;;; on core 3.  On a board without them MAKE-THREAD fails loudly -- the player runs in
;;;; WARP-MEDIA:*COOPERATIVE* mode there and never asks.

(defpackage #:bordeaux-threads
  (:nicknames #:bt)
  (:use #:cl)
  (:export #:make-lock #:with-lock-held #:acquire-lock #:release-lock
           #:make-recursive-lock #:with-recursive-lock-held
           #:make-thread #:destroy-thread #:current-thread #:all-threads #:thread-alive-p #:join-thread
           #:make-condition-variable #:condition-wait #:condition-notify
           #:thread-name #:interrupt-thread #:condition-broadcast
           #:make-semaphore #:signal-semaphore #:wait-on-semaphore
           #:with-timeout #:timeout #:*default-special-bindings*))

(in-package #:bordeaux-threads)

;;; A KERNEL function's name is interned only once some loaded source has READ it, so
;;; FIND-SYMBOL answers NIL for one nothing mentions (BT-PIN-NEXT: the decoder's
;;; MAKE-THREAD called NIL).  INTERN finds the image's function either way.
(defun %kernel-fn (name)
  (let ((s (intern name "MODUS-INT")))
    (and (fboundp s) s)))

(defun %threaded-p ()
  "Whether this board runs threads (modus bare-threads.lisp is in the image, or a PowerPC Mac's ppcmac-threads.lisp)."
  (and (or (%kernel-fn "BT-START-EXECUTOR") (%kernel-fn "CO-SPAWN")) t))

(defun make-lock (&optional name) (sb-thread:make-mutex :name name))
(defun make-recursive-lock (&optional name) (sb-thread:make-mutex :name name))
(defmacro with-lock-held ((lock &rest options) &body body)
  (declare (ignore options))
  `(sb-thread:with-recursive-lock (,lock) ,@body))
(defmacro with-recursive-lock-held ((lock &rest options) &body body)
  (declare (ignore options))
  `(sb-thread:with-recursive-lock (,lock) ,@body))
(defun acquire-lock (lock &optional (wait t)) (sb-thread:grab-mutex lock :waitp wait))
(defun release-lock (lock) (sb-thread:release-mutex lock))

(defun make-thread (fn &key name)
  (unless (%threaded-p)
    (error "bordeaux-threads: this board has one thread; nothing may start another (~a)" name))
  ;; the media decoder gets core 3 to itself: the USB thread has core 1, the screen core 2
  (when (and (stringp name) (search "decode" name))
    (funcall (%kernel-fn "BT-PIN-NEXT") 3))
  (sb-thread:make-thread fn :name name))
(defun destroy-thread (thread)
  (error "bordeaux-threads: modus threads are not destroyed; tell yours to stop (~a)" thread))
(defun current-thread () sb-thread:*current-thread*)
(defun all-threads () (list sb-thread:*current-thread*))   ; the shim keeps no list we may read
(defun thread-alive-p (thread) (sb-thread:thread-alive-p thread))
(defun join-thread (thread) (sb-thread:join-thread thread :default nil))
(defun make-condition-variable (&key name) (sb-thread:make-waitqueue :name name))
(defun condition-wait (cv lock &key timeout) (sb-thread:condition-wait cv lock :timeout timeout))
(defun condition-notify (cv) (sb-thread:condition-notify cv))

;;; THE REST OF THE V1 SURFACE, and below it bordeaux-threads' APIv2 (BT2), which Lem and its
;;; libraries (lem-mailbox, bt-semaphore) are written against.  Both over the same SB-THREAD.
(defvar *default-special-bindings* nil
  "(SYMBOL . FORM) pairs a new thread binds, each to FORM's value evaluated in that thread.")
(defun thread-name (thread) (sb-thread:thread-name thread))
(defun interrupt-thread (thread fn) (sb-thread:interrupt-thread thread fn))
(defun condition-broadcast (cv) (sb-thread:condition-broadcast cv))
(defun make-semaphore (&key name (count 0)) (sb-thread:make-semaphore :name name :count count))
(defun signal-semaphore (sem &key (count 1)) (sb-thread:signal-semaphore sem count))
(defun wait-on-semaphore (sem &key timeout) (sb-thread:wait-on-semaphore sem :timeout timeout))
(define-condition timeout (serious-condition) ((length :initform nil :initarg :length)))
(defmacro with-timeout ((seconds) &body body)
  "BODY, without a deadline: nothing here can interrupt a running thread on a timer, so
   SECONDS is not enforced (and TIMEOUT never signalled)."
  `(progn ,seconds ,@body))

(defun %bound-thunk (fn bindings)
  (if bindings
      (lambda () (progv (mapcar #'car bindings) (mapcar (lambda (b) (eval (cdr b))) bindings)
                   (funcall fn)))
      fn))

(defpackage #:bordeaux-threads-2
  (:nicknames #:bt2)
  (:use #:cl)
  (:import-from #:bordeaux-threads #:*default-special-bindings* #:timeout #:with-timeout)
  (:export #:thread #:threadp #:make-thread #:current-thread #:all-threads #:thread-alive-p
           #:join-thread #:thread-name #:interrupt-thread #:destroy-thread #:thread-yield
           #:*default-special-bindings*
           #:lock #:lockp #:make-lock #:acquire-lock #:release-lock #:with-lock-held
           #:recursive-lock #:make-recursive-lock #:acquire-recursive-lock
           #:release-recursive-lock #:with-recursive-lock-held
           #:condition-variable #:make-condition-variable #:condition-wait #:condition-notify
           #:condition-broadcast
           #:semaphore #:make-semaphore #:signal-semaphore #:wait-on-semaphore
           #:timeout #:with-timeout))

(in-package #:bordeaux-threads-2)

(deftype thread () 'sb-thread:thread)
(deftype lock () 'sb-thread:mutex)
(deftype recursive-lock () 'sb-thread:mutex)
(deftype condition-variable () 'sb-thread:waitqueue)
(deftype semaphore () 'sb-thread:semaphore)
(defun threadp (x) (typep x 'sb-thread:thread))
(defun lockp (x) (typep x 'sb-thread:mutex))

(defun make-thread (fn &key name initial-bindings trap-conditions)
  (declare (ignore trap-conditions))
  (bordeaux-threads:make-thread
   (bordeaux-threads::%bound-thunk fn (append initial-bindings *default-special-bindings*))
   :name name))
(defun current-thread () (bordeaux-threads:current-thread))
(defun all-threads () (bordeaux-threads:all-threads))
(defun thread-alive-p (thread) (bordeaux-threads:thread-alive-p thread))
(defun join-thread (thread) (bordeaux-threads:join-thread thread))
(defun thread-name (thread) (sb-thread:thread-name thread))
(defun interrupt-thread (thread fn &rest args)
  (sb-thread:interrupt-thread thread (lambda () (apply fn args))))
(defun destroy-thread (thread) (bordeaux-threads:destroy-thread thread))
(defun thread-yield () (sb-thread:thread-yield))

(defun make-lock (&key name) (sb-thread:make-mutex :name name))
(defun make-recursive-lock (&key name) (sb-thread:make-mutex :name name))
(defun acquire-lock (lock &key (wait t) timeout)
  (declare (ignore timeout))
  (sb-thread:grab-mutex lock :waitp wait))
(defun release-lock (lock) (sb-thread:release-mutex lock))
(defun acquire-recursive-lock (lock &key (wait t) timeout) (acquire-lock lock :wait wait :timeout timeout))
(defun release-recursive-lock (lock) (sb-thread:release-mutex lock))
(defmacro with-lock-held ((lock &key timeout) &body body)
  (declare (ignore timeout))
  `(sb-thread:with-recursive-lock (,lock) ,@body))
(defmacro with-recursive-lock-held ((lock &key timeout) &body body)
  (declare (ignore timeout))
  `(sb-thread:with-recursive-lock (,lock) ,@body))

(defun make-condition-variable (&key name) (sb-thread:make-waitqueue :name name))
(defun condition-wait (cv lock &key timeout) (sb-thread:condition-wait cv lock :timeout timeout))
(defun condition-notify (cv) (sb-thread:condition-notify cv))
(defun condition-broadcast (cv) (sb-thread:condition-broadcast cv))

(defun make-semaphore (&key name (count 0)) (sb-thread:make-semaphore :name name :count count))
(defun signal-semaphore (sem &key (count 1)) (sb-thread:signal-semaphore sem count))
(defun wait-on-semaphore (sem &key timeout) (sb-thread:wait-on-semaphore sem :timeout timeout))
