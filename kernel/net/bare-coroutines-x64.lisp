;;;; bare-coroutines-x64.lisp - COROUTINES on bare x86-64 (MODUS_X64_THREADS=1): several
;;;; stacks, the main thread's core and heap, an explicit transfer between them.  The API
;;;; and the semantics are hosted x86-64's (modus net/hosted-coroutines.lisp,
;;;; docs/coroutines.md): COROUTINES-START, COROUTINE-CREATE, COROUTINE-TRANSFER,
;;;; COROUTINE-CURRENT, COROUTINE-DONE-P.  Linked after bare-threads-x64.lisp.
;;;;
;;;; THE SHAPE.  A coroutine is a thread SLOT that the scheduler never runs: a RECORD
;;;; from the same pool (%BT-FREE-SLOT, %BT-GROW), with its stack, window (FS), handler
;;;; frames and binding stack, in run state 5 (%BT-READY-P answers NIL, %BT-FREE-SLOT
;;;; passes it by).  Only the main thread makes and enters coroutines; id 0 is the main
;;;; computation, any other id is its record's number.
;;;;
;;;; RECORD 0 IS WHICHEVER COMPUTATION OF MAIN'S IS RUNNING.  The scheduler and the
;;;; preempt stub know main as record 0: a slot that blocks switches to it, main's waits
;;;; run slots from it.  So a transfer does not make the target's record the running one;
;;;; it points record 0's stack words (+0x70 saved SP, +0x78 stack top) and window delta
;;;; (+0x38) at the target, and parks the computation it leaves in THAT computation's own
;;;; record.  Main's base computation parks in record 1 (unused on one core).  The
;;;; collector then needs nothing new: a parked computation is a SAFE record with its SP
;;;; published, scanned like a switched-out slot (translate-x64 EMIT-X64-STW-EXTRA-ROOTS),
;;;; and the running one is record 0, scanned as the collector's own stack or as main.
;;;;
;;;; THE TRANSFER is the threads' SWITCH stub with FROM = the leaving computation's record
;;;; and TO = record 0 (already describing the target): SP published, SAFE, FS from
;;;; record 0's +0x38, GS main's per-CPU block, the target's registers popped.  Between
;;;; re-pointing record 0 and the switch nothing allocates and main is never preempted, so
;;;; no collection sees the half-made state.  A coroutine's first entry is the frame
;;;; %BT-PREPARE-RECORD builds, returning into %CO-ENTRY.
;;;;
;;;; A coroutine runs with main's per-CPU block: it IS the main thread to everything
;;;; else (PERCPU-REF 16 = 0), so its waits run the ready slots as main's do, and it is
;;;; never preempted.

(defvar *co-up* nil)
(defvar *co-cur* 0 "The running computation: 0 (main's own) or a coroutine's record.")
(defvar *co-fns* nil "Record -> the function its coroutine runs (one argument).")
(defvar *co-state* nil "Record -> 0 none, 1 made, 2 ran, 3 done.")
(defvar *co-resumer* nil "Record -> the computation that last transferred to it.")
(defvar *co-value* nil "The value in flight across a transfer.")
(defvar *co-reap* -1 "A finished coroutine's record, freed by whoever runs next.")

(defun %co-base-rec () 1)                    ; where main's own computation parks
(defun %co-rec-of (id) (if (zerop id) (%co-base-rec) id))

(defun coroutines-started-p () *co-up*)

(defun coroutine-stack-bytes ()
  "Bytes of stack a new coroutine gets: a slot's (1 MB in the first block, about 2.8 MB
   in one %BT-GROW adds).  Fixed on bare metal."
  #x100000)

(defun set-coroutine-stack-bytes (bytes)
  (declare (ignore bytes))
  (error "set-coroutine-stack-bytes: a bare coroutine's stack is its thread slot's."))

(defun coroutines-start ()
  "Bring coroutines up on the main thread: the thread layer on, and record 1 made the
   place main's own computation parks.  Returns T or signals."
  (when *co-up* (return-from coroutines-start t))
  (when (and (%bt-up-p) (not (zerop (percpu-ref 16))))   ; GS is the layer's once it is up
    (error "coroutines-start: call it on the main thread."))
  (when (zerop (%bt-init)) (error "coroutines-start: the thread layer could not start."))
  (let ((r0 (%bt-rec 0)) (rb (%bt-rec (%co-base-rec))))
    (dotimes (k 16) (%gc-write64 (+ rb (* k 8)) 0))
    (%gc-write64 (+ rb #x38) (%gc-read64 (+ r0 #x38)))
    (%gc-write64 (+ rb #x40) (%gc-read64 (+ r0 #x40)))
    (%gc-write64 (+ rb #x48) (%gc-read64 (+ r0 #x48)))
    (%gc-write64 (+ rb #x78) (%gc-read64 (+ r0 #x78)))
    (setf (mem-ref (+ rb #x60) :u32) 5))
  (setq *co-fns* (make-array (%bt-max-recs) :initial-element nil)
        *co-state* (make-array (%bt-max-recs) :initial-element 0)
        *co-resumer* (make-array (%bt-max-recs) :initial-element 0)
        *co-cur* 0
        *co-reap* -1)
  (setf (svref *co-state* 0) 2)
  (setq *co-up* t))

(defun coroutine-current () (if *co-up* *co-cur* 0))

(defun coroutine-done-p (id)
  (and *co-up* (> id 0) (< id (%bt-max-recs)) (= (svref *co-state* id) 3)))

(defun coroutine-create (fn)
  "A new coroutine that will run FN, a function of one argument: the value of the first
   transfer to it.  Returns its id.  It does not run until COROUTINE-TRANSFER enters it."
  (unless *co-up* (coroutines-start))
  (unless (zerop (percpu-ref 16)) (error "coroutine-create: only on the main thread."))
  (%co-reap)
  (let ((lk (%bt-spawn-lock)))
    (loop (when (zerop (xchg-mem lk 1)) (return nil)) (bt-yield))
    (let ((i (let ((f (%bt-free-slot))) (if (< f 0) (%bt-grow) f))))
      (when (< i 0)
        (%mutex-unlock lk)
        (error "coroutine-create: every thread record is in use."))
      (setf (svref *co-fns* i) fn)
      (setf (svref *co-state* i) 1)
      ;; parked from birth: SAFE, its SP the first-entry frame, which returns into
      ;; %CO-ENTRY; never picked by the scheduler
      (let ((rec (%bt-prepare-record i 0 (%bt-entry '%co-entry))))
        (setf (mem-ref (+ rec #x60) :u32) 5))
      (%mutex-unlock lk)
      i)))

(defun %co-reap ()
  "Free the record of the coroutine that finished last: not scanned, free for a thread
   or a coroutine.  Called by whatever runs after it."
  (let ((r *co-reap*))
    (when (>= r 0)
      (setq *co-reap* -1)
      (let ((rec (%bt-rec r)))
        (%gc-write64 (+ rec #x68) 0)
        (mfence)
        (setf (mem-ref (+ rec #x60) :u32) 0)))))

(defun %bco-switch (from to)
  "(Not %CO-SWITCH: that name is the PPC Mac's compiler intrinsic, a no-op returning 0 on
   x64.)  Leave computation FROM for computation TO (ids).  Returns when something transfers
   back to FROM.  Nothing here allocates."
  (let* ((r0 (%bt-rec 0))
         (rt (%bt-rec (%co-rec-of to)))
         (top (%gc-read64 (+ rt #x78))))
    ;; record 0 becomes TO; TO's own record stops being scanned (record 0 is it now)
    (%gc-write64 (+ r0 #x70) (%gc-read64 (+ rt #x70)))
    (%gc-write64 (+ r0 #x38) (%gc-read64 (+ rt #x38)))
    (%gc-write64 (+ r0 #x78) top)
    (%gc-meta-write (+ (%gc-region-0) #x18) top (%gc-meta-scale))
    (%gc-write64 (+ rt #x68) 0)
    (setq *co-cur* to)
    (let ((d (+ (%bt-stub) #x800)))
      (%gc-write64 d (%bt-rec (%co-rec-of from)))
      (%gc-write64 (+ d 8) r0)
      (%gc-write64 (+ d 16) (%bt-percpu 0))
      (%jit-call (%bt-stub)))
    0))

(defun coroutine-transfer (id value)
  "Suspend the running computation and run coroutine ID (0: main's own), handing it
   VALUE: its first argument if it has not run yet, else what its own last
   COROUTINE-TRANSFER returns.  Returns the value the next transfer back hands over."
  (unless *co-up* (error "coroutine-transfer: coroutines are not started."))
  (unless (zerop (percpu-ref 16)) (error "coroutine-transfer: only on the main thread."))
  (let ((from *co-cur*))
    (cond ((eql id from) value)
          ((not (and (integerp id) (>= id 0) (< id (%bt-max-recs))
                     (or (zerop id) (member (svref *co-state* id) '(1 2)))))
           (error "coroutine-transfer: there is no live coroutine ~D." id))
          (t
           (setq *co-value* value)
           (setf (svref *co-resumer* id) from)
           (%bco-switch from id)
           (%co-reap)
           (let ((v *co-value*)) (setq *co-value* nil) v)))))

(defun %co-entry ()
  "Where every coroutine starts, on its own stack, by the switch's RET: its function on
   the first value, inside its own computation state.  When the function returns, the
   coroutine is done and its value goes to whoever last resumed it."
  (%co-reap)
  (let* ((id *co-cur*) (first *co-value*) (result nil))
    (setf (svref *co-state* id) 2)
    (setq *co-value* nil)
    (%with-computation-state ((* (+ id 80) 1099511627776))
      (handler-case (setq result (funcall (svref *co-fns* id) first))
        (serious-condition (e)
          (format t "~&modus: coroutine ~D ended with an unhandled error: ~A~%" id e)
          (setq result nil))))
    (setf (svref *co-fns* id) nil)
    (setf (svref *co-state* id) 3)
    (let ((to (svref *co-resumer* id)))
      (when (and (> to 0) (/= (svref *co-state* to) 2)) (setq to 0))
      (setq *co-value* result)
      ;; whoever runs next frees this record (it is still this stack's until the switch)
      (setq *co-reap* id)
      (%bco-switch id to)
      ;; nothing transfers to a done coroutine
      (loop (%bco-switch id 0)))))
