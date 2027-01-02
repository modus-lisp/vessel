;;;; desk-jobs.lisp -- what another thread has the desk's do, and the log and settings its services share.

(in-package :cl-user)

;;; ---- forms for the desk's thread ----------------------------------------------------------------------
;;; The disk's sector buffer, the screen and the desk's own state belong to the desk's thread.
(defvar *t4h-jobs* nil "(THUNK DONE VALUE ERROR) each, oldest last.")
(defvar *t4h-lock* nil "Theirs; made at the first of them, for a saved desk has none.")
(defvar *t4h-here-p* nil
  "True of the desk's own thread: a function of nothing, where the idle hooks run on another (the PowerPC Mac, whose
   desk calls %T4H-SERVE itself).  NIL where they are between its frames.")
(defun %t4h-lock () (or *t4h-lock* (setq *t4h-lock* (sb-thread:make-mutex :name "ssh jobs"))))

(defun %t4h-desk (thunk &optional seconds)
  "THUNK's value, run on the desk's thread; its error signalled here.  After SECONDS without an answer, if any, an error."
  (if (and *t4h-here-p* (funcall *t4h-here-p*))
      (funcall thunk)
      (let ((job (list thunk nil nil nil)) (lock (%t4h-lock))
            (end (and seconds (+ (get-internal-real-time) (* seconds internal-time-units-per-second)))))
        (sb-thread:with-mutex (lock) (push job *t4h-jobs*))
        (loop until (second job)
              do (modus-int::%sleep-ms 1)
                 (when (and end (> (get-internal-real-time) end) (not (second job)))
                   (sb-thread:with-mutex (lock) (setq *t4h-jobs* (remove job *t4h-jobs*)))
                   (error "the desk did not answer in ~D s" seconds)))
        (if (fourth job) (error "~A" (fourth job)) (third job)))))

(defun %t4h-serve ()
  "On the desk's thread: what was asked of it, for at most 40 ms."
  (when (and *t4h-jobs* (or (null *t4h-here-p*) (funcall *t4h-here-p*)))
    (let ((end (+ (get-internal-real-time) (floor internal-time-units-per-second 25))))
      (loop
        (let ((job (sb-thread:with-mutex ((%t4h-lock))
                     (let ((j (car (last *t4h-jobs*)))) (when j (setq *t4h-jobs* (butlast *t4h-jobs*))) j))))
          (unless job (return))
          (handler-case (setf (third job) (funcall (first job)))
            (error (e) (setf (fourth job) (or (ignore-errors (princ-to-string e)) "an error"))))
          (setf (second job) t)
          (when (> (get-internal-real-time) end) (return)))))))

(defun %t4h-setting (key name)
  "The settings' KEY, else CONFIG.TXT's NAME."
  (or (t4-setting key) (and (fboundp 'pc-config) (funcall 'pc-config name))))
(defun %t4h-yes-p (key name)
  (let ((v (%t4h-setting key name))) (or (eq v :yes) (and (stringp v) (string-equal v "yes")))))

;;; Here, and not with the SSH server that runs them: an image without one (kiln bootstrap) loads the files that add some.
(defvar *t4h-commands* nil
  "((NAME . FUNCTION of the channel and the words after it) ...): other files' commands over SSH (desk-sshd.lisp).")
