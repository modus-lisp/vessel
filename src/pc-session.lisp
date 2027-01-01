;;;; pc-session.lisp -- the desk's windows, kept as they are and opened again at the next start.
;;;;
;;;; A restart, asked for or not, should cost nobody their desk: which windows are open, where, and what their
;;;; applications want back -- Notes its text, Paint its strokes, a Terminal its lines and history (GLASS:KEEP-WITH,
;;;; glass.wm's WM-WINDOWS-KEPT).  They go to the data volume two seconds after the hand comes off the keys or the
;;;; mouse, every half minute while it does not, and once a minute for what changes by itself; only when they
;;;; differ from what is there.  What cannot come back does not: SSH connections and the programs of Linux and
;;;; Windows run in memory that is gone.
;;;;
;;;; /SESSION/WINDOWS1.LSP and WINDOWS2.LSP are written in turn, so one is whole whenever the power goes.
;;;; Windows that bring the desk down must not do so for ever: each start counts itself in the file until it has
;;;; run for a minute, and a third in a row opens the usual windows instead; the file is then LAST.LSP.  Starts
;;;; that try a new system do not count: if that is what is wrong, the next start is the old one's.
;;;;
;;;; With them, where the hand last left each application's window and at what size (glass.wm's WM-PLACES), open now
;;;; or not: the next one opens there.  These are kept whatever is chosen below.
;;;;
;;;; SETTING :session (the Updates window; settings.lisp; or CONFIG.TXT, session = off): :off keeps nothing.

(in-package :cl-user)

(defvar *ps-text* nil "What was last written, or read: the windows, printed.")
(defvar *ps-seq* 0)
(defvar *ps-seen* 0 "*KILN-INPUT-AT* as of the last save.")
(defvar *ps-at* 0 "When that was, internal real time.")
(defvar *ps-begun* nil "When the desk opened its windows, until a minute has passed.")
(defvar *ps-ms* 0 "What the last save took.")
(defparameter *ps-dir* "/SESSION/")
(defparameter *ps-not* '("Power" "Chat" "Fluid" "GPU Benchmark")
  "Not opened again: notices, and what sets the graphics card to work.")

(defun pc-session-p ()
  (and (t4-data-kept-p)
       (not (eq (or (t4-setting :session)
                    (let ((c (and (fboundp 'pc-config) (funcall 'pc-config "session")))) (and c (string-equal c "off") :off)))
                :off))))
(defun %ps-places (desk) (and (%wm-sym "WM-PLACES") (%wm-call "WM-PLACES" desk)))

(defun %ps-file (seq) (format nil "~AWINDOWS~D.LSP" *ps-dir* (+ 1 (mod seq 2))))
(defun %ps-print (x) (let ((*package* (find-package :keyword)) (*print-pretty* nil) (*print-length* nil) (*print-level* nil)) (prin1-to-string x)))
(defun %ps-read (file)
  (let ((x (ignore-errors (let ((text (t4-data-read-string file)) (*read-eval* nil) (*package* (find-package :cl-user)))
                            (and text (read-from-string text))))))
    (and (consp x) (eql (getf x :session) 1) (eq (getf x :end) t) (integerp (getf x :seq)) (listp (getf x :windows)) x)))
(defun %ps-newest ()
  (let ((a (%ps-read (%ps-file 0))) (b (%ps-read (%ps-file 1))))
    (cond ((null a) b) ((null b) a) ((> (getf a :seq) (getf b :seq)) a) (t b))))

(defun %ps-write (windows places tries)
  "WINDOWS and PLACES, printed.  Returns what they are together, to compare."
  (unless (t4-data-list *ps-dir*) (ignore-errors (t4-data-mkdir (string-right-trim "/" *ps-dir*))))
  (incf *ps-seq*)
  (t4-data-write (%ps-file *ps-seq*)
                 (format nil "(:session 1 :seq ~D :tries ~D :windows ~A :places ~A :end t)" *ps-seq* tries windows places))
  (when (fboundp 'pc-disk-sync) (funcall 'pc-disk-sync))
  (list windows places))

(defvar *ps-on-desk* nil
  "NIL where the idle hooks run on the desk's thread; else a function that has its argument called there and answers
   its value (NIL: it was not called).  Looking at the windows takes the desk some milliseconds; the disk, which can take
   half a second, is the caller's to wait for.")

(defun %ps-look ()
  "(WINDOWS PLACES) as they are, printed."
  (list (%ps-print (and (pc-session-p)
                        (remove-if (lambda (w) (member (getf w :app) *ps-not* :test #'equal))
                                   (%wm-call "WM-WINDOWS-KEPT" *kiln-desk*))))
        (%ps-print (%ps-places *kiln-desk*))))

(defun pc-session-save ()
  "The windows, on the disk, if they are not there as they are.  True if it wrote."
  (let ((now (get-internal-real-time)))
    (setq *ps-seen* *kiln-input-at* *ps-at* now)
    (when (and *kiln-desk* (%wm-desk-p *kiln-desk*) (%wm-sym "WM-WINDOWS-KEPT") (t4-data-kept-p))
      (let ((found (funcall (or *ps-on-desk* #'funcall) #'%ps-look)))
        (when (and found (not (equal found *ps-text*)))
          (setq *ps-text* (%ps-write (first found) (second found) 0)
                *ps-ms* (round (* 1000 (- (get-internal-real-time) now)) internal-time-units-per-second))
          t)))))

(defun pc-session-restore (desk)
  "*KILN-DESK-RESTORE*: the places of the last time, and its windows.  NIL when there are none to open."
  (setq *ps-begun* (get-internal-real-time) *ps-at* *ps-begun*)
  (when (and (%wm-desk-p desk) (%wm-sym "WM-WINDOWS-REOPEN") (t4-data-kept-p))
    (let* ((s (%ps-newest)) (tries (or (getf s :tries) 0)) (windows (and (pc-session-p) (getf s :windows))))
      (when s
        (setq *ps-seq* (getf s :seq))
        (when (%wm-sym "WM-SET-PLACES") (%wm-call "WM-SET-PLACES" desk (getf s :places)))
        (let ((text (%ps-print windows)) (places (%ps-print (%ps-places desk))))
          (cond ((null windows) nil)
                ((>= tries 2)
                 (t4-log "session: its ~D windows were not up for a minute twice: left closed (~ALAST.LSP)" (length windows) *ps-dir*)
                 (t4-data-write (concatenate 'string *ps-dir* "LAST.LSP") text)
                 (%ps-write "nil" places 0)
                 nil)
                ;; a new system's first minute has a way back of its own (pc-live-system.lisp), and no part in this count
                (t (%ps-write text places (if (and (boundp '*lvs-trial*) (symbol-value '*lvs-trial*)) tries (+ 1 tries)))
                   (let ((n (%wm-call "WM-WINDOWS-REOPEN" desk windows)))
                     (t4-log "session: ~D of ~D windows open again" n (length windows))
                     (plusp n)))))))))
(setq *kiln-desk-restore* 'pc-session-restore)

(defun pc-session-tick ()
  "An idle hook of the desk's."
  (let ((now (get-internal-real-time)) (s internal-time-units-per-second))
    (cond ((< (- now *ps-at*) (* 2 s)))
          ((and *ps-begun* (>= (- now *ps-begun*) (* 60 s)))
           (setq *ps-begun* nil *ps-text* nil)              ; they lasted: written again, with no tries counted
           (%ps-tick-save))
          ((/= *ps-seen* *kiln-input-at*)
           (when (or (> (- now *kiln-input-at*) (* 2 s)) (> (- now *ps-at*) (* 30 s))) (%ps-tick-save)))
          ((and (null *ps-begun*) (> (- now *ps-at*) (* 60 s))) (%ps-tick-save)))))
(defun %ps-tick-save ()
  (handler-case (pc-session-save) (error (e) (t4-log "session: not kept: ~A" e))))
(pushnew 'pc-session-tick *t4-idle-hooks*)
