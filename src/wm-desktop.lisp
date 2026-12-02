;;;; wm-desktop.lisp — what every kiln desktop on glass's window manager (glass/wm) shares.
;;;;
;;;; Two launchers start one: serve-desktop.lisp (kiln bundle's kiln-run, and anything that
;;;; starts a desktop from the environment) and the boot file `kiln local' generates.  They differ in what they were asked for; they
;;;; must not differ in what the systems, the control socket or a window's name mean.  So those
;;;; live here, once:
;;;;
;;;;   (kiln-wm-load)                     glass/wm and the optional systems the menu offers --
;;;;                                      done when this file loads, since what follows names
;;;;                                      GLASS symbols and could not be READ without them
;;;;   (kiln-wm-labels "terminal,Files")  GLASS_APPS / --apps -> the menu labels to open
;;;;   (kiln-start-control-socket ...)    the control wire: eval in GLASS.WM
;;;;
;;;; In CL-USER with a KILN- prefix, as the rest of vessel's launch files are.

(in-package :cl-user)

(defparameter *kiln-wm-optional-systems*
  '(:glass/wm-sound                  ; the session's sound, on AUDIO-PORT
    :glass/mic-stream                ; a peer's microphone, inbound
    :glass/speech                    ; the voice, via chord
    :glass/nostr                     ; admission and enrolment
    :glass/voice-apps                ; Speak and Listen
    :glass/mixer-desk                ; Mixer
    :glass/remote-webrtc             ; Remote
    :warren                          ; Files
    :loom/glass                      ; Browser
    :spool/desk)                     ; Podcasts
  "Each optional: a desktop without one is still a desktop, and the menu offers what loaded
   (glass.wm's *WM-OPTIONAL-APPS*).")

(defun kiln-wm-load ()
  "Load glass/wm and VNC auth (required), and *KILN-WM-OPTIONAL-SYSTEMS* (each if it will).
   In a core that has them all this is a lookup, not a build."
  (handler-bind ((warning #'muffle-warning))
    (let ((*standard-output* (make-broadcast-stream)))
      (asdf:load-system :glass/wm)
      (asdf:load-system :glass/vncauth)           ; VNC passwords: DES via seal
      (dolist (sys *kiln-wm-optional-systems*)
        (ignore-errors (asdf:load-system sys))))))

;; NOW, before anything below is read: KILN-START-CONTROL-SOCKET says GLASS:OPEN-LISTENER, and
;; the reader needs the package to exist to read that.
(kiln-wm-load)

(defun kiln-split-commas (string)
  (loop with start = 0
        for comma = (position #\, string :start start)
        for word = (string-trim " " (subseq string start comma))
        when (plusp (length word)) collect word
        while comma do (setf start (1+ comma))))

(defun kiln-wm-labels (names &optional (apps (funcall (find-symbol "WM-AVAILABLE-APPS" "GLASS.WM"))))
  "NAMES, a comma-separated string (GLASS_APPS, --apps), as the menu labels of APPS to open at
   start.  The McCLIM desktop's spellings map to their glass windows: `terminal' to Terminal and
   anything naming a listener (`clim-listener::listener') to Lisp.  Anything else is matched
   against the labels ignoring case, and named on stderr if nothing matches."
  (loop for name in (kiln-split-commas (or names ""))
        for want = (cond ((string-equal name "terminal") "Terminal")
                         ((search "listener" name :test #'char-equal) "Lisp")
                         (t name))
        for app = (find want apps :key #'first :test #'string-equal)
        if app collect (first app)
        else do (format *error-output* "~&kiln: no window called ~s on the menu~%" name)))

;;; ---- the control socket ----------------------------------------------------------------------
;;; A read-eval-print wire onto this image: one form per connection, evaluated in GLASS.WM, its
;;; printed value written back with a newline.  Moved from the McCLIM desktop's
;;; backend/control.lisp (now glass-mcclim/src/control.lisp), whose rules it keeps: every
;;; failure answers -- a form that will not READ comes back as `ERROR: unreadable form: ...' and
;;; one that will not EVAL as `ERROR: ...' -- and what the form prints comes back before its
;;; value.  This is an unauthenticated EVAL: a TCP port binds 127.0.0.1 only, and a socket file
;;; is 0600.  The window manager's state is its compositor thread's own, so a form that wants it
;;; asks through GLASS.WM:WM-SESSION-CALL:
;;;
;;;   echo '(wm-session-call nil (lambda (wm) (mapcar (function surf-title) (wm-surfaces wm))))' \
;;;     | nc -U ~/.glass/run/kiln-1.control

(defun kiln-control-answer (stream)
  "Read ONE form from STREAM, evaluate it in GLASS.WM, and return what to say back, or NIL if
   the stream held nothing at all."
  (let ((*package* (or (find-package "GLASS.WM") *package*)))
    (multiple-value-bind (form read-error)
        (handler-case (values (read stream nil nil) nil)
          (error (e) (values nil e)))
      (cond (read-error (format nil "ERROR: unreadable form: ~a" read-error))
            ((null form) nil)
            (t
             (let ((printed (make-string-output-stream)))
               (handler-case
                   (let* ((value (let ((*standard-output* printed)) (eval form)))
                          (text (get-output-stream-string printed))
                          (shown (princ-to-string value)))
                     (if (plusp (length text))
                         (format nil "~a~:[~;~%~]~a" text
                                 (char/= (char text (1- (length text))) #\Newline)
                                 shown)
                         shown))
                 (error (e)
                   (let ((text (get-output-stream-string printed)))
                     (format nil "~@[~a~%~]ERROR: ~a" (and (plusp (length text)) text) e))))))))))

(defun kiln-start-control-socket (&key port path (name "kiln-control"))
  "Serve KILN-CONTROL-ANSWER on PATH (a UNIX socket) or on PORT (TCP, 127.0.0.1 only).
   Returns the thread and the listener."
  (let ((listen (if path
                    (glass:open-listener :unix :path path)
                    (glass:open-listener :tcp :port port :address "127.0.0.1"))))
    (values
     (sb-thread:make-thread
      (lambda ()
        (loop
          (handler-case
              (let ((s (glass:accept-stream listen :element-type 'character :buffering :full)))
                (when s
                  (unwind-protect
                       (let ((answer (kiln-control-answer s)))
                         (when answer
                           (write-string answer s) (terpri s) (force-output s)))
                    (ignore-errors (close s)))))
            ;; a dead connection is not an event, and nothing here may end this thread
            (error () nil))))
      :name name)
     listen)))
