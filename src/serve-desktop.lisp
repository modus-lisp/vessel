;;;; serve-desktop.lisp — kiln's desktop: glass's window manager (glass/wm) over RFB (blocks).
;;;;
;;;;   sbcl --control-stack-size 256 --dynamic-space-size 4096 --load vessel/src/serve-desktop.lisp
;;;;
;;;; This replaces glass's backend/inspect/serve-desktop.lisp, the McCLIM desktop's launcher,
;;;; which glass removed on 2026-11-25 (glass 0bfc8e8) when glass/wm replaced that desktop; the
;;;; McCLIM one lives on in glass-mcclim.  kiln's container entrypoint (`desktop') and vessel's
;;;; one.lisp (`web') both load this file.  It reads the same environment the old one did, so
;;;; nothing that starts a desktop had to change what it says:
;;;;
;;;;   GLASS_DISPLAY     N, X-style (default 1): VNC on 5900+N, sound on 5910+N, control on 4008+N
;;;;   GLASS_BIND        the interface the screen binds (default 127.0.0.1)
;;;;   GLASS_RFB_SOCKET  a socket file for the screen instead of a port: `auto' (or 1) for
;;;;                     glass's runtime directory, or an absolute path.  The sound, microphone
;;;;                     and admission sockets are its SOCKET-SIBLINGs, as before.
;;;;   GLASS_SIZE        WxH (default 1280x800)
;;;;   GLASS_APPS        windows to open at start, comma-separated menu labels: `Lisp',
;;;;                     `Terminal', `Files', ...  (`terminal' and `listener' as the McCLIM
;;;;                     desktop spelled them still work)
;;;;   ~/.glass-vnc-pass a VNC password, if present
;;;;   GLASS_NOSTR_SEC   (or NOSTR_SEC) this box's identity, for admission
;;;;
;;;; What the McCLIM launcher did that this does not: a wallpaper (glass/wm draws its own
;;;; background and SERVE-WM takes none).

(require :asdf)

;; Quicklisp, wherever it is -- and not at all when it is already here.  A core with the
;; systems already in it needs none of this; a source checkout needs it for chipz and jzon.
(let ((ql (find-if #'probe-file
                   (list #p"/opt/quicklisp/setup.lisp"
                         (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))))
  (when (and ql (not (find-package '#:quicklisp))) (load ql)))

;; glass/wm, VNC auth, every optional system the menu offers, and the control socket:
;; wm-desktop.lisp, which kiln local's boot file loads as well, so the two cannot drift.
(load (merge-pathnames "wm-desktop.lisp" (or *load-truename* *default-pathname-defaults*)))

(defparameter *display*
  (or (ignore-errors (parse-integer (or (sb-ext:posix-getenv "GLASS_DISPLAY") "1"))) 1))
(defparameter *vnc-port* (+ 5900 *display*))
(defparameter *audio-port* (+ 5910 *display*))
(defparameter *control-port* (+ 4008 *display*))

;; ONLY IF NOBODY HAS NAMED IT.  A launcher that gave this session an identity also gave it
;; a name (kiln does: three words read off its own pubkey), and this file loading afterwards
;; must not paint over it.  "glass" is the placeholder GLASS:*DESKTOP-NAME* starts as.
(when (or (null glass:*desktop-name*)
          (string= glass:*desktop-name* "glass"))
  (setf glass:*desktop-name* (format nil "modus-lisp :: glass desktop :~d" *display*)))

(defvar *bind-address* (or (sb-ext:posix-getenv "GLASS_BIND") "127.0.0.1"))

(defvar *rfb-socket*
  (let ((v (sb-ext:posix-getenv "GLASS_RFB_SOCKET")))
    (cond ((or (null v) (string= v "") (string= v "0")) nil)
          ((or (string= v "auto") (string= v "1"))
           (glass:socket-path (format nil "seat-~d.rfb" *display*)))
          (t v))))

(defvar *size*
  (let* ((v (or (sb-ext:posix-getenv "GLASS_SIZE") ""))
         (x (position #\x v :test #'char-equal))
         (w (and x (ignore-errors (parse-integer v :end x))))
         (h (and x (ignore-errors (parse-integer v :start (1+ x))))))
    (if (and w h (plusp w) (plusp h)) (list w h) (list 1280 800))))

;;; ---- start ------------------------------------------------------------------------------------

(let ((pwfile (merge-pathnames ".glass-vnc-pass" (user-homedir-pathname))))
  (when (probe-file pwfile)
    (let ((pw (string-trim '(#\Space #\Tab #\Newline #\Return)
                           (with-open-file (in pwfile) (or (read-line in nil "") "")))))
      (when (plusp (length pw)) (setf glass:*vnc-password* pw)))))

(let* ((apps (glass.wm:wm-available-apps))
       (open (kiln-wm-labels (sb-ext:posix-getenv "GLASS_APPS") apps))
       (sound (let ((s (find-symbol "AUDIO-OUT-OPEN" "GLASS.WM"))) (and s (fboundp s))))
       (audio (cond ((not sound) '())
                    (*rfb-socket* (list :audio-path (glass:socket-sibling *rfb-socket* "audio")))
                    (t (list :audio-port *audio-port*)))))
  (kiln-start-control-socket :port *control-port*)
  ;; The way back IN: the peer's microphone, on its own sibling socket, as the McCLIM
  ;; desktop had it.  Found by name: a build without :glass/mic-stream still starts.
  (let ((start (find-symbol "START-SESSION-MIC" :glass)))
    (when (and start (fboundp start))
      (handler-case
          (if *rfb-socket*
              (funcall start :path (glass:socket-sibling *rfb-socket* "mic"))
              (funcall start :port (glass:seat-mic-port *vnc-port*) :address "127.0.0.1"))
        (serious-condition (e)
          (format *error-output* "~&@@ microphone not listening: ~a~%" e)))))
  ;; The voice, if :glass/speech loaded and one is on this box.  GLASS_VOICE still wins.
  (let ((var (find-symbol "*SPEECH-VOICE*" :glass))
        (here "/mnt/lisp/chord/export/en_US-lessac-medium.graph"))
    (when (and var (boundp var) (null (symbol-value var)) (probe-file here))
      (setf (symbol-value var) here)))
  ;; ADMISSION, when this desktop has an identity of its own: the allowlist, the enrolment
  ;; store and the login tokens live in the desktop, on the same key the gateway runs on.
  ;; *BOX-SECRET* is a DEFVAR read when :glass/nostr loaded -- at image-build time, in a core,
  ;; where there was no identity -- so the launcher, which knows, sets it.
  (let ((start (find-symbol "START-SESSION-NOSTR" :glass))
        (secvar (find-symbol "*BOX-SECRET*" :glass))
        (key (or (sb-ext:posix-getenv "GLASS_NOSTR_SEC") (sb-ext:posix-getenv "NOSTR_SEC"))))
    (when (and start (fboundp start) key (plusp (length key)))
      (when secvar (setf (symbol-value secvar) key))
      (handler-case
          (funcall start :path (and *rfb-socket* (glass:socket-sibling *rfb-socket* "admit")))
        (serious-condition (e)
          (format *error-output* "~&@@ admission failed to start: ~a~%" e)))))
  ;; THE ADDRESS IT ACTUALLY BINDS, not a literal.
  (if *rfb-socket*
      (format *error-output* "~&@@ glass desktop :~d serving on ~a (~dx~d, glass/wm)~%"
              *display* *rfb-socket* (first *size*) (second *size*))
      (format *error-output* "~&@@ glass desktop :~d serving on ~a:~d (~dx~d, glass/wm)~%"
              *display* *bind-address* *vnc-port* (first *size*) (second *size*)))
  (when (and (null *rfb-socket*) (string= *bind-address* "0.0.0.0"))
    (format *error-output* "@@ WARNING: bound to every interface (GLASS_BIND) — ~
                            ~:[NO PASSWORD IS SET~;a password is set~]~%"
            glass:*vnc-password*))
  (format *error-output* "@@ control socket on 127.0.0.1:~d, session audio ~:[off (no glass/wm-sound)~;on ~:*~a~]~%"
          *control-port*
          (cond ((not sound) nil)
                (*rfb-socket* (glass:socket-sibling *rfb-socket* "audio"))
                (t (format nil "~a:~d" *bind-address* *audio-port*))))
  (format *error-output* "@@ VNC auth: ~:[OPEN — any password accepted~;REQUIRED — ~:*~d-char password loaded~]~%"
          (and glass:*vnc-password* (length glass:*vnc-password*)))
  (format *error-output* "@@ menu: ~{~a~^, ~}~@[; opening ~{~a~^, ~}~]~%" (mapcar #'first apps) open)
  (finish-output *error-output*)
  (apply #'glass.wm:serve-wm *vnc-port*
         :width (first *size*) :height (second *size*)
         :apps apps :open open :address *bind-address*
         (append (and *rfb-socket* (list :rfb-path *rfb-socket*)) audio)))
