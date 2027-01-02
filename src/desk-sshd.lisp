;;;; desk-sshd.lisp -- the desk reached over SSH, and brought another version of itself.
;;;;
;;;; SSH is conch's server on port 22, OFF unless the settings say :ssh :yes and give a key in
;;;; :ssh-keys ("ssh-ed25519 AAAA..." strings) -- or CONFIG.TXT's ssh = yes and ssh-key.  conch
;;;; takes ANY key when its list of keys is empty, so without a key nothing listens.  The host key
;;;; is made from the seed desk-ssh.lisp keeps, the same every start.  Forwarding is off.
;;;;     ssh desk                      a Lisp prompt
;;;;     ssh desk '(+ 1 2)'            one form, run on the desk's own thread
;;;;     ssh desk log                  the log so far
;;;;     ssh desk put efi|sum|core N   N bytes from standard input into the version not running
;;;;     ssh desk try                  check it, and start it at the next restart
;;;;     ssh desk restart
;;;;
;;;; The versions are the machine's: the PC's files on its card (pc-update.lisp), the PowerPC Mac's places on its
;;;; disk (modus scripts/ppcmac/ppcmac-slots.lisp).  Each has PC-SLOTS-FIND, PC-SLOT-TRY, %PCU-FILE, %PCU-WRITE,
;;;; %PCU-SIZE, %PCU-CHECK-START and -STEP, %PCU-WELL-P and %PCU-KEEP, and %T4H-LOG-TEXT.

(in-package :cl-user)

;;; ---- the SSH server --------------------------------------------------------------------------------------
(defvar *t4h* nil "The server's thread, :OFF, :FAILED or NIL (not looked at yet).")
(defvar *t4h-at* 0 "When the desk was first idle.")
(defvar *t4h-tried* 0 "The second (from *T4H-AT*) of the last try to start it.")
(defvar *t4h-port* 22)

(defun %t4h-wanted-p () (%t4h-yes-p :ssh "ssh"))
(defun %t4h-keys ()
  "The keys that may log in, 32 bytes each: those that can be read."
  (let ((v (%t4h-setting :ssh-keys "ssh-key")))
    (loop for line in (if (listp v) v (list v))
          for words = (and (stringp line) (%t4r-words line))
          for key = (and (cdr words) (string= (first words) "ssh-ed25519")
                         (ignore-errors (conch::parse-ed25519-blob (conch::base64-decode (second words)) "a key")))
          if (and key (= (length key) 32)) collect key
          else do (t4-log "ssh: a key that is not an ssh-ed25519 one is left out"))))
(defun %t4h-host-key ()
  "(SECRET PUBLIC), from the seed of the client's identity (desk-ssh.lisp), which lasts; not that identity itself."
  (let ((secret (subseq (natrium:sha512 (concatenate '(vector (unsigned-byte 8)) (map 'vector #'char-code "t420 ssh host key")
                                                     (first (kiln-desk-ssh::%identity))))
                        0 32)))
    (list secret (natrium:ed25519-public-key secret))))

(defun %t4h-say (chan fmt &rest args) (conch:chan-write chan (conch::string->utf8 (apply #'format nil fmt args))))
(defun %t4h-eval (text)
  "TEXT's form's value printed, or its error; second value the exit code."
  (handler-case (values (%t4h-desk (lambda () (let ((*package* (find-package :cl-user))) (prin1-to-string (eval (read-from-string text)))))) 0)
    (error (e) (values (format nil "error: ~A" e) 1))))

(defun %t4h-put (chan what bytes)
  "BYTES bytes from CHAN into file WHAT of the version not running."
  (let* ((file (%t4h-desk (lambda () (pc-slots-find) (%pcu-file what)))) (piece 131072)
         (buf (make-array piece :element-type '(unsigned-byte 8))) (at 0) (t0 (get-internal-real-time)))
    (when (or (< bytes 20) (> bytes (* 512 (third file)))) (error "~D bytes do not fit its place on the disk" bytes))
    (%t4h-desk (lambda () (when *pcu-writer* (error "that version is being written already")) (setq *pcu-writer* :ssh)))
    (unwind-protect
         (progn
           (%t4h-desk (lambda () (%pcu-size file 0)))          ; half a file is never a version
           (loop while (< at bytes)
                 do (let ((n (min piece (- bytes at))))
                      (conch::chan-read-into chan buf 0 n)
                      (let ((from at)) (%t4h-desk (lambda () (%pcu-write file from buf n))))
                      (incf at n)))
           (%t4h-desk (lambda () (%pcu-size file bytes))))
      (setq *pcu-writer* nil))
    (%t4h-say chan "~A: ~D bytes in ~D s~%" what bytes
              (round (- (get-internal-real-time) t0) internal-time-units-per-second))
    0))

(defun %t4h-try (chan)
  (%t4h-desk (lambda () (pc-slots-find) (%pcu-check-start)))
  (loop until (zerop (%t4h-desk #'%pcu-check-step)))
  (%t4h-desk #'pc-slot-try)
  (%t4h-say chan "read back and right: version ~D is tried at the next start~%" (- 3 (pc-slot-running)))
  0)

(defun %t4h-prompt (chan)
  "A Lisp prompt on CHAN's terminal: a line is a form."
  (%t4h-say chan "Modus desk.  A form a line; Ctrl-D ends.~C~C> " #\Return #\Newline)
  (let ((line nil))
    (loop
      (let ((b (handler-case (conch::chan-read-byte chan) (error () (return 0)))))
        (cond ((and (= b 4) (null line)) (return 0))
              ((= b 3) (setq line nil) (%t4h-say chan "~C~C> " #\Return #\Newline))
              ((member b '(8 127)) (when line (pop line) (%t4h-say chan "~C ~C" #\Backspace #\Backspace)))
              ((member b '(10 13))
               (let ((text (conch::utf8->string (coerce (reverse line) '(simple-array (unsigned-byte 8) (*))))))
                 (setq line nil)
                 (%t4h-say chan "~C~C" #\Return #\Newline)
                 (when (string-equal (string-trim " " text) "exit") (return 0))
                 (when (plusp (length (string-trim " " text)))
                   (%t4h-say chan "~A~C~C" (%t4h-eval text) #\Return #\Newline))
                 (%t4h-say chan "> ")))
              ((>= b 32) (push b line)
               (conch:chan-write chan (make-array 1 :element-type '(unsigned-byte 8) :initial-element b))))))))

(defvar *t4h-commands* nil "((NAME . FUNCTION of the channel and the words after it) ...): other files' commands.")
(defun %t4h-session (command chan)
  (handler-case
      (let* ((text (string-trim '(#\Space #\Newline #\Return) (or command ""))) (w (%t4r-words text '(#\Space))))
        (cond ((null w) (%t4h-prompt chan))
              ((string= (first w) "log") (%t4h-say chan "~A" (%t4h-desk '%t4h-log-text)) 0)
              ((and (string= (first w) "put") (= (length w) 3))
               (%t4h-put chan (or (cdr (assoc (second w) '(("efi" . :efi) ("sum" . :sum) ("core" . :core)) :test #'string=))
                                  (error "put efi, sum or core: what this desk starts from"))
                         (parse-integer (third w))))
              ((assoc (first w) *t4h-commands* :test #'string=)
               (apply (cdr (assoc (first w) *t4h-commands* :test #'string=)) chan (cdr w)))
              ((string= text "try") (%t4h-try chan))
              ((string= text "restart") (%t4h-say chan "restarting~%")
               (sb-thread:with-mutex ((%t4h-lock)) (push (list (lambda () (modus-int::%sleep-ms 300) (pc-restart)) nil nil nil) *t4h-jobs*)) 0)
              (t (multiple-value-bind (out code) (%t4h-eval text) (%t4h-say chan "~A~%" out) code))))
    (error (e) (ignore-errors (%t4h-say chan "error: ~A~%" e)) 1)))

(defun %t4h-serve-connections (host keys)
  "Connections taken for as long as the desk runs.  One that cannot be taken (gone before it was looked at, no
   thread free for it) is not the end of the server; after five of those in a row it listens anew."
  (loop
    (let ((listen (conch::tcp-listen *t4h-port*)) (bad 0))
      (loop while (< bad 5)
            do (let ((conn nil))
                 (handler-case
                     (progn
                       (setq conn (conch::accept-conn listen))
                       (let ((conn conn))
                         (sb-thread:make-thread
                          (lambda () (handler-case (conch::serve-connection conn (first host) (second host) :authorized-keys keys
                                                                            :handler '%t4h-session :allow-forwarding nil)
                                       (error (e) (t4-log "ssh: a connection ended: ~A" e))))
                          :name "ssh connection"))
                       (setq bad 0))
                   (error (e)
                     (incf bad)
                     (t4-log "ssh: a connection was not taken: ~A" e)
                     (when conn (ignore-errors (sb-bsd-sockets:socket-close (conch::ssh-conn-socket conn))))
                     (sleep 1)))))
      (ignore-errors (sb-bsd-sockets:socket-close listen))
      (sleep 5))))

(defun t4-ssh-tick ()
  "An idle hook: the server started once the desk has a network and its randomness; the desk's thread
   lent to it; a tried version kept."
  (%t4h-serve)
  (when (zerop *t4h-at*) (setq *t4h-at* (get-internal-real-time)))
  (let ((up (floor (- (get-internal-real-time) *t4h-at*) internal-time-units-per-second)))
    (when (and (> up 60) (not *pcu-kept*) (%pcu-well-p))
      (handler-case (%pcu-keep) (error (e) (t4-log "update: ~A" e))))
    ;; a server that ended (its port could not be had, say) is tried again a minute later
    (when (and (or (eq *t4h* :failed) (and (typep *t4h* 'sb-thread:thread) (not (sb-thread:thread-alive-p *t4h*))))
               (> (- up *t4h-tried*) 60))
      (setq *t4h* nil))
    (when (and (null *t4h*) (> up 5) (integerp (first *t4-ip*)))
      (setq *t4h-tried* up)
      (cond ((not (%t4h-wanted-p)) (setq *t4h* :off))
            ((< (t4-entropy-ready) 100))                ; asked again
            (t (handler-case
                   (let ((keys (%t4h-keys)))
                     (cond ((null keys) (setq *t4h* :off) (t4-log "ssh: on in the settings, but no key may log in: off"))
                           ((not (or (kiln-desk-ssh::%disk-seed) (t4-data-kept-p)))
                            (setq *t4h* :off) (t4-log "ssh: nothing here keeps a host key: off"))
                           (t (%t4h-lock)
                              (let ((host (%t4h-host-key)))
                                (setq *t4h* (sb-thread:make-thread (lambda () (handler-case (%t4h-serve-connections host keys)
                                                                                (error (e) (setq *t4h* :failed) (t4-log "ssh: ~A" e))))
                                                                   :name "ssh server")))
                              (t4-log "ssh: port ~D, ~D key~:P may log in" *t4h-port* (length keys)))))
                 (error (e) (setq *t4h* :failed) (t4-log "ssh: not started: ~A" e))))))))
