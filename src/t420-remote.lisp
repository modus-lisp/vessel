;;;; t420-remote.lisp -- remote access to this desk: whether it is on, for whom, and by what way.
;;;;
;;;; The way in is the nostr gateway (t420-gateway.lisp), where the build has it.  Nothing listens
;;;; on the network: the desk connects out to relays, and answers an offer only from its owner or
;;;; from a browser its owner let in.  This file decides when that runs.
;;;;
;;;; ON AN IMAGE FOR ANYBODY'S MACHINE IT IS OFF (kiln t420 --public: *T4-REMOTE-DEFAULT* NIL), and
;;;; only the person at the machine, or whoever wrote the card, turns it on.  It then needs, and
;;;; none of these is chosen for them:
;;;;   an owner       who may connect, and is sent the link
;;;;   relays         the servers the two ends find each other through; they learn that this desk
;;;;                  exists and when it is on, not what is said
;;;;   a page         the web client the link opens
;;;;   randomness     for the desk's own key (t420-entropy.lisp T4-ENTROPY-READY)
;;;; and can have
;;;;   a TURN server  which carries the traffic (it stays encrypted end to end) where the two ends
;;;;                  cannot reach each other: a phone on a mobile network, mostly.  Its user and
;;;;                  password go in the link, so whoever the link reaches can use the server.  It
;;;;                  also tells the desk its own public address; with none named, an image for
;;;;                  anybody's machine asks nobody
;;;;
;;;; WHERE THE SETTINGS ARE.  What the Settings window's Remote tab was told counts first.  It is
;;;; written to the data volume (t420-data.lisp) where there is one, and lasts until the next start
;;;; where there is none.  At a start CONFIG.TXT on the card counts before the data volume, so
;;;; taking a line out of it, or writing "remote-access = no", is always enough:
;;;;   remote-access = yes           yes or no
;;;;   remote-owner = name@domain    an npub, a hex key or a NIP-05 name
;;;;   remote-relays = wss://... wss://...
;;;;   remote-page = https://...
;;;;   remote-turn = turn:host:port user password

(in-package :cl-user)

(defvar *t4-remote-default* t
  "Whether access is on where nothing says: the rig's desk has an owner only because somebody put
   one on its data volume.  NIL in an image for other people's machines.")
(defvar *t4r-later* nil "(internal-real-time . function) the gateway is to call then, or NIL.")
(defvar *t4r-told* nil "What the Remote tab was told since the start, a plist.")

(defun %t4r-words (s &optional (between '(#\Space #\Tab #\Newline #\Return #\,)))
  "S's words, which spaces or commas part."
  (let ((out nil) (a 0) (n (length s)))
    (loop
      (let* ((b (or (position-if-not (lambda (c) (find c between)) s :start (min a n)) n))
             (e (or (position-if (lambda (c) (find c between)) s :start b) n)))
        (when (= b n) (return (nreverse out)))
        (push (subseq s b e) out)
        (setq a e)))))

(defun %t4r-starts (prefix s)
  (and (stringp s) (> (length s) (length prefix)) (string-equal prefix s :end2 (length prefix))))

(defun %t4r-parse (key text)
  "TEXT as setting KEY, or (values NIL why)."
  (case key
    (:remote (cond ((string-equal text "yes") :yes) ((string-equal text "no") :no)
                   (t (values nil "yes or no"))))
    (:relays (let ((l (%t4r-words text)))
               (cond ((null l) (values nil "nothing typed"))
                     ((notevery (lambda (r) (%t4r-starts "wss://" r)) l) (values nil "a relay begins with wss://"))
                     (t l))))
    (:page (if (and (%t4r-starts "https://" text) (null (position #\Space text)) (null (position #\# text)))
               (if (char= (char text (- (length text) 1)) #\/) text (concatenate 'string text "/"))
               (values nil "a page begins with https://")))
    (:turn (%t4r-parse-turn text))
    (t (if (plusp (length text)) text (values nil "nothing typed")))))

(defun %t4r-parse-turn (text)
  "TEXT as \"turn:host:port user password\", :NONE for nothing or \"none\", or (values NIL why)."
  (let* ((w (%t4r-words text '(#\Space #\Tab #\Newline #\Return))) (n (length w)) ; a password can have a comma
         (s (cond ((zerop n) nil) ((%t4r-starts "turn:" (first w)) (subseq (first w) 5)) (t (first w))))
         (c (and s (position #\: s))) (off (and (= n 1) (member s '("none" "off" "no") :test #'string-equal))))
    (cond ((or (zerop n) off) :none)
          ((/= n 3) (values nil "a server, a user and a password, with spaces between"))
          ((or (%t4r-starts "turns:" s) (find #\? s)) (values nil "only plain turn:host:port, over UDP"))
          ;; (a sentence of four words is no server)
          ((not (find-if (lambda (ch) (find ch ".:")) s)) (values nil "the server is host:port"))
          ((and c (not (let ((p (ignore-errors (parse-integer s :start (+ c 1)))))
                         (and p (< 0 p 65536)))))
           (values nil "the server is host:port"))
          (t (format nil "turn:~A~:[:3478~;~] ~A ~A" s c (second w) (third w))))))

(defun t4-remote-turn-shown (turn)
  "The setting TURN with its password as dots: for a screen."
  (let ((w (%t4r-words turn '(#\Space))))
    (if (third w) (format nil "~A ~A ~A" (first w) (second w) (make-string 8 :initial-element #\*)) turn)))

(defparameter *t4r-names* '((:remote . "remote-access") (:owner . "remote-owner")
                            (:relays . "remote-relays") (:page . "remote-page")
                            (:turn . "remote-turn"))
  "The settings' names in CONFIG.TXT.")

(defun %t4r-config (key)
  (let* ((name (cdr (assoc key *t4r-names*)))
         (v (and name (fboundp 'pc-config) (funcall 'pc-config name))))
    (and v (values (%t4r-parse key v)))))

(defun t4-remote-setting (key)
  "Setting KEY -- :REMOTE (:YES, :NO), :OWNER, :RELAYS (a list), :PAGE, :TURN -- or NIL."
  (let ((v (or (getf *t4r-told* key) (%t4r-config key) (t4-setting key))))
    (if (eq v :none) nil v)))

(defun t4-remote-wanted-p ()
  (let ((v (t4-remote-setting :remote))) (if v (eq v :yes) *t4-remote-default*)))

(defun t4-remote-needs ()
  "What is still missing before access can start, as strings; NIL when it can."
  (let ((ready (t4-entropy-ready)))
    (append (unless (t4-remote-setting :owner) (list "an owner"))
            ;; (the rig's desk has glass's own relays and page when its volume names none)
            (unless (or *t4-remote-default* (t4-remote-setting :relays)) (list "a relay"))
            (unless (or *t4-remote-default* (t4-remote-setting :page)) (list "the page"))
            (when (< ready 100)
              (list (format nil "randomness: move the pointer (~D%)" ready))))))

(defun %t4r-gateway-var (name) (let ((p (find-package "T420-GATEWAY"))) (and p (find-symbol name p))))

(defun %t4r-restart ()
  "Make the gateway follow the settings as they are now: stopped, and started if access is on."
  (setq *t4-remote-on* (t4-remote-wanted-p))
  (let ((state (%t4r-gateway-var "*STATE*")) (at (%t4r-gateway-var "*FIRST-TICK-AT*"))
        (stop (%t4r-gateway-var "STOP")))
    (when state
      (when (and stop (fboundp stop)) (funcall stop))
      (when *t4-remote-on* (setf (symbol-value at) nil (symbol-value state) :waiting)))))

(defun t4-remote-boot ()
  "At the desk's start, the card's and the data volume's settings there to read."
  (setq *t4r-told* nil *t4-remote-on* (t4-remote-wanted-p))
  (t4-log "kiln t420: remote access ~:[off~;on~]" *t4-remote-on*))

(defun %t4r-keep (key value)
  "Remember KEY as VALUE.  :VOLUME when the data volume has it, :UNTIL-RESTART when nothing could."
  (setf (getf *t4r-told* key) value)
  (if (and (t4-data-kept-p)
           (ignore-errors
            (let ((settings (copy-list (t4-settings))))
              (setf (getf settings key) value)
              (t4-data-write *t4-data-settings*
                             (let ((*package* (find-package :keyword))) (prin1-to-string settings)))
              t)))
      :volume
      :until-restart))

(defun %t4r-owner-from-nsec (text)
  "The npub of the nsec TEXT.  The secret's bytes are zeroed before this returns; only the public
   key leaves.  An owner is a public key, and a box holding someone's secret would be a box that
   could sign as them."
  (let ((sk (funcall (find-symbol "NSEC-DECODE" "CL-NOSTR.BECH32") text)))
    (unwind-protect
         (funcall (find-symbol "NPUB-ENCODE" "CL-NOSTR.BECH32")
                  (funcall (find-symbol "PUBLIC-KEY-OF-SECRET" "CL-NOSTR.KEYS") sk))
      (when (vectorp sk) (fill sk 0)))))

(defun %t4r-check-owner (text)
  "TEXT -- an npub, 64 hex, a NIP-05 name, or an nsec -- as an owner to keep, or (values NIL why).
   An nsec is kept only as its npub; a NIP-05 name is resolved, which needs the network."
  (let ((owner (if (%t4r-starts "nsec" text) (ignore-errors (%t4r-owner-from-nsec text)) text)))
    (cond ((null owner) (values nil "not a valid nsec"))
          ((zerop (length owner)) (values nil "nothing typed"))
          ((not (find-package "GLASS")) (values nil "this desk has no glass/nostr to check it with"))
          ((null (%t4s-call "GLASS" "NORMALIZE-PUBKEY" owner))
           (values nil (if (find #\@ owner)
                           "that NIP-05 name did not resolve (is the network up?)"
                           "not an npub, a hex key or a NIP-05 name")))
          (t owner))))

(defun %t4r-apply (key)
  "Make the gateway follow setting KEY, just changed.  A TURN server is used from the next connection
   and link on, with nobody dropped -- and it can be set by a message to the bot, which a restart
   would stop in the middle of answering."
  (let ((turn (%t4r-gateway-var "APPLY-TURN")))
    (cond ((not (eq key :turn)) (%t4r-restart))
          ((and turn (fboundp turn)) (funcall turn)))))

(defun t4-remote-set (key text)
  "Setting KEY from what a person typed.  (values T kept-as where), or (values NIL why)."
  (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return) text)))
    (multiple-value-bind (v why) (if (eq key :owner) (%t4r-check-owner text) (%t4r-parse key text))
      ;; V can be TEXT itself, and its typist wipes it, as it may have been a secret; so a copy is
      ;; kept, and a secret's trimmed copy is wiped here
      (when (stringp v) (setq v (copy-seq v)))
      (when (or (eq key :turn) (%t4r-starts "nsec" text)) (fill text #\Nul))
      (if (null v)
          (values nil why)
          (let ((before (t4-remote-setting key)) (where (%t4r-keep key v)))
            ;; another owner: the browsers the last one let in are not this one's
            (when (and (eq key :owner) before (not (equal before v)))
              (ignore-errors (%t4r-forget-browsers)))
            (unless (equal before v) (%t4r-apply key))
            (values t v where))))))

(defun %t4r-forget-browsers ()
  "End every browser's leave to connect without a new link."
  (when (find-package "GLASS")
    ;; (the file the gateway keeps them in, t420-gateway.lisp START, which may not have run)
    (setf (symbol-value (find-symbol "*ENROLMENT-FILE*" "GLASS")) "/glass/devices")
    (%t4s-call "GLASS" "REVOKE-ENROLMENTS" "all" :by "the desk")))

(defun t4-remote-switch (on)
  "Turn remote access ON or off.  Off ends every connection there is.  Where it was kept."
  (setq *t4r-later* nil)
  (prog1 (%t4r-keep :remote (if on :yes :no))
    (t4-log "kiln t420: remote access turned ~:[off~;on~] at the desk" on)
    (%t4r-restart)))

(defun t4-send-owner-link (&optional (owner (t4-remote-setting :owner)))
  "Have the running gateway send OWNER a login link (its tries, every few seconds, until a relay
   takes it).  NIL when there is no gateway running."
  (let ((gw (find-package "T420-GATEWAY")))
    (when (and gw owner (eq (symbol-value (find-symbol "*STATE*" gw)) :running))
      (flet ((set (name v) (setf (symbol-value (find-symbol name gw)) v)))
        (set "*LINK-OWNER*" owner) (set "*LINK-TRIES*" 0) (set "*LINK-AT*" 0)
        (set "*LINK-RESULT*" nil) (set "*LINK-DUE*" t))
      t)))

(defun t4-remote-line ()
  "How remote access stands, in a line, and :OFF, :WAITING, :ON or :FAILED."
  (let* ((st (%t4s-call "T420-GATEWAY" "STATUS")) (state (getf st :state)) (link (getf st :link))
         (viewers (length (remove-if-not (lambda (v) (getf v :open))
                                         (let ((v (getf st :viewers))) (and (listp v) v))))))
    (cond ((not (find-package "T420-GATEWAY")) (values "not in this build" :off))
          ((not *t4-remote-on*) (values "off" :off))
          ((eq state :running)
           (values (format nil "on~[, nobody connected~;, 1 connected~:;, ~:*~D connected~]~@[; the link ~A~]" viewers
                           (cond ((consp link) (format nil "is being sent (try ~D)" (getf (rest link) :tries)))
                                 ((eq link :sent) "was sent") ((eq link :gave-up) "could not be sent")))
                   :on))
          ((and (consp state) (eq (first state) :failed)) (values (format nil "did not start: ~A" (second state)) :failed))
          ((t4-remote-needs) (values (format nil "waiting for ~{~A~^, ~}" (t4-remote-needs)) :waiting))
          ((eq state :off) (values "waiting for the network" :waiting))
          (t (values "starting" :waiting)))))

;;; ---- by message ---------------------------------------------------------------------------
;;;
;;; What the owner can send the desk's bot besides glass's own commands (glass *SESSION-COMMANDS*,
;;; which lets nobody but the owner).  They run inside the bot's own work, on the desk's thread, so
;;; what would stop the bot is put off until its reply has gone: *T4R-LATER*.

(defun t4-remote-later ()
  "Called once a frame by the gateway's TICK."
  (let ((l *t4r-later*))
    (when (and l (>= (get-internal-real-time) (car l)))
      (setq *t4r-later* nil)
      (funcall (cdr l)))))

(defun %t4r-kept-line (where)
  (if (eq where :volume) "Kept." "Kept until this machine restarts; to keep it, write it in CONFIG.TXT on the card."))

(defun %t4r-cmd-turn (arg)
  (if (null arg)
      (let ((turn (t4-remote-setting :turn)))
        (format nil "TURN server: ~A~%~%To set one: turn <host:port> <user> <password>~%To use none: turn off"
                (if turn (t4-remote-turn-shown turn) "none")))
      (multiple-value-bind (ok v where) (t4-remote-set :turn arg)
        (cond ((not ok) (format nil "Not changed: ~A.~%~%turn <host:port> <user> <password>" v))
              ((eq v :none) (format nil "No TURN server now. ~A" (%t4r-kept-line where)))
              (t (values (format nil "TURN server set: ~A. ~A" (first (%t4r-words v)) (%t4r-kept-line where))
                         t))))))

(defun %t4r-cmd-off (arg)
  (declare (ignore arg))
  (setq *t4r-later* (cons (+ (get-internal-real-time) (* 5 internal-time-units-per-second))
                          (lambda () (t4-remote-switch nil))))
  "Remote access goes off in a few seconds, and everybody connected is dropped. I will not hear messages after that: it is turned on again at the machine, in Settings, Remote.")

(defun %t4r-cmd-status (arg)
  (declare (ignore arg))
  (let* ((up (floor (get-internal-real-time) internal-time-units-per-second))
         (ip (and (boundp '*t4-ip*) (symbol-value '*t4-ip*))) (turn (t4-remote-setting :turn))
         (bot (%t4s-call "GLASS" "BOT-RELAYS-LINE")))
    (format nil "Remote access: ~A~%Running for: ~D h ~2,'0D min~%Address: ~A~%TURN server: ~A~@[~%Relays: ~A~]"
            (t4-remote-line) (floor up 3600) (mod (floor up 60) 60)
            (if (and (consp ip) (integerp (first ip))) (format nil "~{~D~^.~}" ip) "none")
            (if turn (first (%t4r-words turn)) "none") (and (stringp bot) bot))))

(defun t4-remote-commands ()
  "For glass *SESSION-COMMANDS*."
  (list (list :status "status" "who is connected, and how this desk is doing" '%t4r-cmd-status)
        (list :turn "turn <host:port> <user> <password>"
              "use this TURN server when you and the desk cannot reach each other directly (turn: what it is now, turn off: none)"
              '%t4r-cmd-turn)
        (list :off "off" "turn remote access off; only somebody at the machine can turn it on again" '%t4r-cmd-off)))
