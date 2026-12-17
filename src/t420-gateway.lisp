;;;; t420-gateway.lisp — the nostr gateway IN the ThinkPad's desk: no socket between them.
;;;;
;;;; kiln's Pi Zero gateway (zero-gateway.lisp) runs the gateway on a thread and reaches the desk,
;;;; and the admission service beside it, over loopback TCP.  Here the gateway and the desk are one
;;;; image and one loop.  The desk's frame calls TICK (t420.lisp *T4-REMOTE-TICK*), and one tick:
;;;;   - turns the gateway once (glass-webrtc START-NOSTR-GATEWAY :STEP -- the relays pumped, the
;;;;     network loop turned, answers published, without waiting);
;;;;   - sends each viewer what the frame drew (zero-rfbs.lisp RFBS-TICK);
;;;;   - does the DM bot's owner work (glass RUN-OWNER-HOOKS).
;;;; A viewer is attached in the same process (*GLASS-IN-PROCESS* -> RFBS-ATTACH), and the gateway
;;;; asks admission questions of the ADMISSION-SERVICE this file installs, which has no socket:
;;;; glass-webrtc's %LOCAL-ADMISSION answers them through ADMISSION-SERVE directly.  The threads
;;;; are the DM bot's (glass's %BOT-MAIN, its crypto off the desk's frame) and cl-nostr's, one per
;;;; relay: an image built with MODUS_X64_THREADS=1, its sockets the Zero's (modus net/tcp-conns,
;;;; vessel kernel/net/bare-sockets, which kiln puts in this file's system).  They run while the
;;;; desk's frame waits (t420.lisp %KILN-FRAME-WAIT), and never touch the disk (below).
;;;;
;;;; WHAT IS NOT IN ANY BUILD.  Everything that names a person or is a key lives on the data volume
;;;; (t420-data.lisp), never in a core or a repo:
;;;;   /settings.lisp      :owner  "npub1..." / hex / NIP-05 -- who may connect and is sent the link
;;;;                       :relays ("wss://..." ...)  optional
;;;;                       :turn   "turn:host:port user pass"  optional
;;;;   /glass/box.sec      the box's nostr secret, 64 hex; made here on first start when absent
;;;; With no :OWNER the desk is the plain desk and nothing here runs.  The settings can also come
;;;; from the Settings window and the card's CONFIG.TXT, and can turn this off: t420-remote.lisp.

(defpackage #:t420-gateway
  (:use #:cl)
  (:export #:tick #:start #:stop #:status #:*state* #:*box-secret-file*))
(in-package #:t420-gateway)

(defparameter *box-secret-file* "/glass/box.sec"
  "The box's identity on the data volume.  Its SSH key is the Zero's, not this; this is nostr's.")
(defparameter *start-after* 5
  "Seconds after the first frame before the gateway starts: the desk paints first, and the start
   (TLS to every relay) holds the frame for a few seconds.")

(defvar *state* :waiting
  ":WAITING (not started), :OFF (no owner or no network; nothing runs), :RUNNING, or (:FAILED why).")
(defvar *step* nil "The gateway's one pass (START-NOSTR-GATEWAY :STEP).")
(defvar *first-tick-at* nil)
(defvar *ticks* 0)
(defvar *last-error* nil "The last error a tick swallowed, as a string, for STATUS.")

(defun %call (pkg name &rest args) (apply #'zero-gateway::%call pkg name args))

;;; THE FRAME'S CALLS, RESOLVED ONCE.  %CALL finds its function by package and name each time
;;; (FIND-PACKAGE, FIND-SYMBOL: lists made at every call on modus), and TICK runs every frame.
(defvar *frame-fns* nil "((pkg name . function) ...): what TICK calls, found the first time.")
(defun %frame-fn (pkg name)
  (let ((hit (dolist (e *frame-fns*)                    ; not FIND-IF: its closure is made per call
               (when (and (string= (car e) pkg) (string= (cadr e) name)) (return e)))))
    (if hit
        (cddr hit)
        (let* ((sym (and (find-package pkg) (find-symbol name pkg)))
               (f (and sym (fboundp sym) (symbol-function sym))))
          (when f (push (list* pkg name f) *frame-fns*))
          (or f (error "~A::~A is not defined" pkg name))))))

(defparameter *slow-every-ms* 50
  "TICK's signalling work -- the gateway's step, the DM bot's owner hooks, the login link -- runs
   at most this often; the viewers' frames (RFBS-TICK) every frame.  Every frame was ~60 passes a
   second of relay pumps and channel polls with nothing to do: most of an idle desk's garbage.")
(defvar *slow-at* 0 "GET-INTERNAL-REAL-TIME of the last slow pass.")
(defun %setting (key) (%call "COMMON-LISP-USER" "T4-REMOTE-SETTING" key))
(defun %log (fmt &rest args)
  (let ((m (apply #'format nil fmt args)))
    (ignore-errors (%call "COMMON-LISP-USER" "T4-LOG" "~A" m))
    m))

(defun %hex (bytes)
  (with-output-to-string (s) (loop for b across bytes do (format s "~(~2,'0x~)" b))))

(defvar *box-secret* nil "The identity this start made and may have had nowhere to write.")
(defun %box-secret ()
  "The box's 64-hex secret from the data volume, made and written there the first time."
  (let ((old (or *box-secret* (ignore-errors
              (with-open-file (s *box-secret-file*) (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                                  (read-line s nil "")))))))
    (if (and old (= (length old) 64) (every (lambda (c) (digit-char-p c 16)) old))
        old
        ;; A FRESH IDENTITY: 32 bytes from natrium (t420-entropy.lisp seeded it at boot), checked
        ;; as a secp256k1 scalar by making the keypair from it -- drawn again in the vanishing case
        ;; that it is not one.
        (let ((hex (loop (let* ((b (make-array 32 :element-type '(unsigned-byte 8)))
                                (h (progn (%call "NATRIUM" "RANDOM-BYTES-INTO" b) (%hex b))))
                           (fill b 0)
                           (when (ignore-errors (%call "CL-NOSTR.KEYS" "KEYPAIR-WIPE"
                                                       (%call "CL-NOSTR.KEYS" "KEYPAIR-FROM-SECRET" h))
                                                t)
                             (return h))))))
          ;; on a desk with no data volume it lasts until the restart (the volume in memory), and the
          ;; owner is sent a link to the next start's
          (if (ignore-errors
               (with-open-file (s *box-secret-file* :direction :output :if-exists :supersede
                                                    :if-does-not-exist :create)
                 (write-line hex s))
               t)
              (%log "gateway: a new box identity, ~:[until this machine restarts~;kept in ~:*~A~]"
                    (and (%call "COMMON-LISP-USER" "T4-DATA-KEPT-P") *box-secret-file*))
              (%log "gateway: a new box identity, until this machine restarts"))
          (setf *box-secret* hex)))))

(defun %network-up-p ()
  (let ((s (find-symbol "*T4-IP*" "COMMON-LISP-USER")))
    (and s (boundp s) (consp (symbol-value s)) (integerp (first (symbol-value s)))
         (plusp (first (symbol-value s))))))

(defun %glass-sym (name) (or (find-symbol name "GLASS") (error "t420-gateway: no GLASS::~a" name)))

(defun %admission-here ()
  "Glass's identity and admission, in this image with no socket: the allowlist, the enrolment
   store, and an ADMISSION-SERVICE the gateway asks directly (glass-webrtc %LOCAL-ADMISSION).
   START-SESSION-NOSTR would open a TCP listener and a thread to accept on it; nothing here
   connects, so neither is made."
  (%call "GLASS" "REFRESH-NOSTR-ALLOW")
  (%call "GLASS" "LOAD-ENROLMENTS")
  (setf (symbol-value (%glass-sym "*SESSION-ADMISSION-SERVICE*"))
        (funcall (%glass-sym "%MAKE-ADMISSION-SERVICE") :port 0 :running t)))

(defun %pin-trust-store ()
  "Parse the CA bundle HERE, on the desk's thread, and make it what :SYSTEM means (seal
   *SYSTEM-TRUST-STORE*): the relays' TLS handshakes run on their own threads, and the files are
   on the main thread's USB disk (t420-usb-disk.lisp %T4D-MAIN-ONLY).  A seal without the variable
   is older than this: then the threads read the bundle, which that guard refuses."
  (let ((v (find-symbol "*SYSTEM-TRUST-STORE*" "SEAL")))
    (unless v (error "t420-gateway: this seal has no *SYSTEM-TRUST-STORE*; its relay threads would read the disk"))
    (setf (symbol-value v) (%call "SEAL" "LOAD-SYSTEM-TRUST-STORE"))))

(defun %dhcp-dns-first ()
  "The resolver DHCP named, ahead of bare-sockets' public ones (*BARE-DNS-SERVERS*): a network
   that blocks outside DNS still answers its own.  The address is the IP state block's +#x58."
  (let ((v (find-symbol "*BARE-DNS-SERVERS*" "MODUS-INT"))
        (dns (ignore-errors (cl-user::mem-ref (+ (%call "MODUS-INT" "E1000-STATE-BASE") #x58) :u32))))
    (when (and v (boundp v) (integerp dns) (plusp dns))
      (setf (symbol-value v) (cons dns (remove dns (symbol-value v)))))))

(defun %in-process (send ready)
  "glass-webrtc *GLASS-IN-PROCESS*: a viewer of this desk, attached with no socket."
  (let ((c (%call "KILN-ZERO-RFBS" "RFBS-ATTACH" send :ready ready)))
    (values (lambda (bytes) (%call "KILN-ZERO-RFBS" "RFBS-INPUT" c bytes))
            (lambda () (%call "KILN-ZERO-RFBS" "RFBS-DETACH" c)))))

;;; What cl-transport came with, kept from before this file changes it.
(defvar *stun-default* nil)

(defun apply-turn (&optional (turn (%setting :turn)))
  "Use TURN, \"turn:host:port user password\", or no TURN server if NIL: for every offer answered and
   every link made from here on.  Both are read then, so a running gateway needs no new start.

   The desk learns its own public address from the same server.  With none named, an image for
   anybody's machine asks nobody (cl-transport would ask two public servers); the rig's asks those."
  (let* ((p1 (and turn (position #\Space turn))) (p2 (and p1 (position #\Space turn :start (1+ p1))))
         (url (and p2 (subseq turn 0 p1))) (user (and p2 (subseq turn (1+ p1) p2)))
         (pass (and p2 (subseq turn (1+ p2))))
         (srv (and url (if (and (> (length url) 5) (string-equal "turn:" url :end2 5)) (subseq url 5) url)))
         (colon (and srv (position #\: srv)))
         (stun (find-symbol "*STUN-SERVERS*" "CL-TRANSPORT.ICE")))
    (loop for (k v) in (list (list "TURN_ICE" (and p2 turn)) (list "TURN_SERVER" srv)
                             (list "TURN_USER" user) (list "TURN_PASS" pass))
          do (zero-gateway:setenv k v))
    (zero-gateway::%set-by-name "GLASS" "*TURN-ICE*" (and p2 (list url user pass)))
    (when stun
      (unless *stun-default* (setf *stun-default* (list (symbol-value stun))))
      (setf (symbol-value stun)
            (cond (srv (list (cons (subseq srv 0 colon)
                                   (or (and colon (parse-integer srv :start (1+ colon) :junk-allowed t)) 3478))))
                  ((symbol-value (find-symbol "*T4-REMOTE-DEFAULT*" "COMMON-LISP-USER")) (first *stun-default*)))))
    (and p2 t)))

(defun start (&key (owner (%setting :owner)) (relays (%setting :relays)) (turn (%setting :turn))
                   (login-ttl 3600)
                   (login-url-base (or (%setting :page) (format nil "https://~a.~a/" zero-gateway::*client-npub*
                                           zero-gateway::*client-nsite*))))
  "Start the gateway for OWNER (the data volume's :OWNER): identity, admission, the DM bot, and the
   gateway's step function in *STEP*.  OWNER is sent the login link once the gateway is ready."
  (unless owner (error "t420-gateway: no :owner in the data volume's settings"))
  (%call "COMMON-LISP-USER" "T4-ENTROPY-RENEW")         ; before the box's key and any relay's TLS
  (let ((secret (%box-secret)) (setenv #'zero-gateway:setenv))
    (funcall setenv "NOSTR_SEC" secret)
    (funcall setenv "GLASS_NOSTR_SEC" secret)
    (funcall setenv "GLASS_NOSTR_ALLOW" owner)
    (when relays (funcall setenv "NOSTR_RELAYS" (format nil "~{~a~^,~}" relays)))
    (apply-turn turn)
    (unless (zero-gateway::%install-ca-bundle)
      (error "t420-gateway: no CA bundle, so no relay's TLS certificate can be checked"))
    (%pin-trust-store)
    (%dhcp-dns-first)
    (zero-gateway::%install-payload)
    (flet ((set (pkg name v) (zero-gateway::%set-by-name pkg name v)))
      ;; read at LOAD by glass/nostr and the gateway, which for a core was build time
      (set "GLASS" "*BOX-SECRET*" secret)
      (set "GLASS" "*ENROLMENT-FILE*" "/glass/devices")
      (set "GLASS" "*SEAT-KEY-FILE*" "/glass/seats")
      (set "GLASS" "*LOGIN-CODE-FILE*" nil)
      (set "GLASS" "*LOGIN-TTL*" login-ttl)
      (set "GLASS" "*LOGIN-URL-BASE*" login-url-base)
      (set "WEBRTC-DATA" "*BOX-SECRET*" secret)
      (set "WEBRTC-DATA" "*STATS-FILE*" "/glass/stats.sexp")
      (set "WEBRTC-DATA" "*OFFER-BACKLOG*" 3)
      (set "WEBRTC-DATA" "*GLASS-IN-PROCESS*" #'%in-process)
      (when relays
        (set "GLASS" "*NOSTR-RELAYS*" relays)
        (set "WEBRTC-DATA" "*RELAYS*" relays))
      ;; the desk sends on its own frame: RFBS-TICK, not a timer on a loop.  What it sends is
      ;; this desk's framebuffer: left NIL, the server asks the Zero's HDMI console for its
      ;; geometry (MODUS-INT::HCON-GET, not in this image), its ClientInit errs, and every viewer
      ;; was dropped at rfb=connecting with the data channel open.
      (set "KILN-ZERO-RFBS" "*SCREEN*" (cl-user::t4-rfb-screen))
      (%admission-here)
      (set "GLASS" "*SESSION-COMMANDS*" (%call "COMMON-LISP-USER" "T4-REMOTE-COMMANDS"))
      ;; the DM bot: its owner work on this (the desk's) thread through the owner hooks
      (%call "GLASS" "START-NOSTR-BOT" :service :hook)
      ;; THE LINK, once a relay has it.  The gateway is ready before the bot's relays have all
      ;; connected (each is a thread, a DNS lookup and a TLS handshake), and the first boot's
      ;; link went to no relay: TICK tries again until SEND-LOGIN-LINK says a relay took it.
      (setf *link-owner* owner *link-tries* 0 *link-at* 0)
      (set "WEBRTC-DATA" "*ON-READY*" (lambda () (setf *link-due* t)))
      (setf *step* (%call "WEBRTC-DATA" "START-NOSTR-GATEWAY" :step t))
      (setf *state* :running))))

(defvar *link-due* nil "T while the owner's login link is still to be sent.")
(defvar *link-owner* nil)
(defvar *link-tries* 0)
(defvar *link-at* 0 "GET-INTERNAL-REAL-TIME of the last try.")
(defvar *link-result* nil ":SENT, :GAVE-UP, or NIL while pending / never started.")
(defparameter *link-every* 15 "Seconds between tries at the login link.")
(defparameter *link-max-tries* 40 "Then it is given up on, and said so (about ten minutes).")

(defun %link-tick ()
  (when (and *link-due*
             (>= (- (get-internal-real-time) *link-at*) (* *link-every* internal-time-units-per-second)))
    (setf *link-at* (get-internal-real-time))
    (incf *link-tries*)
    (cond ((ignore-errors (%call "GLASS" "SEND-LOGIN-LINK" *link-owner*))
           (setf *link-due* nil *link-result* :sent) (%log "gateway: login link sent (try ~D)" *link-tries*))
          ((>= *link-tries* *link-max-tries*)
           (setf *link-due* nil *link-result* :gave-up)
           (%log "gateway: login link NOT sent after ~D tries: no relay took it" *link-tries*)))))

(defun tick ()
  "The desk's once-a-frame call (*T4-REMOTE-TICK*): start the gateway a few seconds into the desk,
   when the data volume names an owner and the network is up; then one pass of everything."
  (incf *ticks*)
  (case *state*
    (:running
     (handler-case (funcall (%frame-fn "KILN-ZERO-RFBS" "RFBS-TICK"))
       (error (e) (setf *last-error* (princ-to-string e))))
     (let ((now (get-internal-real-time)))
       (when (>= (- now *slow-at*) (* *slow-every-ms* (floor internal-time-units-per-second 1000)))
         (setf *slow-at* now)
         (handler-case (funcall *step*)
           (error (e) (setf *last-error* (princ-to-string e))))
         (handler-case (funcall (%frame-fn "GLASS" "RUN-OWNER-HOOKS"))
           (error (e) (setf *last-error* (princ-to-string e))))
         (handler-case (%link-tick)
           (error (e) (setf *last-error* (princ-to-string e))))
         ;; last: what the owner's message asked for that ends the bot answering it, or this gateway
         (handler-case (funcall (%frame-fn "COMMON-LISP-USER" "T4-REMOTE-LATER"))
           (error (e) (setf *last-error* (princ-to-string e)))))))
    (:waiting
     (let ((now (get-internal-real-time)))
       (unless *first-tick-at* (setf *first-tick-at* now))
       (when (>= (- now *first-tick-at*) (* *start-after* internal-time-units-per-second))
         (cond ((not (%setting :owner))
                (setf *state* :off) (%log "gateway: off (no :owner in /settings.lisp)"))
               ((not (%network-up-p))
                (setf *state* :off) (%log "gateway: off (no network)"))
               ;; something missing (t420-remote.lisp), which the Remote tab says: asked again
               ((%call "COMMON-LISP-USER" "T4-REMOTE-NEEDS") (setf *first-tick-at* now))
               (t
                (%log "gateway: starting")
                (handler-case (progn (start) (%log "gateway: running"))
                  (error (e)
                    (setf *state* (list :failed (princ-to-string e)))
                    (%log "gateway: not started: ~A" e))))))))))

(defun stop ()
  "Remote access off: every viewer dropped, the relays and the DM bot closed.  START, or *STATE*
   :WAITING, begins again with the settings of that moment."
  (when (eq *state* :running)
    (flet ((try (pkg name &rest args)
             (handler-case (apply #'%call pkg name args)
               (error (e) (%log "gateway: stopping: ~A: ~A" name e)))))
      (dolist (c (symbol-value (find-symbol "*CLIENTS*" "KILN-ZERO-RFBS"))) (try "KILN-ZERO-RFBS" "RFBS-DETACH" c))
      (try "WEBRTC-DATA" "STOP-NOSTR-GATEWAY")
      (try "GLASS" "STOP-NOSTR-BOT")
      (setf (symbol-value (%glass-sym "*SESSION-ADMISSION-SERVICE*")) nil))
    (%log "gateway: stopped"))
  (setf *step* nil *link-due* nil *link-result* nil *state* :off)
  t)

(defun status ()
  (list :state *state* :ticks *ticks* :last-error *last-error*
        :link (if *link-due* (list :due :tries *link-tries*) *link-result*)
        :admission (ignore-errors (%call "GLASS" "ADMISSION-SERVICE-REPORT"))
        :viewers (ignore-errors (%call "KILN-ZERO-RFBS" "RFBS-STATUS"))))

;;; The desk calls it from here on: a core carries this setting, and TICK does nothing until the
;;; data volume says whom to serve.
(setf (symbol-value (intern "*T4-REMOTE-TICK*" "COMMON-LISP-USER")) 'tick)
