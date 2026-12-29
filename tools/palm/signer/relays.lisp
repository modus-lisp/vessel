;;;; tools/palm/signer/relays.lisp -- the Signer on relays by itself: ws.lisp's WebSocket client over
;;;; the Palm's Bluetooth network (kernel/palm/palm-net.lisp).  A boot payload's --extra files, in this
;;;; order: signer.lisp ws.lisp relays.lisp, and for wss:// seal's X.509 files, tls.lisp and the roots
;;;; tls-roots.lisp makes -- and only on a base built with the network stack (MODUS_NET_BUILD=1).
;;;; Without them the Signer is as before: USB and the bridge.
;;;;
;;;; Which relays is the user's to say, on the Signer's Relays screen: wss:// or ws:// URLs, kept in
;;;; the store with the key.  None is built in.  The bunker URI names them, after the bridge's if it
;;;; is there.  A wss:// relay the Palm reaches itself, TLS and all (tls.lisp), at the address clients
;;;; use.  A relay that a client reaches at wss:// and the Palm at ws:// is one relay with two addresses:
;;;; the client must be told the one it can use.  Caddy on the access point (tools/palm/pi/
;;;; relays.Caddyfile) says it in its handshake (WS-PUBLIC), and from then on the URI has that one.
;;;;
;;;; A response is kept until its relay says OK, and sent again when the connection comes back:
;;;; signing takes seconds, in which a connection can go.  The same request from two relays, or
;;;; again from one, is answered once (SG-EVENT, by its id).

(in-package :modus.mvm)

(defvar *sg-ws* '() "The relays' connections (WS), one for each of *SG-DIRECT*.")
(defvar *sg-owed* '() "Responses no relay has said OK to, newest first: (WS ID OCTETS).")
(defvar *sg-random* nil "Random octets not used yet, and where they start: (OCTETS . AT).")
(defvar *sg-was-online* nil "The network was there at the last look.")

(defconstant +sg-net+ #x0E080000 "The stack's state (palm-net.lisp's E1000-STATE-BASE).")

;;; ---- what ws.lisp needs of the machine -------------------------------------------------------

(defun sg-random (n)
  "N random octets, drawn 256 at a time: a frame wants 4, and each call of the DRBG costs the same."
  (when (or (null *sg-random*) (> (+ (cdr *sg-random*) n) 256))
    (setq *sg-random* (cons (natrium:random-bytes 256) 0)))
  (let ((at (cdr *sg-random*)))
    (setf (cdr *sg-random*) (+ at n))
    (subseq (car *sg-random*) at (+ at n))))

(defun sg-mem32 (at)
  "Four bytes at AT, the first the highest: an address as ws.lisp and IP-SEND count it."
  (logior (ash (mem-ref at :u8) 24) (ash (mem-ref (+ at 1) :u8) 16)
          (ash (mem-ref (+ at 2) :u8) 8) (mem-ref (+ at 3) :u8)))

(defun sg-local-ip () (sg-mem32 (+ +sg-net+ #x18)))

(defun sg-tcp-out (ip segment) (modus-int::ip-send ip 6 segment (length segment)))

(setq *tcp-out* 'sg-tcp-out *tcp-local-ip* 'sg-local-ip *tcp-random* 'sg-random)

(defun sg-dotted (s)
  "S as an address, if it is four numbers with dots: else NIL."
  (let ((v 0) (start 0))
    (dotimes (i 4 v)
      (let* ((e (if (< i 3) (position #\. s :start start) (length s)))
             (n (and e (< start e (+ start 4)) (every #'digit-char-p (subseq s start e))
                     (parse-integer s :start start :end e))))
        (unless (and n (< n 256)) (return nil))
        (setq v (+ (* v 256) n) start (1+ e))))))

(defun sg-resolve (host)
  "HOST's address or NIL.  A name asks the DNS server DHCP named, and waits for it."
  (or (sg-dotted host)
      (unless (zerop (mem-ref (+ +sg-net+ #x58) :u32))
        ;; not DNS-RESOLVE: its wait throws away every frame but UDP, and so the other relays'
        ;; TCP (a lost SYN-ACK costs a second or more, each time)
        (let ((q (make-array 512)) (until (+ (ws-now) 3000)))
          (modus-int::udp-send (mem-ref (+ +sg-net+ #x58) :u32) 53 12345 q
                               (modus-int::dns-build-query (map 'vector #'char-code host) (length host) q))
          (loop while (< (ws-now) until)
                do (let ((n (modus.net:nic-receive)))
                     (when (and n (plusp n))
                       (let ((b (modus.net:nic-rx-buf)))
                         (if (and (>= n 42) (= (mem-ref (+ b 12) :u8) 8) (= (mem-ref (+ b 13) :u8) 0)
                                  (= (mem-ref (+ b 23) :u8) 17) (= (logand (mem-ref (+ b 14) :u8) 15) 5)
                                  (= (mem-ref (+ b 34) :u8) 0) (= (mem-ref (+ b 35) :u8) 53)
                                  (= (mem-ref (+ b 36) :u8) (ash 12345 -8))
                                  (= (mem-ref (+ b 37) :u8) (logand 12345 #xFF)))
                             (progn (modus-int::udp-handle b 14)
                                    (let ((ip (modus-int::dns-parse-response)))
                                      (return (if (eql ip 0) nil ip))))
                             (sg-net-frame b n))))))))))

(defun sg-link-p () "The link is up, with an address."
  (and *bt-net-fns* (eq *bt-bnep-state* :up) (not (zerop (mem-ref (+ +sg-net+ #x18) :u8)))))

(defun sg-online-p ()
  "The link is up, and the gateway's own address on it known: all frames go there."
  (and (sg-link-p)
       (not (zerop (logior (mem-ref (+ +sg-net+ #x28) :u16) (mem-ref (+ +sg-net+ #x2A) :u16)
                           (mem-ref (+ +sg-net+ #x2C) :u16))))))

(defvar *sg-arp-at* 0 "When the gateway was last asked for its address (WS-NOW).")

(defun sg-ask-gateway ()
  "Ask the gateway for its address on the link, once a second.  DHCP-CLIENT asks too, but a radio's
answer can come after it stopped waiting."
  (when (> (abs (- (ws-now) *sg-arp-at*)) 1000)
    (setq *sg-arp-at* (ws-now))
    (modus-int::arp-request (mem-ref (+ +sg-net+ #x1C) :u32))))

(defvar *sg-asked-since* nil "When the asking began (WS-NOW), T once its failing has been noted, or NIL.")

(defun sg-note-silent ()
  "A link up on which the gateway has not said its address for 20 s: noted, once."
  (cond ((null *sg-asked-since*) (setq *sg-asked-since* (ws-now)))
        ((and (integerp *sg-asked-since*) (> (abs (- (ws-now) *sg-asked-since*)) 20000))
         (setq *sg-asked-since* t)
         (sg-note "connected, but the access point does not answer"))))

(defun sg-arp-in (b)
  "An ARP frame: a question for our address answered, the gateway's answer kept."
  (if (and (= (mem-ref (+ b 21) :u8) 2) (= (sg-mem32 (+ b 28)) (mem-ref (+ +sg-net+ #x1C) :u32)))
      (dotimes (i 6) (setf (mem-ref (+ +sg-net+ #x28 i) :u8) (mem-ref (+ b 22 i) :u8)))
      (modus-int::arp-answer b)))

(defconstant +sg-held+ 16384 "Radio bytes SG-RADIO-HOLD keeps for BT-POLL: a TLS flight and more.")

(defun sg-radio-hold ()
  "Through seconds of computation (a TLS handshake's): what the radio sent, read into BT-POLL's
held bytes.  Left unread, the UART's flow control stops the radio for as long, and the E2's radio
does not come back from that: the link times out (measured: dropped 30 s after DHCP, twice).  The
kernel's %BT-HOLD, the buffer made +SG-HELD+ long first (it grows from there)."
  (when *bt-handle*
    (let ((h *bt-held*))
      (when (or (null h) (< (length h) +sg-held+))
        (let ((new (make-array +sg-held+ :element-type '(unsigned-byte 8))))
          (when h (replace new h :end2 *bt-held-n*))
          (setq *bt-held* new))))
    (%bt-hold)))

(defun sg-net-frame (b n)
  "The frame at B, N bytes: TCP to the connections, a question for our address answered."
  (when (and (>= n 42) (= (mem-ref (+ b 12) :u8) 8))
    (if (= (mem-ref (+ b 13) :u8) 6)
        (sg-arp-in b)
        (let* ((h (* 4 (logand (mem-ref (+ b 14) :u8) 15)))
               (len (+ (* 256 (mem-ref (+ b 16) :u8)) (mem-ref (+ b 17) :u8)))
               (k (- len h)))
          ;; TCP, whole (not a fragment), and all there
          (when (and (= (mem-ref (+ b 13) :u8) 0) (= (mem-ref (+ b 23) :u8) 6)
                     (zerop (logand (mem-ref (+ b 20) :u8) #x3F)) (zerop (mem-ref (+ b 21) :u8))
                     (= (sg-mem32 (+ b 30)) (sg-local-ip))
                     (>= k 20) (<= (+ 14 len) n))
            (let ((seg (%octets k)) (from (+ b 14 h)))
              (dotimes (i k) (setf (aref seg i) (mem-ref (+ from i) :u8)))
              (tcp-input (sg-mem32 (+ b 26)) seg)))))))

(defun sg-net-poll ()
  "The frames that have come, up to 16 of them, to SG-NET-FRAME."
  (loop repeat 16
        do (let ((n (modus.net:nic-receive)))
             (when (or (null n) (zerop n)) (return))
             (sg-net-frame (modus.net:nic-rx-buf) n))))

;;; ---- the relays ------------------------------------------------------------------------------

(defun sg-relays-set (urls)
  "URLS (strings) are the relays to reach: the wss:// and ws:// ones of them; the rest are noted and
left out."
  (sg-relays-close)
  (setq *sg-direct* '() *sg-ws* '())
  (dolist (u urls)
    (let ((w (ws-for u)))
      (cond ((null w) (sg-note "not a wss:// or ws:// relay: ~A" u))
            ((member u *sg-direct* :test #'string=))
            (t (setq *sg-direct* (append *sg-direct* (list u)) *sg-ws* (append *sg-ws* (list w)))))))
  (sg-store-save)
  (sg-name-relays))

(defun sg-relays-close ()
  "The connections dropped, to be opened at the next look."
  (dolist (w *sg-ws*)
    (unless (eq (ws-state w) :down) (ws-down w "closed here"))
    (setf (ws-retry-at w) 0 (ws-wait w) 2000))
  (setq *sg-was-online* nil))

(defun sg-relays-up ()
  "How many are open: a loop, looked at every tick (COUNT with :KEY was keyword checks and a
funcall a relay)."
  (let ((n 0)) (dolist (w *sg-ws* n) (when (eq (ws-state w) :open) (incf n)))))

(defun sg-relay-opened (w)
  "W is up: the clock from it if the bridge has not set it, the subscription, and what it is owed."
  (when (and (fboundp 'tls-times) (ws-tls w))
    (sg-send "LOG" (format nil "~A: TLS ~A" (ws-host w) (funcall 'tls-times (ws-tcp w)))))
  (let ((u (and (not *sg-clock*) (ws-date w) (sg-http-date (ws-date w)))))
    (when u
      (set-universal-time u)
      (setq *sg-clock* t)
      (sg-note "clock set from the relay")))
  ;; what was sent in the last minute, if we know when that is; else only what comes from now on
  (ws-send w (%ascii (format nil "[\"REQ\",\"palm\",{\"kinds\":[24133],\"#p\":[\"~A\"],~A}]"
                             (cl-nostr.nip46:signer-pubkey *sg-signer*)
                             (if *sg-clock*
                                 (format nil "\"since\":~D" (- (get-universal-time) 2208988800 60))
                                 "\"limit\":0"))))
  (when (fboundp 'rl-opened) (rl-opened w))
  (dolist (o (reverse *sg-owed*))
    (when (eq (first o) w) (ws-send w (third o))))
  (sg-name-relays)                      ; it may have said its address for clients
  (sg-note "up: ~A" (or (ws-public w) (ws-host w))))

(defun sg-relay-names ()
  "The Palm's own relays, as a client reaches them."
  (or (mapcar (lambda (w) (or (ws-public w) (ws-url w))) *sg-ws*) *sg-direct*))

(defun sg-http-date (s)
  "The universal time of \"Wed, 16 Dec 2026 19:37:39 GMT\", or NIL."
  (handler-case
      (let* ((c (1+ (position #\Space s))) (n (lambda (a b) (parse-integer s :start (+ c a) :end (+ c b))))
             (m (search (subseq s (+ c 3) (+ c 6)) "JanFebMarAprMayJunJulAugSepOctNovDec"))
             (y (funcall n 7 11)))
        (when (and m (>= y 2026))
          (encode-universal-time (funcall n 18 20) (funcall n 15 17) (funcall n 12 14)
                                 (funcall n 0 2) (1+ (floor m 3)) y 0)))
    (error () nil)))

(defun sg-relay-message (w octets)
  "One message from W: an event is the Signer's, an OK settles what was owed, a refusal is shown."
  (let* ((n (length octets)) (tag (%text octets 0 (min n 12)))
         (s (if (search "\"EVENT\"" tag) nil (%text octets))))
    (cond ((null s)                                        ; the event alone made a string: it can be 32 KB
           (let ((a (position 123 octets)) (b (position 125 octets :from-end t)))            ; { and }
             (when (and a b (< a b))
               (let ((release (and (fboundp 'rl-event) (search "\"release\"" (%text octets 0 a))))
                     (e (%text octets a (1+ b))))
                 (if release (rl-event e) (sg-event e))))))
          ((search "\"OK\"" tag)
           (let ((o (find-if (lambda (o) (and (eq (first o) w) (search (second o) s))) *sg-owed*)))
             (when o (setq *sg-owed* (remove o *sg-owed*)))
             (when (fboundp 'sg-note-ok) (sg-note-ok w s))
             (when (search "false" s) (sg-note "~A: ~A" (ws-host w) (subseq s (min n (or (search "false" s) 0)))))))
          ((or (search "\"CLOSED\"" tag) (search "\"AUTH\"" tag) (search "\"NOTICE\"" tag))
           (sg-note "~A: ~A" (ws-host w) (subseq s 0 (min n 200)))))))

(setq *ws-on-skip* (lambda (w n) (sg-note "~A: a message of ~D KB passed over: too much for the Palm" (ws-host w) (ceiling n 1024))))

(defun sg-relays-publish (event json)
  "A response to every relay: now, or when its connection comes back."
  (when *sg-ws*
    (let ((octets (%ascii (concatenate 'string "[\"EVENT\"," json "]"))))
      (dolist (w *sg-ws*)
        (push (list w (cl-nostr.event:event-id event) octets) *sg-owed*)
        (ws-send w octets))
      (when (> (length *sg-owed*) 8) (setq *sg-owed* (subseq *sg-owed* 0 8)))
      ;; out before the next request's seconds of arithmetic, not after them
      (sg-net-poll))))

;;; ---- the link lost -----------------------------------------------------------------------------

(defvar *sg-redial-at* nil "When to dial an access point (again) (WS-NOW), or NIL: online, or never asked to be.")

(defun sg-link-lost ()
  "The link went: the radio's state noted (what the bytes held through a long tick came to, the
radio log's last lines), and a redial set for 5 s on."
  (sg-note "link lost: bnep ~A, handle ~A, held ~D of ~D (taken ~D); ~{~A~^ | ~}"
           *bt-bnep-state* *bt-handle* *bt-held-n* (if *bt-held* (length *bt-held*) 0) *bt-held-at*
           (mapcar (lambda (l) (subseq l 0 (min 60 (length l))))
                   (subseq *bt-log* 0 (min 4 (length *bt-log*)))))
  (setq *sg-redial-at* (+ (ws-now) 5000)))

(defun sg-redial ()
  "Lost and not on the Relays screen: the access point dialled again, every 30 s."
  (when (and *sg-redial-at* (>= (ws-now) *sg-redial-at*) (not *sg-editing*))
    (setq *sg-redial-at* (+ (ws-now) 30000))
    (sg-go-online)
    (when (sg-link-p) (setq *sg-redial-at* nil))))

(defun sg-opening-p (w)
  "W is between its connection's start and its handshake's end."
  (let ((s (ws-state w))) (or (eq s :connecting) (eq s :http))))

(defun sg-relays-tick ()
  "One look at the network and each relay; never waits, but for a name's address."
  (when *sg-signer*
    (unless (= (length *sg-ws*) (length *sg-direct*))     ; the store's, or a new key's
      (setq *sg-ws* (remove nil (mapcar #'ws-for *sg-direct*))))
    (cond ((null *sg-ws*))
          ((not (sg-online-p))
           (cond (*sg-was-online* (sg-link-lost) (sg-relays-close))
                 ;; or it went before the Signer was ever on it: put up since the start (*PD-BT-LINK*, which
                 ;; a disconnect asked for clears; the stack's address can be left from before a reset)
                 ((not (or *sg-redial-at* (sg-link-p) (not (eq (second *pd-bt-link*) :net))))
                  (sg-link-lost)))
           (if (sg-link-p)
               (progn (sg-net-poll) (sg-ask-gateway) (sg-note-silent))
               (progn (setq *sg-asked-since* nil) (sg-redial))))
          ((let ((t0 (sg-ms)))
             (prog1 (sg-net-poll-and-prepare) (sg-spent 1 t0)))
           (setq *sg-was-online* t *sg-asked-since* nil))       ; a key made this tick: no relay ticked
          (t
           (setq *sg-was-online* t *sg-asked-since* nil)
           (let ((t0 (sg-ms)))
             ;; one handler for all of them (each one is ~400 bytes of garbage on the Palm, signalled
             ;; or not): an error takes down the relay it came from, and the rest go on under another
             ;; one handshake at a time: on the Palm a TLS one holds the CPU for seconds a tick,
             ;; and three at once after a redial left the radio unread long enough to drop the link
             ;; again (overnight 2026-12-23: 6 drops in 8 minutes).  A relay down and due waits
             ;; while another is opening.
             (let ((rest *sg-ws*) (was nil) (why nil) (opening nil))
               (dolist (w rest) (when (sg-opening-p w) (setq opening t)))
               (flet ((noted (w)
                        ;; noted as it goes down, and again when it fails another way (its name not found)
                        (when (and (eq (ws-state w) :down) (or (not (eq was :down)) (not (equal why (ws-why w)))))
                          (sg-note "~A: ~A" (ws-host w) (ws-why w)))))
                 (loop while rest
                       do (handler-case
                              (loop while rest
                                    do (let ((w (first rest)))
                                         (setq was (ws-state w) why (ws-why w))
                                         (unless (and opening (eq was :down))
                                           (ws-tick w #'sg-resolve #'sg-relay-opened #'sg-relay-message))
                                         (when (sg-opening-p w) (setq opening t))
                                         (noted w)
                                         (pop rest)))
                            (error (e)
                              (let ((w (pop rest)))
                                (sg-note "~A: ~A" (ws-host w) e)
                                (ws-down w "an error here")
                                (noted w)))))))
             (sg-spent 2 t0))))))

(defvar *sg-tls-prepare* nil "TLS-PREPARE once tls.lisp is in (it sets this), or NIL.")

(defun sg-net-poll-and-prepare ()
  "Online: the frames taken; then, while every relay is down, the TLS key pairs their ClientHellos
will need made first, one a tick and before any connection (no server's clock runs yet) -- true
while that goes on.  Later, refilled when no handshake is under way."
  (sg-net-poll)
  (when *sg-tls-prepare*
    (let ((n 0) (down t))
      (dolist (w *sg-ws*)
        (when (ws-tls w) (incf n))
        (unless (eq (ws-state w) :down) (setq down nil)))
      (let ((made (funcall *sg-tls-prepare* n)))
        (and down made)))))

(defun sg-relays-key ()
  "What SG-RELAYS-STATUS depends on, as a number: looked at every tick, so it makes no garbage."
  (cond ((null *sg-direct*) 0) ((not (sg-online-p)) 1) (t (+ 2 (sg-relays-up)))))

(defun sg-relays-status ()
  "The relays in a few words for the screen, or NIL when there are none."
  (when *sg-direct*
    (cond ((not (sg-online-p)) "Relays: no network")
          ((plusp (sg-relays-up)) (format nil "~D of ~D relays up, ~D answered" (sg-relays-up) (length *sg-ws*) *sg-handled*))
          (t "Relays: connecting..."))))

;;; ---- the screen ------------------------------------------------------------------------------

(defvar *sg-text* "")

(defun sg-words (s)
  (let ((out '()) (cur '()))
    (flet ((end () (when cur (push (coerce (nreverse cur) 'string) out) (setq cur '()))))
      (loop for c across s do (if (char<= c #\Space) (end) (push c cur)))
      (end))
    (nreverse out)))

(defun sg-relays-screen ()
  (setq *sg-editing* t *pd-buttons* '() *pd-kbd-layer* 0
        *sg-text* (if *sg-direct* (format nil "~{~A~^ ~}" *sg-direct*) "wss://"))
  (pd-clear)
  (pd-text 4 30 "Relays, wss:// or ws://:" :fg *pd-grey*)
  (pd-button 250 26 66 26 "Done" (lambda ()
                                   (setq *sg-editing* nil *pd-kbd-sink* nil *pd-text-redraw* nil)
                                   (sg-relays-set (set-difference (sg-words *sg-text*) '("wss://" "ws://") :test #'string=))
                                   (sg-draw))
             :solid)
  (setq *pd-kbd-sink*
        (lambda (k)
          (setq *sg-text* (cond ((eq k :delete) (subseq *sg-text* 0 (max 0 (1- (length *sg-text*)))))
                                ((eq k :enter) (concatenate 'string *sg-text* " "))
                                ((characterp k) (concatenate 'string *sg-text* (string k)))
                                (t *sg-text*)))
          (sg-relays-draw)))
  (setq *pd-text-redraw* #'sg-relays-draw)
  (sg-relays-draw)
  (pd-input-draw))

(defun sg-relays-draw () (pd-text-area 4 56 38 6 *sg-text* :cursor t))

(defvar *sg-dial* 0 "Which of the paired access points is next: one that did not answer gives way to the one after it.")
(defvar *sg-rounds* 0 "How often all of them have been tried since the last address: a phone often takes a few.")

(defun sg-access-points ()
  (remove-if-not (lambda (r) (and (fourth r) (eq (third r) :net))) (pd-bt-rows)))

(defun sg-access-point ()
  "The paired access point to go online by, when we are not."
  (and *sg-direct* *bt-net-fns* (not (sg-online-p))
       (let ((l (sg-access-points))) (and l (nth (mod *sg-dial* (length l)) l)))))

(defun sg-dial-soon ()
  "The Signer opened, and not online: it goes online by itself, once its screen has been seen."
  (when (and (null *sg-redial-at*) (sg-access-point)
             (not (and *bt-handle* (eq (second *pd-bt-link*) :keys))))      ; one link: a keyboard's stays
    (setq *sg-rounds* 0 *sg-redial-at* (+ (ws-now) 1500))))

(defun sg-go-online ()
  "Dial.  No network: the next access point in 3 s; once each has been tried, the first again in 5 (three
times), then in 30."
  (let ((r (sg-access-point)))
    (when r
      (sg-status (format nil "Connecting to ~A..." (second r)))
      (let ((ip (and (pd-bt-radio)
                     (handler-case (funcall (first *bt-net-fns*) (first r) (second r)) (error () nil)))))
        (if ip
            (setq *pd-bt-link* (list (second r) :net) *pd-bt-status* "Online." *sg-redial-at* nil *sg-rounds* 0)
            (progn
              ;; half a link is no start for the next dial
              (when *bt-handle* (handler-case (bt-disconnect) (error () nil)))
              (setq *sg-dial* (mod (1+ *sg-dial*) (length (sg-access-points))))
              (when (zerop *sg-dial*) (incf *sg-rounds*))
              (setq *sg-redial-at* (+ (ws-now) (cond ((plusp *sg-dial*) 3000) ((<= *sg-rounds* 3) 5000) (t 30000))))))
        (sg-note (if ip "online: ~A" "no network: ~A") (or ip (first *bt-log*) "no answer")))))
  (sg-draw))

(dolist (f '(sg-random sg-mem32 sg-local-ip sg-tcp-out sg-dotted sg-resolve sg-link-p sg-online-p sg-ask-gateway sg-arp-in sg-net-frame sg-net-poll sg-net-poll-and-prepare
             sg-relays-set sg-relays-close sg-relays-up sg-relay-opened sg-relay-names sg-http-date sg-relay-message
             sg-relays-publish sg-relays-tick sg-relays-key sg-relays-status sg-words sg-relays-screen sg-relays-draw
             sg-access-points sg-access-point sg-dial-soon sg-go-online sg-radio-hold sg-link-lost sg-redial sg-note-silent))
  (compile f))
(setq *sg-relays-p* t)
