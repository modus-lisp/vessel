;;;; tools/palm/signer/tls.lisp -- TLS 1.3 under the Signer's WebSocket: wss:// to a relay with no
;;;; forwarder in between.  Like ws.lisp nothing here waits: TLS-PUMP takes what TCP has brought,
;;;; answers it, and returns.  WS-TICK drives it through the %LN- functions (ws.lisp).
;;;;
;;;; ONE SUITE.  TLS_CHACHA20_POLY1305_SHA256 with an X25519 key share, nothing else offered: no TLS 1.2,
;;;; no HelloRetryRequest (a server that asks for another group is refused), no resumption.  Every
;;;; public relay tried takes it (relay.damus.io, relay.primal.net, nos.lol: 2026-12-19).
;;;;
;;;; THE SERVER IS AUTHENTICATED as seal does it, with seal's code: the leaf names the host, the chain
;;;; links verify (seal VERIFY-CERT-SIGNATURE, which remembers what verified, so the next handshake
;;;; to a relay skips the intermediates' arithmetic), every issuer is a CA, the top is signed by -- or
;;;; is -- a root in *TLS-ROOTS*, and the server's CertificateVerify is checked with the leaf's key.
;;;; The roots are the build machine's CA bundle, as every image of ours that speaks TLS has them
;;;; (vessel zero-boot, kiln), cut to what path validation reads: subject, key, expiry
;;;; (tls-roots.lisp makes them).
;;;;
;;;; THE CLOCK.  Validity needs the time, and the Signer sets its clock from the bridge or from the
;;;; first relay's Date header -- which now comes over this.  Until then the Palm's RTC is all there
;;;; is (local time, maybe hours off), so before the clock is set a certificate must not have
;;;; expired by the later of the RTC and *TLS-BUILT* (the image's build time), and not-before is not
;;;; checked.  Once set, both ends are.
;;;;
;;;; FINISHED FIRST, THE CHECKS AFTER.  A server waits only so long for the client's Finished
;;;; (Cloudflare's relay.damus.io and relay.primal.net: 16 s from the ClientHello; nos.lol 61 s),
;;;; and the Palm's signature checks take longer than that.  So the Finished goes as soon as the keys
;;;; are known (X25519 and the server's Finished, both quick), and the server is authenticated after
;;;; it, in state :VERIFY -- before anything of ours is sent under the keys or anything of theirs is
;;;; read: until then TLS-STATE says :SYN, TLS-WRITE holds, TLS-READ returns nothing, and a failed
;;;; check resets the connection as before.  One thing may go first: what was written before the
;;;; handshake ended, on a connection opened EARLY -- the WebSocket upgrade, which says only what the
;;;; ClientHello's server name already did.  Cloudflare closes a connection that has sent no request
;;;; 15 s after its handshake, too; ws.lisp opens EARLY unless the path has a query (a token, maybe).
;;;; The checks wait while another connection is between
;;;; connecting and its Finished (its clock running: 15 s from connecting to the ClientHello at
;;;; Cloudflare), for up to 20 s.

(in-package :modus.mvm)

(defvar *tls-roots* nil
  "The trust anchors: one octet vector of records [subject length (2), subject (the DN as seal's
X.509 parser renders it), SPKI length (2), SPKI DER, not-after (5, universal time)].")
(defvar *tls-built* 0 "Universal time of the build: the clock is never taken to be earlier.")

(defun tls-use-roots (v)
  "Take V, tls-roots.lisp's records, as the trust anchors; its first record, of no subject and
no key, carries the build time."
  (when (and v (>= (length v) 9) (= 0 (aref v 0) (aref v 1) (aref v 2) (aref v 3)))
    (setq *tls-built* (+ (* 4294967296 (aref v 4)) (* 16777216 (aref v 5)) (* 65536 (aref v 6))
                         (* 256 (aref v 7)) (aref v 8))))
  (setq *tls-roots* v))
(defvar *tls-root-keys* '() "(SPKI DER . seal SPKI struct) of the roots used, parsed once.")

(defconstant +tls-record-max+ 18432 "2^14 + 2048: the largest ciphertext RFC 8446 allows a server.")
(defconstant +tls-fragment+ 4096 "The most plaintext we put in one record.")

(defstruct tl
  tcp host
  (state :hello)                        ; :hello :sh :flight :verify :open :closed
  (why nil)
  (rbuf (%octets 0))                    ; TCP bytes not yet a whole record
  (hs (%octets 0))                      ; handshake bytes not yet a whole message
  th                                    ; the transcript's SHA-256, running
  priv                                  ; our X25519 scalar
  chs shs cap sap                       ; traffic secrets: handshake, then application
  ckey civ skey siv (cseq 0) (sseq 0)   ; the keys in use each way
  (certs '())                           ; the server's chain, parsed, leaf first
  (early nil)                           ; what was written goes at our Finished, not after the checks
  (times '())                           ; (phase . WS-NOW), newest first: TLS-TIMES
  (cv nil)                              ; its CertificateVerify, checked in :VERIFY: (code sig signed)
  (since 0)                             ; when :VERIFY began (WS-NOW)
  (out '())                             ; plaintext written before the handshake ended, oldest first
  (in '())                              ; plaintext received, newest first
  (fin nil))                            ; the server said close_notify

;;; ---- small pieces ------------------------------------------------------------------------------

(defun %tl-bytes (&rest bytes)
  (let ((v (%octets (length bytes)))) (dotimes (i (length bytes) v) (setf (aref v i) (nth i bytes)))))

(defun %tl-cat (&rest vs)
  (let ((v (%octets (reduce #'+ vs :key #'length))) (at 0))
    (dolist (p vs v) (replace v p :start1 at) (incf at (length p)))))

(defun %tl-u24 (v i) (+ (* 65536 (aref v i)) (%get16 v (+ i 1))))

(defun %tl-hex (s)
  "The octets hex string S spells (tls-roots.lisp writes *TLS-ROOTS* so)."
  (let ((v (%octets (floor (length s) 2))))
    (dotimes (i (length v) v) (setf (aref v i) (parse-integer s :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defvar *tls-live* '() "The connections not closed: a check in :VERIFY waits for the others' Finished.")

(defun %tl-fail (tl why)
  (unless (eq (tl-state tl) :closed)
    (setf (tl-state tl) :closed (tl-why tl) (or why "TLS failed") (tl-out tl) '() (tl-in tl) '()
          *tls-live* (remove tl *tls-live*))
    (tcp-shut (tl-tcp tl))))

;;; ---- the key schedule (RFC 8446 7.1, SHA-256) -----------------------------------------------------

(defun %tl-th (tl)
  "The transcript's hash so far."
  (let ((s (natrium:make-sha256-state)))
    (natrium:sha256-copy-state (tl-th tl) s)
    (natrium:sha256-final-into s (%octets 32))))

(defun %tl-label (secret label context n)
  "HKDF-Expand-Label."
  (let* ((l (%ascii (concatenate 'string "tls13 " label)))
         (info (%tl-cat (%tl-bytes (ash n -8) (logand n 255) (length l)) l
                        (%tl-bytes (length context)) context)))
    (natrium:hkdf-expand #'natrium:hmac-sha256 32 secret info n)))

(defun %tl-extract (salt ikm) (natrium:hkdf-extract #'natrium:hmac-sha256 32 salt ikm))

(defun %tl-derived (secret) (%tl-label secret "derived" (natrium:sha256 (%octets 0)) 32))

(defun %tl-finished (secret th)
  (natrium:hmac-sha256 (%tl-label secret "finished" (%octets 0) 32) th))

(defun %tl-keys (tl secret client)
  (let ((k (%tl-label secret "key" (%octets 0) 32)) (iv (%tl-label secret "iv" (%octets 0) 12)))
    (if client
        (setf (tl-ckey tl) k (tl-civ tl) iv (tl-cseq tl) 0)
        (setf (tl-skey tl) k (tl-siv tl) iv (tl-sseq tl) 0))))

;;; ---- records -----------------------------------------------------------------------------------------

(defun %tl-nonce (iv seq)
  (let ((n (copy-seq iv)))
    (dotimes (i 4 n) (setf (aref n (- 11 i)) (logxor (aref n (- 11 i)) (logand (ash seq (* -8 i)) 255))))))

(defun %tl-seal (tl type data)
  "DATA (at most +TLS-FRAGMENT+ octets) of content TYPE as one encrypted record."
  (let* ((inner (%tl-cat data (%tl-bytes type))) (n (+ (length inner) 16))
         (head (%tl-bytes 23 3 3 (ash n -8) (logand n 255))))
    (multiple-value-bind (ct tag)
        (natrium:chacha20-poly1305-encrypt (tl-ckey tl) (%tl-nonce (tl-civ tl) (tl-cseq tl)) inner head)
      (incf (tl-cseq tl))
      (%tl-cat head ct tag))))

(defun %tl-open (tl rec)
  "(values type content) of encrypted record REC, or NIL if it does not authenticate."
  (let ((n (- (length rec) 21)))                ; the ciphertext's length: header 5, tag 16
    (when (>= n 1)
      (let ((pt (natrium:chacha20-poly1305-decrypt (tl-skey tl) (%tl-nonce (tl-siv tl) (tl-sseq tl))
                                                   (subseq rec 5 (+ 5 n)) (subseq rec (+ 5 n))
                                                   (subseq rec 0 5))))
        (when pt
          (incf (tl-sseq tl))
          (let ((end (1- (length pt))))
            (loop while (and (>= end 0) (zerop (aref pt end))) do (decf end))
            (when (>= end 0) (values (aref pt end) (subseq pt 0 end)))))))))

(defun %tl-send (tl type data)
  "DATA as records of TYPE, encrypted under the client keys in use."
  (let ((at 0) (n (length data)))
    (loop (let ((k (min +tls-fragment+ (- n at))))
            (tcp-write (tl-tcp tl) (%tl-seal tl type (subseq data at (+ at k))))
            (incf at k)
            (when (>= at n) (return))))))

;;; ---- ClientHello / ServerHello ---------------------------------------------------------------------

(defun %tl-ext (type data) (%tl-cat (%tl-bytes (ash type -8) (logand type 255) (ash (length data) -8) (logand (length data) 255)) data))

(defvar *tls-spares* '()
  "Ephemeral X25519 key pairs (PRIV . PUB) made ahead (TLS-PREPARE), each used once: a ClientHello
then goes as soon as TCP is up -- Cloudflare closes a connection with none in 15 s, and the Palm
takes seconds a key.")

(defun %tl-mark (tl phase)
  "PHASE (a string: a keyword's name may print as another's on the Palm -- :HELLO came out :FOLDED2)."
  (push (cons phase (ws-now)) (tl-times tl)))

(defun tls-times (tl)
  "When TL reached each phase, as text: milliseconds from its start."
  (let ((t0 (cdr (car (last (tl-times tl))))))
    (format nil "~{~A~^, ~}" (mapcar (lambda (m) (format nil "~A ~D" (car m) (- (cdr m) t0)))
                                     (rest (reverse (tl-times tl)))))))

(defun tls-prepare (&optional (n 3))
  "One more key pair for *TLS-SPARES* if it has fewer than N and no handshake is under way (none of
our arithmetic in a server's clock): true if one was made."
  (when (and (< (length *tls-spares*) n)
             (notany (lambda (o) (member (tl-state o) '(:hello :sh :flight :verify))) *tls-live*))
    (let ((priv (natrium:random-bytes 32)))
      (push (cons priv (natrium:x25519-base priv)) *tls-spares*)
      t)))

(defun %tl-client-hello (tl)
  (let* ((pair (or (pop *tls-spares*) (let ((p (natrium:random-bytes 32))) (cons p (natrium:x25519-base p)))))
         (priv (car pair)) (pub (cdr pair))
         (host (%ascii (tl-host tl))) (hn (length host))
         (alpn (%ascii "http/1.1"))
         (exts (%tl-cat
                (%tl-ext 0 (%tl-cat (%tl-bytes (ash (+ hn 3) -8) (logand (+ hn 3) 255) 0 (ash hn -8) (logand hn 255)) host))
                (%tl-ext 10 (%tl-bytes 0 2 0 #x1d))                          ; x25519
                ;; ECDSA P-256/P-384, RSA-PSS, and PKCS#1 (which certificate signatures use)
                (%tl-ext 13 (%tl-bytes 0 16 4 3 5 3 8 4 8 5 8 6 4 1 5 1 6 1))
                (%tl-ext 16 (%tl-cat (%tl-bytes 0 (1+ (length alpn)) (length alpn)) alpn))
                (%tl-ext 43 (%tl-bytes 2 3 4))                               ; TLS 1.3
                (%tl-ext 51 (%tl-cat (%tl-bytes 0 36 0 #x1d 0 32) pub))))
         (body (%tl-cat (%tl-bytes 3 3) (natrium:random-bytes 32)
                        (%tl-bytes 32) (natrium:random-bytes 32)             ; a session id: middleboxes
                        (%tl-bytes 0 2 #x13 #x03 1 0)                        ; CHACHA20_POLY1305_SHA256; no compression
                        (%tl-bytes (ash (length exts) -8) (logand (length exts) 255)) exts))
         (msg (%tl-cat (%tl-bytes 1 0 (ash (length body) -8) (logand (length body) 255)) body)))
    (setf (tl-priv tl) priv (tl-th tl) (natrium:make-sha256-state))
    (natrium:sha256-update (tl-th tl) msg)
    (tcp-write (tl-tcp tl) (%tl-cat (%tl-bytes 22 3 1 (ash (length msg) -8) (logand (length msg) 255)) msg))))

(defparameter +tls-hrr-random+
  (let ((v (%octets 32)) (s "CF21AD74E59A6111BE1D8C021E65B891C2A211167ABB8C5E079E09E2C8A8339C"))
    (dotimes (i 32 v) (setf (aref v i) (parse-integer s :start (* 2 i) :end (+ 2 (* 2 i)) :radix 16)))))

(defun %tl-server-hello (tl msg)
  "MSG, the whole ServerHello: the handshake keys from its share."
  (let* ((n (length msg)) (sid (aref msg 38)) (at (+ 39 sid)) (version nil) (share nil))
    (when (equalp (subseq msg 6 38) +tls-hrr-random+) (error "the server asked for another key share"))
    (unless (= (%get16 msg at) #x1303) (error "the server chose another cipher suite"))
    (let ((end (min n (+ at 5 (%get16 msg (+ at 3))))))
      (setq at (+ at 5))
      (loop while (<= (+ at 4) end)
            do (let ((type (%get16 msg at)) (len (%get16 msg (+ at 2))))
                 (case type
                   (43 (setq version (%get16 msg (+ at 4))))
                   (51 (when (and (= (%get16 msg (+ at 4)) #x1d) (= (%get16 msg (+ at 6)) 32))
                         (setq share (subseq msg (+ at 8) (+ at 40))))))
                 (incf at (+ 4 len)))))
    (unless (eql version #x0304) (error "the server does not speak TLS 1.3"))
    (unless share (error "no X25519 share from the server"))
    (natrium:sha256-update (tl-th tl) msg)
    (let* ((ecdhe (natrium:x25519 (tl-priv tl) share))
           (hs (%tl-extract (%tl-derived (%tl-extract (%octets 32) (%octets 32))) ecdhe))
           (th (%tl-th tl)))
      (setf (tl-priv tl) nil
            (tl-chs tl) (%tl-label hs "c hs traffic" th 32)
            (tl-shs tl) (%tl-label hs "s hs traffic" th 32)
            ;; the master secret, kept where the application secrets will be until Finished
            (tl-cap tl) (%tl-extract (%tl-derived hs) (%octets 32)))
      (%tl-keys tl (tl-chs tl) t)
      (%tl-keys tl (tl-shs tl) nil))))

;;; ---- the server's encrypted flight -----------------------------------------------------------------

(defun %tl-scheme (code)
  "(values scheme hash) of a TLS SignatureScheme seal verifies, or NIL."
  (case code
    (#x0403 (values :ecdsa :sha256)) (#x0503 (values :ecdsa :sha384))
    (#x0804 (values :rsa-pss :sha256)) (#x0805 (values :rsa-pss :sha384)) (#x0806 (values :rsa-pss :sha512))))

(defun %tl-certificates (tl msg)
  (let* ((at (+ 5 (aref msg 4))) (end (min (length msg) (+ at 3 (%tl-u24 msg at)))) (certs '()))
    (incf at 3)
    (loop while (< (+ at 3) end)
          do (let ((n (%tl-u24 msg at)))
               (push (seal::parse-certificate (subseq msg (+ at 3) (+ at 3 n))) certs)
               (setq at (+ at 3 n 2 (%get16 msg (+ at 3 n))))))
    (unless certs (error "the server sent no certificate"))
    (setf (tl-certs tl) (nreverse certs))))

(defun %tl-certificate-verify (tl msg)
  "Kept for :VERIFY: the signature, and what it must sign (the transcript up to here)."
  (setf (tl-cv tl)
        (list (%get16 msg 4) (subseq msg 8 (+ 8 (%get16 msg 6)))
              (%tl-cat (make-array 64 :element-type '(unsigned-byte 8) :initial-element 32)
                       (%ascii "TLS 1.3, server CertificateVerify") (%tl-bytes 0) (%tl-th tl)))))

(defun %tl-check-cv (tl)
  (destructuring-bind (code sig signed) (or (tl-cv tl) (error "the server sent no CertificateVerify"))
    (multiple-value-bind (scheme hash) (%tl-scheme code)
      (let ((leaf (first (tl-certs tl))))
        (unless (and scheme leaf (seal::verify-signature (seal::certificate-spki leaf) scheme hash nil signed sig))
          (error "the server's CertificateVerify does not verify"))))))

(defun %tl-now ()
  "(values now set): the clock, and whether it has been set since boot."
  (let ((set (and (boundp '*sg-clock*) (symbol-value '*sg-clock*))))
    (values (if set (get-universal-time) (max (get-universal-time) *tls-built*)) set)))

(defun %tl-root-key (spki)
  (or (cdr (assoc spki *tls-root-keys* :test #'equalp))
      (let ((k (seal::parse-spki (seal::der-read spki 0) spki)))
        (push (cons spki k) *tls-root-keys*)
        k)))

(defun %tl-anchor (top now)
  "True if TOP is a root, or a root signed it: *TLS-ROOTS* read for both."
  (let ((v *tls-roots*) (at 0) (issuer (seal::certificate-issuer top)) (subject (seal::certificate-subject top)))
    (loop while (and v (< at (length v)))
          do (let* ((sn (%get16 v at)) (s (map 'string #'code-char (subseq v (+ at 2) (+ at 2 sn))))
                    (kn (%get16 v (+ at 2 sn))) (spki (subseq v (+ at 4 sn) (+ at 4 sn kn)))
                    (after (+ (* 4294967296 (aref v (+ at 4 sn kn))) (* 65536 (%get16 v (+ at 5 sn kn)))
                              (%get16 v (+ at 7 sn kn)))))
               (when (and (> after now)
                          (or (and (string= s subject) (equalp spki (seal::spki-raw (seal::certificate-spki top))))
                              (and (string= s issuer)
                                   (seal::verify-cert-signature
                                    top (seal::make-certificate :subject s :spki (%tl-root-key spki))))))
                 (return-from %tl-anchor t))
               (setq at (+ at 9 sn kn))))
    nil))

(defun %tl-validate (tl)
  "The chain names TL's host, is in date, links up by CAs' signatures, and ends at a root."
  (let ((certs (tl-certs tl)))
    (unless (seal::certificate-matches-host-p (first certs) (tl-host tl))
      (error "the certificate is not for ~A" (tl-host tl)))
    (multiple-value-bind (now set) (%tl-now)
      (let ((chain (seal::build-ordered-chain certs)))
        (dolist (c chain)
          (let ((nb (seal::certificate-not-before-univ c)) (na (seal::certificate-not-after-univ c)))
            (unless (and na (> na now)) (error "a certificate has expired: ~A" (seal::certificate-subject c)))
            (when (and set (or (null nb) (< now nb))) (error "a certificate is not valid yet"))))
        (loop for (child parent) on chain while parent
              do (unless (seal::certificate-ca-p parent) (error "an issuer is not a CA: ~A" (seal::certificate-subject parent)))
                 (unless (seal::verify-cert-signature child parent)
                   (error "a signature in the chain does not verify: ~A" (seal::certificate-subject child))))
        (unless (%tl-anchor (car (last chain)) now)
          (error "the chain does not end at a trusted root (~A)" (seal::certificate-issuer (car (last chain)))))))))

(defun %tl-server-finished (tl msg)
  (unless (equalp (subseq msg 4) (%tl-finished (tl-shs tl) (%tl-th tl)))
    (error "the server's Finished does not verify"))
  (natrium:sha256-update (tl-th tl) msg)
  ;; our Finished under the handshake keys, after the change_cipher_spec middleboxes expect
  (let* ((th (%tl-th tl)) (master (tl-cap tl))
         (mine (%tl-cat (%tl-bytes 20 0 0 32) (%tl-finished (tl-chs tl) th))))
    (setf (tl-cap tl) (%tl-label master "c ap traffic" th 32)
          (tl-sap tl) (%tl-label master "s ap traffic" th 32))
    (tcp-write (tl-tcp tl) (%tl-bytes 20 3 3 0 1 1))
    (%tl-send tl 22 mine)
    (%tl-keys tl (tl-cap tl) t)
    (%tl-keys tl (tl-sap tl) nil)
    (setf (tl-state tl) :verify (tl-since tl) (ws-now) (tl-chs tl) nil (tl-shs tl) nil)
    (%tl-mark tl "finished")
    (when (tl-early tl)
      (dolist (d (tl-out tl)) (%tl-send tl 23 d))
      (setf (tl-out tl) '()))))

(defun %tl-verify (tl)
  "The server authenticated (see FINISHED FIRST above), then what was held sent: :OPEN."
  (%tl-validate tl)
  (%tl-check-cv tl)
  (setf (tl-state tl) :open (tl-certs tl) '() (tl-cv tl) nil)
  (%tl-mark tl "checked")
  (dolist (d (tl-out tl)) (%tl-send tl 23 d))
  (setf (tl-out tl) '()))

(defun %tl-verify-now-p (tl)
  "No other connection is between connecting and its Finished (a server's clock running: Cloudflare
also closes a connection with no ClientHello in 15 s), or we have waited 20 s."
  (or (> (- (ws-now) (tl-since tl)) 20000)
      (notany (lambda (o) (and (not (eq o tl)) (member (tl-state o) '(:hello :sh :flight)))) *tls-live*)))

(defun %tl-handshake (tl)
  "Act on each whole handshake message in TL's handshake bytes."
  (loop
    (let ((b (tl-hs tl)))
      (when (< (length b) 4) (return))
      (let ((n (+ 4 (%tl-u24 b 1))))
        (when (< (length b) n) (return))
        (when (> n 32768) (error "a handshake message too long for the Palm"))
        (let ((msg (subseq b 0 n)) (type (aref b 0)))
          (setf (tl-hs tl) (subseq b n))
          (case (tl-state tl)
            (:sh (unless (= type 2) (error "expected the ServerHello"))
                 (%tl-server-hello tl msg)
                 (%tl-mark tl "keys")
                 (setf (tl-state tl) :flight))
            (:flight
             (case type
               (8 (natrium:sha256-update (tl-th tl) msg))
               (11 (%tl-certificates tl msg) (natrium:sha256-update (tl-th tl) msg))
               (15 (%tl-certificate-verify tl msg) (natrium:sha256-update (tl-th tl) msg))
               (20 (%tl-server-finished tl msg) (return))
               (t (error "an unexpected handshake message (~D)" type))))
            ((:verify :open)
             (case type
               (24                                  ; KeyUpdate
                (setf (tl-sap tl) (%tl-label (tl-sap tl) "traffic upd" (%octets 0) 32))
                (%tl-keys tl (tl-sap tl) nil)
                (when (= (aref msg 4) 1)
                  (%tl-send tl 22 (%tl-bytes 24 0 0 1 0))
                  (setf (tl-cap tl) (%tl-label (tl-cap tl) "traffic upd" (%octets 0) 32))
                  (%tl-keys tl (tl-cap tl) t)))
               (t nil)))))))))                       ; NewSessionTicket: not kept

(defun %tl-record (tl)
  "Act on one whole record from TL's TCP bytes: true if there was one."
  (let ((b (tl-rbuf tl)))
    (when (< (length b) 5) (return-from %tl-record nil))
    (let ((n (+ 5 (%get16 b 3))) (type (aref b 0)))
      (when (> n (+ 5 +tls-record-max+)) (error "a record too long"))
      (when (< (length b) n) (return-from %tl-record nil))
      (let ((rec (subseq b 0 n)))
        (setf (tl-rbuf tl) (subseq b n))
        (case type
          (20 nil)                                   ; change_cipher_spec
          (21 (error "the server sent alert ~D" (if (> n 6) (aref rec 6) 0)))
          (22 (unless (eq (tl-state tl) :sh) (error "a plaintext handshake record after the ServerHello"))
              (setf (tl-hs tl) (%tl-cat (tl-hs tl) (subseq rec 5)))
              (%tl-handshake tl))
          (23 (when (eq (tl-state tl) :sh) (error "an encrypted record before the ServerHello"))
              (multiple-value-bind (inner data) (%tl-open tl rec)
                (case inner
                  ((nil) (error "a record does not authenticate"))
                  (22 (setf (tl-hs tl) (%tl-cat (tl-hs tl) data)) (%tl-handshake tl))
                  (23 (unless (member (tl-state tl) '(:verify :open)) (error "application data before the handshake ended"))
                      (when (plusp (length data)) (push data (tl-in tl))))
                  (21 (if (and (> (length data) 1) (= (aref data 1) 0))
                          (setf (tl-fin tl) t)
                          (error "the server sent alert ~D" (if (> (length data) 1) (aref data 1) 0))))
                  (t (error "an unknown record type inside (~D)" inner)))))
          (t (error "an unknown record type (~D)" type)))
        t))))

;;; ---- the connection, as ws.lisp sees it -------------------------------------------------------------

(defun tls-open (ip port host &optional early)
  "A TLS connection to HOST (the name it must prove) at IP and PORT, begun: its handshake follows.
EARLY: what is written before the handshake ends is sent before the server is authenticated."
  (let ((tl (make-tl :tcp (tcp-open ip port) :host host :early early)))
    (%tl-mark tl "start")
    (push tl *tls-live*)
    tl))

(defun tls-pump (tl)
  "Send what may go, take what has come, and answer it."
  (let ((c (tl-tcp tl)))
    (unless (eq (tl-state tl) :closed)
      (tcp-pump c)
      (when (and (eq (tl-state tl) :hello) (eq (tc-state c) :open))
        (%tl-mark tl "tcp")
        (%tl-client-hello tl)
        (%tl-mark tl "hello")
        (setf (tl-state tl) :sh))
      (let ((d (tcp-read c)))
        (when d (setf (tl-rbuf tl) (if (zerop (length (tl-rbuf tl))) d (%tl-cat (tl-rbuf tl) d)))))
      ;; the handler only when there is work for it: one costs ~400 bytes of garbage on the Palm
      ;; even when nothing is signalled (measured), and this runs every tick for every relay
      (when (or (>= (length (tl-rbuf tl)) 5) (eq (tl-state tl) :verify))
        (handler-case (progn (loop while (and (not (eq (tl-state tl) :closed)) (%tl-record tl)))
                             (when (and (eq (tl-state tl) :verify) (%tl-verify-now-p tl)) (%tl-verify tl)))
          (error (e) (%tl-fail tl (princ-to-string e)))))
      (when (and (eq (tc-state c) :closed) (not (eq (tl-state tl) :closed)))
        (%tl-fail tl (tc-why c))))))

(defun tls-write (tl octets)
  "OCTETS sent once the handshake is done (now, if it is)."
  (case (tl-state tl)
    (:closed nil)
    (:open (%tl-send tl 23 octets) (tcp-pump (tl-tcp tl)))
    (t (setf (tl-out tl) (append (tl-out tl) (list octets))))))

(defun tls-read (tl)
  "What has come since the last read, as one octet vector, or NIL (nothing before the server is
authenticated)."
  (when (and (tl-in tl) (eq (tl-state tl) :open))
    (let ((l (reverse (tl-in tl))))
      (setf (tl-in tl) '())
      (apply #'%tl-cat l))))

(defun tls-state (tl)
  "As TC-STATE: :SYN while connecting or shaking hands, :OPEN, :CLOSED."
  (case (tl-state tl) (:open :open) (:closed :closed) (t :syn)))

(defun tls-fin (tl) (or (tl-fin tl) (and (eq (tl-state tl) :open) (tc-fin (tl-tcp tl)))))

(defun tls-shut (tl)
  "Done with TL: close_notify if it was open, then the TCP connection reset."
  (when (eq (tl-state tl) :open) (ignore-errors (%tl-send tl 21 (%tl-bytes 1 0))))
  (%tl-fail tl "closed here"))

(dolist (f '(%tl-bytes %tl-cat %tl-u24 %tl-fail %tl-th %tl-label %tl-extract %tl-derived %tl-finished %tl-keys
             %tl-nonce %tl-seal %tl-open %tl-send %tl-ext %tl-client-hello %tl-server-hello %tl-scheme
             %tl-certificates %tl-certificate-verify %tl-check-cv %tl-now %tl-root-key %tl-anchor %tl-validate
             %tl-server-finished %tl-verify %tl-verify-now-p %tl-mark tls-times tls-prepare %tl-handshake %tl-record tls-open tls-pump tls-write tls-read tls-state
             tls-fin tls-shut tls-use-roots %tl-hex make-tl))
  (compile f))

;; the Palm: the build's roots, the payload entry tls-roots.bin (put before this file); and the
;; radio read through the handshake's seconds of arithmetic (relays.lisp SG-RADIO-HOLD)
(when (fboundp (quote iphone-file))
  (tls-use-roots (funcall (quote iphone-file) "tls-roots.bin")))
(when (fboundp (quote sg-radio-hold))
  (setq natrium::*work-hook* (function sg-radio-hold) seal::*work-hook* (function sg-radio-hold)))
;; relays.lisp's tick calls it through this, not by name
(when (boundp (quote *sg-tls-prepare*)) (setq *sg-tls-prepare* (function tls-prepare)))
