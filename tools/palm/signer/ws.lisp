;;;; tools/palm/signer/ws.lisp -- relays without the bridge: a small TCP client and a WebSocket one
;;;; over it (ws://, and wss:// through tls.lisp), for the Signer.  Nothing here waits: the desk's tick calls
;;;; WS-TICK, which takes what has come, sends what may go, and returns.
;;;;
;;;; PLAINTEXT.  What goes over it is NIP-46's kind-24133 events: their content is sealed (NIP-44)
;;;; and every event signed, so the path between reads who talks to whom, when and how much, and can
;;;; drop messages -- it cannot read or forge a request.  Public relays mostly answer port 80 with a
;;;; redirect to https; a relay of one's own, or a forwarder to wss:// on the access point, takes it.
;;;;
;;;; WHY NOT net/ip.lisp's TCP.  It has one connection, waits inside its calls, and never sends a
;;;; lost segment again.  This keeps its IP below and does: several connections, retransmission with
;;;; backoff, and what comes early kept until the hole before it is filled.
;;;;
;;;; The file is portable but for *TCP-OUT*, which the Palm's glue (relays.lisp) and the test
;;;; (tools/palm/signer/ws-test.lisp, a lossy peer on SBCL) each set.

(in-package :modus.mvm)

;;; ---- TCP ---------------------------------------------------------------------------------------

(defconstant +tcp-mss+ 1360 "The most data a segment carries either way: under BNEP's 1500.")
(defconstant +tcp-window+ 8160 "What we offer: the link queues few frames while the desk computes.")

(defvar *tcp-out* nil "(lambda (dst-ip segment)): sends SEGMENT (octets: header and data) as IP protocol 6.")
(defvar *tcp-local-ip* nil "(lambda ()): our address as an integer, for the checksum.")
(defvar *tcp-random* nil "(lambda (n)): N random octets (ports, sequence numbers, frame masks).")
(defvar *tcp-conns* '() "The open connections.")

(defstruct tc
  ip port lport
  (state :syn)                          ; :syn :open :closed
  (why nil)                             ; why it closed
  (una 0) (nxt 0)                       ; oldest unacknowledged, next to send (mod 2^32)
  (rcv 0)                               ; next expected (mod 2^32)
  (wnd 0)                               ; what the peer takes
  (unacked '())                         ; (seq flags data) oldest first
  (pending '())                         ; octet vectors not sent yet, oldest first
  (in '())                              ; octet vectors received, newest first
  (early '())                           ; (seq . octets) past a hole, within the window
  (fin nil)                             ; the peer closed its side
  (rto 1000) (tries 0) (sent-at 0)
  (recover nil)                         ; after a loss: what had been sent by then
  (ack-due nil))

(defun %octets (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))
(defun %text (octets &optional (start 0) (end (length octets)))
  "OCTETS[START,END) as a string, a character each.  A loop: (MAP 'STRING ...) makes 33 bytes a character
on Modus and holds them until it is done, so three relays with one 8 KB request ended the Palm's heap."
  (let ((s (make-string (- end start))))
    (loop for i from start below end for k from 0 do (setf (char s k) (code-char (aref octets i))))
    s))
(defun %join (vectors)
  "The octets of VECTORS, a list, one after another.  (CONCATENATE: 5 bytes made for each.)"
  (let ((v (%octets (reduce #'+ vectors :key #'length))) (at 0))
    (dolist (p vectors v) (replace v p :start1 at) (incf at (length p)))))
(defun %seq+ (a n) (logand (+ a n) #xFFFFFFFF))
(defun %seq- (a b) "A - B as a signed distance."
  (let ((d (logand (- a b) #xFFFFFFFF))) (if (>= d #x80000000) (- d #x100000000) d)))
(defun %put16 (v i n) (setf (aref v i) (logand (ash n -8) 255) (aref v (1+ i)) (logand n 255)))
(defun %put32 (v i n) (%put16 v i (logand (ash n -16) #xFFFF)) (%put16 v (+ i 2) (logand n #xFFFF)))
(defun %get16 (v i) (+ (* 256 (aref v i)) (aref v (1+ i))))
(defun %get32 (v i) (+ (* 65536 (%get16 v i)) (%get16 v (+ i 2))))

(defvar *ws-units-per-ms* (max 1 (floor internal-time-units-per-second 1000)))
(defun ws-now ()
  "Milliseconds, from any start.  On Modus the board's own counter, a fixnum for six days: its
microsecond clock is a bignum after nine minutes on a 32-bit board (2^29 us), and (* 1000 ...) of
it before the floor was another -- 109 us and 337 bytes a call on the Palm (measured), a dozen
calls a tick; the counter is 3 us and nothing."
  #+modus (let ((hz (cntfrq)))
            (if (and (integerp hz) (> hz 0))
                (let ((k (rdtsc))) (+ (* (floor k hz) 1000) (floor (* (mod k hz) 1000) hz)))
                (floor (get-internal-real-time) *ws-units-per-ms*)))
  #-modus (floor (get-internal-real-time) *ws-units-per-ms*))

(defun tcp-sum (seg src dst)
  "The checksum of SEG (its own field zero) between addresses SRC and DST."
  (let ((sum (+ 6 (length seg) (ash src -16) (logand src #xFFFF) (ash dst -16) (logand dst #xFFFF)))
        (n (length seg)))
    (loop for i from 0 below (1- n) by 2 do (incf sum (%get16 seg i)))
    (when (oddp n) (incf sum (* 256 (aref seg (1- n)))))
    (setq sum (+ (logand sum #xFFFF) (ash sum -16)))
    (setq sum (+ (logand sum #xFFFF) (ash sum -16)))
    (logxor sum #xFFFF)))

(defun %tc-emit (c seq flags data)
  (let* ((syn (logtest flags 2)) (h (if syn 24 20)) (n (length data)) (s (%octets (+ h n))))
    (%put16 s 0 (tc-lport c)) (%put16 s 2 (tc-port c)) (%put32 s 4 seq)
    (when (logtest flags 16) (%put32 s 8 (tc-rcv c)))
    (setf (aref s 12) (if syn #x60 #x50) (aref s 13) flags)
    (%put16 s 14 +tcp-window+)
    (when syn (setf (aref s 20) 2 (aref s 21) 4) (%put16 s 22 +tcp-mss+))
    (when (plusp n) (replace s data :start1 h))
    (%put16 s 16 (tcp-sum s (funcall *tcp-local-ip*) (tc-ip c)))
    (when (logtest flags 16) (setf (tc-ack-due c) nil))
    (funcall *tcp-out* (tc-ip c) s)))

(defun %tc-transmit (c flags data)
  "A segment that takes sequence space: sent, and kept until it is acknowledged."
  (let ((seq (tc-nxt c)))
    (unless (tc-unacked c) (setf (tc-sent-at c) (ws-now) (tc-tries c) 0 (tc-rto c) 1000))
    (setf (tc-unacked c) (append (tc-unacked c) (list (list seq flags data)))
          (tc-nxt c) (%seq+ seq (+ (length data) (if (logtest flags 3) 1 0))))
    (%tc-emit c seq flags data)))

(defun %tc-drop (c why)
  (setf (tc-state c) :closed (tc-why c) (or (tc-why c) why) (tc-unacked c) '() (tc-pending c) '() (tc-early c) '())
  (setq *tcp-conns* (remove c *tcp-conns*)))

(defun tcp-open (ip port)
  "A connection to IP (an integer) and PORT, begun: :SYN now, :OPEN or :CLOSED later."
  (let* ((r (funcall *tcp-random* 6)) (isn (%get32 r 0))
         (c (make-tc :ip ip :port port :una isn :nxt isn)))
    (loop (setf (tc-lport c) (+ 49152 (logand (%get16 r 4) #x3FFF)))
          (if (find (tc-lport c) *tcp-conns* :key #'tc-lport) (setq r (funcall *tcp-random* 6)) (return)))
    (push c *tcp-conns*)
    (%tc-transmit c 2 (%octets 0))
    c))

(defun tcp-write (c octets)
  "OCTETS queued; TCP-PUMP sends them as the peer takes them."
  (unless (eq (tc-state c) :closed)
    (setf (tc-pending c) (append (tc-pending c) (list octets)))
    (tcp-pump c)))

(defun tcp-read (c)
  "What has come since the last read, as one octet vector, or NIL."
  (when (tc-in c)
    (let ((l (nreverse (tc-in c))))
      (setf (tc-in c) '())
      (if (rest l) (%join l) (first l)))))

(defun tcp-shut (c)
  "Done with C: a reset, which frees both ends at once (nothing of ours is owed an orderly end)."
  (when (eq (tc-state c) :open) (%tc-emit c (tc-nxt c) #x14 (%octets 0)))
  (%tc-drop c "closed here"))

(defun tcp-pump (c)
  "Send what may go; send again what was not acknowledged in time; acknowledge what is owed."
  (let ((now (ws-now)))
    (when (and (tc-unacked c) (> (- now (tc-sent-at c)) (tc-rto c)))
      (cond ((>= (incf (tc-tries c)) 7) (%tc-drop c "no answer") (return-from tcp-pump))
            (t (let ((u (first (tc-unacked c)))) (%tc-emit c (first u) (second u) (third u)))
               (setf (tc-sent-at c) now (tc-rto c) (min 16000 (* 2 (tc-rto c)))
                     (tc-recover c) (tc-nxt c)))))
    (when (eq (tc-state c) :open)
      (loop while (tc-pending c)
            do (let* ((out (%seq- (tc-nxt c) (tc-una c)))
                      ;; a closed window is probed with one byte, which is then sent again as above
                      (room (min (* 3 +tcp-mss+) (max (tc-wnd c) (if (zerop out) 1 0))))
                      (p (first (tc-pending c)))
                      (n (min (length p) +tcp-mss+ (- room out))))
                 (when (< n 1) (return))
                 (if (= n (length p)) (pop (tc-pending c))
                     (setf (first (tc-pending c)) (subseq p n)))
                 (%tc-transmit c 24 (if (= n (length p)) p (subseq p 0 n)))))
      (when (tc-ack-due c) (%tc-emit c (tc-nxt c) 16 (%octets 0))))))

(defun %tc-keep-early (c seq octets)
  "OCTETS from SEQ, past a hole: kept, if they are inside the window and there is room for them.
Without this one lost segment costs the whole window behind it, sent again a piece at a time."
  (when (and (<= (%seq- (%seq+ seq (length octets)) (tc-rcv c)) +tcp-window+)
             (not (assoc seq (tc-early c)))
             (<= (+ (length octets) (reduce #'+ (tc-early c) :key (lambda (e) (length (cdr e))))) +tcp-window+))
    (push (cons seq octets) (tc-early c))))

(defun %tc-join-early (c)
  "The hole is filled, or some of it: what was kept and follows now, taken; what is old, let go."
  (loop
    (let ((e (find-if (lambda (e) (>= (%seq- (tc-rcv c) (car e)) 0)) (tc-early c))))
      (unless e (return))
      (setf (tc-early c) (remove e (tc-early c)))
      (let ((skip (%seq- (tc-rcv c) (car e))) (n (length (cdr e))))
        (when (< skip n)
          (push (if (zerop skip) (cdr e) (subseq (cdr e) skip)) (tc-in c))
          (setf (tc-rcv c) (%seq+ (car e) n)))))))

(defun tcp-input (src seg)
  "SEG, a TCP segment from address SRC: true if it was one of ours."
  (when (< (length seg) 20) (return-from tcp-input nil))
  (let* ((sport (%get16 seg 0)) (dport (%get16 seg 2))
         (c (find-if (lambda (c) (and (= (tc-lport c) dport) (= (tc-port c) sport) (= (tc-ip c) src))) *tcp-conns*)))
    (unless c (return-from tcp-input nil))
    (let ((have (%get16 seg 16)))
      (%put16 seg 16 0)
      (unless (= have (tcp-sum seg src (funcall *tcp-local-ip*))) (return-from tcp-input t)))
    (let* ((seq (%get32 seg 4)) (ack (%get32 seg 8)) (flags (aref seg 13))
           (off (* 4 (ash (aref seg 12) -4))) (n (- (length seg) off)))
      (when (or (< off 20) (< n 0)) (return-from tcp-input t))
      (cond
        ((logtest flags 4)                                        ; RST: only one in sequence counts
         (when (if (eq (tc-state c) :syn) (and (logtest flags 16) (= ack (tc-nxt c))) (= seq (tc-rcv c)))
           (%tc-drop c (if (eq (tc-state c) :syn) "refused" "reset by the relay"))))
        ((eq (tc-state c) :syn)
         (when (and (= (logand flags #x12) #x12) (= ack (tc-nxt c)))
           (setf (tc-una c) ack (tc-unacked c) '() (tc-rcv c) (%seq+ seq 1) (tc-wnd c) (%get16 seg 14)
                 (tc-state c) :open (tc-ack-due c) t)
           (tcp-pump c)))
        (t
         (when (logtest flags 16)
           (let ((d (%seq- ack (tc-una c))))
             (when (and (>= d 0) (<= (%seq- ack (tc-nxt c)) 0))
               (setf (tc-wnd c) (%get16 seg 14))
               (when (plusp d)
                 (setf (tc-una c) ack (tc-tries c) 0 (tc-rto c) 1000 (tc-sent-at c) (ws-now)
                       (tc-unacked c)
                       (remove-if (lambda (u) (<= (%seq- (%seq+ (first u) (length (third u))) ack) 0))
                                  (tc-unacked c)))
                 ;; what followed the lost segment was most likely dropped too: sent again now, one
                 ;; for each acknowledgement, not one for each timeout
                 (when (tc-recover c)
                   (if (or (null (tc-unacked c)) (>= (%seq- ack (tc-recover c)) 0))
                       (setf (tc-recover c) nil)
                       (let ((u (first (tc-unacked c)))) (%tc-emit c (first u) (second u) (third u)))))))))
         (when (or (plusp n) (logtest flags 1))
           (setf (tc-ack-due c) t)
           ;; in order, or overlapping what we have (a segment sent again with more in it)
           (let ((skip (%seq- (tc-rcv c) seq)))
             (when (and (>= skip 0) (<= skip n) (not (tc-fin c)))
               (when (< skip n)
                 (push (subseq seg (+ off skip)) (tc-in c))
                 (setf (tc-rcv c) (%seq+ seq n))
                 (when (tc-early c) (%tc-join-early c)))
               ;; (nothing can follow a FIN, so nothing joined moved RCV past this one)
               (when (logtest flags 1) (setf (tc-rcv c) (%seq+ (tc-rcv c) 1) (tc-fin c) t)))
             ;; an early FIN is left for the peer to send again
             (when (and (< skip 0) (plusp n) (not (logtest flags 1)) (not (tc-fin c)))
               (%tc-keep-early c seq (subseq seg off)))))
         (tcp-pump c))))
    t))

;;; ---- WebSocket (RFC 6455, client, text) ----------------------------------------------------------

(defconstant +ws-max+ 32768 "The longest message taken: the Palm's heap is small.")
(defconstant +ws-budget+ 40000
  "What messages on their way may come to, over all the relays: three relays with one 30 KB request
do not fit the heap together, and the first of them is enough.")
(defvar *ws-coming* '() "(ws . size) of each message begun and not whole.")
(defvar *ws-on-skip* nil "(lambda (ws size)), or NIL: told of a message passed over.")

(defstruct ws
  url host port path
  (tls nil)                             ; a wss:// relay: TLS (tls.lisp) over the TCP connection
  (state :down)                         ; :down :connecting :http :open
  tcp
  (buf (%octets 0))                     ; bytes not parsed yet
  (parts '())                           ; a message's fragments, newest first
  (skip 0) (dropping nil)               ; octets to pass over; the rest of the message too
  (retry-at 0) (wait 2000)
  (heard-at 0) (pinged nil)
  (why nil) (date nil)                  ; DATE: the handshake's Date header, when the relay sent one
  (public nil))                         ; its address for everyone else (X-Relay-URL): pi/relays.Caddyfile's

(defun ws-parse-url (url)
  "(values host port path tls) of a ws:// or wss:// URL, or NIL."
  (let ((tls (and (> (length url) 6) (string-equal (subseq url 0 6) "wss://"))))
    (when (or tls (and (> (length url) 5) (string-equal (subseq url 0 5) "ws://")))
      (let* ((at (if tls 6 5)) (slash (position #\/ url :start at)) (auth (subseq url at slash))
             (colon (position #\: auth))
             (port (if colon (ignore-errors (parse-integer auth :start (1+ colon))) (if tls 443 80)))
             (host (subseq auth 0 colon)))
        (when (and port (< 0 port 65536) (plusp (length host))
                   (every (lambda (ch) (char< #\Space ch #\Rubout)) url))
          (values host port (if slash (subseq url slash) "/") tls))))))

(defun ws-for (url)
  (multiple-value-bind (host port path tls) (ws-parse-url url)
    (and host (make-ws :url url :host host :port port :path path :tls tls))))

;;; The connection under a WebSocket: TCP's TC, or tls.lisp's TL over one.
(defun %ln-pump (c) (if (tc-p c) (tcp-pump c) (tls-pump c)))
(defun %ln-write (c octets) (if (tc-p c) (tcp-write c octets) (tls-write c octets)))
(defun %ln-read (c) (if (tc-p c) (tcp-read c) (tls-read c)))
(defun %ln-state (c) (if (tc-p c) (tc-state c) (tls-state c)))
(defun %ln-why (c) (if (tc-p c) (tc-why c) (tl-why c)))
(defun %ln-fin (c) (if (tc-p c) (tc-fin c) (tls-fin c)))
(defun %ln-shut (c) (if (tc-p c) (tcp-shut c) (tls-shut c)))

(defun %ascii (string) (let ((v (%octets (length string)))) (dotimes (i (length string) v) (setf (aref v i) (logand 255 (char-code (char string i)))))))

(defun ws-frame (op payload)
  "PAYLOAD (octets) as one masked frame with opcode OP."
  (let* ((n (length payload)) (h (if (< n 126) 2 4)) (f (%octets (+ h 4 n))) (mask (funcall *tcp-random* 4)))
    (setf (aref f 0) (logior #x80 op))
    (if (< n 126) (setf (aref f 1) (logior #x80 n)) (progn (setf (aref f 1) (logior #x80 126)) (%put16 f 2 n)))
    (replace f mask :start1 h)
    (dotimes (i n f) (setf (aref f (+ h 4 i)) (logxor (aref payload i) (aref mask (logand i 3)))))))

(defun ws-send (w octets)
  "OCTETS (UTF-8 text) as a message, if W is open and it is not past 64 KB: true if queued."
  (when (and (eq (ws-state w) :open) (< (length octets) 65536))
    (%ln-write (ws-tcp w) (ws-frame 1 octets))
    t))

(defun ws-down (w why)
  "W's connection ended: tried again after a wait that doubles to a minute."
  (when (ws-tcp w) (%ln-shut (ws-tcp w)))
  (setf (ws-state w) :down (ws-tcp w) nil (ws-why w) why (ws-buf w) (%octets 0) (ws-parts w) '() (ws-pinged w) nil
        (ws-skip w) 0 (ws-dropping w) nil *ws-coming* (remove w *ws-coming* :key #'car)
        (ws-retry-at w) (+ (ws-now) (ws-wait w)) (ws-wait w) (min 60000 (* 2 (ws-wait w)))))

(defun ws-connect (w ip)
  (let ((r (funcall *tcp-random* 16)))
    (setf (ws-tcp w) (if (ws-tls w) (tls-open ip (ws-port w) (ws-host w) (not (find #\? (ws-path w)))) (tcp-open ip (ws-port w)))
          (ws-state w) :connecting (ws-heard-at w) (ws-now) (ws-date w) nil)
    (%ln-write (ws-tcp w)
               (%ascii (let ((crlf (coerce (list (code-char 13) (code-char 10)) 'string)))
                         (concatenate 'string "GET " (ws-path w) " HTTP/1.1" crlf "Host: " (ws-host w)
                                      (if (= (ws-port w) (if (ws-tls w) 443 80)) "" (format nil ":~D" (ws-port w))) crlf
                                      "Upgrade: websocket" crlf "Connection: Upgrade" crlf
                                      "Sec-WebSocket-Key: " (%ws-base64-16 r) crlf "Sec-WebSocket-Version: 13" crlf crlf))))
    w))

(defun %ws-base64-16 (v)
  (let ((al "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/") (out '()))
    (loop for i from 0 below 15 by 3
          do (let ((a (aref v i)) (b (aref v (+ i 1))) (c (aref v (+ i 2))))
               (push (char al (ash a -2)) out)
               (push (char al (logior (ash (logand a 3) 4) (ash b -4))) out)
               (push (char al (logior (ash (logand b 15) 2) (ash c -6))) out)
               (push (char al (logand c 63)) out)))
    (push (char al (ash (aref v 15) -2)) out)
    (push (char al (ash (logand (aref v 15) 3) 4)) out)
    (concatenate 'string (nreverse out) "==")))

(defun %ws-public-url (s)
  "S if it can stand in a bunker URI as a relay: a short wss:// URL, no blanks or quotes."
  (and s (< 8 (length s) 200) (string-equal (subseq s 0 6) "wss://")
       (every (lambda (ch) (and (char< #\Space ch #\Rubout) (not (find ch "\"\\<>")))) s)
       s))

(defun %ws-take-http (w)
  "The handshake's answer, once it is whole: :OPEN, or down.  (Sec-WebSocket-Accept is not checked:
it proves the other end speaks WebSocket, not who it is.)"
  (let* ((b (ws-buf w))
         (end (loop for i from 0 below (- (length b) 3)
                    when (and (= (aref b i) 13) (= (aref b (+ i 1)) 10) (= (aref b (+ i 2)) 13) (= (aref b (+ i 3)) 10))
                      return i)))
    (cond (end
           (let* ((head (%text b 0 end)) (sp (position #\Space head))
                  (code (and sp (ignore-errors (parse-integer head :start (1+ sp) :junk-allowed t))))
                  (field (lambda (name)
                           (let ((d (search (concatenate 'string (coerce (list (code-char 10)) 'string) name ": ")
                                            head :test #'char-equal)))
                             (and d (subseq head (+ d (length name) 3) (position (code-char 13) head :start d)))))))
             (if (eql code 101)
                 (setf (ws-state w) :open (ws-wait w) 2000 (ws-buf w) (subseq b (+ end 4)) (ws-why w) nil
                       (ws-date w) (funcall field "date") (ws-public w) (%ws-public-url (funcall field "x-relay-url")))
                 (ws-down w (if (and code (<= 300 code 399)) "redirected: it wants wss://"
                                (format nil "refused: HTTP ~A" code))))))
          ((> (length b) 4096) (ws-down w "not a WebSocket")))))

(defun %ws-room-p (w n)
  "May W's message, N octets so far as is known, be kept?  Noted as coming if so."
  (let ((others (loop for (o . size) in *ws-coming* unless (eq o w) sum size)))
    (when (and (<= n +ws-max+) (<= (+ n others) +ws-budget+))
      (setq *ws-coming* (cons (cons w n) (remove w *ws-coming* :key #'car)))
      t)))

(defun %ws-pass-over (w size n fin)
  "W's frame, its N octets still to come or in the buffer, and the message it is of: not kept.  The relay
stays: hung up on, it would only send the same message again."
  (let* ((b (ws-buf w)) (k (min n (length b))))
    (unless (ws-dropping w) (when *ws-on-skip* (funcall *ws-on-skip* w size)))
    (setf (ws-buf w) (subseq b k) (ws-skip w) (- n k) (ws-dropping w) (not fin) (ws-parts w) '()
          *ws-coming* (remove w *ws-coming* :key #'car))
    t))

(defun %ws-take-frame (w on-message)
  "One whole frame from W's bytes, acted on: true if there was one."
  (when (plusp (ws-skip w))
    (let ((k (min (ws-skip w) (length (ws-buf w)))))
      (decf (ws-skip w) k)
      (setf (ws-buf w) (subseq (ws-buf w) k))))
  (let* ((b (ws-buf w)) (have (length b)))
    (when (< have 2) (return-from %ws-take-frame nil))
    (let* ((b0 (aref b 0)) (op (logand b0 15)) (n (logand (aref b 1) 127)) (h 2))
      (when (logtest (aref b 1) 128) (ws-down w "a masked frame from the relay") (return-from %ws-take-frame nil))
      (cond ((= n 126) (when (< have 4) (return-from %ws-take-frame nil)) (setq n (%get16 b 2) h 4))
            ((= n 127) (when (< have 10) (return-from %ws-take-frame nil))
                       (unless (zerop (%get32 b 2))
                         (ws-down w "a message too long for anyone") (return-from %ws-take-frame nil))
                       (setq n (%get32 b 6) h 10)))
      (if (< op 8)
          (let ((size (+ n (reduce #'+ (ws-parts w) :key #'length))))
            (when (or (ws-dropping w) (not (%ws-room-p w size)))
              (return-from %ws-take-frame (%ws-pass-over w size (+ h n) (logtest b0 128)))))
          (when (> n 125) (ws-down w "a bad frame from the relay") (return-from %ws-take-frame nil)))
      (when (< have (+ h n)) (return-from %ws-take-frame nil))
      (let ((data (subseq b h (+ h n))))
        (setf (ws-buf w) (subseq b (+ h n)))
        (case op
          ((0 1 2)
           (push data (ws-parts w))
           (when (logtest b0 128)
             (let* ((l (reverse (ws-parts w))) (m (if (rest l) (%join l) (first l))))
               (setf (ws-parts w) '() *ws-coming* (remove w *ws-coming* :key #'car))
               (funcall on-message w m))))
          (9 (%ln-write (ws-tcp w) (ws-frame 10 data)))
          (8 (ws-down w "closed by the relay"))))
      t)))

(defun ws-tick (w resolve on-open on-message)
  "One look at W.  RESOLVE (host) gives an address or NIL; ON-OPEN (w) is called as it opens;
ON-MESSAGE (w octets) for each message."
  (let ((now (ws-now)) (c (ws-tcp w)))
    (if (eq (ws-state w) :down)
        (when (>= now (ws-retry-at w))
          (let ((ip (funcall resolve (ws-host w))))
            (if ip (ws-connect w ip) (ws-down w "no address for its name"))))
        (progn
          (%ln-pump c)
          (let ((d (%ln-read c)))
            (when d
              (setf (ws-heard-at w) now (ws-pinged w) nil
                    (ws-buf w) (if (zerop (length (ws-buf w))) d (%join (list (ws-buf w) d))))))
          (when (and (eq (ws-state w) :connecting) (eq (%ln-state c) :open)) (setf (ws-state w) :http))
          (when (eq (ws-state w) :http)
            (%ws-take-http w)
            (when (eq (ws-state w) :open) (funcall on-open w)))
          (loop while (and (eq (ws-state w) :open) (%ws-take-frame w on-message)))
          (cond ((eq (ws-state w) :down))
                ((eq (%ln-state c) :closed) (ws-down w (%ln-why c)))
                ((%ln-fin c) (ws-down w "closed by the relay"))
                ;; a link that went quiet: a ping after a minute, given up 20 s later.  Opening is
                ;; given 2 minutes: on the Palm a TLS chain's signatures take half a minute between
                ;; the server's flight and our answer
                ((and (not (eq (ws-state w) :open)) (> (- now (ws-heard-at w)) 120000)) (ws-down w "no handshake"))
                ((and (ws-pinged w) (> (- now (ws-pinged w)) 20000)) (ws-down w "gone quiet"))
                ((and (eq (ws-state w) :open) (not (ws-pinged w)) (> (- now (ws-heard-at w)) 60000))
                 (setf (ws-pinged w) now)
                 (%ln-write c (ws-frame 9 (%octets 0)))))))
    (ws-state w)))

(dolist (f '(%text %join tcp-sum %tc-emit %tc-transmit tcp-open tcp-write tcp-read tcp-shut tcp-pump %tc-keep-early %tc-join-early tcp-input
             %ln-pump %ln-write %ln-read %ln-state %ln-why %ln-fin %ln-shut
             ws-frame ws-send ws-down ws-connect %ws-room-p %ws-pass-over %ws-public-url %ws-take-http %ws-take-frame ws-tick
             ;; the constructors too: translated on the Palm at their first call, a structure's
             ;; module wants more heap than the Signer leaves (measured: MAKE-WS, 230 KB free)
             make-tc make-ws %octets %seq+ %seq- %put16 %put32 %get16 %get32 ws-now %tc-drop
             ws-parse-url ws-for %ascii %ws-base64-16))
  (compile f))
