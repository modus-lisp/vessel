;;;; tools/palm/signer/blob.lisp -- one blob by its SHA-256 from a server that answers GET /<sha256>
;;;; (a Blossom server, BUD-01), over ws.lisp's TCP or tls.lisp's TLS.  A boot payload's --extra file,
;;;; after ws.lisp and relays.lisp (and tls.lisp, for https://).
;;;;
;;;; The server and the path to it are not trusted: the caller gives the hash and the size, and nothing
;;;; else is believed.  So http:// is enough -- a blob is public, and what is wrong is refused.
;;;;
;;;; NOTHING IS HELD.  An image is 13 MB and the heap has 300 KB: each piece is hashed and given to the
;;;; caller's SINK as it comes, BEFORE the hash is known.  A sink writes where a wrong blob does no
;;;; harm, and what it wrote is used only once BL-STATE says :DONE.
;;;;
;;;; A LOST CONNECTION is made again and asked for the rest (Range); a server that sends the whole blob
;;;; again instead has the part already taken passed over.  Like WS-TICK, BL-TICK never waits.

(in-package :modus.mvm)

(defconstant +bl-quiet+ 30000 "Milliseconds with nothing new before the connection is made again.")
(defconstant +bl-tries+ 8 "Connections in a row that brought nothing before it is given up.")

(defstruct bl
  url host port path tls
  sha size                              ; what it must be: 64 hex digits, bytes
  sink                                  ; (lambda (octets start end at)): OCTETS[START,END) is the blob from AT; NIL: failed
  (state :down)                         ; :down :head :body, then :done or :failed for good
  conn ctx
  (got 0)                               ; bytes hashed and given to the sink
  (skip 0)                              ; bytes to pass over: a server that began again
  (buf nil)                             ; the answer's header so far
  (retry-at 0) (heard-at 0)
  (tries 0) (conns 0)
  (why nil))

(defun %bl-hex-p (s)
  (and (stringp s) (= (length s) 64) (every (lambda (ch) (or (char<= #\0 ch #\9) (char<= #\a ch #\f))) s)))

(defun bl-for (server sha size sink)
  "The blob SHA (lower-case hex) of SIZE bytes from SERVER, http://HOST[:PORT][/PATH] or https://...;
NIL if one of them is not that.  Begun by BL-TICK."
  (let ((ws (cond ((not (stringp server)) nil)
                  ((and (> (length server) 7) (string-equal (subseq server 0 7) "http://"))
                   (concatenate 'string "ws" (subseq server 4)))
                  ((and (> (length server) 8) (string-equal (subseq server 0 8) "https://"))
                   (concatenate 'string "wss" (subseq server 5))))))
    (when (and ws (%bl-hex-p sha) (integerp size) (plusp size))
      (multiple-value-bind (host port path tls) (ws-parse-url ws)
        (when (and host (not (find #\? path)) (not (find #\# path)))
          (make-bl :url server :host host :port port :tls tls :sha sha :size size :sink sink
                   :path (concatenate 'string (string-right-trim "/" path) "/" sha)
                   :ctx (natrium:make-sha256-state)))))))

(defun %bl-close (b)
  (when (bl-conn b) (%ln-shut (bl-conn b)))
  (setf (bl-conn b) nil (bl-buf b) nil))

(defun %bl-fail (b why) (%bl-close b) (setf (bl-state b) :failed (bl-why b) why))

(defun %bl-down (b why)
  "The connection ended early: another in 1 s, then 2, to 30; given up after +BL-TRIES+ that brought nothing."
  (%bl-close b)
  (setf (bl-state b) :down (bl-why b) why)
  (if (>= (bl-tries b) +bl-tries+)
      (setf (bl-state b) :failed)
      (setf (bl-retry-at b) (+ (ws-now) (min 30000 (ash 500 (bl-tries b)))))))

(defun %bl-connect (b ip)
  (incf (bl-tries b)) (incf (bl-conns b))
  (setf (bl-conn b) (if (bl-tls b) (tls-open ip (bl-port b) (bl-host b)) (tcp-open ip (bl-port b)))
        (bl-state b) :head (bl-heard-at b) (ws-now) (bl-buf b) (%octets 0) (bl-skip b) 0)
  (let ((crlf (coerce (list (code-char 13) (code-char 10)) 'string)))
    (%ln-write (bl-conn b)
               (%ascii (concatenate 'string "GET " (bl-path b) " HTTP/1.1" crlf "Host: " (bl-host b)
                                    (if (= (bl-port b) (if (bl-tls b) 443 80)) "" (format nil ":~D" (bl-port b))) crlf
                                    (if (plusp (bl-got b)) (format nil "Range: bytes=~D-~A" (bl-got b) crlf) "")
                                    "Accept-Encoding: identity" crlf "Connection: close" crlf crlf)))))

(defun %bl-field (head name)
  "Header NAME's value in HEAD, or NIL."
  (let ((d (search (concatenate 'string (string (code-char 10)) name ":") head :test #'char-equal)))
    (and d (string-trim " " (subseq head (+ d (length name) 2) (position (code-char 13) head :start d))))))

(defun %bl-number (s &optional (start 0))
  (and s (ignore-errors (parse-integer s :start start :junk-allowed t))))

(defun %bl-head (b end)
  "The answer's header, BUF[0,END): the body follows, or it is no use."
  (let* ((head (map 'string #'code-char (subseq (bl-buf b) 0 end)))
         (sp (position #\Space head)) (code (%bl-number head (if sp (1+ sp) 0)))
         (length (%bl-number (%bl-field head "content-length"))))
    (cond ((%bl-field head "transfer-encoding") (%bl-fail b "the server sends it in chunks"))
          ((eql code 200)
           (if (and length (/= length (bl-size b)))
               (%bl-fail b (format nil "it is ~D bytes there, not ~D" length (bl-size b)))
               (setf (bl-skip b) (bl-got b) (bl-state b) :body)))
          ((and (eql code 206) (plusp (bl-got b)))
           (let* ((r (%bl-field head "content-range")) (slash (and r (position #\/ r))))
             (if (and slash (> slash 6) (string-equal (subseq r 0 6) "bytes ")
                      (eql (%bl-number r 6) (bl-got b)) (eql (%bl-number r (1+ slash)) (bl-size b)))
                 (setf (bl-state b) :body)
                 (%bl-fail b "the server sent another part"))))
          ((and code (or (= code 429) (<= 500 code 599))) (%bl-down b (format nil "HTTP ~D" code)))
          (t (%bl-fail b (if code (format nil "HTTP ~D" code) "not an HTTP server"))))))

(defun %bl-hash-p (ctx sha)
  "True if CTX, finished here, comes to SHA (hex)."
  (let ((d (natrium:sha256-final-into ctx (%octets 32))))
    (dotimes (i 32 t)
      (unless (= (aref d i) (+ (* 16 (digit-char-p (char sha (* 2 i)) 16)) (digit-char-p (char sha (1+ (* 2 i))) 16)))
        (return nil)))))

(defun %bl-body (b v start)
  "V from START is the body's next bytes: hashed, and to the sink.  The last one settles it."
  (let ((s (min (bl-skip b) (- (length v) start))))
    (decf (bl-skip b) s) (incf start s))
  (let* ((n (min (- (length v) start) (- (bl-size b) (bl-got b)))) (end (+ start n)))
    (when (plusp n)
      (natrium:sha256-update (bl-ctx b) v :start start :end end)
      (unless (or (null (bl-sink b)) (funcall (bl-sink b) v start end (bl-got b)))
        (%bl-fail b "it could not be written") (return-from %bl-body))
      (incf (bl-got b) n)
      (setf (bl-tries b) 0))
    (cond ((< end (length v)) (%bl-fail b "more came than its size"))
          ((= (bl-got b) (bl-size b))
           (%bl-close b)
           (if (%bl-hash-p (bl-ctx b) (bl-sha b))
               (setf (bl-state b) :done (bl-why b) nil)
               (setf (bl-state b) :failed (bl-why b) "its hash is not the one asked for"))))))

(defun %bl-take (b v)
  "V, the connection's next bytes."
  (if (eq (bl-state b) :body)
      (%bl-body b v 0)
      (let* ((buf (concatenate '(vector (unsigned-byte 8)) (bl-buf b) v))
             (end (loop for i from 0 below (- (length buf) 3)
                        when (and (= (aref buf i) 13) (= (aref buf (+ i 1)) 10) (= (aref buf (+ i 2)) 13) (= (aref buf (+ i 3)) 10))
                          return i)))
        (setf (bl-buf b) buf)
        (cond (end (%bl-head b end)
                   (setf (bl-buf b) nil)
                   (when (eq (bl-state b) :body) (%bl-body b buf (+ end 4))))
              ((> (length buf) 8192) (%bl-fail b "not an HTTP server"))))))

(defun bl-tick (b resolve)
  "One look at B: its state.  RESOLVE (host) gives an address or NIL."
  (let ((now (ws-now)))
    (case (bl-state b)
      ((:done :failed))
      (:down (when (>= now (bl-retry-at b))
               (let ((ip (funcall resolve (bl-host b))))
                 (if ip (%bl-connect b ip)
                     (progn (incf (bl-tries b)) (%bl-down b "no address for its name"))))))
      (t (let ((c (bl-conn b)))
           (%ln-pump c)
           (let ((v (%ln-read c)))
             (when v (setf (bl-heard-at b) now) (%bl-take b v)))
           (when (bl-conn b)
             (cond ((eq (%ln-state c) :closed) (%bl-down b (%ln-why c)))
                   ((%ln-fin c) (%bl-down b "closed by the server"))
                   ;; opening may take TLS its two minutes, as WS-TICK allows
                   ((> (- now (bl-heard-at b)) (if (and (bl-tls b) (eq (bl-state b) :head)) 120000 +bl-quiet+))
                    (%bl-down b "gone quiet")))))))
    (bl-state b)))

(defun bl-run (server sha size &key sink (every 1048576))
  "From the console, the Signer closed and the network up: the blob fetched and checked, a line each
EVERY bytes; (state bytes milliseconds connections why)."
  (let* ((b (or (bl-for server sha size sink) (error "not a server, a hash and a size"))) (t0 (ws-now)) (next every))
    (loop until (or (eq (bl-state b) :done) (eq (bl-state b) :failed))
          do (if (sg-online-p) (sg-net-poll) (progn (sg-net-poll) (sg-ask-gateway)))
             (when (sg-online-p) (bl-tick b #'sg-resolve))
             (when (>= (bl-got b) next)
               (format t "~&blob: ~D KB, ~D ms~%" (ash (bl-got b) -10) (- (ws-now) t0))
               (incf next every)))
    (list (bl-state b) (bl-got b) (- (ws-now) t0) (bl-conns b) (bl-why b))))

(dolist (f '(make-bl %bl-hex-p bl-for %bl-close %bl-fail %bl-down %bl-connect %bl-field %bl-number %bl-head %bl-hash-p %bl-body
             %bl-take bl-tick bl-run))
  (compile f))
