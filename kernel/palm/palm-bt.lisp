;;;; palm-bt.lisp -- the Palm Tungsten|E2's Bluetooth radio (board palmte2), first contact: the
;;;; PXA255's HWUART (PA #x41600000, mapped at +PM-HWUART+), where Palm OS leaves the radio -- GPIO
;;;; 42-45 on alternate function 3 (HWRXD, HWTXD, HWCTS, HWRTS), CKEN bit 4 on -- when Bluetooth is
;;;; on in Palm OS before Modus starts.  The UART is taken as Palm OS left it (its divisor, its
;;;; flow control): BT-UART-STATE reads it, BT-HCI sends one HCI command in H4 framing (#x01,
;;;; opcode, length, parameters) and answers the bytes that come back, polled.
;;;;
;;;; The HWUART is the PXA's 16550-like UART, a register a word: RBR/THR +0, IER +4 (bit 6 UUE: the
;;;; unit on), IIR/FCR +8, LCR +#xC (bit 7 DLAB: +0/+4 are then DLL/DLH), MCR +#x10 (bit 5 AFE:
;;;; RTS/CTS by the hardware), LSR +#x14 (bit 0 DR, bit 5 TDRQ), MSR +#x18.  The baud is 921600 /
;;;; the divisor (a 14.7456 MHz clock / 16).
;;;;
;;;; Over it, a small HCI host -- modus scripts/ppcmac/ppcmac-bt.lisp's, the PowerBook's, with H4 on
;;;; the UART for its USB endpoints: BT-POLL drains the UART into an H4 parser, events queue for
;;;; BT-WAIT, ACL goes to L2CAP signalling and the HID profile's channels (control PSM #x11, interrupt
;;;; #x13).  A keyboard in boot protocol sends A1 01 <boot report>; its new keys go to *BT-KEY-HOOK*
;;;; (the desk's keyboard sink: a character, :ENTER or :DELETE).  BT-INIT, BT-INQUIRY and
;;;; BT-CONNECT-KEYBOARD are what a user calls.  Not yet: pairing (a real keyboard asks for a PIN),
;;;; the radio's power and its Broadcom set-up (Palm OS's, for now), SDP.  Under QEMU,
;;;; tools/palm/bt-radio.py is the radio, with a keyboard in range.

(defconstant +pm-hwuart+ #x0EA00000)

(defun %hw-r (off) (%ip-in32 (+ +pm-hwuart+ off)))
(defun %hw-w (off v) (%ip-out32 (+ +pm-hwuart+ off) v))

(defun bt-uart-state ()
  "The HWUART as it is: a plist of its registers, the divisor (DLAB set a moment, LCR put back)
   and so the baud.  Reads RBR not at all: no byte is taken."
  (let* ((lcr (%hw-r #xC)) (ier (%hw-r 4)) (mcr (%hw-r #x10)) (lsr (%hw-r #x14)) (msr (%hw-r #x18))
         (div (progn (%hw-w #xC (logior lcr #x80))
                     (prog1 (logior (logand (%hw-r 0) #xFF) (ash (logand (%hw-r 4) #xFF) 8))
                       (%hw-w #xC lcr)))))
    (list :ier ier :lcr lcr :mcr mcr :lsr lsr :msr msr :div div
          :baud (if (zerop div) 0 (floor 921600 div)))))

(defun %bt-wait (ms)
  "Internal-time units in MS milliseconds."
  (max 1 (floor (* ms internal-time-units-per-second) 1000)))

(defun bt-send (bytes)
  "BYTES (a list) out of THR, each when the FIFO has room (TDRQ); NIL if it never had in 0.2 s."
  (dolist (b bytes t)
    (let ((end (+ (get-internal-real-time) (%bt-wait 200))))
      (loop until (logtest (%hw-r #x14) #x20)
            do (when (> (get-internal-real-time) end) (return-from bt-send nil))))
    (%hw-w 0 b)))

(defun bt-recv (&optional (ms 300))
  "The bytes in RBR until none has come for MS milliseconds: a list."
  (let ((out '()) (end (+ (get-internal-real-time) (%bt-wait ms))))
    (loop
      (cond ((logtest (%hw-r #x14) 1)
             (push (logand (%hw-r 0) #xFF) out)
             (setq end (+ (get-internal-real-time) (%bt-wait ms))))
            ((> (get-internal-real-time) end) (return (nreverse out)))))))

(defun bt-hci (ogf ocf &rest params)
  "One HCI command (OGF, OCF, the parameter bytes) to the radio, H4-framed: the bytes it answers.
   (BT-HCI 4 1) is Read Local Version Information: #x04 #x0E ... its HCI version, revision, LMP
   version, manufacturer (2 bytes, little-endian) and LMP subversion."
  (let ((op (logior (ash ogf 10) ocf)))
    (bt-recv 20)                                          ; whatever was waiting, gone
    (and (bt-send (list* 1 (logand op #xFF) (ash op -8) (length params) params))
         (bt-recv))))


;;; ---- H4 in: events and ACL, parsed as the bytes come -------------------------------------------

(defvar *bt-rx* nil "The bytes of the packet coming in: the first *BT-RX-N* of a 1100-byte vector.")
(defvar *bt-rx-n* 0)
(defvar *bt-events* '() "HCI events not yet taken (BT-WAIT), oldest first.")
(defvar *bt-handle* nil "The ACL connection's handle, or NIL.")
(defvar *bt-sig-ident* 0)
(defvar *bt-chans* '())
(defvar *bt-report* '() "The keyboard's keys down at its last report.")
(defvar *bt-key-hook* nil "Called with each key a Bluetooth keyboard types.")
(defvar *bt-log* '())
(defvar *bt-on* nil "True once BT-INIT found the radio: the desk then polls it.")

(defun bt-log (fmt &rest args)
  (push (apply #'format nil fmt args) *bt-log*)
  (when (> (length *bt-log*) 40) (setq *bt-log* (subseq *bt-log* 0 40))))

(defun %bt-u16 (v i) (+ (aref v i) (* 256 (aref v (1+ i)))))
(defun %bt-le16 (v) (list (logand v 255) (ash v -8)))

(defun %bt-whole ()
  "The packet in *BT-RX*, if it is whole: its length, else NIL.  A type byte other than an event's
   or ACL's is dropped."
  (let ((v *bt-rx*) (n *bt-rx-n*))
    (case (aref v 0)
      (4 (and (>= n 3) (>= n (+ 3 (aref v 2))) (+ 3 (aref v 2))))
      (2 (and (>= n 5) (>= n (+ 5 (%bt-u16 v 3))) (+ 5 (%bt-u16 v 3))))
      (t (setq *bt-rx-n* 0) nil))))

(defun bt-poll ()
  "The bytes waiting in the UART, through the parser: events queued, ACL handled."
  (unless *bt-rx* (setq *bt-rx* (make-array 1100 :initial-element 0) *bt-rx-n* 0))
  (loop while (logtest (%hw-r #x14) 1)
        do (when (>= *bt-rx-n* 1100) (setq *bt-rx-n* 0))           ; nothing is that long: lost sync
           (setf (aref *bt-rx* *bt-rx-n*) (logand (%hw-r 0) #xFF))
           (incf *bt-rx-n*)
           (let ((n (%bt-whole)))
             (when n
               (let ((type (aref *bt-rx* 0)) (p (subseq *bt-rx* 1 n)))
                 (setq *bt-rx-n* 0)
                 (if (= type 4)
                     (unless (= (aref p 0) #x13)                ; Number of Completed Packets
                       (setq *bt-events* (append *bt-events* (list p))))
                     (bt-acl-in p)))))))

(defun bt-wait (pred &optional (ms 3000))
  "Poll until an event satisfying PRED arrives (removed and returned), or NIL."
  (let ((end (+ (get-internal-real-time) (%bt-wait ms))))
    (loop
      (bt-poll)
      (let ((e (find-if pred *bt-events*)))
        (when e (setq *bt-events* (remove e *bt-events* :count 1)) (return e)))
      (when (> (get-internal-real-time) end) (return nil)))))

;;; ---- out: commands, ACL ---------------------------------------------------------------------------

(defun bt-cmd (ogf ocf &rest params)
  "Send an HCI command; T when the UART took it."
  (let ((op (logior (ash ogf 10) ocf)))
    (bt-send (list* 1 (logand op #xFF) (ash op -8) (length params) params))))

(defun bt-command (ogf ocf &rest params)
  "Send a command and wait for its Command Complete (its return parameters, status first) or
   Command Status (a list (:status S)).  NIL on a timeout."
  (let ((op (logior (ash ogf 10) ocf)))
    (apply #'bt-cmd ogf ocf params)
    (let ((e (bt-wait (lambda (e) (or (and (= (aref e 0) #x0E) (= (%bt-u16 e 3) op))
                                      (and (= (aref e 0) #x0F) (= (%bt-u16 e 4) op)))))))
      (cond ((null e) nil)
            ((= (aref e 0) #x0E) (subseq e 5))
            (t (list :status (aref e 2)))))))

(defun bt-acl-send (bytes)
  "One ACL packet (a list: header and data)."
  (bt-send (cons 2 bytes)))

;;; ---- L2CAP ----------------------------------------------------------------------------------------

(defstruct bt-l2 psm local remote (open nil) (configured nil))

(defun bt-l2-send (cid payload)
  (let ((n (length payload)))
    (bt-acl-send (append (%bt-le16 (logior *bt-handle* (ash 2 12))) (%bt-le16 (+ n 4))
                         (%bt-le16 n) (%bt-le16 cid) payload))))

(defun bt-l2-sig (code data)
  "A signalling command; its identifier."
  (let ((id (setq *bt-sig-ident* (1+ (mod *bt-sig-ident* 254)))))
    (bt-l2-send 1 (append (list code id) (%bt-le16 (length data)) data))
    id))

(defun bt-acl-in (p)
  "An ACL packet from the radio (handle, length, L2CAP): signalling, or a channel's data."
  (when (>= (length p) 8)
    (let* ((cid (%bt-u16 p 6)) (len (min (%bt-u16 p 4) (- (length p) 8))) (d (subseq p 8 (+ 8 len))))
      (if (= cid 1)
          (bt-signal d)
          (let ((c (find cid *bt-chans* :key #'bt-l2-local)))
            (when c (bt-channel-data c d)))))))

(defun bt-signal (d)
  (loop while (>= (length d) 4)
        do (let* ((code (aref d 0)) (id (aref d 1)) (n (%bt-u16 d 2))
                  (x (subseq d 4 (min (length d) (+ 4 n)))))
             (case code
               (#x03                                          ; Connection Response
                (let ((c (find (%bt-u16 x 2) *bt-chans* :key #'bt-l2-local)))
                  (when (and c (zerop (%bt-u16 x 4)))
                    (setf (bt-l2-remote c) (%bt-u16 x 0) (bt-l2-open c) :connected))))
               (#x04                                          ; Configure Request: accepted
                (let ((c (find (%bt-u16 x 0) *bt-chans* :key #'bt-l2-local)))
                  (when c
                    (bt-l2-send 1 (append (list #x05 id) (%bt-le16 6) (%bt-le16 (bt-l2-remote c))
                                          (%bt-le16 0) (%bt-le16 0)))
                    (setf (bt-l2-configured c) t))))
               (#x05                                          ; Configure Response
                (let ((c (find (%bt-u16 x 0) *bt-chans* :key #'bt-l2-local)))
                  (when (and c (zerop (%bt-u16 x 4))) (setf (bt-l2-open c) t))))
               (#x06                                          ; Disconnection Request
                (bt-l2-send 1 (append (list #x07 id) (%bt-le16 4) (coerce (subseq x 0 4) 'list)))
                (setq *bt-chans* (remove (%bt-u16 x 0) *bt-chans* :key #'bt-l2-local))))
             (setq d (subseq d (min (length d) (+ 4 n)))))))

(defun bt-l2-connect (psm local)
  "Open a channel to PSM, ours LOCAL: the channel once both ways are configured, else NIL."
  (let ((c (make-bt-l2 :psm psm :local local))
        (end (+ (get-internal-real-time) (%bt-wait 3000))))
    (push c *bt-chans*)
    (bt-l2-sig #x02 (append (%bt-le16 psm) (%bt-le16 local)))
    (loop until (or (> (get-internal-real-time) end) (bt-l2-open c)) do (bt-poll))
    (when (eq (bt-l2-open c) :connected)
      (bt-l2-sig #x04 (append (%bt-le16 (bt-l2-remote c)) (%bt-le16 0))))   ; ours: no options
    (loop until (or (> (get-internal-real-time) end) (and (eq (bt-l2-open c) t) (bt-l2-configured c)))
          do (bt-poll))
    (and (eq (bt-l2-open c) t) (bt-l2-configured c) c)))

;;; ---- HID: a keyboard's boot reports, keys -------------------------------------------------------

(defun bt-usage-key (u shift)
  "A boot keyboard's usage U as a key: a character, :ENTER or :DELETE; NIL for the rest."
  (cond ((<= 4 u 29) (code-char (+ u (if shift 61 93))))                ; a-z, A-Z
        ((<= 30 u 39) (char (if shift "!@#$%^&*()" "1234567890") (- u 30)))
        ((= u 40) :enter) ((= u 42) :delete) ((= u 43) #\Space) ((= u 44) #\Space)
        ((<= 45 u 56) (char (if shift "_+{}|~:\"~<>?" "-=[]\\#;'`,./") (- u 45)))))

(defun bt-report (r)
  "A boot report (modifiers, reserved, six keys): each key not down before, to *BT-KEY-HOOK*."
  (let ((shift (logtest (aref r 0) #x22)) (keys '()))
    (loop for i from 2 below (min 8 (length r)) for u = (aref r i)
          do (when (> u 3) (push u keys)
                   (unless (member u *bt-report*)
                     (let ((k (bt-usage-key u shift)))
                       (bt-log "key ~D ~S" u k)
                       (when (and k *bt-key-hook*) (funcall *bt-key-hook* k))))))
    (setq *bt-report* keys)))

(defun bt-channel-data (c d)
  "Data on an open channel: the HID interrupt channel's input reports (A1 01 <report>)."
  (when (and (= (bt-l2-psm c) #x13) (>= (length d) 10) (= (aref d 0) #xA1) (= (aref d 1) 1))
    (bt-report (subseq d 2 10))))

;;; ---- what a user calls ----------------------------------------------------------------------------

(defun bt-addr-string (v &optional (start 0))
  (format nil "~{~2,'0X~^:~}" (loop for i from 5 downto 0 collect (aref v (+ start i)))))

(defun bt-init ()
  "Reset the radio, events on, scans on: its address, or NIL when it does not answer."
  (setq *bt-events* '() *bt-handle* nil *bt-chans* '() *bt-report* '() *bt-on* nil)
  (bt-recv 20)
  (setq *bt-rx-n* 0)
  (when (bt-command 3 3)                                       ; Reset
    (bt-command 3 1 #xFF #xFF #xFF #xFF #xFF #xFF #xFF #x3F)   ; Set Event Mask
    (bt-command 3 #x1A 3)                                      ; Write Scan Enable: inquiry + page
    (let ((r (bt-command 4 9)))                                ; Read BD_ADDR
      (when (and r (zerop (aref r 0)))
        (setq *bt-on* t)
        (bt-addr-string r 1)))))

(defun bt-inquiry (&optional (units 4))
  "Look for devices for UNITS x 1.28 s: a list (ADDRESS-STRING NAME CLASS ADDRESS-BYTES) each."
  (bt-command 1 1 #x33 #x8B #x9E units 0)                     ; Inquiry, GIAC
  (let ((found '()) (end (+ (get-internal-real-time) (%bt-wait (* 1000 (+ 2 (* 2 units)))))))
    (loop
      (let ((e (bt-wait (lambda (e) (member (aref e 0) '(#x01 #x02))) 500)))
        (cond ((and e (= (aref e 0) #x02))
               ;; arrays of fields: N addresses, N scan modes, N x 2 reserved, N classes, N clocks
               (dotimes (k (aref e 2))
                 (let* ((n (aref e 2)) (o (+ 3 (* 6 k))) (a (subseq e o (+ o 6)))
                        (c (+ 3 (* 9 n) (* 3 k)))
                        (class (+ (aref e c) (* 256 (aref e (+ c 1))) (* 65536 (aref e (+ c 2))))))
                   (unless (find a found :key #'fourth :test #'equalp)
                     (push (list (bt-addr-string a) nil class a) found)))))
              ((and e (= (aref e 0) #x01)) (return))
              ((> (get-internal-real-time) end) (return)))))
    (dolist (f found)
      (apply #'bt-command 1 #x19 (append (coerce (fourth f) 'list) (list 1 0 0 0)))
      (let ((e (bt-wait (lambda (e) (= (aref e 0) #x07)) 5000)))
        (when (and e (zerop (aref e 2)))
          (setf (second f)
                (map 'string #'code-char (subseq e 9 (or (position 0 e :start 9) (length e))))))))
    (nreverse found)))

(defun bt-connect-keyboard (addr-bytes)
  "Connect to the keyboard at ADDR-BYTES (from BT-INQUIRY), open its HID channels, ask for boot
   protocol: T when its keys reach *BT-KEY-HOOK*."
  (apply #'bt-cmd 1 5 (append (coerce addr-bytes 'list) (list #x18 #xCC 1 0 0 0 1)))   ; Create Connection
  (let ((e (bt-wait (lambda (e) (= (aref e 0) #x03)) 10000)))
    (unless (and e (zerop (aref e 2)))
      (bt-log "connect failed: ~S" e)
      (return-from bt-connect-keyboard nil))
    (setq *bt-handle* (logand (%bt-u16 e 3) #xFFF) *bt-chans* '() *bt-report* '()))
  (let ((ctrl (bt-l2-connect #x11 #x0040)))
    (when ctrl
      (let ((intr (bt-l2-connect #x13 #x0041)))
        (when intr
          (bt-l2-send (bt-l2-remote ctrl) (list #x70))          ; SET_PROTOCOL: boot
          t)))))

(defvar *palm-bt* '(bt-uart-state bt-hci bt-send bt-recv bt-init bt-inquiry bt-connect-keyboard bt-log)
  "Named at top level: kept through MODUS_SHAKE for the REPL.")
