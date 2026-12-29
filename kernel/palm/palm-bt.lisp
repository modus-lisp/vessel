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
;;;; SDP, the mini-driver Palm OS downloads into the radio (its ROM does all we ask).  Under QEMU,
;;;; tools/palm/bt-radio.py is the radio, with a keyboard in range.

(defconstant +pm-hwuart+ #x0EA00000)

(defun %hw-r (off) (%ip-in32 (+ +pm-hwuart+ off)))
(defun %hw-w (off v) (%ip-out32 (+ +pm-hwuart+ off) v))

(defun bt-uart-state ()
  "The HWUART as it is: a plist of its registers, the divisor (DLAB set a moment, LCR put back)
   and so the baud.  Reads RBR not at all: no byte is taken."
  (let ((ring *bt-ring-on*))                    ; with DLAB set, the ring's FIQ would read DLL as a byte
    (when ring (bt-ring-stop))
    (prog1
        (let* ((lcr (%hw-r #xC)) (ier (%hw-r 4)) (mcr (%hw-r #x10)) (lsr (%hw-r #x14)) (msr (%hw-r #x18))
               (div (progn (%hw-w #xC (logior lcr #x80))
                           (prog1 (logior (logand (%hw-r 0) #xFF) (ash (logand (%hw-r 4) #xFF) 8))
                             (%hw-w #xC lcr)))))
          (list :ier ier :lcr lcr :mcr mcr :lsr lsr :msr msr :div div
                :baud (if (zerop div) 0 (floor 921600 div))))
      (when ring (bt-ring-start)))))

(defconstant +bt-ring+ #x0E0D0000
  "The radio's ring (modus boot/boot-arm32-cl.lisp EMIT-RX-DRAIN, the board's :FIQ-RX): +0 head
   (the FIQ's), +4 tail (ours), +8 FIQs taken, +12 times it was full, bytes from +#x100, #x8000.")
(defconstant +bt-ring-mask+ #x7FFF)
(defvar *bt-ring-on* nil
  "True once BT-RING-START armed the FIQ: the radio's bytes are then the ring's, and the UART's RBR
   is not read here at all (the FIQ may take a byte between an LSR read and an RBR read).")

(defvar *bt-ring-wanted* t "BT-INIT arms the ring (BT-RING-START) once the radio answers.")

(defun %bt-rx-ready-p ()
  "A byte from the radio is waiting: in the ring once armed, else in the UART."
  (if *bt-ring-on*
      (/= (mem-ref +bt-ring+ :u32) (mem-ref (+ +bt-ring+ 4) :u32))
      (logtest (%hw-r #x14) 1)))

(defun %bt-rx-byte ()
  "The next byte from the radio (%BT-RX-READY-P said there is one)."
  (if *bt-ring-on*
      (let* ((tl (mem-ref (+ +bt-ring+ 4) :u32))
             (b (mem-ref (+ +bt-ring+ #x100 tl) :u8)))
        (setf (mem-ref (+ +bt-ring+ 4) :u32) (logand (1+ tl) +bt-ring-mask+))
        b)
      (logand (%hw-r 0) #xFF)))

(defconstant +bt-ost+ #x0E800000 "The OS timer (OSMR3 +#xC, OSCR +#x10, OSSR +#x14, OIER +#x1C).")
(defconstant +bt-intc+ #x0E900000 "The interrupt controller (ICMR +4, ICLR +8); OS timer match 3 is bit 29.")

(defun bt-ring-start ()
  "The radio read by FIQ from now on, every 4 ms whatever runs (the stub's EMIT-RX-DRAIN): OS timer
   match 3 routed to FIQ and unmasked, the stub's flag (vars +200) set so the pager returns with FIQ
   on.  What the UART holds now is the ring's first bytes.  Idempotent."
  (unless *bt-ring-on*
    (setf (mem-ref +bt-ring+ :u32) 0 (mem-ref (+ +bt-ring+ 4) :u32) 0
          (mem-ref (+ +bt-ring+ 8) :u32) 0 (mem-ref (+ +bt-ring+ 12) :u32) 0)
    (%ip-out32 (+ +bt-ost+ #x0C) (logand (+ (%ip-in32 (+ +bt-ost+ #x10)) 14746) #xFFFFFFFF))
    (%ip-out32 (+ +bt-ost+ #x14) 8)                                         ; OSSR: M3 cleared
    (%ip-out32 (+ +bt-ost+ #x1C) (logior (%ip-in32 (+ +bt-ost+ #x1C)) 8))   ; OIER: E3
    ;; ours alone (and the sampler's, match 2, when it is on): what Palm OS left routed or unmasked
    ;; would interrupt for ever, nobody here clearing it
    (let ((ours (if (zerop (%ip-in32 #x10C0)) (ash 1 29) (ash 3 28))))
      (%ip-out32 (+ +bt-intc+ 8) ours)                                      ; ICLR: to FIQ
      (%ip-out32 (+ +bt-intc+ 4) ours))                                     ; ICMR: on
    (setq *bt-ring-on* t)
    (%ip-out32 #x10C8 1))
  t)

(defun bt-ring-stop ()
  "Back to reading the UART here: the FIQ masked off at the controller, what the ring still holds
   moved to *BT-HELD* first."
  (when *bt-ring-on*
    (%ip-out32 (+ +bt-intc+ 4) (logand (%ip-in32 (+ +bt-intc+ 4)) (lognot (ash 1 29))))
    (%ip-out32 (+ +bt-ost+ #x1C) (logand (%ip-in32 (+ +bt-ost+ #x1C)) (lognot 8)))
    (%ip-out32 #x10C8 0)
    (%bt-hold)
    (setq *bt-ring-on* nil))
  t)

(defun bt-ring-stat ()
  "The ring now: (:FIQS n :FULL n :WAITING n), the bytes waiting in it."
  (list :fiqs (mem-ref (+ +bt-ring+ 8) :u32) :full (mem-ref (+ +bt-ring+ 12) :u32)
        :waiting (logand (- (mem-ref +bt-ring+ :u32) (mem-ref (+ +bt-ring+ 4) :u32)) +bt-ring-mask+)))

(defun %bt-wait (ms)
  "Internal-time units in MS milliseconds."
  (max 1 (floor (* ms internal-time-units-per-second) 1000)))

(defvar *bt-held* nil "Bytes read from the radio while sending, not yet parsed: BT-POLL takes them first.")
(defvar *bt-held-n* 0)
(defvar *bt-held-at* 0 "How many of *BT-HELD* BT-POLL has taken.")

(defun %bt-hold ()
  "What the radio has sent, read into *BT-HELD*: while we wait to send, our FIFO filling would stop
   the radio (flow control), and a radio that cannot send stops taking what we send.  Read to the
   buffer's own length (a caller may have made it longer), and a full buffer doubled, to
   64 KB: a buffer that stopped taking at 4096 bytes left the radio unread once a long tick
   had held that much (the Signer's), and the link was lost (\"the radio takes nothing\", device)."
  (unless *bt-held* (setq *bt-held* (make-array 4096 :element-type '(unsigned-byte 8))))
  (loop while (%bt-rx-ready-p)
        do (when (>= *bt-held-n* (length *bt-held*))
             (when (>= (length *bt-held*) 65536) (return))
             (let ((new (make-array (min 65536 (* 2 (length *bt-held*)))
                                    :element-type '(unsigned-byte 8))))
               (replace new *bt-held* :end2 *bt-held-n*)
               (setq *bt-held* new)))
           (setf (aref *bt-held* *bt-held-n*) (%bt-rx-byte))
           (incf *bt-held-n*)))

(defun bt-send (bytes)
  "BYTES (a list) out of THR, each when the FIFO has room (TDRQ), what comes meanwhile held.  NIL
   if the radio took nothing for 2 s: it is then taken to be lost (half a packet leaves it out of
   step, and the E2's Broadcom radio answers that with a Hardware Error)."
  (dolist (b bytes t)
    (let ((end (+ (get-internal-real-time) (%bt-wait 2000))))
      (loop until (logtest (%hw-r #x14) #x20)
            do (%bt-hold)
               (when (> (get-internal-real-time) end)
                 (bt-log "the radio takes nothing")
                 (%bt-lost)
                 (return-from bt-send nil))))
    (%hw-w 0 b)))

(defun bt-recv (&optional (ms 300))
  "The bytes in RBR until none has come for MS milliseconds: a list."
  (let ((out '()) (end (+ (get-internal-real-time) (%bt-wait ms))))
    (loop
      (cond ((%bt-rx-ready-p)
             (push (%bt-rx-byte) out)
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


;;; ---- the radio's power --------------------------------------------------------------------------
;;; Three GPIOs, found in the Palm's own Serial and BtTransport drivers (no Linux port names them):
;;; 80 the radio's reset (low holds it), 32 its power, 33 its wake (low: awake).  The order and the
;;; waits are theirs.  Our RTS must be OFF while it starts: on, the radio comes up deaf.

(defun bt-power (on)
  "The radio off; then, if ON, started, at 115200 baud, ready for a command.  The ring off first
   (BT-INIT starts it again): the UART is set up anew, DLAB and all."
  (bt-ring-stop)
  (%pm-gpio-out 80 nil) (%pm-gpio-out 32 nil) (%pm-gpio-out 33 nil)
  (%hw-w #x10 8)                                         ; RTS off, no flow control
  (when on
    (%bt-sleep 300)                                      ; long enough to forget
    (%hw-w #xC #x83) (%hw-w 0 8) (%hw-w 4 0) (%hw-w #xC 3)   ; 921600 / 8, 8N1
    (%hw-w 4 #x40) (%hw-w 8 #xC7)                        ; the unit on; FIFOs emptied, RTS off at 32 bytes
    (%pm-gpio-out 80 t) (%pm-gpio-out 32 t)
    (%bt-sleep 100)
    (%hw-w #x10 #x0A)))                                  ; RTS on

(defun %bt-sleep (ms)
  (let ((end (+ (get-internal-real-time) (%bt-wait ms))))
    (loop while (< (get-internal-real-time) end))))

(defvar *bt-own-addr* nil
  "The address the radio is given when it has none (a list, least significant first), the same from
then on: the desk keeps it in its store.  Palm OS writes the Palm's own one at every start; ours is
random, marked locally administered.")

(defun bt-own-addr ()
  (or *bt-own-addr*
      (let ((x (logxor (get-universal-time) (%ip-in32 #x0E800010))))   ; the date and the 3.7 MHz counter
        (setq *bt-own-addr*
              (append (loop repeat 5
                            do (%bt-sleep 1)
                               (setq x (logand #xFFFFFFFF (logxor (+ (* 69069 (logand x #xFFFF)) (ash x -11) 12345)
                                                                  (%ip-in32 #x0E800010))))
                            collect (logand (ash x -5) #xFF))
                      (list 2))))))

;;; ---- state -----------------------------------------------------------------------------------------

(defvar *bt-rx* nil "The bytes of the packet coming in: the first *BT-RX-N* of a 2100-byte vector.")
(defvar *bt-rx-n* 0)
(defvar *bt-events* '() "HCI events not yet taken (BT-WAIT), oldest first; 30 at most.")
(defvar *bt-handle* nil "The ACL connection's handle, or NIL (one connection at a time).")
(defvar *bt-peer* nil "The connected device's address bytes (as HCI has them, little-endian).")
(defvar *bt-local* nil "The radio's own address bytes.")
(defvar *bt-sig-ident* 0)
(defvar *bt-chans* '())
(defvar *bt-frag* nil "An L2CAP frame being put back together from ACL fragments.")
(defvar *bt-acl-mtu* 339 "The radio's ACL buffer size (Read Buffer Size).")
(defvar *bt-acl-credits* 8 "ACL packets the radio has room for (Number of Completed Packets gives back).")
(defvar *bt-report* '() "The keyboard's keys down at its last report.")
(defvar *bt-key-hook* nil "Called with each key a Bluetooth keyboard types.")
(defvar *bt-pin* "0000" "The PIN answered when a device asks to pair (legacy pairing), or NIL to refuse.")
(defvar *bt-paired* '() "Paired devices: (ADDRESS-BYTES KEY-BYTES NAME) lists, saved with the desk's store.")
(defvar *bt-paired-hook* nil "Called after a new link key is kept (the desk saves its store).")
(defvar *bt-peer-name* nil)
(defvar *bt-bnep* nil "The BNEP channel, once set up.")
(defvar *bt-bnep-state* nil "NIL, :waiting, :up or (:refused CODE).")
(defvar *bt-net-rx* '() "Ethernet frames from BNEP not yet taken (vectors), oldest first.")
(defvar *bt-net-dropped* 0 "Frames dropped because *BT-NET-RX* was full.")
(defvar *bt-log* '())
(defvar *bt-net-fns* nil
  "A network build's (UP IP PING-GATEWAY) functions (kernel/palm/palm-net.lisp), set at boot; else NIL.")
(defvar *bt-on* nil "True once BT-INIT found the radio: the desk then polls it.")

(defvar *bt-lost* nil "True from %BT-LOST until BT-INIT: the next dial starts the radio again first (PD-BT-RADIO).")

(defun %bt-lost ()
  "The radio is no longer to be trusted: no link; BT-INIT starts it again.  The ring's counts go
   to the log (BT-RING-STAT): a FULL there says the radio was read too slowly even so."
  (when *bt-ring-on* (bt-log "lost; ring ~S" (bt-ring-stat)))
  (setq *bt-lost* t *bt-handle* nil *bt-chans* '() *bt-bnep* nil *bt-bnep-state* nil *bt-frag* nil))

(defun bt-log (fmt &rest args)
  (push (apply #'format nil fmt args) *bt-log*)
  (when (> (length *bt-log*) 40) (setq *bt-log* (subseq *bt-log* 0 40))))

(defun %bt-u16 (v i) (+ (aref v i) (* 256 (aref v (1+ i)))))
(defun %bt-be16 (v i) (+ (* 256 (aref v i)) (aref v (1+ i))))
(defun %bt-le16 (v) (list (logand v 255) (ash v -8)))
(defun %bt-addr (v start) (coerce (subseq v start (+ start 6)) 'list))

;;; ---- H4 in: events and ACL, parsed as the bytes come -------------------------------------------

(defun %bt-whole ()
  "The packet in *BT-RX*, if it is whole: its length, else NIL.  A type byte other than an event's
   or ACL's is dropped."
  (let ((v *bt-rx*) (n *bt-rx-n*))
    (case (aref v 0)
      (4 (and (>= n 3) (>= n (+ 3 (aref v 2))) (+ 3 (aref v 2))))
      (2 (and (>= n 5) (>= n (+ 5 (%bt-u16 v 3))) (+ 5 (%bt-u16 v 3))))
      (t (setq *bt-rx-n* 0) nil))))

(defun bt-poll ()
  "The bytes waiting in the UART, through the parser: events answered or queued, ACL handled."
  (unless *bt-rx* (setq *bt-rx* (make-array 2100 :element-type '(unsigned-byte 8) :initial-element 0) *bt-rx-n* 0))
  (loop while (or (< *bt-held-at* *bt-held-n*) (%bt-rx-ready-p))
        do (when (>= *bt-rx-n* 2100) (setq *bt-rx-n* 0))           ; nothing is that long: lost sync
           (setf (aref *bt-rx* *bt-rx-n*)                          ; what was held first: it came first
                 (if (< *bt-held-at* *bt-held-n*)
                     (prog1 (aref *bt-held* *bt-held-at*)
                       (when (= (incf *bt-held-at*) *bt-held-n*) (setq *bt-held-at* 0 *bt-held-n* 0)))
                     (%bt-rx-byte)))
           (incf *bt-rx-n*)
           (let ((n (%bt-whole)))
             (when n
               (let ((type (aref *bt-rx* 0)) (p (subseq *bt-rx* 1 n)))
                 (setq *bt-rx-n* 0)
                 (if (= type 4)
                     (unless (bt-event p)
                       (setq *bt-events* (append *bt-events* (list p)))
                       (when (> (length *bt-events*) 30) (pop *bt-events*)))
                     (bt-acl-in p)))))))

(defun bt-wait (pred &optional (ms 3000))
  "Poll until an event satisfying PRED arrives (removed and returned), or NIL."
  (let ((end (+ (get-internal-real-time) (%bt-wait ms))))
    (loop
      (bt-poll)
      (let ((e (find-if pred *bt-events*)))
        (when e (setq *bt-events* (remove e *bt-events* :count 1)) (return e)))
      (when (> (get-internal-real-time) end) (return nil)))))

;;; ---- events the host answers itself: pairing, a device's connection, flow ----------------------

(defun bt-paired-key (addr)
  (second (find addr *bt-paired* :key #'first :test #'equal)))

(defun bt-forget (addr)
  "ADDR (address bytes) no longer paired."
  (setq *bt-paired* (remove addr *bt-paired* :key #'first :test #'equal)))

(defun bt-event (e)
  "An event's effect on the host's state; T when it is answered here and not queued."
  (case (aref e 0)
    (#x10                                                  ; Hardware Error: the radio must be started again
     (bt-log "the radio failed (~D)" (aref e 2))
     (%bt-lost)
     nil)
    (#x13                                                  ; Number of Completed Packets
     (let ((n (aref e 2)))
       (dotimes (k n) (incf *bt-acl-credits* (%bt-u16 e (+ 3 (* 2 n) (* 2 k))))))
     t)
    (#x16                                                  ; PIN Code Request
     (let ((a (%bt-addr e 2)))
       (bt-log "PIN asked by ~A" (bt-addr-string e 2))
       (if *bt-pin*
           (apply #'bt-cmd 1 #x0D (append a (list (length *bt-pin*))
                                          (loop for i below 16
                                                collect (if (< i (length *bt-pin*)) (char-code (char *bt-pin* i)) 0))))
           (apply #'bt-cmd 1 #x0E a)))
     t)
    (#x17                                                  ; Link Key Request
     (let* ((a (%bt-addr e 2)) (k (bt-paired-key a)))
       (if k (apply #'bt-cmd 1 #x0B (append a k)) (apply #'bt-cmd 1 #x0C a)))
     t)
    (#x18                                                  ; Link Key Notification: paired
     (let ((a (%bt-addr e 2)) (k (coerce (subseq e 8 24) 'list)))
       (bt-forget a)
       (push (list a k (or (and (equal a *bt-peer*) *bt-peer-name*) (bt-addr-string e 2))) *bt-paired*)
       (bt-log "paired with ~A" (bt-addr-string e 2))
       (when *bt-paired-hook* (funcall *bt-paired-hook*)))
     t)
    (#x04                                                  ; Connection Request: an ACL one is taken
     (let ((a (%bt-addr e 2)))
       (if (and (= (aref e 11) 1) (null *bt-handle*))
           (apply #'bt-cmd 1 #x09 (append a (list 1)))      ; Accept, staying slave
           (apply #'bt-cmd 1 #x0A (append a (list #x0F)))))
     t)
    (#x03                                                  ; Connection Complete: noted, and queued
     (when (zerop (aref e 2))
       (setq *bt-handle* (logand (%bt-u16 e 3) #xFFF) *bt-peer* (%bt-addr e 5)
             *bt-chans* '() *bt-frag* nil *bt-report* '()))
     nil)
    (#x05                                                  ; Disconnection Complete
     (when (and *bt-handle* (= (logand (%bt-u16 e 3) #xFFF) *bt-handle*))
       (bt-log "disconnected, reason ~2,'0X" (aref e 5))
       (setq *bt-handle* nil *bt-chans* '() *bt-bnep* nil *bt-bnep-state* nil *bt-frag* nil))
     nil)
    (t nil)))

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

(defun bt-begin (ogf ocf &rest params)
  "Send a command that answers with a Command Status at once and its outcome later: T when the radio
   took it.  One that says nothing in 3 s is out of step with us (half a packet sent will do it)
   and would say nothing to every dial after: it is lost."
  (let ((r (apply #'bt-command ogf ocf params)))
    (cond ((null r) (%bt-lost) (bt-log "the radio does not answer") nil)
          ((and (consp r) (not (zerop (second r)))) (bt-log "command ~X: status ~2,'0X" ocf (second r)) nil)
          (t t))))

(defun %bt-credit ()
  "Wait for room in the radio's ACL buffers, 2 s at most: T and the room taken, or NIL.  (Sending
   without room overruns the radio.)"
  (let ((end (+ (get-internal-real-time) (%bt-wait 2000))))
    (loop until (or (plusp *bt-acl-credits*) (> (get-internal-real-time) end) (null *bt-handle*))
          do (bt-poll))
    (when (and *bt-handle* (plusp *bt-acl-credits*))
      (decf *bt-acl-credits*)
      t)))

;;; ---- L2CAP ----------------------------------------------------------------------------------------

(defstruct bt-l2 psm local remote (open nil) (configured nil))

(defun bt-l2-send (cid payload)
  "PAYLOAD (a list or vector of bytes) on channel CID: an L2CAP frame, in ACL packets the radio's
   buffers take."
  (when *bt-handle*
    (let ((frame (append (%bt-le16 (length payload)) (%bt-le16 cid) (coerce payload 'list))) (pb 2))
      (loop while frame
            do (let* ((k (min (length frame) *bt-acl-mtu*)))
                 (unless (%bt-credit)                       ; the frame dropped: TCP sends it again
                   (bt-log "no room in the radio") (return-from bt-l2-send nil))
                 (bt-send (append (list 2) (%bt-le16 (logior *bt-handle* (ash pb 12))) (%bt-le16 k)
                                  (subseq frame 0 k)))
                 (setq pb 1 frame (nthcdr k frame))))
      t)))

(defun bt-l2-sig (code data)
  "A signalling command; its identifier."
  (let ((id (setq *bt-sig-ident* (1+ (mod *bt-sig-ident* 254)))))
    (bt-l2-send 1 (append (list code id) (%bt-le16 (length data)) data))
    id))

(defun %bt-sig-reply (code id data)
  (bt-l2-send 1 (append (list code id) (%bt-le16 (length data)) data)))

(defun bt-acl-in (p)
  "An ACL packet from the radio (handle and flags, length, data): an L2CAP frame's first part or a
   continuation; a whole frame goes on."
  (let ((d (subseq p 4)))
    (if (= (logand (ash (aref p 1) -4) 3) 1)
        (when *bt-frag* (setq *bt-frag* (concatenate '(vector (unsigned-byte 8)) *bt-frag* d)))
        (setq *bt-frag* d))
    (let ((f *bt-frag*))
      (when (and f (>= (length f) 4) (>= (length f) (+ 4 (%bt-u16 f 0))))
        (setq *bt-frag* nil)
        (let ((cid (%bt-u16 f 2)) (d (subseq f 4 (+ 4 (%bt-u16 f 0)))))
          (if (= cid 1)
              (bt-signal d)
              (let ((c (find cid *bt-chans* :key #'bt-l2-local)))
                (when c (bt-channel-data c d)))))))))

(defun %bt-config-request (c)
  "Ours: an MTU of 1691 (BNEP's least)."
  (bt-l2-sig #x04 (append (%bt-le16 (bt-l2-remote c)) (%bt-le16 0) (list 1 2) (%bt-le16 1691))))

(defun bt-signal (d)
  (loop while (>= (length d) 4)
        do (let* ((code (aref d 0)) (id (aref d 1)) (n (%bt-u16 d 2))
                  (x (subseq d 4 (min (length d) (+ 4 n)))))
             (case code
               (#x02                                          ; Connection Request: HID, BNEP taken
                (let* ((psm (%bt-u16 x 0)) (scid (%bt-u16 x 2))
                       (local (case psm (#x11 #x0040) (#x13 #x0041) (#x0F #x0042))))
                  (if local
                      (let ((c (make-bt-l2 :psm psm :local local :remote scid :open :connected)))
                        (setq *bt-chans* (cons c (remove local *bt-chans* :key #'bt-l2-local)))
                        (%bt-sig-reply #x03 id (append (%bt-le16 local) (%bt-le16 scid) (%bt-le16 0) (%bt-le16 0)))
                        (%bt-config-request c))
                      (%bt-sig-reply #x03 id (append (%bt-le16 0) (%bt-le16 scid) (%bt-le16 2) (%bt-le16 0))))))
               (#x03                                          ; Connection Response (1: pending)
                (let ((c (find (%bt-u16 x 2) *bt-chans* :key #'bt-l2-local)))
                  (when c
                    (case (%bt-u16 x 4)
                      (0 (setf (bt-l2-remote c) (%bt-u16 x 0) (bt-l2-open c) :connected))
                      (1 nil)
                      (t (setf (bt-l2-open c) :refused))))))
               (#x04                                          ; Configure Request: accepted
                (let ((c (find (%bt-u16 x 0) *bt-chans* :key #'bt-l2-local)))
                  (when c
                    (%bt-sig-reply #x05 id (append (%bt-le16 (bt-l2-remote c)) (%bt-le16 0) (%bt-le16 0)))
                    (setf (bt-l2-configured c) t))))
               (#x05                                          ; Configure Response
                (let ((c (find (%bt-u16 x 0) *bt-chans* :key #'bt-l2-local)))
                  (when (and c (zerop (%bt-u16 x 4))) (setf (bt-l2-open c) t))))
               (#x06                                          ; Disconnection Request
                (%bt-sig-reply #x07 id (coerce (subseq x 0 4) 'list))
                (let ((c (find (%bt-u16 x 0) *bt-chans* :key #'bt-l2-local)))
                  (when (and c (eq c *bt-bnep*)) (setq *bt-bnep* nil *bt-bnep-state* nil)))
                (setq *bt-chans* (remove (%bt-u16 x 0) *bt-chans* :key #'bt-l2-local)))
               (#x08 (%bt-sig-reply #x09 id (coerce x 'list)))  ; Echo
               (#x0A                                          ; Information Request
                (let ((type (%bt-u16 x 0)))
                  (%bt-sig-reply #x0B id (append (%bt-le16 type)
                                                 (case type
                                                   (2 (list 0 0 0 0 0 0))            ; features: none
                                                   (3 (list 0 0 2 0 0 0 0 0 0 0))    ; fixed: signalling
                                                   (t (list 1 0))))))))
             (setq d (subseq d (min (length d) (+ 4 n)))))))

(defun bt-l2-connect (psm local &optional (ms 10000))
  "Open a channel to PSM, ours LOCAL: the channel once both ways are configured, else NIL."
  (let ((c (make-bt-l2 :psm psm :local local))
        (end (+ (get-internal-real-time) (%bt-wait ms))))
    (setq *bt-chans* (cons c (remove local *bt-chans* :key #'bt-l2-local)))
    (bt-l2-sig #x02 (append (%bt-le16 psm) (%bt-le16 local)))
    (loop until (or (> (get-internal-real-time) end) (bt-l2-open c) (null *bt-handle*)) do (bt-poll))
    (when (eq (bt-l2-open c) :connected) (%bt-config-request c))
    (loop until (or (> (get-internal-real-time) end) (null *bt-handle*)
                    (and (eq (bt-l2-open c) t) (bt-l2-configured c)))
          do (bt-poll))
    (if (and (eq (bt-l2-open c) t) (bt-l2-configured c))
        c
        (progn (bt-log "L2CAP ~X: ~S" psm (bt-l2-open c)) nil))))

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
                       (when (and k *bt-key-hook*) (funcall *bt-key-hook* k))))))
    (setq *bt-report* keys)))

(defun bt-channel-data (c d)
  "Data on an open channel: the HID interrupt channel's input reports (A1 01 <report>), BNEP's."
  (case (bt-l2-psm c)
    (#x13 (when (and (>= (length d) 10) (= (aref d 0) #xA1) (= (aref d 1) 1))
            (bt-report (subseq d 2 10))))
    (#x0F (unless *bt-bnep* (setq *bt-bnep* c))
          (bt-bnep-in d))))

;;; ---- BNEP: Ethernet over L2CAP (PAN) --------------------------------------------------------------

(defun bt-mac (addr) "An address's bytes as a MAC (most significant first)." (reverse addr))

(defun %bt-bnep-control (d at)
  "A BNEP control message at AT of D."
  (case (aref d at)
    (1 (bt-l2-send (bt-l2-remote *bt-bnep*) (list 1 2 0 0)))          ; a setup asked of us: yes
    (2 (let ((r (%bt-be16 d (1+ at))))                                ; our setup's answer
         (setq *bt-bnep-state* (if (zerop r) :up (list :refused r)))
         (bt-log "BNEP setup: ~D" r)))
    (3 (bt-l2-send (bt-l2-remote *bt-bnep*) (list 1 4 0 0)))          ; network type filter: taken
    (5 (bt-l2-send (bt-l2-remote *bt-bnep*) (list 1 6 0 0)))          ; multicast filter: taken
    ((0 4 6) nil)
    (t (bt-l2-send (bt-l2-remote *bt-bnep*) (list 1 0 (aref d at))))))

(defun %bt-skip-ext (d at ext)
  "Past the extension headers at AT (when EXT): where the payload starts."
  (loop while ext
        do (setq ext (logtest (aref d at) #x80) at (+ at 2 (aref d (1+ at)))))
  at)

(defun bt-bnep-in (d)
  "A BNEP packet: control answered; Ethernet (whole or with addresses left out) queued as a frame,
   if it is for us: to our address, or ARP or IPv4 to everyone.  (An access point multicasts its
   services' names, and on a screen that reads no network sixteen of those filled the heap.)"
  (when (plusp (length d))
    (let* ((type (logand (aref d 0) #x7F)) (ext (logtest (aref d 0) #x80))
           (me (bt-mac *bt-local*)) (them (bt-mac *bt-peer*)) dst src at)
      (case type
        (0 (setq dst (coerce (subseq d 1 7) 'list) src (coerce (subseq d 7 13) 'list) at 13))
        (1 (%bt-bnep-control d 1) (return-from bt-bnep-in))
        (2 (setq dst me src them at 1))
        (3 (setq dst me src (coerce (subseq d 1 7) 'list) at 7))
        (4 (setq dst (coerce (subseq d 1 7) 'list) src them at 7))
        (t (return-from bt-bnep-in)))
      (when (or (equal dst me)
                (and (every (lambda (b) (= b 255)) dst) (member (%bt-be16 d at) '(#x0800 #x0806))))
        (let* ((pay (%bt-skip-ext d (+ at 2) ext))
               (f (make-array (+ 14 (- (length d) pay)) :element-type '(unsigned-byte 8))))
          (replace f dst) (replace f src :start1 6)
          (replace f d :start1 12 :start2 at :end2 (+ at 2))
          (replace f d :start1 14 :start2 pay)
          (setq *bt-net-rx* (append *bt-net-rx* (list f)))
          ;; 48: what a few seconds of a busy Palm (a TLS handshake's arithmetic) let pile up --
          ;; three servers' certificate flights -- and a sender then retransmits nothing
          (when (> (length *bt-net-rx*) 48) (pop *bt-net-rx*) (incf *bt-net-dropped*)))))))

(defun bt-net-send (frame)
  "An Ethernet frame (destination, source, type, payload: a vector or list) out over BNEP."
  (when (and *bt-bnep* (eq *bt-bnep-state* :up))
    (bt-l2-send (bt-l2-remote *bt-bnep*) (cons 0 (coerce frame 'list)))))

(defun bt-net-receive ()
  "The oldest Ethernet frame BNEP brought, or NIL; the radio polled first."
  (bt-poll)
  (pop *bt-net-rx*))

;;; ---- what a user calls ----------------------------------------------------------------------------

(defun bt-addr-string (v &optional (start 0))
  (format nil "~{~2,'0X~^:~}" (loop for i from 5 downto 0 collect (aref v (+ start i)))))

(defun bt-init (&optional (name "Tungsten E2 (Modus)"))
  "Start the radio, its buffers read, its address given if it has none, events on, named, a PDA on
   a network, scans on: its address, or NIL when it does not answer.  Then the UART's flow control
   on (AFE, RTS)."
  (setq *bt-events* '() *bt-handle* nil *bt-chans* '() *bt-report* '() *bt-on* nil *bt-frag* nil *bt-held-n* 0 *bt-held-at* 0
        *bt-bnep* nil *bt-bnep-state* nil *bt-net-rx* '() *bt-lost* nil)
  (bt-power t)
  (bt-recv 20)
  (setq *bt-rx-n* 0)
  (when (or (bt-command 3 3) (bt-command 3 3))                 ; Reset
    (%hw-w #x10 (logior (%hw-r #x10) #x22))
    (let ((a (bt-command 4 9)))                                ; no address of its own: ours (Broadcom's
      (when (and a (zerop (aref a 0)) (every #'zerop (subseq a 1 7)))   ; command), lost at each Reset
        (apply #'bt-command #x3F 1 (bt-own-addr))))
    (let ((b (bt-command 4 5)))                                ; Read Buffer Size
      (when (and b (zerop (aref b 0)))
        (setq *bt-acl-mtu* (min 1021 (%bt-u16 b 1)) *bt-acl-credits* (%bt-u16 b 4))))
    (bt-command 3 1 #xFF #xFF #xFF #xFF #xFF #xFF #xFF #x3F)   ; Set Event Mask
    (apply #'bt-command 3 #x13 (loop for i below 248            ; Write Local Name
                                     collect (if (< i (length name)) (char-code (char name i)) 0)))
    (bt-command 3 #x24 #x14 #x01 #x02)                         ; Class: computer, PDA; networking
    (bt-command 3 #x1A 3)                                      ; Write Scan Enable: inquiry + page
    (let ((r (bt-command 4 9)))                                ; Read BD_ADDR
      (when (and r (zerop (aref r 0)))
        (setq *bt-on* t *bt-local* (%bt-addr r 1))
        (when *bt-ring-wanted* (bt-ring-start))                  ; read by FIQ from now on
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
                     (push (list (bt-addr-string a) nil class (coerce a 'list)) found)))))
              ((and e (= (aref e 0) #x01)) (return))
              ((> (get-internal-real-time) end) (return)))))
    (dolist (f found)
      (apply #'bt-command 1 #x19 (append (fourth f) (list 1 0 0 0)))
      (let ((e (bt-wait (lambda (e) (= (aref e 0) #x07)) 5000)))
        (when (and e (zerop (aref e 2)))
          (setf (second f)
                (map 'string #'code-char (subseq e 9 (or (position 0 e :start 9) (length e))))))))
    (nreverse found)))

(defun bt-connect (addr &optional name)
  "An ACL connection to ADDR (address bytes): T, or NIL (the reason in *BT-LOG*).  One at a time:
   one already up to another device is closed first."
  (when (and *bt-handle* (not (equal addr *bt-peer*))) (bt-disconnect))
  (when (and *bt-handle* (equal addr *bt-peer*)) (return-from bt-connect t))
  (setq *bt-peer-name* name)
  ;; what earlier links left unread is not this one's: a phone that had called and gone left its
  ;; Connection Complete, and every dial after took that for its own and gave up (device)
  (setq *bt-events* '())
  (unless (apply #'bt-begin 1 5 (append addr (list #x18 #xCC 1 0 0 0 1)))   ; Create Connection, role switch ok
    (return-from bt-connect (and *bt-handle* (equal addr *bt-peer*))))       ; it had just called us itself
  (let ((e (bt-wait (lambda (e) (and (= (aref e 0) #x03) (equal (%bt-addr e 5) addr))) 15000)))
    (cond ((and e (zerop (aref e 2))) t)
          (t (bt-log "connect: ~A" (if e (format nil "status ~2,'0X" (aref e 2)) "no answer")) nil))))

(defun bt-disconnect ()
  (when *bt-handle*
    (apply #'bt-cmd 1 6 (append (%bt-le16 *bt-handle*) (list #x13)))   ; user ended it
    (bt-wait (lambda (e) (= (aref e 0) #x05)) 3000)
    (setq *bt-handle* nil *bt-chans* '() *bt-bnep* nil *bt-bnep-state* nil)))

(defvar *bt-key-refused* nil "True when the last BT-SECURE failed because the device no longer takes the key kept for it.")

(defun bt-secure ()
  "Authentication (pairing with *BT-PIN* if no key is kept: the device then asks for it), then
   encryption: T when both took.  A kept key the device refuses (it forgot us) sets *BT-KEY-REFUSED*."
  (setq *bt-key-refused* nil)
  (unless *bt-handle* (bt-log "the link went before pairing"))
  (when *bt-handle*
    (setq *bt-events* (remove-if (lambda (e) (member (aref e 0) '(#x06 #x08))) *bt-events*))
    (unless (apply #'bt-begin 1 #x11 (%bt-le16 *bt-handle*))         ; Authentication Requested
      (return-from bt-secure nil))
    (let ((a (bt-wait (lambda (e) (= (aref e 0) #x06)) 30000)))
      (unless (and a (zerop (aref a 2)))
        (when (and a (member (aref a 2) '(5 6)) (bt-paired-key *bt-peer*)) (setq *bt-key-refused* t))
        (bt-log "authentication: ~A" (if a (format nil "status ~2,'0X" (aref a 2)) "no answer"))
        (return-from bt-secure nil)))
    (apply #'bt-cmd 1 #x13 (append (%bt-le16 *bt-handle*) (list 1)))   ; Set Connection Encryption
    (let ((e (bt-wait (lambda (e) (= (aref e 0) #x08)) 10000)))
      (if (and e (zerop (aref e 2)) (plusp (aref e 5)))
          t
          (progn (bt-log "encryption: ~A" (if e (format nil "status ~2,'0X" (aref e 2)) "no answer")) nil)))))

(defun bt-connect-keyboard (addr &optional name)
  "Connect to the keyboard at ADDR (from BT-INQUIRY), pair if it asks, open its HID channels, ask
   for boot protocol: T when its keys reach *BT-KEY-HOOK*."
  (when (bt-connect (coerce addr 'list) name)
    (bt-secure)                                                      ; a keyboard may not need it
    (let ((ctrl (bt-l2-connect #x11 #x0040)))
      (when ctrl
        (let ((intr (bt-l2-connect #x13 #x0041)))
          (when intr
            (bt-l2-send (bt-l2-remote ctrl) (list #x70))              ; SET_PROTOCOL: boot
            t))))))

(defun bt-connect-network (addr &optional name)
  "PAN: connect to the access point at ADDR, pair and encrypt, open BNEP (PSM #x0F) and set it up
   as PANU to NAP: T when Ethernet frames go both ways (BT-NET-SEND, BT-NET-RECEIVE)."
  (when (bt-connect (coerce addr 'list) name)
    (unless (bt-secure) (return-from bt-connect-network nil))
    (let ((c (bt-l2-connect #x0F #x0042)))
      (when c
        (setq *bt-bnep* c *bt-bnep-state* :waiting *bt-net-rx* '())
        (bt-l2-send (bt-l2-remote c) (list 1 1 2 #x11 #x16 #x11 #x15))   ; setup: NAP from PANU
        (let ((end (+ (get-internal-real-time) (%bt-wait 10000))))
          (loop while (and (eq *bt-bnep-state* :waiting) (< (get-internal-real-time) end)) do (bt-poll)))
        (eq *bt-bnep-state* :up)))))

(defvar *palm-bt* '(bt-power bt-own-addr bt-uart-state bt-hci bt-send bt-recv bt-init bt-inquiry bt-connect-keyboard
                    bt-connect-network bt-net-send bt-net-receive bt-disconnect bt-forget bt-log)
  "Named at top level: kept through MODUS_SHAKE for the REPL.")
