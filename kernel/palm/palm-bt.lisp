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

(defvar *palm-bt* '(bt-uart-state bt-hci bt-send bt-recv)
  "Named at top level: kept through MODUS_SHAKE for the REPL.")
