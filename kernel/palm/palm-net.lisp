;;;; palm-net.lisp -- the Tungsten|E2's network: Bluetooth PAN (BNEP) as the stack's NIC (net/nic.lisp's
;;;; contract: PALM-BNEP-PROBE / -SEND / -RECEIVE / -RX-BUF).  The link is kernel/palm/palm-bt.lisp's:
;;;; BT-CONNECT-NETWORK pairs with an access point (NAP) and sets BNEP up; from then on an Ethernet
;;;; frame is BT-NET-SEND out and BT-NET-RECEIVE in.
;;;;
;;;; Spliced after net/arch-arm32-cl.lisp, whose net block (VA #x03800000..) is past the Palm's 16 MB:
;;;; the board keeps no net block (:NO-NET-BLOCK), and the state the stack keeps at fixed addresses
;;;; lives in RAM's top megabyte (the board's :LOW-MAPS, VA #x0E000000), past the screen (..#x32000),
;;;; its descriptor, the desk's words (#x40000) and the synchronisation arena (#x50000..#x60000), and
;;;; below the page table (#xFC000):
;;;;   #x0E080000  the stack's state (8 KB zeroed by the pipeline; fe-scratch at +#x900)
;;;;   #x0E0C0000  the received frame (2 KB)
;;;; No SSH here: its blocks are named only so the build's references resolve.
;;;;
;;;; The desk reaches this through MODUS-INT::*BT-NET-FNS* (PALM-NET-UP, PALM-NET-IP, PALM-NET-PING-GW),
;;;; which %BIND-NIC-SEAMS sets at boot: an image without the stack leaves it NIL.

(in-package :modus.board)

(defconstant +pn-rx+ #x0E0C0000 "The received frame, for the stack to read.")

(declaim (overridable e1000-state-base))
(defun e1000-state-base () #x0E080000)
(declaim (overridable fe-scratch-base))
(defun fe-scratch-base ()  #x0E080900)
(declaim (overridable ssh-conn-base))
(defun ssh-conn-base ()    #x0E084000)
(declaim (overridable ssh-ipc-base))
(defun ssh-ipc-base ()     #x0E086000)

;; nothing on a bus to set up
(defun pci-assign-bars () nil)

(defun palm-bnep-probe ()
  "1 when BNEP is up (BT-CONNECT-NETWORK has run), with the MAC set from the radio's address; else 0."
  (if (eq modus-int::*bt-bnep-state* :up)
      (let ((mac (modus-int::bt-mac modus-int::*bt-local*))
            (state (e1000-state-base)))
        (dotimes (i 6) (setf (mem-ref (+ state #x08 i) :u8) (nth i mac)))
        (write-string-serial "BNEP:UP") (write-char-serial 10)
        1)
      (progn (write-string-serial "BNEP:DOWN") (write-char-serial 10) 0)))

(defun palm-bnep-send (buf len)
  "Frame BUF (LEN bytes, the stack's vector) out over BNEP: 1, or 0 when the link is down."
  (let ((l '()))
    (dotimes (i len) (push (aref buf (- len 1 i)) l))
    (if (modus-int::bt-net-send l) 1 0)))

(defvar *pn-dialling* nil "True while PALM-NET-UP asks for an address: a link that goes ends the wait for it.")

(defun palm-bnep-receive ()
  "A received frame's length (also at state +#x44), copied to +PN-RX+; or 0."
  (let ((f (modus-int::bt-net-receive)))
    (when (and *pn-dialling* (not (eq modus-int::*bt-bnep-state* :up))) (throw 'pn-hung-up nil))
    (if (null f)
        0
        (let ((n (min (length f) 2048)))
          (dotimes (i n) (setf (mem-ref (+ +pn-rx+ i) :u8) (aref f i)))
          (setf (mem-ref (+ (e1000-state-base) #x44) :u32) n)
          n))))

(defun palm-bnep-rx-buf () +pn-rx+)

(defun palm-net-up (addr &optional name)
  "The whole road: Bluetooth PAN to the access point at ADDR (paired and encrypted), the NIC probed,
   and an address by DHCP.  The address as a string, or NIL."
  (when (modus-int::bt-connect-network addr name)
    (let ((state (e1000-state-base)))
      (dotimes (i 1024) (setf (mem-ref (+ state (* i 8)) :u32) 0)
                        (setf (mem-ref (+ state (* i 8) 4) :u32) 0))
      (when (= (modus.net:nic-probe) 1)
        ;; a phone may take the link, give no address and hang up; another dial may then do
        (let ((t0 (get-internal-real-time)))
          (setq *pn-dialling* t)
          (catch 'pn-hung-up
            (dotimes (k 3)
              (when (zerop (mem-ref (+ state #x18) :u8)) (modus-int::dhcp-client))))
          (setq *pn-dialling* nil)
          (or (palm-net-ip)
              (progn (modus-int::bt-log "no address in ~D s~:[: it hung up~;~]"
                                        (round (- (get-internal-real-time) t0) internal-time-units-per-second)
                                        (eq modus-int::*bt-bnep-state* :up))
                     nil)))))))

(defun palm-net-ip ()
  "The stack's address as a dotted string, or NIL before DHCP gave one."
  (let ((s (e1000-state-base)))
    (unless (zerop (mem-ref (+ s #x18) :u8))
      (format nil "~D.~D.~D.~D" (mem-ref (+ s #x18) :u8) (mem-ref (+ s #x19) :u8)
              (mem-ref (+ s #x1A) :u8) (mem-ref (+ s #x1B) :u8)))))

(defun palm-net-ping-gw ()
  "Ping the gateway DHCP named: the round trip in milliseconds, or NIL."
  (let* ((s (e1000-state-base))
         (gw (mem-ref (+ s #x1C) :u32))          ; a host-order word (the address at +#x18 is bytes)
         (t0 (get-internal-real-time)))
    (unless (zerop gw)
      (when (= (modus-int::ping gw) 1)
        (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))))

(defvar *palm-net* '(palm-net-up palm-net-ip palm-net-ping-gw palm-bnep-probe palm-bnep-send palm-bnep-receive
                     palm-bnep-rx-buf)
  "Named at top level: kept through MODUS_SHAKE for the REPL and the desk.")
