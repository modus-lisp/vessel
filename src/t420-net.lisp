;;;; t420-net.lisp -- the wired network at the start of a PC, a desk or not: the card, its link, an address.
;;;; The card is one of modus's drivers (the E1000 family) or one of *T4-NIC-PROBES* (pc-rtl8169.lisp,
;;;; pc-igb.lisp).  A USB adapter is pc-usb-net.lisp's.

(in-package :cl-user)

(defvar *t4-ip* nil "The address the network pipeline got at boot (four octets), or why not.")

(defun %t4-dhcp-wait (ms)
  "Poll the NIC for a DHCP reply (BOOTREPLY with the magic cookie) for up to MS by the clock:
   DHCP-PARSE-OFFER's answer (the offered address), or NIL."
  (let* ((state (modus-int::e1000-state-base))
         (end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop
      (when (> (get-internal-real-time) end) (return nil))
      (let ((n (modus.net:nic-receive)))
        (unless (zerop n)
          (let ((buf (modus.net:nic-rx-buf)))
            (when (and (= (mem-ref (+ buf 12) :u8) 8) (= (mem-ref (+ buf 13) :u8) 0)
                       (= (mem-ref (+ buf 23) :u8) 17)
                       (= (logior (ash (mem-ref (+ buf 34) :u8) 8) (mem-ref (+ buf 35) :u8)) 67))
              (modus-int::udp-handle buf 14)
              (let ((d (mem-ref (+ state #x7C) :u32)))
                (when (and (= (mem-ref d :u8) 2) (= (mem-ref (+ d 236) :u8) 99))
                  (let ((ip (modus-int::dhcp-parse-offer)))
                    (unless (zerop ip) (return ip))))))))))))

(defvar *t4-nic-probes* nil
  "Drivers of the desk's own for a wired NIC: functions of nothing that find theirs, bind MODUS.NET's NIC
   functions to it and answer true, or NIL.")
(defvar *t4-wired* nil
  "Whether MODUS.NET's NIC functions are a wired NIC's: PC-WIRED-KEEP (pc-usb-net.lisp) asks for an address
   there once a cable is in, when the start got none.")
(defvar *t4-carrier* nil "A function of nothing for the NIC bound by one of *T4-NIC-PROBES*: whether it has a link.")

(defun %t4-net-up (&optional (total-ms 16000) (window-ms 2000))
  "The network, as the image's RUN-NET-PIPELINE brings it up (state zeroed, BARs, the NIC
   probed, DHCP, the gateway's MAC by ARP), with DHCP's waits by the clock: a DISCOVER sent
   before the link carries is lost, and the image's pipeline then waited ~26 s for nothing
   (its window is a poll count sized for QEMU, and a poll of this NIC takes ~1.85 ms).  The
   address (four octets), or NIL."
  (let ((s (modus-int::e1000-state-base))
        (end (+ (get-internal-real-time) (* total-ms (floor internal-time-units-per-second 1000)))))
    ;; the 8 KB state block zeroed (real RAM is not): 32-bit stores -- a :U64 store is ONE 32-bit
    ;; store on this tower, so the image's 8-byte-stride loop is rewritten for i386 (measured: a copy
    ;; of it left half the block garbage, and the desk hung before its first log flush)
    (dotimes (i 2048) (setf (mem-ref (+ s (* i 4)) :u32) 0))
    (ignore-errors (modus-int::pci-assign-bars))
    (let* ((kernel (not (eql (modus.net:nic-probe) 0)))                ; the kernel's drivers, then the desk's
           ;; a link takes a few seconds; with no cable there is nothing to ask
           (link (and kernel (%t4-carrier-wait 4000)))
           (desk (and (not link) (some (lambda (f) (and (fboundp f) (ignore-errors (funcall f)))) *t4-nic-probes*))))
      (when desk (setq link (%t4-carrier-wait 4000)))
      (setq *t4-wired* (or kernel desk))
      (cond (link (%t4-dhcp-arp end window-ms))
            (*t4-wired* (t4-log "network: no cable") nil)
            (t (t4-log "network: no card this desk has a driver for~{; there is ~A~}" (ignore-errors (%t4-nics)))
               nil)))))

(defun %t4-carrier-p ()
  "Whether the NIC has a link, as far as it can say."
  (cond (*t4-carrier* (funcall *t4-carrier*))
        ;; the kernel's e1000 keeps its registers' address there; its STATUS says link up in bit 1
        ((plusp (mem-ref (modus-int::e1000-state-base) :u32)) (logbitp 1 (modus.net:nic-read-reg 8)))
        (t t)))

(defun %t4-carrier-wait (ms)
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (when (%t4-carrier-p) (return t))
          (when (> (get-internal-real-time) end) (return nil)))))

(defun %t4-nics ()
  "The network controllers on the PCI bus, for the log: \"vendor:device\" each."
  (loop for (nil nil nil id) in (and (fboundp 'pc-pci-find) (funcall 'pc-pci-find '(#x020000 #x028000)))
        collect (format nil "~(~4,'0X:~4,'0X~)" (logand id #xFFFF) (ash id -16))))

(defun %t4-dhcp-arp (end window-ms)
  "DHCP (DISCOVER / REQUEST, each answer awaited WINDOW-MS by the clock) until the clock passes
   END, then the gateway's MAC by ARP, over whatever MODUS.NET's NIC functions are bound to.
   The address (four octets), or NIL."
  (let ((s (modus-int::e1000-state-base)))
    (loop
      (when (> (get-internal-real-time) end) (return nil))
      (modus-int::dhcp-discover)
      (when (%t4-dhcp-wait window-ms)
        (modus-int::dhcp-request (mem-ref (+ s #x68) :u32) (mem-ref (+ s #x6C) :u32))
        (when (%t4-dhcp-wait window-ms)
          (let ((ip (mem-ref (+ s #x68) :u32)))
            (setf (mem-ref (+ s #x18) :u8) (logand (ash ip -24) #xFF)
                  (mem-ref (+ s #x19) :u8) (logand (ash ip -16) #xFF)
                  (mem-ref (+ s #x1A) :u8) (logand (ash ip -8) #xFF)
                  (mem-ref (+ s #x1B) :u8) (logand ip #xFF)
                  (mem-ref (+ s #x60) :u32) 3))
          ;; the gateway's MAC (every packet goes to it): NET-RECEIVE keeps an ARP reply's
          (modus-int::arp-request (mem-ref (+ s #x1C) :u32))
          (let ((arp-end (+ (get-internal-real-time) (floor internal-time-units-per-second 2))))
            (loop (modus-int::net-receive)
                  (when (or (plusp (mem-ref (+ s #x28) :u8)) (plusp (mem-ref (+ s #x29) :u8))
                            (> (get-internal-real-time) arp-end))
                    (return))))
          (return (list (mem-ref (+ s #x18) :u8) (mem-ref (+ s #x19) :u8)
                        (mem-ref (+ s #x1A) :u8) (mem-ref (+ s #x1B) :u8))))))))

(defun %t4-net-idle ()
  "An idle hook: what the wired NIC received, through the stack -- ARP and ping answered, and no ring left
   to fill up while nothing here has asked for a frame."
  (if (fboundp 'modus-int::net-pump)
      (funcall 'modus-int::net-pump 16)
      (dotimes (i 16) (when (zerop (modus-int::net-receive)) (return)))))
