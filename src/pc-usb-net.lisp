;;;; pc-usb-net.lisp -- a USB Ethernet adapter as the desk's NIC: CDC-ECM, the class driver.
;;;;
;;;; Any device whose configuration has a CDC Ethernet (ECM) function: a communications interface
;;;; (class 2, subclass 6) with its Ethernet functional descriptor (the MAC as a string), and a
;;;; data interface (class 10) whose alternate setting with two bulk endpoints carries the frames,
;;;; one frame a bulk transfer.  The configuration is found by reading every configuration
;;;; descriptor, so a device that also offers a vendor configuration or RNDIS (QEMU's usb-net, the
;;;; RTL8153) is put into its ECM one.  Nothing here knows a vendor or a product.
;;;;
;;;; The pipes ride the EHCI layer of t420-usb.lisp: two bulk QHs stay in the controller's async
;;;; ring (*T4U-RING*), so control transfers to the keyboard, mouse and hubs on the same controller
;;;; pass in front of them.  One IN transfer is always armed; a poll that finds it done copies the
;;;; frame out and arms it again.
;;;;
;;;; The stack sees it through MODUS.NET's NIC-SEND / NIC-RECEIVE / NIC-RX-BUF, bound by
;;;; PC-USB-NET-UP, as the WiFi card is (t420-wifi.lisp).
;;;;
;;;; MEMORY: the controller's 64 KB schedule area (t420-usb.lisp lays out #x0000-#x3FFF); this file
;;;; takes #x8000-#xBFFF of it.

(defvar *pun* nil
  "The bound adapter: a plist (:dev :area :usb :cfg :data-if :data-alt :comm-if :in :out :in-mps
   :out-mps :mac), or NIL.")
(defvar *pun-net-on* nil "Whether the IP stack runs over the adapter (the idle pass drains it).")
(defvar *pun-stats* (vector 0 0 0 0) "Frames in, frames out, IN halts, OUT failures.")

(defun %pun-qh (dir) (%t4u-va (if (eq dir :in) #x8000 #x8080)))
(defun %pun-td (dir) (%t4u-va (if (eq dir :in) #x8100 #x8140)))
;; on xHCI (pc-xhci.lisp), the controller's 1 MB area: the pipes' rings at +#x30800 / +#x30C00
;; (past its keyboard's and mouse's), the buffers at +#x46000.. (past its page tables)
(defun %pun-xp (&optional (p *pun*)) (getf (getf p :dev) :slot))
(defun %pun-in-buf (&optional (p *pun*)) (if (%pun-xp p) (%px-va #x46000) (%t4u-va #x9000)))   ; 2 KB
(defun %pun-out-buf (&optional (p *pun*)) (if (%pun-xp p) (%px-va #x47000) (%t4u-va #xA000))) ; 2 KB
(defun %pun-rx-buf (&optional (p *pun*)) (if (%pun-xp p) (%px-va #x48000) (%t4u-va #xB000)))  ; NIC-RX-BUF

;;; ---- the transport: EHCI (t420-usb.lisp) or xHCI (pc-xhci.lisp) ---------------------------------
;;; A device on xHCI is a slot (its plist has :SLOT); on EHCI an address.  Everything above these
;;; few functions -- ECM, the RTL8153, the keeper -- is the same on both.

(defun %pun-ctl (dev rtype req value index len &optional out)
  "A control transfer to DEV (IN data at %PUN-DATA; OUT sends OUT, a vector).  Bytes moved, or -1."
  (if (getf dev :slot)
      (let ((*px* (%px-of dev))) (%px-control (getf dev :slot) rtype req value index len out))
      (t4-usb-control (getf dev :addr) (getf dev :speed) (getf dev :tthub) (getf dev :ttport)
                      (getf dev :mps0) rtype req value index len out)))

(defun %pun-where (dev)
  "DEV for the log: its xHCI slot or EHCI address."
  (if (getf dev :slot) (format nil "xHCI slot ~D" (getf dev :slot)) (format nil "address ~D" (getf dev :addr))))

(defun %pun-data (dev) (if (getf dev :slot) (let ((*px* (%px-of dev))) (%px-data)) (%t4u-data-buf)))

(defun %pun-configure (dev cfg)
  (unless (and (= (%pun-ctl dev #x80 8 0 0 1) 1) (= (%t4u-byte (%pun-data dev) 0) cfg))
    (%pun-ctl dev #x00 9 cfg 0 0)))                      ; SET_CONFIGURATION

(defun %pun-string (dev index)
  "String descriptor INDEX of DEV (English), or NIL."
  (when (plusp index)
    (let ((n (%pun-ctl dev #x80 6 (logior #x300 index) #x409 64)))
      (when (> n 2)
        (let* ((b (%pun-data dev)) (len (min n (%t4u-byte b 0))))
          (coerce (loop for i from 2 below len by 2
                        for c = (%t4u-u16 b i)
                        collect (if (< 31 c 127) (code-char c) #\?))
                  'string))))))

(defvar *pun-xs* (vector :idle :idle)
  "xHCI: the IN and OUT pipes' last transfer: :IDLE, :ARMED, or its event's code * 2^24 + residual
   (a number: whichever thread took the event, there is nothing of its heap in here).")
(defun %pun-x-ring (dir) (%px-va (if (eq dir :in) #x30800 #x30C00)))
(defun %pun-x-dci (p dir) (if (eq dir :in) (+ 1 (* 2 (getf p :in))) (* 2 (getf p :out))))

(defun %pun-status (dir)
  "DIR's transfer: :BUSY, :HALT, or the octets it fell short of what was armed."
  (if (%pun-xp)
      (progn
        (%px-events)
        (let ((s (aref *pun-xs* (if (eq dir :in) 0 1))))
          (cond ((eq s :armed) :busy)
                ((eq s :idle) 0)
                ((member (ash s -24) '(1 13)) (logand s #xFFFFFF))          ; success, short packet
                (t :halt))))
      (let ((tok (%t4u-r (+ (%pun-td dir) 8))))
        (cond ((logbitp 7 tok) :busy) ((logbitp 6 tok) :halt) (t (logand (ash tok -16) #x7FFF))))))

(defmacro %with-pun ((&optional (p '*pun*)) &body body)
  "BODY with the EHCI layer, or the xHCI one, pointed at the adapter's controller."
  `(let* ((%p ,p) (*t4u-area* (getf %p :area)) (*t4-usb* (getf %p :usb)) (*px* (%px-of (getf %p :dev))))
     ,@body))

;;; ---- finding the ECM function -----------------------------------------------------------------

(defun %pun-config-bytes (dev index)
  "Configuration descriptor INDEX of DEV, all of it, as a list of octets, or NIL."
  (when (= (%pun-ctl dev #x80 6 (logior #x200 index) 0 9) 9)
    (let ((total (min 2048 (%t4u-u16 (%pun-data dev) 2))))
      (when (= (%pun-ctl dev #x80 6 (logior #x200 index) 0 total) total)
        (loop for i below total collect (%t4u-byte (%pun-data dev) i))))))

(defun %pun-parse (bytes)
  "The ECM function in one configuration's descriptors: a plist (:cfg :comm-if :data-if :data-alt
   :in :out :in-mps :out-mps :imac), or NIL."
  (let ((cfg (nth 5 bytes)) comm imac data-if data-alt in out in-mps out-mps
        cur-if cur-alt cur-class cur-sub eps)
    (flet ((close-alt ()
             ;; a data interface's alternate setting with a bulk IN and a bulk OUT: the frames
             (when (and (eql cur-class 10) (not data-if))
               (let ((i (find-if (lambda (e) (and (= (second e) 2) (logbitp 7 (first e)))) eps))
                     (o (find-if (lambda (e) (and (= (second e) 2) (not (logbitp 7 (first e))))) eps)))
                 (when (and i o)
                   ;; one variable a SETQ: a multi-variable SETQ here lost DATA-ALT on Modus
                   (setq data-if cur-if) (setq data-alt cur-alt)
                   (setq in (logand (first i) 15)) (setq in-mps (third i))
                   (setq out (logand (first o) 15)) (setq out-mps (third o)))))))
      (loop with i = 0
            while (< (+ i 1) (length bytes))
            do (let ((len (nth i bytes)) (type (nth (+ i 1) bytes)))
                 (when (< len 2) (return))
                 (case type
                   (4 (close-alt)
                    (setq cur-if (nth (+ i 2) bytes) cur-alt (nth (+ i 3) bytes)
                          cur-class (nth (+ i 5) bytes) cur-sub (nth (+ i 6) bytes) eps nil)
                    (when (and (eql cur-class 2) (eql cur-sub 6)) (setq comm cur-if)))
                   (5 (push (list (nth (+ i 2) bytes) (logand (nth (+ i 3) bytes) 3)
                                  (logior (nth (+ i 4) bytes) (ash (logand (nth (+ i 5) bytes) 7) 8)))
                            eps))
                   (#x24 (when (and (eql cur-class 2) (eql (nth (+ i 2) bytes) #x0F))
                           (setq imac (nth (+ i 3) bytes)))))
                 (incf i len)))
      (close-alt))
    (when (and comm data-if)
      (list :cfg cfg :comm-if comm :data-if data-if :data-alt data-alt :in in :out out
            :in-mps in-mps :out-mps out-mps :imac imac))))

(defun %pun-mac (dev imac)
  "The MAC from string descriptor IMAC (12 hex digits), as a vector of 6 octets, or NIL."
  (let ((s (and imac (%pun-string dev imac))))
    (when (and s (= (length s) 12) (every (lambda (c) (digit-char-p c 16)) s))
      (coerce (loop for k below 6 collect (parse-integer s :start (* 2 k) :end (+ 2 (* 2 k)) :radix 16))
              'vector))))

(defun pc-usb-net-find ()
  "Every USB device on the desk's controllers with an ECM function: a list of
   (DEV AREA USB ECM-PLIST)."
  (let (out)
    (dolist (c (remove-duplicates
                (list* (list *t4u-area* *t4-usb* *t4-usb-devices*)
                       ;; the boot disk's controller: a gadget there (the Zero) can carry ECM too
                       (list *t4d-area* (first *t4d-walk*) (second *t4d-walk*))
                      (mapcar (lambda (m) (list (getf m :area) (getf m :ctl) (getf m :devices)))
                              (remove-if-not #'consp *t4u-more*)))
                :key #'first :from-end t))
      (destructuring-bind (area usb devs) c
        (when (and area usb)
          (let ((*t4u-area* area) (*t4-usb* usb))
            (dolist (d devs)
              (unless (eql (getf d :class) 9)
                (when (= (%pun-ctl d #x80 6 #x100 0 18) 18)
                  (let ((n (%t4u-byte (%pun-data d) 17)))
                    (dotimes (k n)
                      (let ((e (%pun-parse (%pun-config-bytes d k))))
                        (when e (push (list d area usb e) out) (return))))))))))))
    (nreverse out)))

;;; ---- the pipes ----------------------------------------------------------------------------------

(defun %pun-arm (dir bytes &optional (p *pun*))
  "Arm DIR's one transfer for BYTES from or into its buffer."
  (when (%pun-xp p)
    (setf (aref *pun-xs* (if (eq dir :in) 0 1)) :armed)
    (return-from %pun-arm
      (px-transfer (getf p :dev) (%pun-x-dci p dir) (%pun-x-ring dir)
                   (if (eq dir :in) (%pun-in-buf p) (%pun-out-buf p)) bytes (eq dir :in))))
  (let ((td (%pun-td dir)) (buf (if (eq dir :in) (%pun-in-buf) (%pun-out-buf))))
    (%t4u-td td nil nil bytes (if (eq dir :in) 1 0) buf)
    (let ((qh (%pun-qh dir)))
      (when (logbitp 6 (%t4u-r (+ qh 24))) (%t4u-w (+ qh 24) 0))   ; a halted overlay: clear it
      (%t4u-w (+ qh 16) (%t4u-pa td)))))

(defun %pun-link-x (p)
  "xHCI: the adapter's bulk IN and OUT endpoints configured, their events to *PUN-XS*, IN armed."
  (let* ((dev (getf p :dev)) (slot (getf dev :slot)) (in (%pun-x-dci p :in)) (out (%pun-x-dci p :out))
         (*px* (%px-of dev)))
    (setq *pun-xs* (vector :idle :idle))
    (when (px-configure-endpoints dev (list (list in 6 (getf p :in-mps) (%pun-x-ring :in))
                                            (list out 2 (getf p :out-mps) (%pun-x-ring :out))))
      (setf (%px-ep-handlers)
            (list* (cons (cons slot in) (lambda (code res) (setf (aref *pun-xs* 0) (+ (ash code 24) res))))
                   (cons (cons slot out) (lambda (code res) (setf (aref *pun-xs* 1) (+ (ash code 24) res))))
                   (remove slot (%px-ep-handlers) :key #'caar)))
      (%pun-arm :in 2048 p)
      t)))

(defun %pun-link (p)
  "Put the adapter's two QHs in the async ring for good: head -> IN -> OUT -> head (xHCI: its two
   endpoints configured)."
  (when (%pun-xp p) (return-from %pun-link (%pun-link-x p)))
  (let* ((dev (getf p :dev)) (in (%pun-qh :in)) (out (%pun-qh :out)))
    (dolist (q (list (list in (getf p :in) (getf p :in-mps)) (list out (getf p :out) (getf p :out-mps))))
      (destructuring-bind (qh ep mps) q
        ;; all but the link word: a QH already resident (a second open) keeps its place in the
        ;; ring -- zeroed, the link is a QH at physical 0, and the ring behind it (the boot disk's
        ;; pipes) was lost: the desk hung on its disk (2026-12-21)
        (%t4u-clear (+ qh 4) 124)
        (%t4u-w (+ qh 4) (%t4u-qh-chars (getf dev :addr) ep mps (getf dev :speed) :rl 4))
        (%t4u-w (+ qh 8) (%t4u-qh-caps (getf dev :tthub) (getf dev :ttport) 0 0))
        (%t4u-w (+ qh 16) 1) (%t4u-w (+ qh 20) 1)))
    (%t4u-ring-add (list in out))
    (%pun-arm :in 2048 p)))

(defun %pun-clear-halt (p dir)
  (when (%pun-xp p)                       ; the controller's endpoint too: Reset Endpoint, ring anew
    (px-endpoint-reset (getf p :dev) (%pun-x-dci p dir) (%pun-x-ring dir))
    (setf (aref *pun-xs* (if (eq dir :in) 0 1)) :idle))
  (%pun-ctl (getf p :dev) #x02 1 0 (if (eq dir :in) (logior #x80 (getf p :in)) (getf p :out)) 0))

;;; ---- the NIC functions --------------------------------------------------------------------------

(defun pc-usb-net-receive ()
  "MODUS.NET:NIC-RECEIVE: a frame's length (copied to NIC-RX-BUF), or 0."
  (let ((p *pun*))
    (if (null p)
        0
        (%with-pun (p)
          (let ((st (%pun-status :in)))
            (cond ((eq st :busy) 0)                                  ; still armed: nothing yet
                  ((eq st :halt)                                     ; halted: clear, arm again
                   (incf (aref *pun-stats* 2))
                   (%pun-clear-halt p :in) (%pun-arm :in 2048) 0)
                  (t (let* ((n (- 2048 st))
                            (rtl (eq (getf p :kind) :rtl8153))
                            (src (if rtl (+ (%pun-in-buf) 24) (%pun-in-buf))))
                       ;; Realtek: a 24-byte descriptor, its low 15 bits the frame's length with the CRC
                       (when rtl
                         (setq n (if (< n 24) 0
                                     (max 0 (- (logand (logior (mem-ref (%pun-in-buf) :u8)
                                                               (ash (mem-ref (+ (%pun-in-buf) 1) :u8) 8))
                                                       #x7FFF)
                                               4)))))
                       (when (> n 0)
                         (let ((dst (%pun-rx-buf)))
                           (dotimes (i (min n 1600)) (setf (mem-ref (+ dst i) :u8) (mem-ref (+ src i) :u8)))))
                       (%pun-arm :in 2048)
                       (cond ((>= n 14) (incf (aref *pun-stats* 0)) (min n 1600))
                             (t 0))))))))))

(defun pc-usb-net-rx-buf () (%with-pun () (%pun-rx-buf)))

(defun pc-usb-net-send (pkt len)
  "MODUS.NET:NIC-SEND: PKT's first LEN octets as one frame.  LEN."
  (let ((p *pun*))
    (when (and p (>= len 14))
      (%with-pun (p)
        (progn
          ;; the previous frame first (a frame is one transfer; there is one qTD)
          (unless (%t4u-wait (lambda () (not (eq (%pun-status :out) :busy))) 50)
            (incf (aref *pun-stats* 3)))
          (when (eq (%pun-status :out) :halt) (incf (aref *pun-stats* 3)) (%pun-clear-halt p :out))
          ;; a frame that fills its last packet exactly would need a zero-length packet to end it:
          ;; one octet more instead (the receiver's IP length ignores it)
          (let* ((rtl (eq (getf p :kind) :rtl8153)) (h (if rtl 8 0))
                 (mps (getf p :out-mps)) (n (+ h (if (zerop (mod (+ h len) mps)) (1+ len) len)))
                 (b (%pun-out-buf)))
            (when rtl                                   ; Realtek: length | first | last, then 0
              (let ((o (logior len #xC0000000)))
                (dotimes (i 4) (setf (mem-ref (+ b i) :u8) (ldb (byte 8 (* 8 i)) o)
                                     (mem-ref (+ b 4 i) :u8) 0))))
            (dotimes (i len) (setf (mem-ref (+ b h i) :u8) (aref pkt i)))
            (when (> n (+ h len)) (setf (mem-ref (+ b h len) :u8) 0))
            (%pun-arm :out n)
            (incf (aref *pun-stats* 1))))))
    len))

;;; ---- bring-up -----------------------------------------------------------------------------------

(defun pc-usb-net-open (&optional (found (first (pc-usb-net-find))))
  "Put the first ECM adapter (or FOUND, from PC-USB-NET-FIND) in its ECM configuration, frames
   flowing.  The adapter's plist (also *PUN*), or NIL."
  (when (and found (member (getf (first found) :id) (quote (#x0BDA8153 #x0BDA8151))) (fboundp 'rtl8153-open))
    ;; ECM on this chip moves no frames (pc-usb-rtl8153.lisp): its vendor configuration
    (return-from pc-usb-net-open (funcall 'rtl8153-open found)))
  (when found
    (destructuring-bind (dev area usb e) found
      (let ((*t4u-area* area) (*t4-usb* usb))
        (%pun-configure dev (getf e :cfg))
        ;; data interface: the setting with the pipes, none, then the pipes again.  Linux's ECM
        ;; gadget (u_ether) marks its link suspended when the bus idles -- a host rebooting -- and
        ;; clears that only on a resume or a disconnect, not a connect: its frames then wait for a
        ;; wakeup forever (a Pi Zero's, 2026-12-21).  Leaving the setting is a disconnect.
        (%pun-ctl dev #x01 11 (getf e :data-alt) (getf e :data-if) 0)
        (%pun-ctl dev #x01 11 0 (getf e :data-if) 0)
        (%pun-ctl dev #x01 11 (getf e :data-alt) (getf e :data-if) 0)
        (%pun-ctl dev #x21 #x43 #x0C (getf e :comm-if) 0)              ; directed + broadcast
        (let ((p (append (list :dev dev :area area :usb usb :mac (%pun-mac dev (getf e :imac))) e)))
          (%pun-link p)
          (%t4u-say "USB Ethernet: ~A, config ~D, MAC ~{~2,'0X~^:~}"
                    (%pun-where dev) (getf e :cfg) (coerce (or (getf p :mac) #()) 'list))
          (setq *pun* p))))))

(defun %pun-idle ()
  "The desk's idle pass: frames that arrive go through the stack (ARP, ping answered)."
  (when (and *pun* *pun-net-on*)
    (dotimes (i 16) (when (zerop (modus-int::net-receive)) (return)))))

;; ---- the stack on the adapter ----

(defun %pun-bind-stack (p)
  "MODUS.NET's NIC functions bound to adapter P, its MAC in the stack's state block (zeroed: no address)."
  (let ((s (modus-int::e1000-state-base)) (mac (getf p :mac)))
    (dotimes (i 2048) (setf (mem-ref (+ s (* i 4)) :u32) 0))
    (dotimes (i 6) (setf (mem-ref (+ s 8 i) :u8) (aref mac i)))
    (setq *pun-net-on* nil *t4-wired* nil)            ; the wired NIC's driver kept its place in there
    (setf (fdefinition 'modus.net:nic-send) #'pc-usb-net-send
          (fdefinition 'modus.net:nic-receive) #'pc-usb-net-receive
          (fdefinition 'modus.net:nic-rx-buf) #'pc-usb-net-rx-buf)
    (pushnew '%pun-idle *t4-idle-hooks*)))

(defun pc-usb-net-up (&key (total-ms 20000) (window-ms 3000))
  "The desk's IP stack over the first USB Ethernet adapter: opened, MODUS.NET's NIC functions bound
   to it, its MAC in the stack's state block, then DHCP and the gateway's MAC.  The address (four
   octets), or NIL."
  (let ((p (or *pun* (pc-usb-net-open))))
    (when (and p (getf p :mac))
      (%pun-bind-stack p)
      (progn
        (let ((ip (%t4-dhcp-arp (+ (get-internal-real-time)
                                   (* total-ms (floor internal-time-units-per-second 1000)))
                                window-ms)))
          (%t4u-say "IP over USB Ethernet: ~:[no DHCP answer~;~:*~{~D~^.~}~]" ip)
          (setq *pun-net-on* (and ip t))
          ip)))))

;;; ---- keeping an adapter up ------------------------------------------------------------------------
;;; One rule, run from the desk's idle loop, that converges whatever the adapter did: no adapter open
;;; -> reset the port of every adapter-looking device (and of every connected port the tree lacks),
;;; enumerate it again and open it at once; one open -> ask it something every few seconds, and when
;;; it stops answering forget it and start over.  The T420's dock RTL8153 enumerates as 0BDA:8151 (its
;;; installer CD-ROM) and leaves the bus seconds later when nothing claims it: it was gone before a
;;; later command could open it, and opened at once after a port reset it ran (2026-12-21).  Only the
;;; desk's USB controllers are touched, never the boot disk's.

(defparameter *pun-known-ids* '(#x0BDA8153 #x0BDA8151)
  "Vendor:product IDs the vendor driver takes (pc-usb-rtl8153.lisp): no ECM needed.")
(defparameter *pun-keep-ms* 3000 "How often an open adapter is asked whether it is still there.")
(defparameter *pun-retry-ms* 5000 "The first wait after a look that found nothing; it doubles to 15 s.")
(defvar *pun-keep-ip* nil
  "Whether the keeper also moves the stack to the adapter and runs DHCP there (in steps: %PUN-DHCP-STEP) once one is open.
   Set at the desk's start when the wired NIC got no address; set by a drop of an adapter that had it.")
(defvar *pun-keep-next* 0)
(defvar *pun-keep-wait* 0)
(defvar *pun-keep-fails* 0)
(defvar *pun-not* nil "(addr . id) of devices looked at and not adapters: not asked again.")
(defvar *pun-dhcp* nil
  "The keeper's DHCP, in steps so the desk never waits on it: (PHASE . DEADLINE-MS), PHASE :START,
   :OFFER, :ACK or :ARP; NIL when none is running.")
(defparameter *pun-dhcp-window-ms* 3000 "How long an answer is waited for before DISCOVER again.")

(defun %pun-dhcp-reply ()
  "The next frame, taken: :NONE when there is none; a DHCP reply's address (nonzero); else NIL."
  (let ((n (modus.net:nic-receive)))
    (if (zerop n)
        :none
        (let ((buf (modus.net:nic-rx-buf)) (state (modus-int::e1000-state-base)))
          (when (and (= (mem-ref (+ buf 12) :u8) 8) (= (mem-ref (+ buf 13) :u8) 0)
                     (= (mem-ref (+ buf 23) :u8) 17)
                     (= (logior (ash (mem-ref (+ buf 34) :u8) 8) (mem-ref (+ buf 35) :u8)) 67))
            (modus-int::udp-handle buf 14)
            (let ((d (mem-ref (+ state #x7C) :u32)))
              (when (and (= (mem-ref d :u8) 2) (= (mem-ref (+ d 236) :u8) 99))
                (let ((ip (modus-int::dhcp-parse-offer)))
                  (unless (zerop ip) ip)))))))))

(defun %pun-dhcp-step ()
  "One step of DHCP over the adapter (%T4-DHCP-ARP's, t420-desk.lisp), never waiting: T once the
   address is set and the gateway's MAC asked for."
  (let* ((s (modus-int::e1000-state-base)) (now (%t4u-now-ms)))
    (when (and (member (car *pun-dhcp*) '(:start :offer :ack)) (> now (cdr *pun-dhcp*)))
      (modus-int::dhcp-discover)                          ; the first, or an answer that never came
      (setq *pun-dhcp* (cons :offer (+ now *pun-dhcp-window-ms*))))
    (unless (eq (car *pun-dhcp*) :arp)
      (dotimes (i 16)
        (let ((r (%pun-dhcp-reply)))
          (when (eq r :none) (return))
          (when r
            (if (eq (car *pun-dhcp*) :offer)
                (progn (modus-int::dhcp-request (mem-ref (+ s #x68) :u32) (mem-ref (+ s #x6C) :u32))
                       (setq *pun-dhcp* (cons :ack (+ now *pun-dhcp-window-ms*))))
                (let ((ip (mem-ref (+ s #x68) :u32)))
                  (setf (mem-ref (+ s #x18) :u8) (logand (ash ip -24) #xFF)
                        (mem-ref (+ s #x19) :u8) (logand (ash ip -16) #xFF)
                        (mem-ref (+ s #x1A) :u8) (logand (ash ip -8) #xFF)
                        (mem-ref (+ s #x1B) :u8) (logand ip #xFF)
                        (mem-ref (+ s #x60) :u32) 3)
                  (modus-int::arp-request (mem-ref (+ s #x1C) :u32))
                  (setq *pun-dhcp* (cons :arp (+ now 500)))
                  (return)))))))
    (when (eq (car *pun-dhcp*) :arp)
      (dotimes (i 16) (when (zerop (modus-int::net-receive)) (return)))
      (when (or (plusp (mem-ref (+ s #x28) :u8)) (plusp (mem-ref (+ s #x29) :u8))
                (> now (cdr *pun-dhcp*)))
        (setq *pun-dhcp* nil *pun-net-on* t)
        (let ((ip (loop for k from #x18 to #x1B collect (mem-ref (+ s k) :u8))))
          (cond (*pun* (%t4u-say "IP over USB Ethernet: ~{~D~^.~}" ip))
                (t (setq *t4-ip* ip) (t4-log "network: a cable, and an address: ~{~D~^.~}" ip))))
        t))))

(defvar *pun-wired-next* 0)
(defun pc-wired-keep ()
  "The desk's idle hook while the wired NIC has no address (no cable at the start, or nobody answered):
   DHCP there in steps once it has a link, unless a USB adapter has the stack."
  (when (and *t4-wired* (not *pun*) (not (and (boundp '*t4i-net-on*) (symbol-value '*t4i-net-on*)))
             (not (and (fboundp 'wk-wired-p) (funcall 'wk-wired-p))))      ; Wi-Fi's keeper has it (t420-wifi-keep.lisp)
    (cond (*pun-dhcp* (if (%t4-carrier-p) (%pun-dhcp-step) (setq *pun-dhcp* nil)))
          (*pun-net-on* (dotimes (i 16) (when (zerop (modus-int::net-receive)) (return))))
          ((>= (%t4u-now-ms) *pun-wired-next*)
           (setq *pun-wired-next* (+ (%t4u-now-ms) 1000))
           (when (%t4-carrier-p) (setq *pun-dhcp* (cons :start 0)))))))

(defun %pun-each-controller (fn)
  "FN called with each desk EHCI controller's globals bound (what it changes kept), until it
   answers non-NIL; that answer."
  (or (and *t4-usb* (not (eql *t4u-area* *t4d-area*)) (funcall fn))
      (dolist (c *t4u-more*)
        (when (and (consp c) (not (eql (getf c :area) *t4d-area*)))   ; never the boot disk's
          (let ((r (with-t4u-ctx (c)
                     (prog1 (funcall fn)
                       (setf (getf c :devices) *t4-usb-devices* (getf c :hid) *t4u-hid*
                             (getf c :lost) *t4u-lost*)))))
            (when r (return r)))))))

(defun %pun-candidate (d)
  "(D AREA USB ECM-PLIST) if D is an adapter this driver takes (ECM-PLIST NIL for a known ID), else NIL."
  (let ((key (cons (or (getf d :addr) (list :slot (getf d :hc) (getf d :slot))) (getf d :id))))
    (cond ((member (getf d :id) *pun-known-ids*) (list d *t4u-area* *t4-usb* nil))
          ((or (eql (getf d :class) 9) (member key *pun-not* :test #'equal)) nil)
          ((= (%pun-ctl d #x80 6 #x100 0 18) 18)
           (let ((n (%t4u-byte (%pun-data d) 17)))
             (or (dotimes (k n)
                   (let ((e (%pun-parse (%pun-config-bytes d k))))
                     (when e (return (list d *t4u-area* *t4-usb* e)))))
                 (progn (push key *pun-not*) nil)))))))

(defun %pun-at (hub port)
  (find-if (lambda (d) (and (eql (getf d :parent) hub) (eql (getf d :port) port))) *t4-usb-devices*))

(defun %pun-attempt ()
  "Every desk controller: ports with something the tree lacks enumerated again; each adapter's port
   reset, enumerated and the adapter opened at once.  *PUN*, or NIL."
  (%pun-each-controller
   (lambda ()
     ;; root ports (a NIC plugged straight in after the start), but not ones handed to a companion
     (loop for p from 1 to (or (getf *t4-usb* :ports) 0)
           do (let ((v (%t4u-r (%t4u-portsc p))))
                (when (and (logbitp 0 v) (not (logbitp 13 v)) (not (%pun-at 0 p)))
                  (%t4u-reenumerate 0 p))))
     (dolist (h (remove-if-not (lambda (d) (getf d :hub-ports)) *t4-usb-devices*))
       (loop for p from 1 to (getf h :hub-ports)
             do (unless (%pun-at (getf h :addr) p)
                  (when (%t4u-port-connected-p (getf h :addr) p)
                    (%t4u-reenumerate (getf h :addr) p)))))
     (dolist (d (copy-list *t4-usb-devices*))
       (when (%pun-candidate d)
         (let ((hub (getf d :parent)) (port (getf d :port)))
           (%t4u-reenumerate hub port)
           (let* ((d2 (%pun-at hub port)) (f (and d2 (%pun-candidate d2))))
             (when (and f (ignore-errors (pc-usb-net-open f)))
               (return *pun*)))))))))

(defun %pun-attempt-x ()
  "The xHCI controllers (pc-xhci.lisp): ports with something new walked; each adapter enumerated
   again at its place and opened at once.  *PUN*, or NIL."
  (dolist (c *px-all*)
    (let ((*px* c))
      (ignore-errors (px-scan-new))
      (dolist (d (copy-list (%px-devices)))
        (when (%pun-candidate d)
          (let* ((d2 (px-reenumerate d)) (f (and d2 (%pun-candidate d2))))
            (when (and f (ignore-errors (pc-usb-net-open f)))
              (return-from %pun-attempt-x *pun*))))))))

(defun %pun-alive-p ()
  (%with-pun () (>= (%pun-ctl (getf *pun* :dev) #x80 0 0 0 2) 2)))     ; GET_STATUS

(defun %pun-watch-link ()
  "A vendor adapter (one with :LINK) enabled when its link comes up, as Linux does; a link that
   went and came back gets DHCP again when the stack is on it (another network, perhaps)."
  (let ((was (getf *pun* :link)))
    (when (and was (eq (getf *pun* :kind) :rtl8153))
      (let ((now (if (%with-pun () (rtl8153-link-p)) :up :down)))
        (unless (eq now was)
          (setf (getf *pun* :link) now)
          (%t4u-say "USB Ethernet: link ~(~A~)" now)
          (when (eq now :up)
            (%with-pun () (%rtl-enable))
            (when (or *pun-net-on* *pun-dhcp*)
              (%pun-bind-stack *pun*) (setq *pun-dhcp* (cons :start 0)))))))))

(defun pc-usb-net-keep ()
  "The desk's idle hook keeping a USB Ethernet adapter open (and, with *PUN-KEEP-IP*, the stack on it)."
  (when (and *pun* *pun-dhcp* (not (eq (getf *pun* :link) :down))) (%pun-dhcp-step))      ; every pass while it runs: frames waiting
  (let ((now (%t4u-now-ms)))
    (when (>= now *pun-keep-next*)
      (cond (*pun*
             (setq *pun-keep-next* (+ now *pun-keep-ms*))
             (if (%pun-alive-p)
                 (progn (setq *pun-keep-fails* 0) (%pun-watch-link))
                 (when (>= (incf *pun-keep-fails*) 2)
                   (%t4u-say "USB Ethernet: ~A stopped answering: looking again"
                             (%pun-where (getf *pun* :dev)))
                   (when *pun-net-on* (setq *pun-keep-ip* t))
                   (when (%pun-xp)                             ; its pipes are nobody's (%PX-OWNED-P)
                     (let ((*px* (%px-of (getf *pun* :dev))) (slot (%pun-xp)))
                       (setf (%px-ep-handlers) (remove slot (%px-ep-handlers) :key #'caar))))
                   (setq *pun* nil *pun-net-on* nil *pun-dhcp* nil *pun-keep-fails* 0 *pun-keep-wait* 0))))
            (t
             (let ((p (or (ignore-errors (%pun-attempt)) (ignore-errors (%pun-attempt-x)))))
               (if p
                   (progn (setq *pun-keep-wait* 0)
                          (when *pun-keep-ip*
                            (%pun-bind-stack p) (setq *pun-dhcp* (cons :start 0))))
                   (setq *pun-keep-wait* (min 15000 (max *pun-retry-ms* (* 2 *pun-keep-wait*)))))
               (setq *pun-keep-next* (+ (%t4u-now-ms) (if p *pun-keep-ms* *pun-keep-wait*)))))))))
