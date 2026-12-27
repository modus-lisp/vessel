;;;; pc-rtl8169.lisp -- Realtek's wired PCI Express Ethernet, for the PC desk (x64).
;;;;
;;;; The RTL8111/8168 family (gigabit), the 8101/8136 (100 Mbit/s) and the 8125 (2.5 Gbit/s): the wired
;;;; NIC of more than half of all PCs.  The kernel's own driver is the Intel one (kernel/net/e1000.lisp);
;;;; %T4-NET-UP asks the functions in *T4-NIC-PROBES* when that finds nothing, and PC-RTL8169-PROBE binds
;;;; MODUS.NET's NIC functions to the first chip it can start.
;;;;
;;;; One descriptor ring each way, 16 bytes a descriptor: a word with OWN (the chip's) in bit 31, "last of
;;;; the ring" in bit 30, first and last segment of a frame in 29 and 28 and the length below; a word of
;;;; options; the buffer's address.  All of the family reads the same rings.  What differs is how the
;;;; receiver is let run and how the PHY is reached:
;;;;   up to the F (2012)  the PHY's registers through PHYAR (#x60)
;;;;   the G and later     PHY and more behind GPHY_OCP (#xB8); the receiver gated (MISC bit 19) and the
;;;;                       chip the management firmware's (MCU bit 7) until a driver clears both
;;;;   the 8125            the G's ways, its interrupt and "look at the TX ring" registers elsewhere
;;;; Which one it is, bits 20 and up of TxConfig say (%RTG-SORT; the numbers are those of Linux's r8169).
;;;; Polled, no interrupts.  Checked against qemu-pc's model of the family (rtl8168, chip=c f g h 8106
;;;; 8125b) and run on an 8168E-VL (an ASUS P8H61-I).  Linux also loads tuning for each PHY, which this does not.
;;;;
;;;; MEMORY: #x0F560000: the RX ring (64 descriptors), +#x400 the TX ring (16), +#x1000 sixteen 2 KB TX
;;;; buffers, +#x10000 sixty-four 2 KB RX buffers.

(in-package :cl-user)

(defconstant +rtg-area+ #x0F560000)
(defconstant +rtg-rx+ +rtg-area+)
(defconstant +rtg-tx+ (+ +rtg-area+ #x400))
(defconstant +rtg-tx-bufs+ (+ +rtg-area+ #x1000))
(defconstant +rtg-rx-bufs+ (+ +rtg-area+ #x10000))
(defconstant +rtg-nrx+ 64)
(defconstant +rtg-ntx+ 16)

(defvar *rtg-base* 0 "The registers of the chip in use, or 0.")
(defvar *rtg-sort* nil ":OLD, :EVL (the late E and the F), :G (the G and later) or :8125.")
(defvar *rtg-rx* 0 "The RX descriptor looked at next.")
(defvar *rtg-tx* 0 "The TX descriptor used next.")
(defvar *rtg-stats* (vector 0 0 0 0) "Frames in, frames out, bad frames, frames not sent (ring full).")

(defun %rtg-r8 (o) (mem-ref (+ *rtg-base* o) :u8))
(defun %rtg-r16 (o) (mem-ref (+ *rtg-base* o) :u16))
(defun %rtg-r (o) (modus-int::%mmio-read32 (+ *rtg-base* o)))
(defun %rtg-w8 (o v) (setf (mem-ref (+ *rtg-base* o) :u8) (logand v #xFF)))
(defun %rtg-w16 (o v) (setf (mem-ref (+ *rtg-base* o) :u16) (logand v #xFFFF)))
(defun %rtg-w (o v) (modus-int::%mmio-write32 (+ *rtg-base* o) (logand v #xFFFFFFFF)))

(defun %rtg-say (fmt &rest args) (t4-log "network: Realtek: ~A" (apply #'format nil fmt args)))

(defun %rtg-xid () (logand (ash (%rtg-r #x40) -20) #xFCF))

(defun %rtg-sort (xid)
  (let ((f (logand xid #x7C0)))
    (cond ((= f #x600) :8125) ((= f #x640) :8125)                       ; 8125A, 8125B and the 8126
          ((member f '(#x4C0 #x500 #x540 #x5C0 #x6C0)) :g)              ; 8168G, 8411B and EP, H, GU, M
          ((or (= f #x480) (= (logand xid #x7C8) #x2C8)) :evl)
          (t :old))))

(defun %rtg-later-p () (member *rtg-sort* '(:g :8125)))

;;; ---- the registers behind registers ----
(defun %rtg-eri-write (a mask v)
  "V to the extended register A, its octets in MASK (a bit each)."
  (%rtg-w #x70 v)
  (%rtg-w #x74 (logior #x80000000 (ash mask 12) a))
  (%px-wait (lambda () (not (logbitp 31 (%rtg-r #x74)))) 10))
(defun %rtg-eri-read (a)
  (%rtg-w #x74 (logior #xF000 a))
  (if (%px-wait (lambda () (logbitp 31 (%rtg-r #x74))) 10) (%rtg-r #x70) #xFFFFFFFF))
(defun %rtg-ocp-read (a) (%rtg-w #xB0 (ash a 15)) (logand (%rtg-r #xB0) #xFFFF))
(defun %rtg-ocp-write (a v) (%rtg-w #xB0 (logior #x80000000 (ash a 15) v)))
(defun %rtg-ocp (a off on) (%rtg-ocp-write a (logior (logand (%rtg-ocp-read a) (logxor #xFFFF off)) on)))

(defun %rtg-phy-read (r)
  "The PHY's register R (page 0), or NIL."
  (if (%rtg-later-p)
      (progn (%rtg-w #xB8 (ash (+ #xA400 (* 2 r)) 15))
             (and (%px-wait (lambda () (logbitp 31 (%rtg-r #xB8))) 5) (logand (%rtg-r #xB8) #xFFFF)))
      (progn (%rtg-w #x60 (ash r 16))
             (prog1 (and (%px-wait (lambda () (logbitp 31 (%rtg-r #x60))) 5) (logand (%rtg-r #x60) #xFFFF))
               (%px-sleep 1)))))
(defun %rtg-phy-write (r v)
  (if (%rtg-later-p)
      (progn (%rtg-w #xB8 (logior #x80000000 (ash (+ #xA400 (* 2 r)) 15) v))
             (%px-wait (lambda () (not (logbitp 31 (%rtg-r #xB8)))) 5))
      (prog1 (progn (%rtg-w #x60 (logior #x80000000 (ash r 16) v))
                    (%px-wait (lambda () (not (logbitp 31 (%rtg-r #x60)))) 5))
        (%px-sleep 1))))

(defun %rtg-link-p () (logbitp 1 (%rtg-r8 #x6C)))

(defun %rtg-phy-up (gigabit)
  "The PHY awake and negotiating everything it can.  One that has a link faster than 10 Mbit/s already is
   left alone; one at 10 may be saving power for a firmware that listens for a wake-up."
  (unless (and (%rtg-link-p) (not (logbitp 2 (%rtg-r8 #x6C))))
    (unless (%rtg-later-p) (%rtg-phy-write 31 0))                        ; page 0
    (when (eql (%rtg-xid) #x4C0) (%rtg-eri-write #x1A8 #xF (logior (%rtg-eri-read #x1A8) #xFC000000)))
    (%rtg-phy-write 4 #x0DE1)                                           ; 10 and 100, both ways, and pause
    (when gigabit (%rtg-phy-write 9 (logior (or (%rtg-phy-read 9) 0) #x300)))
    (%rtg-phy-write 0 #x1200)))                                         ; awake, negotiate, now

;;; ---- starting the chip ----
(defun %rtg-stop ()
  "The chip quiet and reset, whatever the firmware had it doing.  T, or NIL: it does not finish."
  (cond ((eq *rtg-sort* :8125) (%rtg-w #x38 0) (%rtg-w #x3C #xFFFFFFFF))
        (t (%rtg-w16 #x3C 0) (%rtg-w16 #x3E #xFFFF)))                    ; no interrupts
  (%rtg-w #x44 (logand (%rtg-r #x44) (lognot #x3F)))                      ; accept nothing
  (cond ((%rtg-later-p)
         (%rtg-w #xF0 (logior (%rtg-r #xF0) (ash 1 19)))                 ; the receiver gated
         (%px-sleep 2)
         (when (eq *rtg-sort* :8125) (%rtg-w8 #x37 (logior (%rtg-r8 #x37) #x80)))
         (%px-wait (lambda () (= (logand (%rtg-r8 #xD3) #x30) #x30)) 5))  ; both FIFOs empty
        (t (%rtg-w8 #x37 (logior (%rtg-r8 #x37) #x80)) (%px-sleep 1)))
  (%rtg-w8 #x37 #x10)
  (%px-wait (lambda () (not (logbitp 4 (%rtg-r8 #x37)))) 100))

(defun %rtg-ours ()
  "A G or later taken from the management firmware."
  (%rtg-w8 #x37 (logand (%rtg-r8 #x37) #xF3)) (%px-sleep 1)
  (%rtg-w8 #xD3 (logand (%rtg-r8 #xD3) #x7F))
  (flet ((ready () (%px-wait (lambda () (logbitp 1 (%rtg-r8 #xD3))) 5)))   ; its buffers' list made again
    (%rtg-ocp #xE8DE #x4000 0) (ready)
    (cond ((eq *rtg-sort* :8125)
           (%rtg-ocp-write #xC0AA #x07D0) (%rtg-ocp-write #xC0A6 #x0150) (%rtg-ocp-write #xC01E #x5555))
          (t (%rtg-ocp #xE8DE 0 #x8000)))
    (ready)))

(defun %rtg-rings ()
  (loop for o from 0 below #x500 by 4 do (modus-int::%mmio-write32 (+ +rtg-area+ o) 0))
  (dotimes (i +rtg-nrx+)
    (let ((d (+ +rtg-rx+ (* 16 i))))
      (modus-int::%mmio-write32 (+ d 8) (+ +rtg-rx-bufs+ (* 2048 i)))
      (%rtg-rx-arm i)))
  (dotimes (i +rtg-ntx+)
    (modus-int::%mmio-write32 (+ +rtg-tx+ (* 16 i) 8) (+ +rtg-tx-bufs+ (* 2048 i))))
  (setq *rtg-rx* 0 *rtg-tx* 0))

(defun %rtg-rx-arm (i)
  "RX descriptor I the chip's again."
  (let ((d (+ +rtg-rx+ (* 16 i))))
    (modus-int::%mmio-write32 (+ d 4) 0)
    (modus-int::%mmio-write32 d (if (= i (- +rtg-nrx+ 1)) #xC0000800 #x80000800))))

(defun %rtg-tune-8125 (xid)
  "What Linux sets on an 8125 before it runs: above all, the descriptors the older chips use."
  (let ((b (= (logand xid #x7CF) #x641)))
    (%rtg-w8 #x34 0)
    (loop for o from #xA00 below (if b #xA80 #xB00) by 4 do (%rtg-w o 0))     ; frames told of at once
    (when b (%rtg-w16 #x7A 0))
    (%rtg-w16 #x382 #x221B) (%rtg-w8 #x4500 0) (%rtg-w16 #x4800 0)
    (%rtg-ocp #xD40A #x10 0)
    (%rtg-w8 #x52 (logand (%rtg-r8 #x52) #xEF))
    (%rtg-ocp-write #xC140 #xFFFF) (%rtg-ocp-write #xC142 #xFFFF)
    (loop for (a off on) in `((#xD3E2 #xFFF #x3A9) (#xD3E4 #xFF 0) (#xE860 0 #x80)
                              (#xEB58 1 0)                               ; the older descriptors
                              (#xE614 #x700 ,(if b #x200 #x300)) (#xE63E #xC30 ,(if b 0 #x20))
                              (#xC0B4 0 #xC) (#xEB6A #xFF #x33) (#xEB50 #x3E0 #x40) (#xE056 #xF0 #x30)
                              (#xE040 #x1000 0) (#xEA1C 3 1) (#xEA1C 4 0) (#xE0C0 #x4F0F #x4403)
                              (#xE052 #x80 #x68) (#xD430 #xFFF #x47F) (#xEA1C 4 0) (#xEB54 0 1))
          do (%rtg-ocp a off on))
    (%px-sleep 1)
    (%rtg-ocp #xEB54 1 0)
    (%rtg-w16 #x1880 (logand (%rtg-r16 #x1880) (lognot #x30)))
    (%rtg-ocp-write #xE098 #xC302)))

(defun %rtg-tune-late ()
  "The FIFO and packet filter settings of an E-VL, F, G or H, as Linux has them."
  (let ((g (eq *rtg-sort* :g)))
    (%rtg-eri-write #xC8 #xF (if g #x00080002 #x00100002))               ; the FIFOs, receiving and sending
    (%rtg-eri-write #xE8 #xF #x00100006)
    (cond (g (%rtg-eri-write #xCC 1 #x38) (%rtg-eri-write #xD0 1 #x48))    ; when to ask for a pause
          (t (%rtg-eri-write #xCC #xF #x50) (%rtg-eri-write #xD0 #xF #x60)))
    (let ((v (%rtg-eri-read #xDC)))                                     ; the packet filter begun again
      (%rtg-eri-write #xDC #xF (logand v (lognot 1)))
      (%rtg-eri-write #xDC #xF (logior v 1)))
    (%rtg-eri-write #xC0 3 0) (%rtg-eri-write #xB8 (if g 3 #xF) 0)
    (unless g (%rtg-w8 #xD3 (logand (%rtg-r8 #xD3) #x7F)))))

(defun %rtg-start (xid)
  "The chip, just reset, running on our rings."
  (when (%rtg-later-p) (%rtg-ours))
  (%rtg-rings)
  (%rtg-w8 #x50 #xC0)                                                  ; the configuration registers unlocked
  (unless (eq *rtg-sort* :old)                                          ; the link's power saving off
    (%rtg-w8 #x53 (logand (%rtg-r8 #x53) #x7F))
    (%rtg-w8 #x56 (logand (%rtg-r8 #x56) #xFE)))
  (%rtg-w16 #xE0 (logand (%rtg-r16 #xE0) #x2003))                         ; no checksums, no VLAN tags
  (ecase *rtg-sort*
    (:old (%rtg-w8 #xEC #x3F) (%rtg-w16 #xE2 0))
    (:evl (%rtg-w8 #xEC #x27) (%rtg-tune-late) (%rtg-w16 #xE2 0))
    (:g (%rtg-w8 #xEC #x27) (%rtg-tune-late) (%rtg-w16 #xE2 0))
    (:8125 (%rtg-tune-8125 xid)))
  (when (%rtg-later-p) (%rtg-w #xF0 (logand (%rtg-r #xF0) (lognot (ash 1 19)))))   ; the receiver let run
  (%rtg-w16 #xDA #x4001)                                               ; no frame too long for it
  (%rtg-w #x24 0) (%rtg-w #x20 +rtg-tx+)
  (%rtg-w #xE8 0) (%rtg-w #xE4 +rtg-rx+)
  (%rtg-w8 #x50 0)
  (%rtg-r8 #x37)
  (%rtg-w8 #x37 #x0C)                                                  ; both ways on
  (%rtg-w #x40 (logior #x03000700 (if (member *rtg-sort* '(:evl :g)) #x80 0)))
  ;; what is received: ours and to all (bits 1 and 3)
  (%rtg-w #x44 (logior #x0A #x700
                       (ecase *rtg-sort*
                         (:old #xC000) (:evl #xC000) (:g #xC800)
                         (:8125 (if (= (logand xid #x7CF) #x609) #x40000000 #x40000800))))))

;;; ---- MODUS.NET's NIC functions ----
;; A ring that filled up (nobody reading for some seconds) leaves "no descriptor" in the interrupt status,
;; and the chip then holds every later frame in its FIFO until that is written back, free descriptors or not:
;; an 8168E-VL took no frame more, for good (an ASUS P8H61-I, 2026-12-27; QEMU's model goes on by itself).
(defun %rtg-acknowledge ()
  "What the chip says has happened, told it is known."
  (if (eq *rtg-sort* :8125)
      (let ((v (%rtg-r #x3C))) (unless (zerop v) (%rtg-w #x3C v)))
      (let ((v (%rtg-r16 #x3E))) (unless (zerop v) (%rtg-w16 #x3E v)))))

(defun pc-rtl8169-receive ()
  "The length of the next frame received, or 0; its octets at PC-RTL8169-RX-BUF until the next call."
  (loop
    (let* ((i *rtg-rx*) (w (modus-int::%mmio-read32 (+ +rtg-rx+ (* 16 i)))))
      (when (logbitp 31 w) (%rtg-acknowledge) (return 0))
      ;; the frame before this one has been read by now: its descriptor is the chip's again
      (%rtg-rx-arm (if (zerop i) (- +rtg-nrx+ 1) (- i 1)))
      (setq *rtg-rx* (if (= i (- +rtg-nrx+ 1)) 0 (+ i 1)))
      (let ((n (- (logand w #x3FFF) 4)))                                ; without its checksum
        (cond ((and (= (logand w #x30200000) #x30000000) (< 0 n 2045))   ; whole, and no error
               (incf (svref *rtg-stats* 0))
               (return n))
              (t (incf (svref *rtg-stats* 2))))))))

(defun pc-rtl8169-rx-buf ()
  (+ +rtg-rx-bufs+ (* 2048 (if (zerop *rtg-rx*) (- +rtg-nrx+ 1) (- *rtg-rx* 1)))))

(defun pc-rtl8169-send (pkt len)
  "The LEN octets of PKT as a frame.  1, or 0: the chip is not sending."
  (let* ((i *rtg-tx*) (d (+ +rtg-tx+ (* 16 i))) (b (+ +rtg-tx-bufs+ (* 2048 i))) (n (max len 60)))
    (cond ((or (> len 2048)
               (not (or (not (logbitp 31 (modus-int::%mmio-read32 d)))
                        (%px-wait (lambda () (not (logbitp 31 (modus-int::%mmio-read32 d)))) 20))))
           (incf (svref *rtg-stats* 3))
           0)
          (t (dotimes (k len) (setf (mem-ref (+ b k) :u8) (aref pkt k)))
             (loop for k from len below n do (setf (mem-ref (+ b k) :u8) 0))
             (modus-int::%mmio-write32 (+ d 4) 0)
             (modus-int::%mmio-write32 d (logior (if (= i (- +rtg-ntx+ 1)) #xF0000000 #xB0000000) n))
             (setq *rtg-tx* (if (= i (- +rtg-ntx+ 1)) 0 (+ i 1)))
             (if (eq *rtg-sort* :8125) (%rtg-w16 #x90 1) (%rtg-w8 #x38 #x40))
             (incf (svref *rtg-stats* 1))
             1))))

(defun pc-rtl8169-status ()
  "For a person at the REPL: the chip's number, its sort, PHYstatus, ChipCmd, MCU, the PHY's control and
   status, and *RTG-STATS*."
  (list :xid (%rtg-xid) :sort *rtg-sort* :phy (%rtg-r8 #x6C) :cmd (%rtg-r8 #x37) :mcu (%rtg-r8 #xD3)
        :bmcr (%rtg-phy-read 0) :bmsr (%rtg-phy-read 1) :stats (copy-seq *rtg-stats*)))

(defparameter *rtg-ids*
  '(#x816810EC #x813610EC #x816110EC #x816210EC #x250210EC #x260010EC #x812510EC #x812610EC #x300010EC)
  "The PCI IDs, vendor in the low half.  Not the old PCI cards (8169, 8167): they need settings of their own.")

(defun %rtg-mac ()
  "The chip's address, six octets, or NIL when it holds none."
  (let ((m (loop for i below 6 collect (%rtg-r8 i))))
    (and (notevery #'zerop m) (evenp (first m)) m)))

(defun pc-rtl8169-probe ()
  "Find a Realtek chip, start it and bind the stack to it: true, or NIL."
  (loop for (bus dev fn id) in (pc-pci-find '(#x020000))
        when (and (member id *rtg-ids*) (pc-ram-free-p +rtg-area+ (+ +rtg-area+ #x30000)))
          do (let ((base (or (pc-pci-bar bus dev fn 2 #x10000) (pc-pci-bar bus dev fn 1 #x1000))))
               (when base
                 (setq *rtg-base* base)
                 (let* ((xid (%rtg-xid)) (mac (%rtg-mac)))
                   (setq *rtg-sort* (%rtg-sort xid))
                   (cond ((not mac) (%rtg-say "chip ~(~X~) holds no address" xid))
                         ((not (%rtg-stop)) (%rtg-say "chip ~(~X~) does not reset" xid))
                         (t (%rtg-start xid)
                            (%rtg-phy-up (/= id #x813610EC))
                            (let ((s (modus-int::e1000-state-base)))
                              (loop for o in mac for i from 0 do (setf (mem-ref (+ s 8 i) :u8) o)))
                            (setf (fdefinition 'modus.net:nic-send) #'pc-rtl8169-send
                                  (fdefinition 'modus.net:nic-receive) #'pc-rtl8169-receive
                                  (fdefinition 'modus.net:nic-rx-buf) #'pc-rtl8169-rx-buf
                                  *t4-carrier* '%rtg-link-p)
                            (%rtg-say "chip ~(~X~) (~(~A~)), PCI ~D:~D.~D" xid *rtg-sort* bus dev fn)
                            (return t))))
                 (setq *rtg-base* 0)))))

(pushnew 'pc-rtl8169-probe *t4-nic-probes*)
