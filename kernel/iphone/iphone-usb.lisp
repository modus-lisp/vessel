;;;; iphone-usb.lisp -- the iPhone 3G as a USB Ethernet adapter (CDC-ECM) on its dock cable: the
;;;; S5L8900's Synopsys DesignWare OTG core in DEVICE mode, polled, DMA.  The network stack's NIC
;;;; (net/nic.lisp's contract: IPHONE-ECM-PROBE / -SEND / -RECEIVE / -RX-BUF).
;;;;
;;;; Register sequences after openiBoot (usb-synopsys/usb.c, plat-s5l8900/usbphy.c): the PHY powered
;;;; and reset, the core soft-reset, DMA on, soft-connect; at USB reset endpoint 0 armed for SETUP;
;;;; each transfer is DxEPTSIZ (packet count, bytes), DxEPDMA (a PHYSICAL address) and DxEPCTL's
;;;; ENABLE + CNAK; completion is the endpoint's XferCompl (and SetUp on endpoint 0 OUT).  Under
;;;; qemu-ios the other end is the model's built-in host (hw/arm/ipod_touch_usb_ecm_host.inc),
;;;; which enumerates this function and bridges its frames to a QEMU NIC (-nic user,model=usb-ecm).
;;;;
;;;; The function: Linux's own ECM gadget's identity (0525:a4a1), so a Linux host binds cdc_ether
;;;; with no driver of its own.  Interface 0 the communications class (ECM, its notification
;;;; endpoint 3 never used), interface 1 the data class: alternate 0 none, alternate 1 bulk IN 1 and
;;;; bulk OUT 2, 512 bytes (high speed).  A frame is one transfer each way.
;;;;
;;;; MEMORY: the registers mapped low (the board's :LOW-MAPS: the core at VA #x0E500000, the PHY at
;;;; #x0E600000) and written whole (%ARM32-OUT32, net/arch-arm32-cl.lisp); the buffers in the net
;;;; block (VA #x03A00000..), whose physical address is VA + the board's RAM base.

(in-package :modus.board)

(defconstant +ipu-core+ #x0E500000 "VA of the OTG core, PA #x38400000.")
(defconstant +ipu-phy+  #x0E600000 "VA of the USB PHY, PA #x3C400000.")
(defconstant +ipu-setup+ #x03A00000 "Endpoint 0's SETUP / OUT buffer (64 bytes).")
(defconstant +ipu-ep0in+ #x03A00100 "Endpoint 0's IN buffer (descriptors, 512 bytes).")
(defconstant +ipu-tx+    #x03A01000 "Bulk IN: the frame being sent.")
(defconstant +ipu-rx+    #x03A02000 "Bulk OUT: the frame being received.")

(defun %ipu-pa (va) (+ va #x08000000))          ; R, the board's RAM base (literals: two constants
                                               ; here collided in the build's global-package check)
(defun %ipu-r (off) (%arm32-in32 (+ +ipu-core+ off)))
(defun %ipu-w (off v) (%arm32-out32 (+ +ipu-core+ off) v))
(defun %ipu-in (ep off) (+ #x900 (* 32 ep) off))
(defun %ipu-out (ep off) (+ #xB00 (* 32 ep) off))

(defvar *ipu-state* 0 "0 off, 1 waiting for the host, 2 addressed, 3 configured (the data alternate on).")
(defvar *ipu-tx-busy* nil)
(defvar *ipu-rx-rearm* nil "The last frame was handed out: arm the endpoint at the next RECEIVE.")

;;; --- the descriptors ---------------------------------------------------------------------
(defun %ipu-device-descriptor ()
  '(18 1 0 2  2 0 0 64  #x25 #x05 #xA1 #xA4  0 1  1 2 0  1))

(defun %ipu-config-descriptor ()
  (let ((d (list
            9 2 80 0 2 1 0 #xC0 50                    ; configuration: 80 bytes, 2 interfaces
            9 4 0 0 1 2 6 0 0                         ; interface 0: CDC communications, ECM
            5 #x24 0 #x10 1                           ; header functional, CDC 1.10
            5 #x24 6 0 1                              ; union: master 0, slave 1
            13 #x24 #x0F 3 0 0 0 0 #xEA 5 0 0 0       ; Ethernet networking: iMAC string 3, 1514
            7 5 #x83 3 16 0 9                         ; endpoint 3 IN, interrupt, 16 bytes
            9 4 1 0 0 #x0A 0 0 0                      ; interface 1 alt 0: data class, no endpoints
            9 4 1 1 2 #x0A 0 0 0                      ; interface 1 alt 1: two bulk endpoints
            7 5 #x81 2 0 2 0                          ; endpoint 1 IN, bulk, 512
            7 5 #x02 2 0 2 0)))                       ; endpoint 2 OUT, bulk, 512
    d))

(defun %ipu-string (s)
  (let ((v (list (+ 2 (* 2 (length s))) 3)))
    (loop for c across s do (setq v (append v (list (char-code c) 0))))
    v))

(defun %ipu-string-descriptor (i)
  (case i
    (0 '(4 3 9 4))
    (1 (%ipu-string "Modus"))
    (2 (%ipu-string "Modus iPhone 3G Ethernet"))
    (3 (%ipu-string "020000000001"))                 ; the HOST side's MAC (ours is ...02)
    (t nil)))

;;; --- endpoint 0 ------------------------------------------------------------------------------
(defun %ipu-arm-setup ()
  "Endpoint 0 OUT ready for the next SETUP (or a status stage's empty packet)."
  (%ipu-w (%ipu-out 0 #x10) (logior (ash 3 29) (ash 1 19) 64))     ; SUPCNT 3, 1 packet, 64 bytes
  (%ipu-w (%ipu-out 0 #x14) (%ipu-pa +ipu-setup+))
  (%ipu-w (%ipu-out 0 0) (logior (%ipu-r (%ipu-out 0 0)) #x84000000)))   ; ENABLE | CNAK

(defun %ipu-send-ep0 (bytes max)
  "BYTES (a list) as endpoint 0's IN data, at most MAX of them (the host's wLength)."
  (let ((n 0))
    (dolist (b bytes)
      (when (< n max) (setf (mem-ref (+ +ipu-ep0in+ n) :u8) b) (setq n (+ n 1))))
    (%ipu-w (%ipu-in 0 #x10) (logior (ash 1 19) n))
    (%ipu-w (%ipu-in 0 #x14) (%ipu-pa +ipu-ep0in+))
    (%ipu-w (%ipu-in 0 0) (logior (%ipu-r (%ipu-in 0 0)) #x84000000))
    n))

(defun %ipu-status-in () (%ipu-send-ep0 nil 0))

(defun %ipu-enable-bulk ()
  "Endpoints 1 (IN) and 2 (OUT) active, bulk, 512 bytes; DATA0; their interrupts unmasked."
  (%ipu-w (%ipu-in 1 0) (logior 512 (ash 1 15) (ash 2 18) (ash 1 22) (ash 1 28)))
  (%ipu-w (%ipu-out 2 0) (logior 512 (ash 1 15) (ash 2 18) (ash 1 28)))
  (%ipu-w #x81C (logior (%ipu-r #x81C) (ash 1 1) (ash 1 18)))
  (setq *ipu-tx-busy* nil))

(defun %ipu-arm-rx ()
  (%ipu-w (%ipu-out 2 #x10) (logior (ash (ceiling 1536 512) 19) 1536))
  (%ipu-w (%ipu-out 2 #x14) (%ipu-pa +ipu-rx+))
  (%ipu-w (%ipu-out 2 0) (logior (%ipu-r (%ipu-out 2 0)) #x84000000)))

(defun %ipu-setup ()
  "The SETUP packet at +IPU-SETUP+, answered."
  (let* ((type (mem-ref +ipu-setup+ :u8)) (req (mem-ref (+ +ipu-setup+ 1) :u8))
         (value (mem-ref (+ +ipu-setup+ 2) :u16)) (index (mem-ref (+ +ipu-setup+ 4) :u16))
         (len (mem-ref (+ +ipu-setup+ 6) :u16)))
    index
    (cond
      ((and (= type #x80) (= req 6))                              ; GET_DESCRIPTOR
       (let ((d (case (ash value -8)
                  (1 (%ipu-device-descriptor))
                  (2 (%ipu-config-descriptor))
                  (3 (%ipu-string-descriptor (logand value #xFF))))))
         (if d (%ipu-send-ep0 d len)
             (%ipu-w (%ipu-in 0 0) (logior (%ipu-r (%ipu-in 0 0)) (ash 1 21))))))   ; STALL
      ((and (= type 0) (= req 5))                                 ; SET_ADDRESS
       (%ipu-w #x800 (logior (logand (%ipu-r #x800) (lognot #x7F0)) (ash (logand value #x7F) 4)))
       (setq *ipu-state* 2)
       (%ipu-status-in))
      ((and (= type 0) (= req 9))                                 ; SET_CONFIGURATION
       (%ipu-enable-bulk)
       (%ipu-status-in))
      ((and (= type 1) (= req 11))                                ; SET_INTERFACE
       (when (and (= index 1) (= value 1))
         (setq *ipu-state* 3)
         (%ipu-arm-rx))
       (%ipu-status-in))
      ((and (= type #x80) (= req 0))                              ; GET_STATUS
       (%ipu-send-ep0 '(0 0) len))
      (t (%ipu-status-in)))))                                     ; class requests: accepted

(defun %ipu-usb-reset ()
  "The host reset the bus: address 0, endpoint 0 armed for SETUP, its interrupts unmasked."
  (%ipu-w #x800 (logand (%ipu-r #x800) (lognot #x7F0)))
  (%ipu-w #x814 (logior 1 8 #x40))                        ; DOEPMSK: XferCompl, SetUp, B2B
  (%ipu-w #x810 (logior 1 4 8))                           ; DIEPMSK: XferCompl, AHBErr, TimeOUT
  (%ipu-w #x81C (logior 1 (ash 1 16)))                    ; DAINTMSK: endpoint 0 both ways
  (%ipu-w (%ipu-in 0 0) 0)                                ; MPS 64
  (%ipu-w (%ipu-out 0 0) 0)
  (setq *ipu-state* 1)
  (%ipu-arm-setup))

(defun iphone-usb-poll ()
  "Serve the bus: resets, SETUPs, endpoint 0 completions, a sent frame's completion.  NIL."
  (let ((g (%ipu-r #x14)))
    (when (logtest g (ash 1 12))                           ; USBRst
      (%ipu-w #x14 (ash 1 12))
      (%ipu-usb-reset))
    (when (logtest g (ash 1 13))                           ; EnumDone
      (%ipu-w #x14 (ash 1 13)))
    ;; endpoint 0 OUT: a SETUP, or a status stage's empty packet
    (let ((i (%ipu-r (%ipu-out 0 8))))
      (when (logtest i 8)
        (%ipu-w (%ipu-out 0 8) i)
        (%ipu-setup)
        (%ipu-arm-setup))
      (when (and (logtest i 1) (not (logtest i 8)))
        (%ipu-w (%ipu-out 0 8) i)
        (%ipu-arm-setup)))
    ;; endpoint 0 IN done: nothing to do (endpoint 0 OUT is armed already)
    (let ((i (%ipu-r (%ipu-in 0 8)))) (when (logtest i 1) (%ipu-w (%ipu-in 0 8) i)))
    ;; endpoint 1 IN: the frame went
    (let ((i (%ipu-r (%ipu-in 1 8)))) (when (logtest i 1) (%ipu-w (%ipu-in 1 8) i) (setq *ipu-tx-busy* nil)))
    nil))

;;; --- the NIC -----------------------------------------------------------------------------------
(defun iphone-usb-init ()
  "The PHY on, the core reset, device mode with DMA, connected; T."
  (%arm32-out32 +ipu-phy+ 0)                                         ; OPHYPWR: power on
  (%arm32-out32 (+ +ipu-phy+ 4) (logand (%arm32-in32 (+ +ipu-phy+ 4)) (lognot 3)))   ; 48 MHz
  (%arm32-out32 (+ +ipu-phy+ 8) (logior (%arm32-in32 (+ +ipu-phy+ 8)) 1))          ; PHY reset
  (io-delay)
  (%arm32-out32 (+ +ipu-phy+ 8) (logand (%arm32-in32 (+ +ipu-phy+ 8)) (lognot 1)))
  (io-delay)
  (%ipu-w #x10 1)                                                    ; GRSTCTL: core soft reset
  (dotimes (i 100000) (unless (logtest (%ipu-r #x10) 1) (return nil)))
  (%ipu-w #x08 (logior #x20 #x0A 1))                                 ; GAHBCFG: DMA, INCR8, interrupts
  (%ipu-w #x0C (logior 8 (ash 1 8) (ash 1 9) (ash 5 10)))            ; GUSBCFG
  (%ipu-w #x800 4)                                                   ; DCFG: high speed, NZ status OUT
  (%ipu-w #x18 (logior (ash 1 12) (ash 1 13)))                       ; GINTMSK: reset, enumeration done
  (%ipu-w #x804 (logand (%ipu-r #x804) (lognot 2)))                  ; DCTL: soft-connect
  (setq *ipu-state* 1 *ipu-tx-busy* nil)
  t)

(defun iphone-ecm-probe ()
  "Up as a USB Ethernet adapter: 1 once a host has configured it (within ~10 s), else 0."
  (iphone-usb-init)
  (let ((t0 (get-internal-real-time)))
    (loop
      (iphone-usb-poll)
      (when (= *ipu-state* 3)
        (write-string-serial "USB-ECM:UP") (write-char-serial 10)
        (return 1))
      (when (> (- (get-internal-real-time) t0) 10000000)
        (write-string-serial "USB-ECM:NO-HOST") (write-char-serial 10)
        (return 0)))))

(defun iphone-ecm-send (buf len)
  "Frame BUF (LEN bytes) out bulk IN 1: 1, or 0 when the link is down or the last one has not gone."
  (iphone-usb-poll)
  (if (or (/= *ipu-state* 3) *ipu-tx-busy*)
      0
      (progn
        (dotimes (i len) (setf (mem-ref (+ +ipu-tx+ i) :u8) (aref buf i)))
        (setq *ipu-tx-busy* t)
        (%ipu-w (%ipu-in 1 #x10) (logior (ash (max 1 (ceiling len 512)) 19) len))
        (%ipu-w (%ipu-in 1 #x14) (%ipu-pa +ipu-tx+))
        (%ipu-w (%ipu-in 1 0) (logior (%ipu-r (%ipu-in 1 0)) #x84000000))
        ;; wait for it (the stack sends a frame at a time)
        (dotimes (i 20000) (iphone-usb-poll) (unless *ipu-tx-busy* (return nil)))
        1)))

(defun iphone-ecm-receive ()
  "A received frame's length (also at state +#x44), or 0."
  (iphone-usb-poll)
  (when (and *ipu-rx-rearm* (= *ipu-state* 3))
    (setq *ipu-rx-rearm* nil)
    (%ipu-arm-rx))
  (if (/= *ipu-state* 3)
      0
      (let ((i (%ipu-r (%ipu-out 2 8))))
        (if (not (logtest i 1))
            0
            (let ((n (- 1536 (logand (%ipu-r (%ipu-out 2 #x10)) #x7FFFF))))
              (%ipu-w (%ipu-out 2 8) i)
              (setf (mem-ref (+ (e1000-state-base) #x44) :u32) n)
              n)))))

(defun iphone-ecm-rx-buf ()
  "The received frame's address.  The endpoint is armed for the next frame at the next RECEIVE,
   when the stack has done with this one: armed now, the host could write the next frame over
   it while it is being read."
  (setq *ipu-rx-rearm* t)
  +ipu-rx+)

;; QEMU's PCI bring-up step in the shared pipeline has nothing to do here
(defun pci-assign-bars () nil)
