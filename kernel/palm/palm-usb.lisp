;;;; palm-usb.lisp -- the Palm Tungsten|E2 as a USB disk (board palmte2): the PXA255's USB device
;;;; controller (UDC, PA #x40600000, mapped at +PM-UDC+) driven by polling, showing the SD card whole
;;;; to the host as one mass-storage LUN (bulk-only transport, SCSI transparent command set) through
;;;; palm-sd.lisp's SD-READ and SD-WRITE.  For putting a new MODUS.BIN on the card without HotSync.
;;;;
;;;; THE CONTROLLER as Linux's pxa25x_udc.c drives it: endpoints are fixed -- 0 control (16-byte
;;;; FIFO), 1 bulk IN, 2 bulk OUT (64 bytes); the hardware answers SET_ADDRESS itself and takes
;;;; SET_CONFIGURATION / SET_INTERFACE itself, which the software still sees, ACKs (UDCCFR AREN with
;;;; ACM set) and takes as a reset of the bulk endpoints.  A SETUP is UDCCS0 SA+OPR with the eight
;;;; bytes in UDDR0; an IN answer is written to UDDR0 and let go by clearing SA+OPR, with IPR for a
;;;; short (last) packet; a full packet goes by itself.  The status OUT afterwards is OPR alone.
;;;; Bulk OUT: UDCCS2 RPC, UBCR2+1 bytes from UDDR2 (none if RNE is clear), RPC written back.  Bulk
;;;; IN: TFS, up to 64 bytes to UDDR1, TPC written (and TSP for a short packet).
;;;;
;;;; THE BOARD: CKEN bit 11 clocks the UDC; GPIO 53 high pulls D+ up (the host then sees a device);
;;;; GPIO 35 low is the cable's VBUS.  No interrupt is taken (the PXA's ICMR leaves IRQ 11 off; UDCCR
;;;; SRM REM masked): the desk polls, in PALM-USB-SERVE, until a button is pressed.  EP0 alone is
;;;; unmasked in UICR0, so that USIR0 IR0 shows a full IN packet gone (IPR always reads 0).
;;;;
;;;; The card's sectors are the host's while this runs: PALM-USB-SERVE's caller must forget what it
;;;; knew of the volume (*SD-FILE*) afterwards -- the host may have moved or deleted MODUS.DAT.

(defconstant +pm-udc+ #x0E700000 "VA of the USB device controller, PA #x40600000.")

(defvar *usb-state* "off" "What the host has done last, for the desk.")
(defvar *usb-config* 0)
(defvar *usb-sectors* 0 "The disk's size in 512-byte sectors.")
(defvar *usb-sense* 0 "Sense key, ASC (two bytes) of the last failed command.")
(defvar *usb-buf* nil)
(defvar *usb-cbw* nil)
(defvar *usb-reads* 0)  (defvar *usb-writes* 0)
(defvar *usb-line* (make-array 7 :element-type '(unsigned-byte 8) :initial-contents '(0 #xC2 1 0 0 0 8))
  "The console's line coding, as the host set it (115200 8N1 until then; it means nothing here).")
(defvar *usb-dtr* nil "The host's DTR: a terminal has the console open.")
(defvar *usb-keys0* 0 "The buttons already held when serving began: only another one stops it.")

(defun %usb-stop-p ()
  "A button pressed since serving began."
  (logtest (pm-keys) (lognot *usb-keys0*)))

(defun %ud-r (off) (%ip-in32 (+ +pm-udc+ off)))
(defun %ud-w (off v) (%ip-out32 (+ +pm-udc+ off) v))

;;; ---- descriptors ----------------------------------------------------------------------------

(defun %usb-bytes (list) (make-array (length list) :element-type '(unsigned-byte 8) :initial-contents list))

(defun %usb-string (s)
  (let ((l (list (+ 2 (* 2 (length s))) 3)))
    (loop for c across s do (setq l (append l (list (char-code c) 0))))
    (%usb-bytes l)))

(defvar *usb-mode* :disk
  "What the Palm is to the host: :DISK (the SD card, mass storage) or :CONSOLE (a CDC ACM serial
   port, the REPL's console).")

(defun %usb-descriptor (type index)
  (if (eq *usb-mode* :console)
      (case type
        (1 (%usb-bytes '(18 1 #x10 1 2 0 0 16  #x25 #x05 #xA7 #xA4  0 1  1 2 3 1)))   ; CDC, 0525:a4a7
        (2 (%usb-bytes '(9 2 67 0 2 1 0 #xC0 50                 ; two interfaces, self-powered
                         9 4 0 0 1 2 2 1 0                      ; communication: ACM, AT commands
                         5 #x24 0 #x10 1                        ;  header, CDC 1.10
                         5 #x24 1 0 1                           ;  call management: none, data on 1
                         4 #x24 2 2                             ;  ACM: line coding and state
                         5 #x24 6 0 1                           ;  union: 0 controls 1
                         7 5 #x85 3 8 0 #xFF                    ;  EP5 interrupt IN (never sent on)
                         9 4 1 0 2 #x0A 0 0 0                   ; data
                         7 5 #x81 2 64 0 0                      ;  EP1 bulk IN
                         7 5 #x02 2 64 0 0)))                   ;  EP2 bulk OUT
        (3 (case index
             (0 (%usb-bytes '(4 3 9 4)))
             (1 (%usb-string "Modus"))
             (2 (%usb-string "Tungsten E2 Lisp console"))
             (3 (%usb-string "MODUS0000002")))))
      (case type
        (1 (%usb-bytes '(18 1 #x10 1 0 0 0 16  #x25 #x05 #xA5 #xA4  0 1  1 2 3 1)))
        (2 (%usb-bytes '(9 2 32 0 1 1 0 #xC0 50                 ; one configuration, self-powered
                         9 4 0 0 2 8 6 #x50 0                   ; mass storage, SCSI, bulk-only
                         7 5 #x81 2 64 0 0                      ; EP1 bulk IN
                         7 5 #x02 2 64 0 0)))                   ; EP2 bulk OUT
        (3 (case index
             (0 (%usb-bytes '(4 3 9 4)))
             (1 (%usb-string "Modus"))
             (2 (%usb-string "Tungsten E2 SD card"))
             (3 (%usb-string "MODUS0000001")))))))

;;; ---- the controller ---------------------------------------------------------------------------

(defun usb-on ()
  "The UDC clocked and enabled, D+ pulled up: the host may now see the Palm."
  (%ip-out32 (+ +pm-clk+ 4) (logior (%ip-in32 (+ +pm-clk+ 4)) #x800))   ; CKEN11: the UDC
  (%ud-w 0 #xA0)                                 ; UDE off, SRM REM masked
  (%ud-w 0 (logior #xA0 #x18))                   ; SUSIR RESIR acked, SRM REM masked
  (%ud-w #x50 #xFE) (%ud-w #x54 #xFF)            ; UICR0: only EP0 unmasked, so USIR0 IR0 latches
                                                 ; (a masked source never sets its USIR bit) -- the
                                                 ; PXA's ICMR keeps IRQ 11 itself off
  (%ud-w 0 #xA1)                                 ; UDE
  (unless (logtest (%ud-r 0) 2) (%ud-w 0 #xE1))  ; not yet active: RSTIR acked
  (%ud-w 8 #x7F)                                 ; UDCCFR: ACM and the must-be-ones
  ;; GPIO 53 (bank 1, bit 21) an output, high: the D+ pull-up
  (let ((gafr1u (+ +pm-gpio+ #x68)) (bit (ash 1 21)))
    (%ip-out32 gafr1u (logand (%ip-in32 gafr1u) (lognot (ash 3 10))))
    (%ip-out32 (+ +pm-gpio+ #x1C) bit)                                 ; GPSR1
    (%ip-out32 (+ +pm-gpio+ #x10) (logior (%ip-in32 (+ +pm-gpio+ #x10)) bit)))  ; GPDR1
  (setq *usb-config* 0 *usb-dtr* nil *usb-state* "waiting for the host"))

(defun usb-off ()
  "D+ let go and the UDC disabled: the host sees the Palm leave."
  (%ip-out32 (+ +pm-gpio+ #x28) (ash 1 21))      ; GPCR1: pull-up off
  (%ud-w 0 #xA0)                                 ; UDE off (a read-modify-write would ack events)
  (setq *usb-config* 0))

(defun usb-cable-p ()
  "True when the cable brings VBUS (GPIO 35 low: GPLR1 bit 3)."
  (not (logtest (%ip-in32 (+ +pm-gpio+ 4)) 8)))

;;; ---- endpoint 0 -------------------------------------------------------------------------------

(defun %ep0-send (data wlength)
  "DATA (at most WLENGTH bytes of it) as the IN data stage, 16 bytes a packet.  SA and OPR are
   cleared first, with the FIFO still empty (the host is NAKed meanwhile, as in Linux's deferred
   replies): on the device that clearing itself latches IR0, which, cleared after it, then means a
   packet went.  IR0 is cleared before each packet is loaded -- nothing can go out before that, so no
   event is lost; a full packet arms itself with its 16th byte, a short one (or a zero-length one
   after a full last packet, when the host asked for more) with IPR.  The device's first descriptor
   came back with its 17th byte over its 1st when IR0 was cleared before SA and OPR."
  (let ((n (min (length data) wlength)) (at 0))
    (%ud-w #x10 #x81)                            ; SA OPR cleared, nothing loaded
    (dotimes (i 100) (%ud-r #x10))               ; the IR0 that latches settles
    (loop
      (let ((k (min 16 (- n at))))
        (%ud-w #x58 1)                           ; USIR0 IR0
        (dotimes (i k) (%ud-w #x80 (aref data (+ at i))))
        (incf at k)
        (when (< k 16) (%ud-w #x10 2) (return t)) ; IPR: a short packet ends it
        ;; a full packet went (IR0), or the host's status OUT came; else, after a while, on anyway
        (dotimes (i 50000)
          (when (logtest (%ud-r #x10) 1) (return-from %ep0-send nil))
          (when (logtest (%ud-r #x58) 1) (return)))
        (when (and (>= at n) (>= n wlength)) (return t))))))

(defun %ep0-recv (wlength)
  "The OUT data stage of a control write (WLENGTH bytes, at most 16 here), then its status IN: the
   bytes, or NIL if the host sent none in time.  SA OPR are cleared first; the data shows as OPR
   without SA, read while RNE, OPR cleared; IPR with an empty FIFO is the status."
  (%ud-w #x10 #x81)
  (let ((d (make-array (min wlength 16) :element-type '(unsigned-byte 8) :initial-element 0)) (n 0))
    (unless (dotimes (i 200000 nil) (when (logtest (%ud-r #x10) 1) (return t)))
      (return-from %ep0-recv nil))
    (loop while (and (logtest (%ud-r #x10) #x40) (< n (length d)))
          do (setf (aref d n) (logand (%ud-r #x80) #xFF)) (incf n))
    (%ud-w #x10 1)                               ; OPR
    (%ud-w #x58 1)
    (%ud-w #x10 2)                               ; IPR: the zero-length status IN
    d))

(defun %ep0-ack () (%ud-w #x10 #x83))            ; no data stage: SA OPR cleared, IPR (a zero-length status IN)
(defun %ep0-stall () (%ud-w #x10 (logior #x20 #x04 #x81)))

(defun %ep0-setup ()
  (let ((u (make-array 8 :element-type '(unsigned-byte 8))))
    (dotimes (i 8) (setf (aref u i) (logand (%ud-r #x80) #xFF)))
    (let ((rt (aref u 0)) (rq (aref u 1)) (value (logior (aref u 2) (ash (aref u 3) 8)))
          (wlength (logior (aref u 6) (ash (aref u 7) 8))))
      (cond
        ((and (= rt #x80) (= rq 6))              ; GET_DESCRIPTOR
         (let ((d (%usb-descriptor (ash value -8) (logand value #xFF))))
           (if d (%ep0-send d wlength) (%ep0-stall))))
        ((and (= rt 0) (= rq 5))                 ; SET_ADDRESS: the hardware's
         (%ud-w #x10 #x81) (setq *usb-state* "addressed"))
        ((or (and (= rt 0) (= rq 9)) (and (= rt 1) (= rq 11)))   ; SET_CONFIGURATION / SET_INTERFACE
         (when (= rq 9) (setq *usb-config* (logand value #xFF)))
         (%ud-w 8 #xFF)                          ; UDCCFR AREN: the hardware's ACK let go
         (%ud-w #x10 #x81)
         (setq *usb-state* (if (plusp *usb-config*) "connected" "addressed")))
        ((and (= rt #x80) (= rq 8)) (%ep0-send (%usb-bytes (list *usb-config*)) wlength))
        ((and (= rt #x81) (= rq 10)) (%ep0-send (%usb-bytes '(0)) wlength))
        ((and (logtest rt #x80) (= rq 0)) (%ep0-send (%usb-bytes '(0 0)) wlength))  ; GET_STATUS
        ((and (= rt #xA1) (= rq #xFE)) (%ep0-send (%usb-bytes '(0)) wlength))     ; GET_MAX_LUN: one
        ((and (= rt #x21) (= rq #xFF)) (%ep0-ack))                                ; mass-storage reset
        ((and (= rt #x21) (= rq #x20))                                            ; SET_LINE_CODING
         (let ((d (%ep0-recv wlength))) (when (and d (= (length d) 7)) (setq *usb-line* d))))
        ((and (= rt #xA1) (= rq #x21)) (%ep0-send *usb-line* wlength))           ; GET_LINE_CODING
        ((and (= rt #x21) (= rq #x22))                                            ; SET_CONTROL_LINE_STATE
         (setq *usb-dtr* (logbitp 0 value)) (%ep0-ack)
         (setq *usb-state* (if *usb-dtr* "a terminal is open" "connected")))
        ((and (= rt #x21) (= rq #x23)) (%ep0-ack))                                ; SEND_BREAK
        ((and (= rt 2) (= rq 1)) (%ep0-ack))                                      ; CLEAR_FEATURE (halt)
        ((and (= rt 0) (member rq '(1 3))) (%ep0-ack))                            ; device features
        (t (%ep0-stall))))))

(defun %usb-ep0-poll ()
  "One look at the bus and endpoint 0: a reset, a SETUP, a status OUT or a stall's end handled."
  (let ((cr (%ud-r 0)))
    (when (logtest cr #x40)                      ; RSTIR: a bus reset
      (%ud-w 0 (logior #xA1 #x40))
      (setq *usb-config* 0 *usb-dtr* nil *usb-state* "reset by the host"))
    (when (logtest cr #x18) (%ud-w 0 (logior #xA1 (logand cr #x18)))))
  (let ((cs (%ud-r #x10)))
    (cond ((logtest cs #x10) (%ud-w #x10 #x10))  ; SST: the stall was sent
          ((= (logand cs #x81) #x81) (%ep0-setup))
          ((logtest cs 1) (%ud-w #x10 1))))      ; OPR alone: a status OUT
  (%ud-w #x58 1))                                ; USIR0 IR0

;;; ---- the FIFOs, a byte at a time ---------------------------------------------------------------
;;; A data register takes one byte a 32-bit access.  %MMIO-WRITE32's way (the address and the value
;;; through the arm32 MMIO words, one STR between) with the address set once for a whole packet:
;;; the same bus access, without three calls a byte.

(defun %usb-fill (buf start k)
  "K bytes of BUF from START into UDDR1 (EP1's FIFO)."
  (setf (mem-ref #x1300 :u32) (+ +pm-udc+ #x100))
  (dotimes (i k) (setf (mem-ref #x1308 :u32) (aref buf (+ start i))) (mmio-do-write32)))

(defun %usb-drain (buf start k room)
  "K bytes from UDDR2 (EP2's FIFO), the first ROOM of them into BUF from START."
  (setf (mem-ref #x1300 :u32) (+ +pm-udc+ #x180))
  (dotimes (i k)
    (mmio-do-read32)
    (when (< i room) (setf (aref buf (+ start i)) (logand (mem-ref #x1308 :u32) #xFF)))))

(defun usb-bench ()
  "Microseconds for 64 x 512 bytes into UDDR1 the old way and the new (two values)."
  (let ((b (make-array 512 :element-type '(unsigned-byte 8))) (t0 (get-internal-real-time)))
    (dotimes (n 64) (dotimes (k 512) (%ud-w #x100 (aref b k))))
    (let ((t1 (get-internal-real-time)))
      (dotimes (n 64) (%usb-fill b 0 512))
      (values (- t1 t0) (- (get-internal-real-time) t1)))))
(defvar *usb-bench* 'usb-bench "Named at top level: kept through MODUS_SHAKE for the REPL.")

;;; ---- the bulk endpoints -----------------------------------------------------------------------

(defun %bulk-recv (buf n &optional (start 0))
  "Up to N bytes from EP2 into BUF at START, packet by packet until N or a short packet: the count,
   or NIL if the host went (reset, unconfigured) or a button was pressed while waiting."
  (let ((got 0))
    (loop
      (loop until (logtest (%ud-r #x18) 2)
            do (%usb-ep0-poll)
               (when (or (zerop *usb-config*) (%usb-stop-p)) (return-from %bulk-recv nil)))
      (let* ((cs (%ud-r #x18)) (k (if (logtest cs #x40) (1+ (logand (%ud-r #x68) #xFF)) 0))
             (room (min k (- n got))))
        (%usb-drain buf (+ start got) k room)
        (incf got room)
        (%ud-w #x18 2)
        (when (or (< k 64) (>= got n)) (return got))))))

(defun %bulk-send (buf n &optional (start 0))
  "N bytes of BUF from START to EP1, 64 a packet (a short last one marked): true once all are in the FIFO."
  (let ((at 0))
    (loop
      (loop until (logtest (%ud-r #x14) 1)
            do (%usb-ep0-poll)
               (when (or (zerop *usb-config*) (%usb-stop-p)) (return-from %bulk-send nil)))
      (let ((k (min 64 (- n at))))
        (%usb-fill buf (+ start at) k)
        (incf at k)
        (%ud-w #x14 2)                           ; TPC
        (when (< k 64) (%ud-w #x14 #x80))        ; TSP: a short packet
        (when (>= at n) (return t))))))

;;; ---- SCSI over bulk-only transport ------------------------------------------------------------

(defun %be (buf at n) (let ((v 0)) (dotimes (i n v) (setq v (+ (ash v 8) (aref buf (+ at i)))))))
(defun %put-be (buf at n v) (dotimes (i n buf) (setf (aref buf (+ at i)) (ldb (byte 8 (* 8 (- n 1 i))) v))))
(defun %put-le (buf at n v) (dotimes (i n buf) (setf (aref buf (+ at i)) (ldb (byte 8 (* 8 i)) v))))

(defun %usb-reply (data want)
  "DATA to the host, padded or cut to WANT bytes: the residue."
  (let ((b (make-array want :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace b data)
    (%bulk-send b want)
    (max 0 (- want (length data)))))

(defun %usb-csw (tag residue status)
  (let ((b (make-array 13 :element-type '(unsigned-byte 8) :initial-element 0)))
    (%put-le b 0 4 #x53425355) (%put-le b 4 4 tag) (%put-le b 8 4 residue) (setf (aref b 12) status)
    (%bulk-send b 13)))

(defun %usb-fail (key asc) (setq *usb-sense* (logior (ash key 16) asc)) 1)

(defun %usb-command (cb want in tag)
  "One SCSI command CB; WANT bytes of data phase, IN toward the host.  Sends the CSW."
  (let ((op (aref cb 0)) (residue 0) (status 0) (buf *usb-buf*))
    (flet ((reply (data) (setq residue (if in (%usb-reply data want) want))))
      (case op
        (#x00 nil)                                                               ; TEST UNIT READY
        (#x12 (reply (let ((d (make-array 36 :element-type '(unsigned-byte 8) :initial-element 32)))
                       (replace d '(0 #x80 4 2 31 0 0 0))
                       (replace d (map 'list #'char-code "Modus   Tungsten E2 SD  1.0 ") :start1 8)
                       d)))
        (#x03 (reply (let ((d (make-array 18 :element-type '(unsigned-byte 8) :initial-element 0)))
                       (setf (aref d 0) #x70 (aref d 2) (ldb (byte 8 16) *usb-sense*) (aref d 7) 10
                             (aref d 12) (ldb (byte 8 8) *usb-sense*) (aref d 13) (ldb (byte 8 0) *usb-sense*))
                       (setq *usb-sense* 0)
                       d)))
        (#x25 (reply (%put-be (%put-be (make-array 8 :element-type '(unsigned-byte 8)) 0 4 (1- *usb-sectors*))
                              4 4 512)))
        (#x23 (reply (let ((d (make-array 12 :element-type '(unsigned-byte 8) :initial-element 0)))
                       (setf (aref d 3) 8) (%put-be d 4 4 *usb-sectors*) (setf (aref d 8) 2)
                       (%put-be d 9 3 512))))
        ((#x1A #x5A) (reply (if (= op #x1A) (%usb-bytes '(3 0 0 0)) (%usb-bytes '(0 6 0 0 0 0 0 0)))))
        ((#x1E #x1B #x2F #x35) nil)                                              ; prevent, start/stop, verify, sync
        (#x28                                                                    ; READ(10)
         (let ((lba (%be cb 2 4)) (n (%be cb 7 2)))
           (dotimes (i n)
             (unless (and (< (+ lba i) *usb-sectors*) (sd-read (+ lba i) buf))
               (fill buf 0) (setq status (%usb-fail 3 #x1100)))
             (unless (%bulk-send buf 512) (return-from %usb-command nil))
             (incf *usb-reads*))
           (setq residue (max 0 (- want (* 512 n))))))
        (#x2A                                                                    ; WRITE(10)
         (let ((lba (%be cb 2 4)) (n (%be cb 7 2)))
           (dotimes (i n)
             (unless (%bulk-recv buf 512) (return-from %usb-command nil))
             (unless (and (< (+ lba i) *usb-sectors*) (sd-write (+ lba i) buf))
               (setq status (%usb-fail 3 #x0C00)))
             (incf *usb-writes*))
           (setq residue (max 0 (- want (* 512 n))))))
        (t (setq status (%usb-fail 5 #x2000))
           (if in (setq residue (%usb-reply #() want))
               (let ((left want))                ; the host's data, read and dropped
                 (loop while (plusp left)
                       do (let ((k (%bulk-recv buf (min 512 left))))
                            (unless k (return-from %usb-command nil))
                            (when (zerop k) (return))
                            (decf left k)))
                 (setq residue left))))))
    (%usb-csw tag residue status)))

(defun %usb-card-sectors ()
  "The disk's size: the end of the volume, or of the partition table's last partition if that is
   further (a FAT volume may end short of its partition; Linux truncates a partition past the disk)."
  (let ((end (nth 6 *sd-vol*)) (b (sd-read 0)))
    (when (and b (= (aref b 510) #x55) (= (aref b 511) #xAA) (not (member (aref b 0) '(#xEB #xE9))))
      (dotimes (e 4)
        (let ((at (+ #x1BE (* 16 e))))
          (when (plusp (aref b (+ at 4)))
            (setq end (max end (+ (%le b (+ at 8) 4) (%le b (+ at 12) 4))))))))
    end))

(defun palm-usb-serve (&optional (status-fn (lambda () nil)))
  "The SD card as a USB disk until a button is pressed: STATUS-FN called now and then to show
   *USB-STATE*.  The card's volume must be forgotten afterwards (see the file's head)."
  (usb-console-off)                              ; the controller is the disk's now
  (unless (or *sd-ok* (sd-init)) (return-from palm-usb-serve nil))
  (unless *sd-vol* (sd-volume))
  (unless *sd-vol* (return-from palm-usb-serve nil))
  (setq *usb-sectors* (%usb-card-sectors) *usb-sense* 0 *usb-reads* 0 *usb-writes* 0
        *usb-buf* (make-array 512 :element-type '(unsigned-byte 8))
        *usb-cbw* (make-array 64 :element-type '(unsigned-byte 8)) *usb-keys0* (pm-keys))
  (usb-on)
  (funcall status-fn)
  (unwind-protect
       (let ((n 0) (shown ""))
         (loop
           (when (%usb-stop-p) (setq *usb-state* (format nil "stopped: buttons #x~X" (pm-keys))) (return))
           (%usb-ep0-poll)
           (when (and (plusp *usb-config*) (logtest (%ud-r #x18) 2))
             (let ((k (%bulk-recv *usb-cbw* 31)))
               (when (and k (= k 31) (= (%le *usb-cbw* 0 4) #x43425355))
                 (let ((cb (subseq *usb-cbw* 15 31)))
                   (%usb-command cb (%le *usb-cbw* 8 4) (logtest (aref *usb-cbw* 12) #x80)
                                 (%le *usb-cbw* 4 4))))))
           (when (or (zerop (mod (incf n) 2000)) (not (eq shown *usb-state*)))
             (setq shown *usb-state*)
             (funcall status-fn))))
    (usb-off)
    (setq *sd-file* nil *sd-vol* nil *sd-ok* nil))
  t)

;;; ---- the console: the REPL over USB (CDC ACM) ------------------------------------------------
;;; The desk's %CONSOLE-READ-CHAR polls USB-CONSOLE-READ while it waits (EP0 served there too), and
;;; %CONSOLE-WRITE-CHAR passes every byte to USB-CONSOLE-WRITE.  Nothing blocks: bytes go out only
;;; while a terminal has the port open (DTR), 63 at most a packet so that each is short and ends a
;;; host read, and are dropped when the host takes none for a while.

(defvar *usb-console* nil "True while the REPL's console is on USB too.")
(defvar *usb-tx-patience* 2000
  "How many polls a packet waits for the host to take the one before it, while a terminal has the
port open, before what waits is dropped.  The REPL's console must never stall the Palm, so a few;
an application whose every byte matters (the Signer: a signed event) binds it high.")
(defvar *usb-tx-wait-ms* nil
  "When a number, a packet waits up to that many milliseconds for the host instead of
*USB-TX-PATIENCE* polls: a poll count is no time at all on a busy host (QEMU under load, a Pi
bridge busy elsewhere), and the Signer's lines lost whole packets that way.")
(defvar *usb-rx* nil)   (defvar *usb-rx-at* 0)   (defvar *usb-rx-n* 0)
(defvar *usb-tx* nil)   (defvar *usb-tx-n* 0)

(defun usb-console-on ()
  "The Palm as a USB serial port carrying the REPL."
  (when (and *usb-console* (eq *usb-mode* :console)) (return-from usb-console-on t))
  (setq *usb-mode* :console *usb-rx* (make-array 64 :element-type '(unsigned-byte 8))
        *usb-tx* (make-array 63 :element-type '(unsigned-byte 8)) *usb-rx-at* 0 *usb-rx-n* 0
        *usb-tx-n* 0)
  (usb-on)
  (setq *usb-console* t))

(defun usb-console-off ()
  (when *usb-console* (setq *usb-console* nil) (usb-off))
  (setq *usb-mode* :disk)
  nil)

(defun usb-console-flush ()
  "The bytes waiting to go, as one short packet if the host takes it soon; else dropped."
  (when (plusp *usb-tx-n*)
    (when (and (plusp *usb-config*) *usb-dtr*
               (let ((end (and *usb-tx-wait-ms*
                               (+ (get-internal-real-time)
                                  (max 1 (floor (* *usb-tx-wait-ms* internal-time-units-per-second)
                                                1000))))))
                 (loop for i from 0
                       do (when (logtest (%ud-r #x14) 1) (return t))
                          (when (zerop (mod i 64))
                            (%usb-ep0-poll)
                            (unless *usb-dtr* (return nil))     ; the host closed the port
                            (when (and end (> (get-internal-real-time) end)) (return nil)))
                          (when (and (null end) (>= i *usb-tx-patience*)) (return nil)))))
      (%usb-fill *usb-tx* 0 *usb-tx-n*)
      (%ud-w #x14 2) (%ud-w #x14 #x80))          ; TPC, TSP: a short packet
    (setq *usb-tx-n* 0)))

(defun usb-console-write (code)
  "CODE to go to the host; a newline as CR LF, as a terminal wants it."
  (when (and *usb-console* (= code 10)) (usb-console-write 13))
  (when *usb-console*
    (when (>= *usb-tx-n* 63) (usb-console-flush))
    (setf (aref *usb-tx* *usb-tx-n*) (logand code #xFF))
    (incf *usb-tx-n*)
    (when (or (= *usb-tx-n* 63) (= code 10)) (usb-console-flush))))

(defun usb-console-read ()
  "A byte from the host, or NIL: EP0 served, output waiting flushed, a packet taken when there is one."
  (when *usb-console*
    (%usb-ep0-poll)
    (when (plusp *usb-tx-n*) (usb-console-flush))
    (when (and (>= *usb-rx-at* *usb-rx-n*) (plusp *usb-config*) (logtest (%ud-r #x18) 2))
      (let* ((cs (%ud-r #x18)) (k (if (logtest cs #x40) (1+ (logand (%ud-r #x68) #xFF)) 0)))
        (%usb-drain *usb-rx* 0 k (min k 64))
        (%ud-w #x18 2)
        (setq *usb-rx-at* 0 *usb-rx-n* (min k 64))))
    (when (< *usb-rx-at* *usb-rx-n*)
      (prog1 (aref *usb-rx* *usb-rx-at*) (incf *usb-rx-at*)))))
