;;;; t420-wifi.lisp -- the T420's Intel Centrino Advanced-N 6205 (8086:0085): bring-up to the
;;;; firmware's ALIVE notification.
;;;;
;;;; THE SEQUENCE is Linux's iwlwifi for this card (gen1 PCIe transport, DVM firmware), step for
;;;; step, from the register-level spec iwl6205-bringup-spec.md (Linux v6.1 file:line for every
;;;; register): prepare the card (NIC_READY), software reset, power management init (MAC clock),
;;;; the RX ring and the TX queue bases, then the firmware's sections uploaded by the FH service
;;;; channel, CPU reset released, and ALIVE read from the first RX buffer.  Step names (H1, F8,
;;;; X10, L7, Z4 ...) are the spec's.
;;;;
;;;; POLLED: no interrupt is taken.  CSR_INT latches whatever the mask says, so each wait polls it
;;;; by the clock (%T4U-WAIT) and acknowledges what it saw.
;;;;
;;;; THE FIRMWARE (iwlwifi-6000g2a-6.ucode, 677296 bytes, Intel's redistributable licence) sits
;;;; raw on the boot disk at *T4I-FW-LBA* (`kiln t420 --wifi-firmware=FILE' puts it there, past the
;;;; log region); it is read whole and its TLVs give the INIT and runtime images.
;;;;
;;;; MEMORY: the card reads and writes host memory by physical address, so its rings and buffers
;;;; live in the net block beside the USB controllers' (t420-usb.lisp): #x0F390000 .. #x0F3EFFFF.

(in-package :cl-user)

(defvar *t4i-fw-lba* nil
  "Boot-disk sector of the firmware file, or NIL: `kiln t420 --wifi-firmware=FILE' writes the
   file past the log region and sets this and *T4I-FW-BYTES* in the core.")
(defvar *t4i-fw-bytes* nil "Its length in bytes.")

(defvar *t4i* nil "The card in use: a plist (:bdf :base :phys), or NIL.")
(defvar *t4i-fw* nil "The firmware file, read from the disk: an (unsigned-byte 8) vector.")
(defvar *t4i-log* nil "What bring-up said, newest first.")
(defvar *t4i-rx-read* 0 "The driver's RX read index.")
(defvar *t4i-rx-write* 0 "The driver's RX write index (RBDs handed to the card).")
(defvar *t4i-rx-held* nil "RBDs the last %T4I-RX-PACKETS read, to go back to the card at the next call.")

(defun %t4i-say (fmt &rest args)
  "Log it, once: what is tried again and says the same again says nothing new."
  (let ((s (apply #'format nil fmt args)))
    (unless (equal s (first *t4i-log*))
      (push s *t4i-log*)
      (when (fboundp 't4-log) (funcall 't4-log "wifi: ~A" s)))
    s))

;;; ---- memory ------------------------------------------------------------------------------------

(defconstant +t4i-area+ #x0F390000)
(defun %t4i-rbd-ring () (+ +t4i-area+ #x0000))     ; 256 x 4, 256-aligned
(defun %t4i-rb-stts () (+ +t4i-area+ #x0400))      ; 16, 16-aligned
(defun %t4i-kw () (+ +t4i-area+ #x1000))           ; keep-warm, 4 KB
(defun %t4i-bc () (+ +t4i-area+ #x2000))           ; scheduler byte counts (after ALIVE)
(defun %t4i-txq (q) (+ +t4i-area+ (if (= q 4) #x8000 #x50000)))     ; command ring; one shared
                                                    ; by the unused queues, clear of the RBs
(defconstant +t4i-nrb+ 16)
(defun %t4i-rb (k) (+ +t4i-area+ #x10000 (* k #x1000)))            ; 16 RBs of 4 KB
(defun %t4i-fwbuf () (+ +t4i-area+ #x30000))       ; 128 KB, the upload chunk
(defconstant +t4i-cmdq+ 4)                          ; the command queue (no PAN), FIFO 7
(defun %t4i-cmdbuf (i) (+ +t4i-area+ #x20000 (* 2048 (logand i 31))))  ; 32 command buffers

(defun %t4i-pa (va) (%t4u-pa va))

;;; ---- registers ---------------------------------------------------------------------------------

(defun %t4i-r (off) (modus-int::%mmio-read32 (+ (getf *t4i* :base) off)))
(defun %t4i-w (off v) (modus-int::%mmio-write32 (+ (getf *t4i* :base) off) (logand v #xFFFFFFFF)))
(defun %t4i-set (off m) (%t4i-w off (logior (%t4i-r off) m)))
(defun %t4i-clr (off m) (%t4i-w off (logand (%t4i-r off) (lognot m))))
(defun %t4i-rmw (off mask v) (%t4i-w off (logior (logand (%t4i-r off) (lognot mask)) v)))
;;; A WAIT CAN LEND THE TIME AWAY.  Bring-up, a scan and a join take from tenths of a second to several,
;;; and the desk has one thread.  Whoever runs them on a coroutine (t420-wifi-keep.lisp) sets *T4I-YIELD*
;;; to what goes back to the desk until its next pass; every wait of this driver calls it between looks.
(defvar *t4i-yield* nil "A function of nothing called between two looks of a wait, or NIL: spin.")
(defun %t4i-yield () (when *t4i-yield* (funcall *t4i-yield*)))
(defun %t4i-wait (pred ms)
  "Poll PRED until it holds, for up to MS by the clock: T when it held."
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (when (funcall pred) (return t))
          (when (> (get-internal-real-time) end) (return nil))
          (%t4i-yield))))

(defun %t4i-poll (off mask want ms)
  (%t4i-wait (lambda () (= (logand (%t4i-r off) mask) want)) ms))
(defun %t4i-delay (ms) (%t4i-wait (lambda () nil) ms))

;; NIC access (spec §2 GRAB / RELEASE)
(defun %t4i-grab ()
  (%t4i-set #x024 #x8)
  (or (%t4i-poll #x024 #x11 #x1 15)
      (progn (%t4i-say "no MAC access (GP_CNTRL ~8,'0X)" (%t4i-r #x024)) nil)))
(defun %t4i-release () (%t4i-clr #x024 #x8))

;; periphery window (PRPH-R / PRPH-W / -SET / -CLR / -RMW)
(defun %t4i-prph-r (a)
  (if (%t4i-grab)
      (prog1 (progn (%t4i-w #x448 (logior (logand a #xFFFFF) #x03000000)) (%t4i-r #x450))
        (%t4i-release))
      #x5A5A5A5A))
(defun %t4i-prph-w (a v)
  (when (%t4i-grab)
    (%t4i-w #x444 (logior (logand a #xFFFFF) #x03000000))
    (%t4i-w #x44C v)
    (%t4i-release)))
(defun %t4i-prph-rmw (a keep bits)
  (when (%t4i-grab)
    (%t4i-w #x448 (logior (logand a #xFFFFF) #x03000000))
    (let ((v (%t4i-r #x450)))
      (%t4i-w #x444 (logior (logand a #xFFFFF) #x03000000))
      (%t4i-w #x44C (logand (logior (logand v keep) bits) #xFFFFFFFF)))
    (%t4i-release)))
(defun %t4i-prph-set (a m) (%t4i-prph-rmw a #xFFFFFFFF m))
(defun %t4i-direct-w (off v) (when (%t4i-grab) (%t4i-w off v) (%t4i-release)))

;;; ---- the card ----------------------------------------------------------------------------------

(defun %t4i-find ()
  "The 6205's (bus dev fn), or NIL: buses 0-8, function 0."
  (loop for bus from 0 to 8
        do (loop for dev from 0 below 32
                 do (when (= (modus-int::pci-config-read bus dev 0 0) #x00858086)
                      (return-from %t4i-find (list bus dev 0))))))

(defun %t4i-prepare ()
  "PREPARE (spec §2): NIC_READY, else PREPARE and retry.  T when the card is ours."
  (flet ((ready ()
           (%t4i-set #x000 #x00400000)
           (when (%t4i-poll #x000 #x00400000 #x00400000 1)
             (%t4i-set #x088 #x20)              ; OS_ALIVE
             t)))
    (or (ready)
        (progn
          (%t4i-set #x250 #x80000000)
          (%t4i-delay 2)
          (dotimes (k 10 (progn (%t4i-say "could not prepare the card") nil))
            (%t4i-set #x000 #x08000000)
            (when (%t4i-wait #'ready 150) (return t))
            (%t4i-delay 25))))))

(defun %t4i-sw-reset ()
  (%t4i-set #x020 #x80)
  (%t4i-delay 6)
  (%t4i-prepare))

(defun %t4i-apm-init ()
  "APM-INIT A1..A9: L0s/L1 workarounds, MAC clock up, DMA clock on."
  (%t4i-set #x100 #x20000000)                   ; A1 DIS_L0S_EXIT_TIMER
  (%t4i-set #x100 #x00800000)                   ; A2 L1A_NO_L0S_RX
  (%t4i-set #x240 #xFFFF0000)                   ; A3 HPET
  (%t4i-set #x000 #x00080000)                   ; A4 HAP_WAKE_L1A
  (%t4i-set #x03C #x2)                          ; A5 L0S_DISABLED
  (%t4i-set #x024 #x4)                          ; A7 INIT_DONE
  (unless (%t4i-poll #x024 #x1 #x1 25)
    (%t4i-say "MAC clock not ready (GP_CNTRL ~8,'0X)" (%t4i-r #x024))
    (return-from %t4i-apm-init nil))
  (%t4i-prph-w #x3004 #x200)                    ; A9 DMA clock request
  (%t4i-delay 1)
  (%t4i-prph-set #x3010 #x800)                  ; L1_ACT_DIS
  (%t4i-prph-w #x301C #x10000000)               ; clear the RTC rfkill interrupt
  t)

(defun %t4i-disable-ints ()
  (%t4i-w #x00C 0) (%t4i-w #x008 #xFFFFFFFF) (%t4i-w #x010 #xFFFFFFFF))

(defun %t4i-rx-init ()
  "RX init X1..X14: the RBD ring with +T4I-NRB+ buffers, rb_stts, channel 0 on."
  (loop for o from 0 below 16 by 4 do (%t4u-w (+ (%t4i-rb-stts) o) 0))
  (dotimes (k 256) (%t4u-w (+ (%t4i-rbd-ring) (* 4 k)) 0))
  (dotimes (k +t4i-nrb+)
    (%t4u-w (+ (%t4i-rbd-ring) (* 4 k)) (ash (%t4i-pa (%t4i-rb k)) -8)))
  (setq *t4i-rx-read* 0 *t4i-rx-write* +t4i-nrb+ *t4i-rx-held* nil)
  (when (%t4i-grab)
    (%t4i-w #x1C00 0) (%t4i-w #x1C08 0) (%t4i-w #x1C10 0) (%t4i-w #x1BCC 0) (%t4i-w #x1BC8 0)
    (%t4i-w #x1BC4 (ash (%t4i-pa (%t4i-rbd-ring)) -8))
    (%t4i-w #x1BC0 (ash (%t4i-pa (%t4i-rb-stts)) -4))
    (%t4i-w #x1C00 #x80801114)                  ; enable, ignore RXF empty, int host, 4K RBs,
    (%t4i-release)                               ; timeout 0x11, 256 RBDs
    (%t4i-w #x1BC8 (logand *t4i-rx-write* (lognot 7)))
    t))

(defun %t4i-tx-init ()
  "TX init T1..T4: scheduler off, keep-warm page, every queue's TFD ring base."
  (%t4i-prph-w #xA02C10 0)
  (dotimes (i 1024) (%t4u-w (+ (%t4i-kw) (* 4 i)) 0))
  (%t4i-direct-w #x197C (ash (%t4i-pa (%t4i-kw)) -4))
  (dotimes (q 20)
    (%t4i-direct-w (if (< q 16) (+ #x19D0 (* 4 q)) (+ #x1BF0 (* 4 (- q 16))))
                   (ash (%t4i-pa (%t4i-txq q)) -8)))
  (%t4i-prph-set #xA02DA8 #x00040000)
  t)

;;; ---- the firmware ------------------------------------------------------------------------------

(defun %t4i-fw-u32 (o)
  (let ((v *t4i-fw*))
    (logior (aref v o) (ash (aref v (+ o 1)) 8) (ash (aref v (+ o 2)) 16) (ash (aref v (+ o 3)) 24))))

(defparameter *t4i-fw-file* "/firmware/iwlwifi-6000g2a-6.ucode"
  "Where the data volume can have the firmware: Intel's file under its own name (linux-firmware's).")

(defun %t4i-read-firmware-file ()
  "The firmware from the data volume (t420-data.lisp).  T when it is there and its header is right."
  (let ((v (and (fboundp 't4-data-read) (ignore-errors (funcall 't4-data-read *t4i-fw-file*)))))
    (cond ((or (null v) (zerop (length v))) (%t4i-say "firmware: none on the boot card, and no ~A" *t4i-fw-file*) nil)
          ((or (< (length v) 88) (/= (progn (setq *t4i-fw* v) (%t4i-fw-u32 4)) #x0A4C5749))
           (%t4i-say "firmware: ~A is not the 6205's" *t4i-fw-file*) (setq *t4i-fw* nil) nil)
          (t t))))

(defun t4i-read-firmware ()
  "Read the firmware file from the boot disk into *T4I-FW*.  T when its header is right."
  (unless (and *t4i-fw-lba* *t4i-fw-bytes*)
    (return-from t4i-read-firmware (%t4i-read-firmware-file)))
  (let* ((n *t4i-fw-bytes*) (v (make-array n :element-type '(unsigned-byte 8))))
    (loop for done from 0 below n by 32768
          for lba from *t4i-fw-lba* by 64
          ;; only the sectors the file reaches: a 64-sector read past the end of the disk fails
          ;; (the file ends the disk kiln writes)
          do (unless (%t4-disk-read lba (min 64 (ceiling (- n done) 512)))
               (%t4i-say "firmware: disk read at ~D failed" lba)
               (return-from t4i-read-firmware nil))
             (loop for i from 0 below (min 32768 (- n done))
                   do (setf (aref v (+ done i)) (mem-ref (+ #x30000 i) :u8))))
    (setq *t4i-fw* v)
    (let ((magic (%t4i-fw-u32 4)))
      (or (= magic #x0A4C5749)
          (progn (%t4i-say "firmware: bad magic ~8,'0X" magic) (setq *t4i-fw* nil) nil)))))

(defun %t4i-fw-tlvs ()
  "The firmware's TLVs: a list of (type offset length)."
  (let ((p 88) (n (length *t4i-fw*)) (acc nil))
    (loop while (<= (+ p 8) n)
          do (let ((type (logand (%t4i-fw-u32 p) #xFFFF)) (len (%t4i-fw-u32 (+ p 4))))
               (push (list type (+ p 8) len) acc)
               (incf p (+ 8 (logand (+ len 3) (lognot 3))))))
    (nreverse acc)))

(defun %t4i-image (which)
  "WHICH (:init or :runtime): its sections in load order, ((sram-dest file-offset length) ...):
   DATA to #x800000 first, then INST to 0 (spec §4.2)."
  (let* ((tlvs (%t4i-fw-tlvs))
         (inst (assoc (if (eq which :init) 3 1) tlvs))
         (data (assoc (if (eq which :init) 4 2) tlvs)))
    (and inst data
         (list (list #x800000 (second data) (third data))
               (list 0 (second inst) (third inst))))))

(defun %t4i-load-chunk (dst off len)
  "L1..L9: LEN bytes of the file at OFF to card SRAM DST through the service channel."
  (let ((buf (%t4i-fwbuf)) (v *t4i-fw*))
    (dotimes (i len) (setf (mem-ref (+ buf i) :u8) (aref v (+ off i))))
    (let ((pa (%t4i-pa buf)))
      (unless (%t4i-grab) (return-from %t4i-load-chunk nil))
      (%t4i-w #x1E20 0)                          ; L2 pause
      (%t4i-w #x19C8 dst)                        ; L3
      (%t4i-w #x1948 (logand pa #xFFFFFFFF))     ; L4
      (%t4i-w #x194C (logior (ash (logand (ash pa -32) #xF) 28) len))   ; L5
      (%t4i-w #x1E28 #x00101003)                 ; L6
      (%t4i-w #x1E20 #x80100000)                 ; L7 go
      (%t4i-release))
    (cond ((%t4i-poll #x008 #x08000000 #x08000000 5000)
           (%t4i-w #x008 #x08000000) (%t4i-w #x010 #x3) t)
          (t (%t4i-say "firmware chunk to ~6,'0X did not complete (INT ~8,'0X)" dst (%t4i-r #x008))
             nil))))

(defun %t4i-load-image (which)
  (dolist (sec (%t4i-image which) t)
    (destructuring-bind (dst off len) sec
      (loop for o from 0 below len by #x20000
            do (unless (%t4i-load-chunk (+ dst o) (+ off o) (min #x20000 (- len o)))
                 (return-from %t4i-load-image nil))))))

;;; ---- RX ------------------------------------------------------------------------------------------

(defun %t4i-u32 (va) (%t4u-r va))
(defun %t4i-u16 (va) (logior (mem-ref va :u8) (ash (mem-ref (+ va 1) :u8) 8)))

(defun %t4i-rx-packets ()
  "Z3..Z7: every packet the card has closed since the last call: a list of (cmd va len), and the
   RBs handed back."
  (let ((closed (logand (%t4i-u16 (%t4i-rb-stts)) #xFF)) (acc nil))
    ;; the last call's RBs go back now: its caller has copied what it wanted out of them
    (dolist (rbd *t4i-rx-held*)
      (%t4u-w (+ (%t4i-rbd-ring) (* 4 *t4i-rx-write*)) rbd)
      (setq *t4i-rx-write* (logand (1+ *t4i-rx-write*) #xFF)))
    (setq *t4i-rx-held* nil)
    (loop until (= *t4i-rx-read* closed)
          do (let* ((rbd (%t4i-u32 (+ (%t4i-rbd-ring) (* 4 *t4i-rx-read*))))
                    (rb (ash rbd 8)) (off 0))
               (loop while (< (+ off 8) 4096)
                     do (let ((lnf (%t4i-u32 (+ rb off))))
                          (when (= lnf #x55550000) (return))
                          (let ((len (+ (logand lnf #x3FFF) 4)))
                            (when (< len 8) (return))
                            (push (list (mem-ref (+ rb off 4) :u8) (+ rb off) len) acc)
                            (incf off (logand (+ len 63) (lognot 63))))))
               ;; the same RB goes back at the write index at the next call, not now: handed
               ;; back at once, the card could fill it again before the caller copied it out
               (push rbd *t4i-rx-held*)
               (setq *t4i-rx-read* (logand (1+ *t4i-rx-read*) #xFF))))
    (%t4i-w #x1BC8 (logand *t4i-rx-write* (lognot 7)))
    (nreverse acc)))

(defun %t4i-alive (pkt)
  "The REPLY_ALIVE packet PKT ((cmd va len)) as a plist."
  (let ((va (second pkt)))
    (list :major (mem-ref (+ va 9) :u8) :minor (mem-ref (+ va 8) :u8)
          :subtype (mem-ref (+ va 21) :u8)
          :log (%t4i-u32 (+ va 24)) :errlog (%t4i-u32 (+ va 28))
          :valid (= (%t4i-u32 (+ va 36)) 1))))

;;; ---- bring-up ----------------------------------------------------------------------------------

(defun t4i-take ()
  "Find the card and map it.  The plist for *T4I*, or NIL."
  (let ((bdf (%t4i-find)))
    (unless bdf (%t4i-say "no 6205 on the PCI bus") (return-from t4i-take nil))
    (destructuring-bind (bus dev fn) bdf
      ;; a 64-bit BAR may be above 4 GB (OVMF puts it there, and so may a PC's firmware): the x64
      ;; desk maps it (pc-disk.lisp PC-PCI-BAR); elsewhere MMIO is 1:1 and only below 4 GB
      (let* ((lo (modus-int::pci-config-read bus dev fn #x10))
             (hi (if (= (logand lo 6) 4) (modus-int::pci-config-read bus dev fn #x14) 0))
             (phys (logior (ash hi 32) (logand lo (lognot #xF))))
             (base (cond ((zerop phys) nil)
                         ((fboundp 'pc-pci-bar) (funcall 'pc-pci-bar bus dev fn 0 #x2000))
                         ((zerop hi) (modus-int::pc-mmio-map phys #x2000)))))
        (unless base
          (%t4i-say "6205 BAR0 ~X cannot be mapped" phys)
          (return-from t4i-take nil))
        (modus-int::pci-config-write bus dev fn 4 (logior (modus-int::pci-config-read bus dev fn 4) 6))
        (setq *t4i* (list :bdf bdf :phys phys :base base))
        (%t4i-say "6205 at ~X:~X.~X, BAR0 ~X, HW_REV ~X" bus dev fn phys (%t4i-r #x028))
        *t4i*))))

(defun t4i-up (&optional (which :init))
  "Bring the card from cold to the firmware's ALIVE with image WHICH (:init or :runtime).
   The ALIVE plist, or NIL (see *T4I-LOG*)."
  (unless (or *t4i* (t4i-take)) (return-from t4i-up nil))
  (unless (or *t4i-fw* (t4i-read-firmware)) (return-from t4i-up nil))
  (macrolet ((need (form msg) `(unless ,form (%t4i-say "~A failed" ,msg) (return-from t4i-up nil))))
    (%t4i-disable-ints)                                       ; P2
    ;; start_hw H1..H7
    (need (%t4i-prepare) "prepare")
    (need (%t4i-sw-reset) "software reset")
    (need (%t4i-apm-init) "APM init")
    (%t4i-w #x00C #x80)
    (need (logbitp 27 (%t4i-r #x024)) "radio switch (it is off)")
    ;; start_fw F1..F15
    (need (%t4i-prepare) "prepare (start_fw)")
    (%t4i-disable-ints)
    (%t4i-w #x05C #x2) (%t4i-w #x05C #x4)                     ; F6
    (%t4i-w #x008 #xFFFFFFFF)                                 ; F7
    (need (%t4i-apm-init) "APM init (nic_init)")              ; F8.1
    (%t4i-prph-rmw #x300C (lognot #x03000000) 0)              ; F8.2 VMAIN
    (%t4i-rmw #x000 #xF (logand (%t4i-r #x028) #xF))          ; F8.3a
    (%t4i-rmw #x000 #xFC00 #x8400)                            ; F8.3b radio 1-2-0 (typical 6205)
    (%t4i-set #x000 #x300)                                    ; F8.3c
    (%t4i-prph-rmw #x300C (lognot #x00400000) #x00400000)     ; F8.3d
    (need (%t4i-rx-init) "RX init")                           ; F8.4
    (need (%t4i-tx-init) "TX init")                           ; F8.5
    (%t4i-w #x00C #x08000000)                                 ; F9
    (%t4i-w #x05C #x2) (%t4i-w #x05C #x2)                     ; F10
    (need (%t4i-load-image which) "firmware upload")          ; F11
    (%t4i-w #x00C #xBA00008B)                                 ; F12
    (%t4i-w #x020 0)                                          ; F13 the firmware runs
    ;; Z1..Z7
    (need (%t4i-wait (lambda () (logtest (%t4i-r #x008) #x80000008)) 1000) "ALIVE (none came)")
    (let ((int (%t4i-r #x008)))
      (%t4i-w #x008 int) (%t4i-w #x010 #x40030000)
      (let* ((pkts (%t4i-rx-packets))
             (alive (find 1 pkts :key #'first)))
        (need alive "ALIVE (no packet)")
        (let ((a (%t4i-alive alive)))
          (%t4i-say "ALIVE: firmware ~D.~D subtype ~D, ~:[NOT valid~;valid~] (INT was ~8,'0X)"
                    (getf a :major) (getf a :minor) (getf a :subtype) (getf a :valid) int)
          (unless (getf a :valid) (return-from t4i-up nil))
          (%t4i-delay 5)
          (append a (list :scd-base (%t4i-fw-alive))))))))

;;; ---- after ALIVE: the scheduler and host commands ---------------------------------------------

(defvar *t4i-scd* nil "The scheduler's SRAM base, read after ALIVE.")
(defvar *t4i-cmd-write* 0 "The command queue's write index.")
(defvar *t4i-notes* nil "Packets the firmware sent on its own (cmd seq bytes), oldest first.")

(defun %t4i-mem-w (addr words)
  "MEM-W: WORDS to the card's SRAM from ADDR (the write address increments)."
  (when (%t4i-grab)
    (%t4i-w #x410 addr)
    (dolist (v words) (%t4i-w #x418 v))
    (%t4i-release)
    t))
(defun %t4i-mem-r (addr)
  (if (%t4i-grab) (prog1 (progn (%t4i-w #x40C addr) (%t4i-r #x41C)) (%t4i-release)) #x5A5A5A5A))

(defvar *t4i-txq-write* (make-array 20 :initial-element 0) "Each data queue's write index.")

(defun %t4i-txq-enable (q fifo)
  "iwl_trans_pcie_txq_enable for data queue Q on FIFO (not aggregating, chain building)."
  (%t4i-prph-w (+ #xA02D0C (* 4 q)) #x80000)
  (%t4i-prph-rmw #xA02CE8 #xFFFFFFFF (ash 1 q))              ; chain-building queue
  (%t4i-prph-rmw #xA02E48 (lognot (ash 1 q)) 0)
  (setf (aref *t4i-txq-write* q) 0)
  (%t4i-direct-w #x460 (ash q 8))
  (%t4i-prph-w (+ #xA02C68 (* 4 q)) 0)
  (%t4i-mem-w (+ *t4i-scd* #x600 (* 8 q)) (list 0 #x00400040))
  (%t4i-prph-w (+ #xA02D0C (* 4 q)) (logior #x017F0018 fifo)))

(defun %t4i-fw-alive ()
  "iwl_pcie_tx_start after ALIVE (spec §5.4): scheduler context cleared, byte-count tables, the
   command queue on FIFO 7, every FIFO and TX DMA channel on.  Interrupts stay off: we poll."
  (let ((scd (%t4i-prph-r #xA02C00)) (q +t4i-cmdq+))
    (setq *t4i-scd* scd *t4i-cmd-write* 0 *t4i-notes* nil)
    (%t4i-mem-w (+ scd #x600) (make-list 130 :initial-element 0))
    (loop for o from 0 below #x6000 by 4 do (%t4u-w (+ (%t4i-bc) o) 0))
    (%t4i-prph-w #xA02C08 (ash (%t4i-pa (%t4i-bc)) -10))
    (%t4i-prph-w #xA02E44 0)                                   ; chain extension off (WA)
    (%t4i-prph-w (+ #xA02D0C (* 4 q)) #x80000)                 ; queue inactive
    (%t4i-prph-rmw #xA02E48 (lognot (ash 1 q)) 0)              ; not an aggregation queue
    (dotimes (i 32) (%t4u-w (+ (%t4i-txq q) (* 4 i)) 0))
    (%t4i-direct-w #x460 (ash q 8))                            ; write pointer 0
    (%t4i-prph-w (+ #xA02C68 (* 4 q)) 0)                       ; read pointer 0
    (%t4i-mem-w (+ scd #x600 (* 8 q)) (list 0 #x00400040))     ; window 64, frame limit 64
    (%t4i-prph-w (+ #xA02D0C (* 4 q)) #x017F001F)              ; active, FIFO 7
    (%t4i-txq-enable 0 3)                                      ; queue 0 -> the VO FIFO: frames
    (%t4i-prph-w #xA02C10 #xFF)                                ; every FIFO on
    (dotimes (ch 8) (%t4i-direct-w (+ #x1D00 (* #x20 ch)) #x80000008))
    (when (%t4i-grab) (%t4i-set #x1E98 2) (%t4i-release))      ; SCD auto-retry
    (%t4i-prph-rmw #x3010 (lognot #x800) 0)                    ; L1-active allowed again
    scd))

(defvar *t4i-ap* nil "The BSSID the station layer joined, or NIL.")
(defvar *t4i-frame-sink* nil
  "(lambda (frame rssi)) taking every received 802.11 frame (without FCS), or NIL: frames stay
   in the packets returned (T4I-SCAN parses them there).")
(defvar *t4i-last-rssi* nil)
(defvar *t4i-tx-status* nil "The last REPLY_TX responses: (status retries), newest first.")

(defun %t4i-sink-frame (v)
  "A REPLY_RX_MPDU_CMD payload V to the frame sink, when its CRC and overflow bits are good."
  (let ((n (logior (aref v 0) (ash (aref v 1) 8))))
    (when (and (>= (length v) (+ 8 n))
               (= (logand (aref v (+ 4 n)) 3) 3))
      (funcall *t4i-frame-sink* (subseq v 4 (+ 4 n)) *t4i-last-rssi*))))

(defun %t4i-rx-take ()
  "Every packet the card has closed since the last call, copied out: (cmd seq bytes), BYTES the
   payload after the command header.  With *T4I-FRAME-SINK*, received frames go there instead,
   and TX responses are noted in *T4I-TX-STATUS*."
  (let ((out nil))
    (dolist (p (%t4i-rx-packets) (nreverse out))
      (destructuring-bind (cmd va len) p
        (let ((v (make-array (max 0 (- len 8)) :element-type '(unsigned-byte 8))))
          (dotimes (i (length v)) (setf (aref v i) (mem-ref (+ va 8 i) :u8)))
          (cond ((and *t4i-frame-sink* (= cmd #xC0) (>= (length v) 36))
                 (let ((agc (ash (logand (logior (aref v 24) (ash (aref v 25) 8)) #xFE00) -9)))
                   (setq *t4i-last-rssi* (- (max (aref v 28) (aref v 30) (aref v 32)) agc 44))))
                ((and *t4i-frame-sink* (= cmd #xC1)) (%t4i-sink-frame v))
                ((and *t4i-frame-sink* (= cmd #x1C) (>= (length v) 34))
                 (push (list (aref v 32) (aref v 3)) *t4i-tx-status*)
                 (when (> (length *t4i-tx-status*) 16)
                   (setq *t4i-tx-status* (subseq *t4i-tx-status* 0 16))))
                (t (push (list cmd (%t4i-u16 (+ va 6)) v) out))))))))

(defun %t4i-put-bytes (va bytes)
  (let ((i 0)) (map nil (lambda (b) (setf (mem-ref (+ va i) :u8) b) (incf i)) bytes)))

(defun t4i-cmd (id payload &key (wait 500))
  "Send host command ID with PAYLOAD (a byte sequence) on the command queue; with WAIT (ms), the
   reply's payload bytes, or NIL if none came.  Everything else that arrives meanwhile is kept in
   *T4I-NOTES*."
  (let* ((q +t4i-cmdq+) (idx *t4i-cmd-write*) (buf (%t4i-cmdbuf idx))
         (size (+ 4 (length payload))) (seq (logior (ash q 8) idx))
         (tfd (+ (%t4i-txq q) (* 128 idx))))
    (setf (mem-ref buf :u8) id (mem-ref (+ buf 1) :u8) 0
          (mem-ref (+ buf 2) :u8) (logand seq #xFF) (mem-ref (+ buf 3) :u8) (ash seq -8))
    (%t4i-put-bytes (+ buf 4) payload)
    (loop for o from 0 below 128 by 4 do (%t4u-w (+ tfd o) 0))
    (flet ((tb (k pa len)
             (%t4u-w (+ tfd 4 (* 6 k)) pa)
             ;; hi_n_len: address bits 35:32 (0 here) and the length << 4, a 16-bit field after
             ;; the 32-bit address: two bytes, as the TBs are only 2-aligned
             (setf (mem-ref (+ tfd 8 (* 6 k)) :u8) (logand (ash len 4) #xFF)
                   (mem-ref (+ tfd 9 (* 6 k)) :u8) (ash len -4))))
      (tb 0 (%t4i-pa buf) (min size 20))
      (when (> size 20) (tb 1 (%t4i-pa (+ buf 20)) (- size 20)))
      (setf (mem-ref (+ tfd 3) :u8) (if (> size 20) 2 1)))
    (setq *t4i-cmd-write* (logand (1+ idx) #xFF))
    (%t4i-w #x460 (logior *t4i-cmd-write* (ash q 8)))
    (when wait
      ;; the reply is looked for among the notes: while this waits, the desk may take what the card
      ;; closed (the IP stack's own polls, %T4I-PUMP), and the reply with it
      (let ((reply nil))
        (%t4i-wait (lambda ()
                     (setq *t4i-notes* (append *t4i-notes* (%t4i-rx-take))
                           reply (find seq *t4i-notes* :key #'second)))
                   wait)
        (cond (reply (setq *t4i-notes* (remove reply *t4i-notes* :count 1)) (third reply))
              (t (%t4i-say "command ~2,'0X: no reply (INT ~8,'0X)" id (%t4i-r 8)) nil))))))

(defun t4i-notes-take (&optional cmd)
  "Remove and return the kept notifications (with CMD, only those)."
  (setq *t4i-notes* (append *t4i-notes* (%t4i-rx-take)))
  (if cmd
      (let ((hit (remove cmd *t4i-notes* :key #'first :test-not #'eql)))
        (setq *t4i-notes* (remove cmd *t4i-notes* :key #'first))
        hit)
      (prog1 *t4i-notes* (setq *t4i-notes* nil))))

;;; ---- the OTP (iwl6205-scan-spec.md §1) --------------------------------------------------------

(defvar *t4i-otp* nil "The card's OTP image (2 KB), read by T4I-READ-OTP.")

(defun %t4i-otp-u16 (o) (logior (aref *t4i-otp* o) (ash (aref *t4i-otp* (1+ o)) 8)))

(defun t4i-read-otp ()
  "Read the OTP image into *T4I-OTP* (§1.2): the card brought up to its MAC clock first, as
   Linux does before any firmware.  The image, or NIL."
  (unless (or *t4i* (t4i-take)) (return-from t4i-read-otp nil))
  (macrolet ((need (form msg) `(unless ,form (%t4i-say "OTP: ~A" ,msg) (return-from t4i-read-otp nil))))
    (%t4i-disable-ints)
    (need (%t4i-prepare) "prepare failed")
    (need (%t4i-sw-reset) "software reset failed")
    (need (%t4i-apm-init) "APM init failed")
    (need (logtest (%t4i-r #x034) #x10000) "not an OTP part")
    (need (= (logand (%t4i-r #x030) 7) 1) "bad signature")
    (need (dotimes (k 1000 nil)                                   ; the semaphore
            (%t4i-set #x000 #x00200000)
            (when (logtest (%t4i-r #x000) #x00200000) (return t)))
          "no semaphore")
    (%t4i-set #x024 #x4)
    (%t4i-poll #x024 #x1 #x1 25)
    (%t4i-prph-rmw #x300C #xFFFFFFFF #x04000000)                  ; OTP reset pulse
    (%t4i-delay 1)
    (%t4i-prph-rmw #x300C (lognot #x04000000) 0)
    (%t4i-set #x250 #x80000000)
    (%t4i-w #x030 (logand (%t4i-r #x030) (lognot #x180)))
    (%t4i-set #x034 #x00300000)
    (let ((img (make-array 2048 :element-type '(unsigned-byte 8))) (bad 0))
      (loop for a from 0 below 2048 by 2
            do (%t4i-w #x02C (logand (ash a 1) #xFFFC))
               (unless (%t4i-poll #x02C 1 1 5)
                 (%t4i-clr #x000 #x00200000)
                 (need nil (format nil "word ~D timed out" a)))
               (let ((r (%t4i-r #x02C)) (s (%t4i-r #x034)))
                 (when (logtest s #x300000) (incf bad) (%t4i-set #x034 (logand s #x300000)))
                 (setf (aref img a) (logand (ash r -16) #xFF)
                       (aref img (1+ a)) (logand (ash r -24) #xFF))))
      (%t4i-clr #x000 #x00200000)
      (setq *t4i-otp* img)
      (%t4i-say "OTP read: version ~4,'0X, MAC ~{~2,'0X~^:~}~@[, ~D ECC events~]"
                (%t4i-otp-u16 #x88) (coerce (subseq img #x2A #x30) 'list) (and (plusp bad) bad))
      img)))

(defun t4i-otp-info ()
  "What the driver needs from the OTP, as a plist."
  (let* ((cal (* 2 (%t4i-otp-u16 #xCE))) (reg (* 2 (%t4i-otp-u16 #xCC)))
         (radio (%t4i-otp-u16 #x90)))
    (list :mac (subseq *t4i-otp* #x2A #x30)
          :version (%t4i-otp-u16 #x88) :sku (%t4i-otp-u16 #x8A)
          :tx-ant (ldb (byte 4 8) radio) :rx-ant (ldb (byte 4 12) radio)
          :calib-version (aref *t4i-otp* cal)
          :xtal (list (%t4i-otp-u16 (+ cal #x250)) (%t4i-otp-u16 (+ cal #x252)))
          :raw-temp (%t4i-otp-u16 (+ cal #x256))
          :ch24 (loop for c from 1 to 14
                      collect (list c (aref *t4i-otp* (+ reg 8 (* 2 (1- c))))
                                    (aref *t4i-otp* (+ reg 9 (* 2 (1- c)))))))))

;;; ---- calibration and the runtime configuration (iwl6205-scan-spec.md §3, §4) -------------------

(defvar *t4i-calib* nil "Calibration results to replay to the runtime image: byte lists, in order.")

(defun %t4i-le (n v) (loop for i below n collect (ldb (byte 8 (* 8 i)) v)))
(defun %t4i-zeros (n) (make-list n :initial-element 0))

(defun %t4i-calib-cfg (is-enable start send-res flags)
  "CALIBRATION_CFG_CMD's 92 bytes (§3.2)."
  (append (%t4i-le 4 is-enable) (%t4i-le 4 start) (%t4i-le 4 send-res) (%t4i-zeros 28)
          (%t4i-le 4 flags) (%t4i-zeros 48)))

(defun %t4i-wait-note (cmd ms)
  "Collect packets into *T4I-NOTES* until one with CMD arrives (T), or MS pass (NIL)."
  (%t4i-wait (lambda ()
               (setq *t4i-notes* (append *t4i-notes* (%t4i-rx-take)))
               (find cmd *t4i-notes* :key #'first))
             ms))

(defun t4i-calibrate ()
  "The INIT image: XTAL from the OTP, every calibration, results kept in *T4I-CALIB* (with the
   XTAL and temperature-offset entries first).  The number of results, or NIL."
  (unless (or *t4i-otp* (t4i-read-otp)) (return-from t4i-calibrate nil))
  (unless (t4i-up :init) (return-from t4i-calibrate nil))
  (let* ((info (t4i-otp-info))
         (xtal (list 15 0 1 1 (logand (first (getf info :xtal)) #xFF)
                     (logand (second (getf info :xtal)) #xFF) 0 0))
         (temp (append (list 18 0 1 1)
                       (%t4i-le 2 (let ((r (getf info :raw-temp))) (if (zerop r) 2700 r)))
                       (list 0 0)))
         (results nil))
    (t4i-cmd #x5A (%t4i-zeros 68))
    (t4i-cmd #xB0 xtal)
    (t4i-cmd #x65 (%t4i-calib-cfg #x5F #x5F #x5F 1))
    (unless (%t4i-wait-note #x67 2000)
      (%t4i-say "calibration: no CALIBRATION_COMPLETE (~D results)"
                (count #x66 *t4i-notes* :key #'first))
      (return-from t4i-calibrate nil))
    (dolist (p (t4i-notes-take #x66))
      (let* ((b (coerce (third p) 'list)) (old (find (first b) results :key #'first)))
        (if old (setf (car (member old results)) b) (setq results (append results (list b))))))
    (t4i-notes-take)
    (setq *t4i-calib* (append (list xtal temp) results))
    (%t4i-say "calibration: ~D results (op codes ~{~D~^ ~})" (length results) (mapcar #'first results))
    (length results)))

(defun %t4i-rxon (channel &key bssid (aid 0) (filter #x4))
  "RXON on 2.4 GHz CHANNEL (§4.5): 50 bytes.  FILTER: ACCEPT_GRP 0x4, DIS_DECRYPT 0x8 (we do
   CCMP in software), ASSOC 0x20 (with AID), BCON_AWARE 0x40."
  (append (coerce (getf (t4i-otp-info) :mac) 'list) (%t4i-zeros 2)    ; node
          (if bssid (coerce bssid 'list) (%t4i-zeros 6)) (%t4i-zeros 2)
          (%t4i-zeros 8)                                              ; wlap bssid
          (list 3 0) (%t4i-le 2 #x2406) (list #x15 #x0F) (%t4i-le 2 aid)
          (%t4i-le 4 #x8005) (%t4i-le 4 filter) (%t4i-le 2 channel)
          (list #xFF #xFF #xFF 0) (%t4i-zeros 4)))

(defun %t4i-add-sta (id addr)
  "ADD_STA station ID for ADDR, and its link quality: 1 Mbit/s CCK on antenna A (§4.6, §4.7).
   T when added."
  (let ((r (t4i-cmd #x18 (append (%t4i-zeros 4) (coerce addr 'list)
                                 (%t4i-zeros 2) (list id 0) (%t4i-zeros 2) (%t4i-zeros 76)))))
    (t4i-cmd #x4E (append (list id 0 0 0 0 0 1 3) (%t4i-zeros 4) (%t4i-le 2 4000) (list 3 0)
                          (%t4i-zeros 4)
                          (loop repeat 16 append (%t4i-le 4 #x420A))
                          (%t4i-zeros 4)))
    (and r (plusp (length r)) (= (aref r 0) 1))))

(defun %t4i-add-bcast () (%t4i-add-sta 15 #(#xFF #xFF #xFF #xFF #xFF #xFF)))

(defvar *t4i-channel* 1 "The channel the last RXON named.")

(defun t4i-start (&optional (channel 1))
  "Calibrate, then bring the runtime image up to an idle, scannable state on CHANNEL (§4.1's
   minimal set).  T, or NIL (see *T4I-LOG*)."
  (unless (or *t4i-calib* (t4i-calibrate)) (return-from t4i-start nil))
  (unless (t4i-up :runtime) (return-from t4i-start nil))
  (t4i-cmd #x5A (%t4i-zeros 68))
  (dolist (c *t4i-calib*) (t4i-cmd #xB0 c))
  (t4i-cmd #x65 (%t4i-calib-cfg #x5DF 2 0 0))
  (t4i-cmd #x98 (%t4i-le 4 (getf (t4i-otp-info) :tx-ant)))
  (setq *t4i-channel* channel *t4i-txq-write* (make-array 20 :initial-element 0))
  (unless (t4i-cmd #x10 (%t4i-rxon channel :filter #xC)) (return-from t4i-start nil))
  (unless (%t4i-add-bcast) (%t4i-say "broadcast station not added") (return-from t4i-start nil))
  (%t4i-w #x05C 8)
  (t4i-cmd #xA4 (append (%t4i-le 4 95) (%t4i-le 4 0) (%t4i-le 4 114)))
  (t4i-cmd #x77 (append (%t4i-le 2 8) (%t4i-zeros 34)))
  (%t4i-say "runtime ready on channel ~D (~D notes)" channel (length *t4i-notes*))
  t)

;;; ---- scanning (iwl6205-scan-spec.md §5) ---------------------------------------------------------

(defvar *t4i-bss* nil "The last scan's networks: plists (:bssid :ssid :channel :rssi :rsn :privacy).")

(defun %t4i-probe-req (&optional (ssid ""))
  "A probe request (§5.2) for SSID, or for any network: 42 bytes and the name."
  (append (list #x40 0 0 0) (%t4i-zeros 0) (make-list 6 :initial-element #xFF)
          (coerce (getf (t4i-otp-info) :mac) 'list) (make-list 6 :initial-element #xFF)
          (list 0 0) (list 0 (length ssid)) (map 'list #'char-code ssid)
          (list 1 8 #x82 #x84 #x8B #x96 #x0C #x12 #x18 #x24) (list 50 4 #x30 #x48 #x60 #x6C)))

(defun %t4i-scan-cmd (&optional (ssid ""))
  "REPLY_SCAN_CMD's payload for channels 1..13 as the OTP allows them (§5.1, §5.3)."
  (let* ((probe (%t4i-probe-req ssid))
         (chans (loop for (c flags) in (getf (t4i-otp-info) :ch24)
                      when (logbitp 0 flags)
                        collect (append (%t4i-le 4 (if (logtest flags #xA) 1 0)) (%t4i-le 2 c)
                                        (list #x28 110) (%t4i-le 2 33) (%t4i-le 2 120))))
         (len (+ 764 (length probe) (* 12 (length chans))))
         (tx (append (%t4i-le 2 (length probe)) (%t4i-le 2 0) (%t4i-le 4 #x2000) (%t4i-le 4 0)
                     (%t4i-le 4 #x420A) (list 15) (%t4i-zeros 23) (%t4i-le 4 #xFFFFFFFF)
                     (%t4i-zeros 12))))
    (append (%t4i-le 2 len) (list 0 (length chans)) (%t4i-le 2 10) (%t4i-le 2 1) (%t4i-le 2 1)
            (%t4i-le 2 #x01B7) (%t4i-le 4 0) (%t4i-le 4 0) (%t4i-le 4 5) (%t4i-le 4 #x44)
            tx (%t4i-zeros (* 20 34))
            probe (apply #'append chans))))

(defun %t4i-v16 (v o) (logior (aref v o) (ash (aref v (1+ o)) 8)))
(defun %t4i-v32 (v o) (logior (%t4i-v16 v o) (ash (%t4i-v16 v (+ o 2)) 16)))

(defun %t4i-parse-beacon (f rssi)
  "A beacon or probe response F (the 802.11 frame, a byte vector) as a plist, or NIL."
  (when (and (>= (length f) 36) (member (aref f 0) '(#x80 #x50)))
    (let ((ssid "") (chan nil) (rsn nil) (wpa nil) (o 36))
      (loop while (<= (+ o 2) (length f))
            do (let ((id (aref f o)) (n (aref f (1+ o))))
                 (when (> (+ o 2 n) (length f)) (return))
                 (case id
                   (0 (setq ssid (map 'string #'code-char (subseq f (+ o 2) (+ o 2 n)))))
                   (3 (setq chan (aref f (+ o 2))))
                   (48 (setq rsn (subseq f (+ o 2) (+ o 2 n))))
                   (221 (when (and (>= n 4) (equalp (subseq f (+ o 2) (+ o 6)) #(0 #x50 #xF2 1)))
                          (setq wpa t))))
                 (incf o (+ 2 n))))
      (list :bssid (subseq f 16 22) :ssid ssid :channel chan :rssi rssi
            :privacy (logbitp 4 (%t4i-v16 f 34)) :rsn rsn :wpa wpa))))

(defun t4i-scan (&key (ms 6000) ssid)
  "Scan 2.4 GHz, asking for SSID (a hidden network answers only to its name) or for any network.  The
   networks seen (also in *T4I-BSS*), strongest first, or NIL.  With *T4I-FRAME-SINK* the beacons go
   to the sink instead, and the answer is NIL."
  (t4i-notes-take)
  (let ((r (t4i-cmd #x80 (%t4i-scan-cmd (if (and ssid (<= (length ssid) 32)) ssid "")))))
    (unless (and r (>= (length r) 4) (= (%t4i-v32 r 0) 1))
      (%t4i-say "scan refused (~A)" r)
      (return-from t4i-scan nil)))
  (unless (%t4i-wait-note #x84 ms) (%t4i-say "scan: no SCAN_COMPLETE"))
  (let ((rssi nil) (seen nil))
    (dolist (p (t4i-notes-take))
      (let ((v (third p)))
        (case (first p)
          (#xC0 (when (>= (length v) 36)
                  (let ((agc (ash (logand (%t4i-v32 v 24) #xFE00) -9)) (w (%t4i-v32 v 28)))
                    (setq rssi (- (max (logand w #xFF) (logand (ash w -16) #xFF)
                                       (logand (%t4i-v32 v 32) #xFF))
                                  agc 44)))))
          (#xC1 (let ((n (%t4i-v16 v 0)))
                  (when (and (>= (length v) (+ 8 n)) (= (logand (%t4i-v32 v (+ 4 n)) 3) 3))
                    (let ((b (%t4i-parse-beacon (subseq v 4 (+ 4 n)) rssi)))
                      (when b
                        (let ((old (find (getf b :bssid) seen :key (lambda (x) (getf x :bssid))
                                                               :test #'equalp)))
                          (if old
                              (when (and rssi (> rssi (or (getf old :rssi) -999)))
                                (setf (getf old :rssi) rssi))
                              (push b seen)))))))))))
    (setq *t4i-bss* (sort seen #'> :key (lambda (b) (or (getf b :rssi) -999))))
    (unless *t4i-frame-sink* (%t4i-say "scan: ~D networks" (length *t4i-bss*)))
    *t4i-bss*))

;;; ---- frames out, and the station layer's device (net/wifi.lisp) --------------------------------

(defun %t4i-txbuf (i) (+ +t4i-area+ #x58000 (* 2048 (logand i 15))))   ; 16 frame buffers

(defun %t4i-tx-frame (frame &key rate)
  "Send the 802.11 FRAME (no FCS) as REPLY_TX on queue 0 (§6.1): 1 Mbit/s CCK on antenna A, the
   AP's station (0) for a frame to the BSSID we joined, else broadcast (15)."
  (declare (ignore rate))
  (let* ((q 0) (idx (aref *t4i-txq-write* q)) (buf (%t4i-txbuf idx))
         (n (length frame)) (size (+ 4 56 n)) (fc0 (aref frame 0))
         (mgmt (= (ldb (byte 2 2) fc0) 0))
         (group (logtest (aref frame 4) 1))
         (sta (if (and *t4i-ap* (not group) (equalp (subseq frame 4 10) *t4i-ap*)) 0 15))
         (tfd (+ (%t4i-txq q) (* 128 idx))))
    (when (> size 2048) (return-from %t4i-tx-frame nil))
    (let ((tx (append (%t4i-le 2 n) (%t4i-le 2 0)
                      (%t4i-le 4 (logior #x2000 (if group 0 #x8)))     ; SEQ_CTL, ACK if unicast
                      (%t4i-zeros 4)                                    ; scratch
                      (%t4i-le 4 #x420A) (list sta 0 0 0) (%t4i-zeros 16) (%t4i-zeros 4)
                      (%t4i-le 4 #xFFFFFFFF)                            ; life time
                      (%t4i-le 4 (%t4i-pa (+ buf 12))) (list 0)         ; scratch pointer
                      (list 60 15 8)                                    ; RTS / data retries, TID non-QoS
                      (%t4i-le 2 (if mgmt (if (member fc0 '(#x00 #x20)) 3 2) 0)) (%t4i-zeros 2))))
      (setf (mem-ref buf :u8) #x1C (mem-ref (+ buf 1) :u8) 0
            (mem-ref (+ buf 2) :u8) idx (mem-ref (+ buf 3) :u8) q)
      (%t4i-put-bytes (+ buf 4) tx)
      (%t4i-put-bytes (+ buf 60) frame))
    ;; byte count: frame + FCS + delimiter, station in the top bits; duplicated below 64
    (let ((bc (logior (+ n 8) (ash sta 12))) (base (+ (%t4i-bc) (* q 640))))
      (dolist (i (if (< idx 64) (list idx (+ 256 idx)) (list idx)))
        (setf (mem-ref (+ base (* 2 i)) :u8) (logand bc #xFF)
              (mem-ref (+ base (* 2 i) 1) :u8) (ash bc -8))))
    (loop for o from 0 below 128 by 4 do (%t4u-w (+ tfd o) 0))
    (flet ((tb (k pa len)
             (%t4u-w (+ tfd 4 (* 6 k)) pa)
             (setf (mem-ref (+ tfd 8 (* 6 k)) :u8) (logand (ash len 4) #xFF)
                   (mem-ref (+ tfd 9 (* 6 k)) :u8) (ash len -4))))
      (tb 0 (%t4i-pa buf) 20)
      (tb 1 (%t4i-pa (+ buf 20)) (- size 20))
      (setf (mem-ref (+ tfd 3) :u8) 2))
    (setf (aref *t4i-txq-write* q) (logand (1+ idx) #xFF))
    (%t4i-w #x460 (logior (aref *t4i-txq-write* q) (ash q 8)))
    t))

(defun %t4i-tx-power ()
  "REPLY_TX_POWER_DBM_CMD: 15 dBm (§4.10); every RXON clears the table."
  (t4i-cmd #x95 (list 30 #x40 #x7F 0)))

(defun %t4i-tune (channel bssid)
  "An unassociated RXON on CHANNEL with BSSID (or none); the stations again (an unassociated
   RXON clears them): broadcast, and the AP's as station 0."
  (setq *t4i-channel* channel *t4i-ap* (and bssid (coerce bssid '(simple-array (unsigned-byte 8) (*)))))
  (t4i-cmd #x10 (%t4i-rxon channel :bssid bssid :filter (if bssid #x4C #xC)))
  (%t4i-add-bcast)
  (when bssid (%t4i-add-sta 0 bssid))
  (%t4i-tx-power)
  t)

(defun %t4i-assoc-rxon (bss aid)
  "After the association response: RXON_TIMING, then the associated RXON (§6.2 step 4)."
  (let ((bi (or (getf bss :beacon-int) 100)))
    (t4i-cmd #x14 (append (%t4i-zeros 8) (%t4i-le 2 bi) (%t4i-le 2 0) (%t4i-le 4 (* bi 1024))
                          (%t4i-le 2 10) (list 1 0))))
  ;; an associated RXON keeps the station table: adding the broadcast station again here is a
  ;; firmware assertion (error 0x2073, data1 15) -- seen on the real card
  (t4i-cmd #x10 (%t4i-rxon *t4i-channel* :bssid *t4i-ap* :aid aid :filter #x2C))
  (%t4i-tx-power)
  t)

(defun %t4i-pump ()
  "The station layer's poll: frames go to the sink; other notifications are kept (the last 64)."
  (let ((rest (%t4i-rx-take)))
    (when rest
      (setq *t4i-notes* (append *t4i-notes* rest))
      (when (> (length *t4i-notes*) 64) (setq *t4i-notes* (last *t4i-notes* 64))))))

(defvar *t4i-dev* nil "The WIFI-DEV T4I-WIFI-DEV made last: the idle hook drains it.")
(defvar *t4i-net-on* nil "T once T4I-NET-UP has the IP stack on *T4I-DEV*.")

(defun t4i-wifi-dev ()
  "A net/wifi.lisp WIFI-DEV for the 6205 (after T4I-START): frames out through REPLY_TX,
   frames in through the RX ring, scans by the firmware, CCMP in software."
  (let ((dev nil))
    (setq dev (make-wifi-dev
               :mac (getf (t4i-otp-info) :mac) :caps nil
               :tx #'%t4i-tx-frame
               :set-channel (lambda (ch) (%t4i-tune ch nil))
               :set-bssid (lambda (b) (%t4i-tune *t4i-channel* b))
               :set-key (lambda (&rest r) (declare (ignore r)) nil)
               :scan (lambda (ssid) (t4i-scan :ssid ssid) nil)
               :assoc (lambda (bss)
                        (let ((aid (and (funcall '%authenticate dev bss) (funcall '%associate dev bss))))
                          (when aid (%t4i-assoc-rxon bss aid))
                          aid))
               :poll (lambda () (%t4i-yield) (%t4i-pump))))
    (setq *t4i-frame-sink* (lambda (f rssi) (wifi-input dev f :rssi rssi)))
    (setq *t4i-dev* dev)
    (pushnew '%t4i-idle *t4-idle-hooks*)
    dev))

(defun %t4i-idle ()
  "The desk's idle pass (*T4-IDLE-HOOKS*).  The RX ring must be drained even while nothing asks
   for frames: left full for some seconds, the firmware asserts (SW_ERR, error #x22CE), measured
   on the real card.  With the IP stack up, what arrives goes through it (ARP and ping answered);
   without, data frames are dropped rather than queued forever."
  (let ((dev *t4i-dev*))
    (when dev
      (if *t4i-net-on*
          (dotimes (i 16) (when (zerop (modus-int::net-receive)) (return)))
          (progn (wifi-pump dev) (setf (wifi-dev-eth-queue dev) nil))))))

(defvar *t4i-empty-at* 0 "When the last empty poll ended.")
(defun %t4i-nic-receive ()
  "MODUS.NET:NIC-RECEIVE over the WiFi device.  An empty poll right after another waits 1 ms: ip.lisp's
   waits count polls (UDP-RECEIVE 500), sized for a wired NIC's IO-DELAY; over WiFi 500 bare polls were
   ~10 ms and half the DNS answers (1-30 ms away) were missed.  (The desk's idle pass polls once and
   goes on: no wait for it.)"
  (let ((n (wifi-nic-receive)))
    (when (zerop n)
      (when (< (- (get-internal-real-time) *t4i-empty-at*) (floor internal-time-units-per-second 5000))
        (modus-int::%sleep-ms 1))
      (setq *t4i-empty-at* (get-internal-real-time)))
    n))

(defun t4i-net-up (dev &key (total-ms 20000) (window-ms 3000))
  "The desk's IP stack over DEV (joined): MODUS.NET's NIC functions bound to it, our MAC in the
   stack's state block, then DHCP and the gateway's MAC (t420-desk.lisp's %T4-DHCP-ARP).  The
   address (four octets), or NIL."
  (let ((s (modus-int::e1000-state-base)) (mac (wifi-dev-mac dev)))
    (dotimes (i 2048) (setf (mem-ref (+ s (* i 4)) :u32) 0))
    (dotimes (i 6) (setf (mem-ref (+ s 8 i) :u8) (aref mac i)))
    (setq *t4i-net-on* nil)
    (wifi-nic-attach dev (+ +t4i-area+ #x48000))       ; the firmware upload buffer, free now
    (setf (fdefinition 'modus.net:nic-receive) #'%t4i-nic-receive)
    (let ((ip (%t4-dhcp-arp (+ (get-internal-real-time)
                               (* total-ms (floor internal-time-units-per-second 1000)))
                            window-ms)))
      (%t4i-say "IP over WiFi: ~:[no DHCP answer~;~:*~{~D~^.~}~]" ip)
      (setq *t4i-net-on* (and ip t))
      ip)))
