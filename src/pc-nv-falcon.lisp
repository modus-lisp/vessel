;;; pc-nv-falcon.lisp -- the falcons of an Ampere GPU: SEC2 and GSP
;;;
;;; A falcon is a small controller with its own code (IMEM) and data
;;; (DMEM) memories.  A driver resets it, has it fetch an image from
;;; system memory by DMA, tells its boot ROM which signature to check
;;; (heavy-secure images are RSA-3072-signed by NVIDIA; the boot ROM
;;; refuses others), starts it and waits for it to halt.  GA102's
;;; registers, from Nova (nova-core falcon.rs, falcon/hal/ga102.rs) and
;;; nouveau (nvkm/falcon/ga102.c, gm200.c, gp102.c).
;;;
;;; The DMA offset is also the code's tag: a section fetched with
;;; FBOFFS = its offset in the image runs at that virtual address, so
;;; the booter's code lands at IMEM 0 and starts at 256.

;;; Before anything else: the VBIOS's own init (GFW) must have finished, and the card needs a
;;; system-memory page to flush to (the CPU driver programs it, not GSP; without it CE and host
;;; flushes go to physical page 0).  docs gsp-boot-ga102.md 2.1-2.2.
(defun nv-gfw-wait (&optional (ms 4000))
  "T when GFW is done: #x118128 bit 0 (the scratch group readable), then #x118234's low byte
   #xFF."
  (and (%nv-wait (lambda () (logbitp 0 (nv-r #x118128))) ms)
       (%nv-wait (lambda () (= (logand (nv-r #x118234) #xFF) #xFF)) ms)
       t))

(defun nv-sysmem-flush-page ()
  "A DMA page for the card's sysmem flushes, programmed: high bits first."
  (let ((pa (or (getf *nv* :flush-page) (nv-dma-alloc #x1000))))
    (nv-w #x100C40 (logand (ash pa -40) #xFFFFFF))
    (nv-w #x100C10 (logand (ash pa -8) #xFFFFFFFF))
    (setf (getf *nv* :flush-page) pa)))

;;; Ada: a card with an external root of trust shares its EEPROM with it; bit 3 of the first software
;;; scratch register says so, bit 4 asks for the ROM and bit 5 grants it (OpenRM's
;;; kbifPreOsGlobalErotGrantRequest_AD102).
(defun nv-rom-grant (&optional (ms 4000))
  "The card's ROM is ours to read: T, or NIL when the grant never came."
  (let ((v (if (nv-ada-p) (nv-r #x1400) 0)))
    (or (not (logbitp 3 v))
        (logbitp 5 v)
        (progn (nv-w #x1400 (logior v 16))
               (%nv-wait (lambda () (logbitp 5 (nv-r #x1400))) ms)))))

(defun nv-vbios-read (&optional (bytes #x100000))
  "The VBIOS from the card's PROM window (BAR0 #x300000), as octets:
the ROM shadow (PCI config #x50 bit 0, mirrored at BAR0 #x88050) off
while reading, as nouveau's shadowrom.c does.  BYTES defaults to the
whole 1 MB window."
  (unless (nv-rom-grant) (%nv-say "the ROM was not granted; reading it all the same"))
  (let ((v (make-array bytes :element-type '(unsigned-byte 8)))
        (old (nv-r #x88050)))
    (nv-w #x88050 (logand old (lognot 1)))
    (unwind-protect
         (loop for o from 0 below bytes by 4
               do (let ((w (nv-r (+ #x300000 o))))
                    (loop for i below (min 4 (- bytes o))
                          do (setf (aref v (+ o i)) (ldb (byte 8 (* 8 i)) w)))))
      (nv-w #x88050 old))
    v))

(defun %nvfa-base (f)
  (ecase f (:gsp #x110000) (:sec2 #x840000)))

(defun nvfa-r (f off) (nv-r (+ (%nvfa-base f) off)))
(defun nvfa-w (f off v) (nv-w (+ (%nvfa-base f) off) v))
(defun nvfa-mask (f off clear set)
  (nvfa-w f off (logior (logand (nvfa-r f off) (lognot clear)) set)))
;; the second register window, PFALCON2 / PRISCV
(defun nvfa-r2 (f off) (nvfa-r f (+ #x1000 off)))
(defun nvfa-w2 (f off v) (nvfa-w f (+ #x1000 off) v))

(defun %nvfa-scrubbed (f)
  ;; HWCFG2 bit 12: memory scrubbing still running
  (unless (%nv-wait (lambda () (not (logbitp 12 (nvfa-r f #xF4)))) 20)
    (error "nv: ~A memory scrubbing did not finish" f)))

(defun %nvfa-pulse (f)
  ;; RESET_READY (HWCFG2 bit 31) is not always set; wait briefly anyway
  (nvfa-r f #xF4)
  (%nv-wait (lambda () (logbitp 31 (nvfa-r f #xF4))) 1)
  (nvfa-mask f #x3C0 1 1)                 ; FALCON_ENGINE reset
  (%nv-wait (lambda () nil) 1)
  (nvfa-mask f #x3C0 1 0)
  (%nvfa-scrubbed f))

(defun nvfa-reset (f)
  "Reset falcon F, select its falcon core (not RISC-V), wait for its
memories to scrub.  As Nova's Falcon::reset for GA102."
  (%nvfa-pulse f)
  ;; BCR_CTRL: core select bit 4 -> falcon; bit 0 says the switch is done
  (when (logbitp 4 (nvfa-r2 f #x668))
    (nvfa-w2 f #x668 0)
    (unless (%nv-wait (lambda () (logbitp 0 (nvfa-r2 f #x668))) 10)
      (error "nv: ~A did not switch to its falcon core" f)))
  (%nvfa-scrubbed f)
  (nvfa-w f #x84 (nv-r 0))                ; FALCON_RM = PMC_BOOT_0
  f)

(defun %nvfa-dma (f base src len dst cmd)
  "Have F fetch LEN bytes (a multiple of 256) from BASE + SRC into its
memory at DST, 256 at a time.  CMD selects the memory."
  (unless (and (zerop (mod len 256)) (zerop (mod base 256)))
    (error "nv: falcon DMA of ~D bytes from ~X: not 256-aligned" len base))
  (nvfa-w f #x110 (logand (ash base -8) #xFFFFFFFF)) ; DMATRFBASE
  (nvfa-w f #x128 (ash base -40))                    ; DMATRFBASE1
  (loop for pos from 0 below len by 256
        do (nvfa-w f #x114 (+ dst pos))               ; DMATRFMOFFS
           (nvfa-w f #x11C (+ src pos))               ; DMATRFFBOFFS
           (nvfa-w f #x118 (logior cmd (ash 6 8)))    ; DMATRFCMD, 256 bytes
           (unless (%nv-wait (lambda () (logbitp 1 (nvfa-r f #x118))) 2000)
             (error "nv: ~A DMA stuck at ~X" f (+ src pos)))))

(defun nvfa-load (f pa &key imem-ns imem-sec dmem)
  "Load the image at PA into F.  IMEM-NS, IMEM-SEC: (offset size dst)
code sections, fetched with their offset as the tag; DMEM: (offset
size dst), fetched from PA + offset."
  (nvfa-mask f #x624 #x80 #x80)                      ; FBIF_CTL allow_phys_no_ctx
  (nvfa-w f #x10C 0)                                 ; DMACTL
  ;; FBIF_TRANSCFG[0]: coherent sysmem, physical, engine id Bar2Fn0
  (nvfa-mask f #x600 #x10007 #x5)
  (when imem-ns
    (destructuring-bind (off size dst) imem-ns
      (%nvfa-dma f pa off size dst #x10)))
  (when imem-sec
    (destructuring-bind (off size dst) imem-sec
      (%nvfa-dma f pa off size dst (logior #x10 #x4))))
  (when dmem
    (destructuring-bind (off size dst) dmem
      (%nvfa-dma f (+ pa off) 0 size dst 0)))
  f)

(defun nvfa-brom (f pkc-offset engine-mask ucode-id)
  "Tell F's boot ROM where the signature is in DMEM and what it signs."
  (nvfa-w2 f #x210 pkc-offset)                       ; BROM_PARAADDR
  (nvfa-w2 f #x19C engine-mask)                      ; BROM_ENGIDMASK
  (nvfa-w2 f #x198 ucode-id)                         ; BROM_CURR_UCODE_ID
  (nvfa-w2 f #x180 1))                               ; MOD_SEL: RSA-3072

(defun nvfa-start (f boot-addr &optional (mbox0 0) (mbox1 0) (ms 2000))
  "Start F at BOOT-ADDR with the mailboxes set; wait up to MS for it to
halt.  (values mailbox0 mailbox1 halted-p)."
  (nvfa-w f #x104 boot-addr)                         ; BOOTVEC
  (nvfa-w f #x40 mbox0)
  (nvfa-w f #x44 mbox1)
  (if (logbitp 6 (nvfa-r f #x100))                   ; CPUCTL alias_en
      (nvfa-w f #x130 2)
      (nvfa-w f #x100 2))
  (let ((halted (%nv-wait (lambda () (logbitp 4 (nvfa-r f #x100))) ms)))
    (values (nvfa-r f #x40) (nvfa-r f #x44) (and halted t))))

(defun nv-fuse-signature-index (engine-mask ucode-id fuse-ver nsig)
  "Which of an image's NSIG signatures the fuses want: the image was
signed for every fuse version up to FUSE-VER, newest first."
  (unless (<= 1 ucode-id 16) (error "nv: ucode id ~D" ucode-id))
  (let* ((reg (cond ((logbitp 0 engine-mask) #x824140)     ; SEC2
                    ((logbitp 2 engine-mask) #x824100)     ; NVDEC
                    ((logbitp 10 engine-mask) #x8241C0)    ; GSP
                    (t (error "nv: engine mask ~X" engine-mask))))
         (v (logand (nv-r (+ reg (* 4 (- ucode-id 1)))) #xFFFF)))
    (if (zerop v)
        (- nsig 1)
        (let ((fl (integer-length v)))
          (when (> fl fuse-ver)
            (error "nv: fuses at version ~D, image signed to ~D" fl fuse-ver))
          (- fuse-ver fl)))))

(defun nv-gsp-riscv-reset (libos-pa)
  "Reset GSP into its RISC-V core, not started, with the libos argument
list's address in its mailboxes -- before booter_load, which starts it.
OpenRM kernel_falcon_ga102.c and nouveau ga102_gsp_reset (Nova selects
the falcon core here instead: OpenRM's order is the one followed)."
  (%nvfa-pulse :gsp)
  (nvfa-w2 :gsp #x668 #x111)              ; BCR_CTRL: valid, RISC-V, brfetch
  (nvfa-w :gsp #x84 (nv-r 0))
  (nvfa-w :gsp #x40 (logand libos-pa #xFFFFFFFF))
  (nvfa-w :gsp #x44 (ash libos-pa -32))
  (nvfa-r2 :gsp #x668))

(defun nv-gsp-riscv-state ()
  "GSP's RISC-V core: :running, :halted (crashed) or :off, from
RISCV_CPUCTL (bit 7 active, bit 4 halted)."
  (let ((c (nvfa-r2 :gsp #x388)))
    (cond ((logbitp 4 c) :halted) ((logbitp 7 c) :running) (t :off))))

;;; ------------------------------------------------------------------
;;; Running a heavy-secure image (the booter) on SEC2

(defun nv-hs-stage (blob hs sig-index)
  "Copy HS image BLOB's payload into fresh DMA memory and patch in
signature SIG-INDEX: the payload's physical address."
  (let* ((pa (nv-dma-alloc (* 256 (ceiling (getf hs :data-size) 256)) 256))
         (sig (nv-fw-hs-signature hs sig-index)))
    (nv-copy-in pa blob (getf hs :data) (+ (getf hs :data) (getf hs :data-size)))
    (nv-copy-in (+ pa (getf hs :patch-loc)) blob (car sig) (+ (car sig) (cdr sig)))
    pa))

(defun nv-hs-run (f blob &key (mbox0 0) (mbox1 0) (ms 2000))
  "Run heavy-secure image BLOB (a bin file: NV-FW-HS layout) on falcon
F, as Ampere loads it: secure code from app 0, data from the OS data
section, signature chosen by the fuses.  (values mbox0 mbox1 halted)."
  (let* ((hs (nv-fw-hs blob))
         (app (first (getf hs :apps)))
         (idx (nv-fuse-signature-index (getf hs :engine-id) (getf hs :ucode-id)
                                       (getf hs :fuse-ver) (getf hs :num-sig)))
         (pa (nv-hs-stage blob hs idx)))
    (%nv-say "~A: HS image, ~D bytes, signature ~D of ~D, engine ~X ucode ~D"
             f (getf hs :data-size) idx (getf hs :num-sig)
             (getf hs :engine-id) (getf hs :ucode-id))
    (nvfa-reset f)
    (nvfa-load f pa
               :imem-sec (list (getf app :offset) (getf app :size) 0)
               :dmem (list (getf hs :os-data-offset) (getf hs :os-data-size) 0))
    (nvfa-brom f (- (getf hs :patch-loc) (getf hs :os-data-offset))
               (getf hs :engine-id) (getf hs :ucode-id))
    (nvfa-start f (getf app :offset) mbox0 mbox1 ms)))

;;; Ada: the video memory GSP-RM is to live in must have been scrubbed.  The VBIOS usually does it;
;;; #x1180FC bits 31:29 = 3 says it is done, and otherwise NVIDIA's scrubber runs on SEC2, before
;;; the booter (OpenRM's kgspExecuteScrubberIfNeeded_AD102).
(defun nv-scrubbed-p () (>= (ldb (byte 3 29) (nv-r #x1180FC)) 3))

(defun nv-scrub (blob)
  "Run the scrubber, BLOB, when this card needs it: :NOT-NEEDED, :DONE, or an error."
  (cond ((or (not (nv-ada-p)) (nv-scrubbed-p)) :not-needed)
        ((null blob) (error "nv: this card's memory needs scrubbing and there is no MEDIA/SCRUBBER.BIN"))
        (t (multiple-value-bind (m0 m1 halted) (nv-hs-run :sec2 blob)
             (unless (nv-scrubbed-p)
               (error "nv: the scrubber did not finish: mailbox ~X ~X~:[, did not halt~;~]" m0 m1 halted))
             :done))))

;;; ------------------------------------------------------------------
;;; FWSEC, from the VBIOS, on the GSP falcon
;;;
;;; FWSEC does what the driver may not: FRTS (init command #x15) carves
;;; the FRTS region out of the top of VRAM and opens WPR2 around it.
;;; Its DMEM holds an interface table; the DMEM-mapper entry (id 4)
;;; says where FWSEC reads its command and arguments.

(defun nv-fwsec-signature-index (reg-fuse sig-versions)
  "Which FWSEC signature the GSP fuses (REG-FUSE, the fuse register's
value) want, of those whose versions bitmask is SIG-VERSIONS: the
versions present below the fused one, counted (Nova's FwsecFirmware::new,
nouveau's ga102_gsp_fwsec_signature)."
  (let ((bit (ash 1 (integer-length reg-fuse))))
    (when (zerop (logand bit sig-versions))
      (error "nv: no FWSEC signature for fuse version ~D (has ~X)"
             (integer-length reg-fuse) sig-versions))
    (logcount (logand sig-versions (- bit 1)))))

(defun %nvf-put32 (v off x)
  (dotimes (i 4) (setf (aref v (+ off i)) (ldb (byte 8 (* 8 i)) x))))

(defun nv-fwsec-image (rom fw sig-index &key (cmd #x15) frts-addr frts-size)
  "FWSEC's image from ROM (NV-VBIOS-FWSEC's FW), signature SIG-INDEX
patched in and the DMEM-mapper set for CMD (#x15 FRTS: FRTS-ADDR and
FRTS-SIZE in bytes, both 4 KB-aligned).  An octet vector: IMEM, then
DMEM padded to 256."
  (let* ((d (getf fw :desc))
         (imem (getf d :imem-load-size))
         (dmem (getf d :dmem-load-size))
         (v (make-array (+ imem (* 256 (ceiling dmem 256)))
                        :element-type '(unsigned-byte 8) :initial-element 0))
         (u (car (getf fw :ucode)))
         (sig (nth sig-index (getf fw :sigs))))
    (unless sig (error "nv: FWSEC has no signature ~D" sig-index))
    (replace v rom :start2 u :end2 (+ u imem dmem))
    ;; the signature, into DMEM at the PKC data offset
    (replace v rom :start1 (+ imem (getf d :pkc-data-offset))
                   :start2 (car sig) :end2 (+ (car sig) (cdr sig)))
    ;; the interface table: header v1 (ver, header size, entry size, count)
    (let* ((h (+ imem (getf d :interface-offset)))
           (entry (progn
                    (unless (= (aref v h) 1)
                      (error "nv: FWSEC interface table version ~D" (aref v h)))
                    (loop for i below (aref v (+ h 3))
                          for e = (+ h (aref v (+ h 1)) (* i (aref v (+ h 2))))
                          when (= (%nvf-u32 v e) 4) return e))))
      (unless entry (error "nv: FWSEC has no DMEM mapper"))
      (let* ((m (+ imem (%nvf-u32 v (+ entry 4))))   ; the mapper, in DMEM
             (in (+ imem (%nvf-u32 v (+ m 8)))))      ; cmd_in_buffer_offset
        (%nvf-put32 v (+ m 44) cmd)                  ; init_cmd
        ;; read_vbios: version 1, 24 bytes, address 0, size 0, flags 2
        (%nvf-put32 v in 1) (%nvf-put32 v (+ in 4) 24)
        (%nvf-put32 v (+ in 8) 0) (%nvf-put32 v (+ in 12) 0)
        (%nvf-put32 v (+ in 16) 0) (%nvf-put32 v (+ in 20) 2)
        (when (= cmd #x15)
          (unless (and frts-addr frts-size
                       (zerop (mod (logior frts-addr frts-size) 4096)))
            (error "nv: FRTS needs a 4 KB-aligned region"))
          ;; frts_region: version 1, 20 bytes, address and size in 4 KB pages, type FB
          (%nvf-put32 v (+ in 24) 1) (%nvf-put32 v (+ in 28) 20)
          (%nvf-put32 v (+ in 32) (ash frts-addr -12))
          (%nvf-put32 v (+ in 36) (ash frts-size -12))
          (%nvf-put32 v (+ in 40) 2))))
    v))

(defun nv-fwsec-run (rom &key (cmd #x15) frts-addr frts-size (ms 2000))
  "Run FWSEC from ROM (the card's VBIOS, octets) on the GSP falcon.
For FRTS, then check FWSEC's error word and read WPR2's bounds.
(values ok wpr2-lo wpr2-hi error-word)."
  (let* ((fw (nv-vbios-fwsec rom))
         (d (getf fw :desc))
         (idx (nv-fwsec-signature-index
               (logand (nv-r (+ #x8241C0 (* 4 (- (getf d :ucode-id) 1)))) #xFFFF)
               (getf d :signature-versions)))
         (img (nv-fwsec-image rom fw idx :cmd cmd :frts-addr frts-addr :frts-size frts-size))
         (pa (nv-dma-alloc (length img) 256))
         (imem (getf d :imem-load-size)))
    (nv-copy-in pa img)
    (%nv-say "FWSEC: ~D + ~D bytes, signature ~D of ~D, command ~X"
             imem (getf d :dmem-load-size) idx (getf d :signature-count) cmd)
    ;; nouveau tags the code 0 and boots at 0; OpenRM boots at IMEMVirtBase.
    ;; They agree when that is 0 -- say so when it is not.
    (unless (zerop (getf d :imem-virt-base))
      (%nv-say "FWSEC: IMEMVirtBase is ~X, not 0: nouveau's load may be wrong here"
               (getf d :imem-virt-base)))
    (nvfa-reset :gsp)
    (nvfa-load :gsp pa
               :imem-sec (list 0 imem (getf d :imem-phys-base))
               :dmem (list imem (- (length img) imem) (getf d :dmem-phys-base)))
    (nvfa-brom :gsp (getf d :pkc-data-offset) (getf d :engine-id-mask) (getf d :ucode-id))
    (multiple-value-bind (m0 m1 halted) (nvfa-start :gsp 0 0 0 ms)
      (declare (ignore m1))
      (let ((err (ash (nv-r (+ #x1400 (* 4 #xE))) -16)))
        (unless halted (%nv-say "FWSEC did not halt in ~D ms (CPUCTL ~X, mailbox0 ~X)" ms (nvfa-r :gsp #x100) m0))
        (values (and halted (zerop m0) (zerop err))
                (nv-r #x1FA824) (nv-r #x1FA828) err halted)))))
