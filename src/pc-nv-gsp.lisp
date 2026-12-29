;;; pc-nv-gsp.lisp -- talking to GSP-RM 570.144: the libos arguments,
;;; the message queues, the first messages, and the whole boot
;;;
;;; Layouts from nv/docs/gsp-rpc-channel-ce-ga102.md part B (each
;;; checked there against open-gpu-kernel-modules 570.144 and NVIDIA's
;;; gsp_abi_check.c); the order from nv/docs/gsp-boot-ga102.md.
;;;
;;; Shared memory (#x81000 bytes, contiguous):
;;;   +#x00000 page table: 129 page addresses, the region itself included
;;;   +#x01000 cmdq (CPU -> GSP): a header page, then 63 elements of 4 KB
;;;   +#x41000 msgq (GSP -> CPU): the same; GSP writes its header
;;; SWAP_RX: each side's read pointer lives in the header of the queue
;;; it produces -- the CPU's msgq read pointer at cmdq+#x20, GSP's cmdq
;;; read pointer at msgq+#x20.

(defvar *nvgsp* nil "GSP's state: a plist of the DMA areas and queue counters.")


(defun %nvg-w64 (pa v) (%nvg-w32 pa v) (%nvg-w32 (+ pa 4) (ash v -32)))

(defun %nvg-r64 (pa) (logior (%nvg-r32 pa) (ash (%nvg-r32 (+ pa 4)) 32)))

(defun %nvg-id8 (name)
  "A libos region name as its u64: the characters big-endian."
  (let ((id 0)) (loop for c across name do (setq id (logior (ash id 8) (char-code c)))) id))

;;; ------------------------------------------------------------------
;;; The libos argument page, its log buffers, RMARGS, shared memory

(defun %nvg-log-buffer (bytes)
  "A GSP log buffer: u64 0 the put pointer, then each page's address."
  (let ((pa (nv-dma-alloc bytes)))
    (dotimes (i (floor bytes 4096)) (%nvg-w64 (+ pa 8 (* 8 i)) (+ pa (* 4096 i))))
    pa))

(defun nv-gsp-areas ()
  "Make GSP's system-memory areas: the shared queues, RMARGS, the log
buffers and the libos page naming them.  *NVG*."
  (let* ((shm (nv-dma-alloc #x81000))
         (cmdq (+ shm #x1000)) (msgq (+ shm #x41000))
         (rmargs (nv-dma-alloc #x1000))
         (logs (loop for n in '("LOGINIT" "LOGINTR" "LOGRM")
                     collect (cons n (%nvg-log-buffer #x10000))))
         (libos (nv-dma-alloc #x1000)))
    ;; the page table: every page of the region, itself included
    (dotimes (i #x81) (%nvg-w64 (+ shm (* 8 i)) (+ shm (* 4096 i))))
    ;; cmdq's header (msgq's is GSP's to write)
    (loop for (off v) in '((0 0) (4 #x40000) (8 #x1000) (#xC 63)
                           (#x10 0) (#x14 1) (#x18 #x20) (#x1C #x1000) (#x20 0))
          do (%nvg-w32 (+ cmdq off) v))
    ;; GSP_ARGUMENTS_CACHED (570's: #x48 bytes, bDmemStack)
    (%nvg-w64 rmargs shm)
    (%nvg-w32 (+ rmargs 8) #x81)
    (%nvg-w64 (+ rmargs #x10) #x1000)
    (%nvg-w64 (+ rmargs #x18) #x41000)
    (%nvg-w32 (+ rmargs #x30) 1)
    ;; libos: id8, address, size, kind contiguous, loc sysmem
    (loop for (name pa size) in (append (loop for (n . pa) in logs collect (list n pa #x10000))
                                        (list (list "RMARGS" rmargs #x1000)))
          for e from libos by #x20
          do (%nvg-w64 e (%nvg-id8 name))
             (%nvg-w64 (+ e 8) pa)
             (%nvg-w64 (+ e #x10) size)
             (%nvg-w32 (+ e #x18) #x0101))
    (setq *nvgsp* (list :shm shm :cmdq cmdq :msgq msgq :rmargs rmargs :libos libos
                      :logs logs :seq 0 :rpc-seq 1))))

(defun nv-gsp-log-put (&optional (name "LOGINIT"))
  "How far GSP has written into log buffer NAME: its put pointer."
  (%nvg-r64 (cdr (assoc name (getf *nvgsp* :logs) :test #'string=))))

;;; ------------------------------------------------------------------
;;; Elements: #x30 bytes of queue header, #x20 of RPC header, payload

(defun nv-gsp-checksum (v n)
  "The element checksum of the first N bytes of V (checkSum field
zero): the XOR of its u64 words, folded to 32 bits."
  (let ((x 0))
    (loop for o from 0 below n by 8
          do (setq x (logxor x (loop for i below 8
                                     sum (if (< (+ o i) n) (ash (aref v (+ o i)) (* 8 i)) 0)))))
    (logxor (ldb (byte 32 0) x) (ldb (byte 32 32) x))))

(defun nv-gsp-element (fn payload seq &key (rpc-seq 0))
  "The element of RPC FN with PAYLOAD (octets), queue sequence SEQ,
whole pages, zero-padded, checksummed."
  (let* ((len (+ #x20 (length payload)))
         (pages (ceiling (+ #x30 len) 4096))
         (v (make-array (* 4096 pages) :element-type '(unsigned-byte 8) :initial-element 0)))
    (when (> pages 16) (error "nv: RPC ~D of ~D bytes needs continuation records" fn len))
    (%nvf-put32 v #x24 seq)
    (%nvf-put32 v #x28 pages)
    (%nvf-put32 v #x30 #x03000000)
    (%nvf-put32 v #x34 #x43505256)                ; "VRPC"
    (%nvf-put32 v #x38 len)
    (%nvf-put32 v #x3C fn)
    (%nvf-put32 v #x40 #xFFFFFFFF)
    (%nvf-put32 v #x44 #xFFFFFFFF)
    (%nvf-put32 v #x48 rpc-seq)
    (replace v payload :start1 #x50)
    (%nvf-put32 v #x20 (nv-gsp-checksum v (+ #x30 len)))
    v))

(defun nv-gsp-send (fn payload &key sync)
  "Queue RPC FN on the cmdq and ring GSP's doorbell.  SYNC numbers the
RPC (a reply is expected); async ones carry RPC sequence 0."
  (let* ((cmdq (getf *nvgsp* :cmdq)) (msgq (getf *nvgsp* :msgq))
         (rpc-seq (if sync (prog1 (getf *nvgsp* :rpc-seq) (incf (getf *nvgsp* :rpc-seq))) 0))
         (v (nv-gsp-element fn payload (getf *nvgsp* :seq) :rpc-seq rpc-seq))
         (pages (floor (length v) 4096))
         (w (%nvg-r32 (+ cmdq #x10))))
    (unless (%nv-wait (lambda () (>= (mod (+ (%nvg-r32 (+ msgq #x20)) 63 (- w) -1) 63) pages)) 1000)
      (error "nv: GSP's command queue is full"))
    (dotimes (i pages)
      (nv-copy-in (+ cmdq #x1000 (* 4096 (mod (+ w i) 63))) v (* 4096 i) (* 4096 (+ i 1))))
    (incf (getf *nvgsp* :seq))
    (%nvg-w32 (+ cmdq #x10) (mod (+ w pages) 63))
    (nv-w #x110C00 0)                              ; tell GSP
    rpc-seq))

(defun nv-gsp-recv-one ()
  "The next message on the msgq, if any: (fn result payload-octets)."
  (let* ((cmdq (getf *nvgsp* :cmdq)) (msgq (getf *nvgsp* :msgq))
         (r (%nvg-r32 (+ cmdq #x20))) (w (%nvg-r32 (+ msgq #x10))))
    (unless (= r w)
      (let* ((e (+ msgq #x1000 (* 4096 r)))
             (len (%nvg-r32 (+ e #x38)))
             (pages (ceiling (+ #x30 len) 4096))
             (v (make-array (* 4096 pages) :element-type '(unsigned-byte 8))))
        (dotimes (p pages)
          (let ((src (+ msgq #x1000 (* 4096 (mod (+ r p) 63)))))
            (dotimes (i 1024)
              (let ((x (%nvg-r32 (+ src (* 4 i)))) (o (+ (* 4096 p) (* 4 i))))
                (dotimes (b 4) (setf (aref v (+ o b)) (ldb (byte 8 (* 8 b)) x)))))))
        (%nvg-w32 (+ cmdq #x20) (mod (+ r pages) 63))
        (unless (zerop (nv-gsp-checksum v (length v)))
          (%nv-say "GSP message fn ~X: bad checksum" (%nvf-u32 v #x3C)))
        (list (%nvf-u32 v #x3C) (%nvf-u32 v #x40) (subseq v #x50 (+ #x30 len)))))))

;;; ------------------------------------------------------------------
;;; Unsolicited events, and the CPU sequencer's register program

(defun %nvg-start-cpu (f)
  (if (logbitp 6 (nvfa-r f #x100)) (nvfa-w f #x130 2) (nvfa-w f #x100 2)))

(defun %nvg-core-op (op)
  "The sequencer's GSP core operations, as nouveau's r535 run_cpu_sequencer: 5 reset (falcon
disable + enable), 6 start, 7 wait for halt, 8 resume (GSP back into RISC-V; SEC2's booter
started again, which restarts it)."
  (%nv-say "sequencer: core op ~D" op)
  (case op
    (5 (nvfa-mask :gsp #x048 3 0)                 ; disable: interrupts off and cleared
       (nvfa-w :gsp #x014 #xFFFFFFFF)
       (%nvfa-pulse :gsp)
       (nvfa-reset :gsp)                          ; enable: pulse, falcon core, scrub, FALCON_RM
       (nvfa-mask :gsp #x624 #x80 #x80)
       (nvfa-w :gsp #x10C 0))
    (6 (%nvg-start-cpu :gsp))
    (7 (unless (%nv-wait (lambda () (logbitp 4 (nvfa-r :gsp #x100))) 2000)
         (%nv-say "sequencer: GSP did not halt (CPUCTL ~X)" (nvfa-r :gsp #x100))))
    (8 (%nvfa-pulse :gsp)
       (nvfa-mask :gsp #x1668 #x111 #x111)
       (let ((libos (getf *nvgsp* :libos)))
         (nvfa-w :gsp #x40 (logand libos #xFFFFFFFF))
         (nvfa-w :gsp #x44 (ash libos -32)))
       (%nvg-start-cpu :sec2)
       (unless (%nv-wait (lambda () (logbitp 26 (nv-r #x1180F8))) 2000)
         (error "nv: sequencer resume: SEC2 never set 0x1180F8 bit 26 (~X)" (nv-r #x1180F8)))
       (let ((m0 (nvfa-r :sec2 #x40)))
         (unless (zerop m0) (error "nv: sequencer resume: SEC2 mailbox0 ~X" m0)))
       (nvfa-w :gsp #x80 (or (getf *nvgsp* :app-version) 0))
       (unless (logbitp 7 (nvfa-r2 :gsp #x388))
         (error "nv: sequencer resume: GSP's RISC-V is not active (~X)" (nvfa-r2 :gsp #x388))))))

(defun %nvg-sequencer (payload)
  "Run the register part of a RUN_CPU_SEQUENCER program; the CORE_*
opcodes (suspend/resume) are logged, not run."
  (let ((n (%nvf-u32 payload 4)) (i 0) (save (make-array 8 :initial-element 0)))
    (flet ((d (k) (%nvf-u32 payload (+ #x28 (* 4 (+ i k))))))
      (loop while (< i n)
            do (let ((op (d 0)))
                 (case op
                   (0 (nv-w (d 1) (d 2)) (incf i 3))
                   (1 (nv-mask (d 1) (d 2) (d 3)) (incf i 4))     ; (rd & ~mask) | val, as nvkm_mask
                   (2 (let ((a (d 1)) (m (d 2)) (val (d 3)) (us (d 4)))
                        (unless (%nv-wait (lambda () (= (logand (nv-r a) m) val))
                                          (if (zerop us) 4000 (ceiling us 1000)))
                          (%nv-say "sequencer: poll of ~X timed out" a))
                        (incf i 6)))
                   (3 (%nv-wait (lambda () nil) (ceiling (d 1) 1000)) (incf i 2))
                   (4 (setf (aref save (d 2)) (nv-r (d 1))) (incf i 3))
                   ((5 6 7 8) (%nvg-core-op op) (incf i 1))
                   (t (%nv-say "sequencer: unknown op ~D" op) (return))))))
    save))

(defun %nvg-event (fn result payload)
  (case fn
    (#x1002 (%nvg-sequencer payload))
    (#x1006 (%nv-say "GSP error log: Xid ~D chid ~D: ~A" (%nvf-u32 payload 0)
                     (%nvf-u32 payload 8) (%nvf-cstring payload #xC 256)))
    (#x1004 (%nv-say "channel ~D torn down (RC): engine ~X, exception ~D, fault ~X"
                     (%nvf-u32 payload 4) (%nvf-u32 payload 0) (%nvf-u32 payload #x10)
                     (logior (%nvf-u32 payload #x1C) (ash (%nvf-u32 payload #x20) 32))))
    (#x1005 (%nv-say "GPU MMU fault queued"))
    ((#x100C #x100F #x101C #x1020) nil)
    (t (%nv-say "GSP event ~X (result ~X, ~D bytes) dropped" fn result (length payload)))))

(defun nv-gsp-wait (fn &optional (ms 4000))
  "Wait for message FN, handling events meanwhile: its payload, or an
error when GSP fails it or it never comes."
  (let ((end (+ (get-internal-real-time) (ceiling (* ms internal-time-units-per-second) 1000))))
    (loop
      (let ((m (nv-gsp-recv-one)))
        (cond ((null m)
               (when (> (get-internal-real-time) end)
                 (error "nv: no GSP message ~X in ~D ms (LOGINIT at ~D, RISC-V ~A)"
                        fn ms (nv-gsp-log-put) (nv-gsp-riscv-state))))
              ((/= (second m) 0)
               (error "nv: GSP failed message ~X: status ~X" (first m) (second m)))
              ((= (first m) fn) (return (third m)))
              (t (%nvg-event (first m) (second m) (third m))))))))

(defun nv-gsp-drain ()
  "Handle every message waiting on the msgq as an event (RC, MMU faults, error logs): how many."
  (let ((n 0))
    (loop for m = (nv-gsp-recv-one)
          while m
          do (incf n) (%nvg-event (first m) (second m) (third m)))
    n))

(defun nv-gsp-rpc (fn payload &optional (ms 4000))
  "Send RPC FN and wait for its reply: the reply's payload."
  (nv-gsp-send fn payload :sync t)
  (nv-gsp-wait fn ms))

;;; ------------------------------------------------------------------
;;; The first two messages, queued before GSP runs

(defun nv-gsp-system-info ()
  "GspSystemInfo (#x3A0 bytes), with the fields nouveau sets."
  (let ((v (make-array #x3A0 :element-type '(unsigned-byte 8) :initial-element 0)))
    (destructuring-bind (bus dev fn) (getf *nv* :bdf)
      (flet ((put64 (o x) (%nvf-put32 v o x) (%nvf-put32 v (+ o 4) (ash x -32))))
        (put64 #x000 (getf *nv* :bar0))
        (put64 #x008 (or (first (getf *nv* :bar1)) 0))
        (put64 #x010 (or (first (getf *nv* :bar3)) 0))
        (put64 #x020 (logior (ash bus 8) (ash dev 3) fn))
        (put64 #x048 #x7FFFFFFFF000)
        (%nvf-put32 v #x050 #x88000)               ; PCI config mirror in BAR0
        (%nvf-put32 v #x054 #x1000)
        (%nvf-put32 v #x058 (getf *nv* :id))
        (%nvf-put32 v #x05C (modus-int::pci-config-read bus dev fn #x2C))
        (%nvf-put32 v #x060 (logand (modus-int::pci-config-read bus dev fn 8) #xFF))
        (setf (aref v #x380) 1)))                  ; bIsPrimary
    v))

(defun nv-gsp-registry (entries)
  "PACKED_REGISTRY_TABLE of ENTRIES, (name . dword) each."
  (let* ((n (length entries))
         (names-at (+ 8 (* 16 n)))
         (size (+ names-at (loop for (k) in entries sum (+ 1 (length k)))))
         (v (make-array size :element-type '(unsigned-byte 8) :initial-element 0))
         (at names-at))
    (%nvf-put32 v 0 size)
    (%nvf-put32 v 4 n)
    (loop for (k . x) in entries for e from 8 by 16
          do (%nvf-put32 v e at)
             (setf (aref v (+ e 4)) 1)             ; DWORD
             (%nvf-put32 v (+ e 8) x)
             (%nvf-put32 v (+ e 12) 4)
             (loop for c across k for i from at do (setf (aref v i) (char-code c)))
             (setq at (+ at 1 (length k))))
    v))

(defparameter *nv-gsp-registry*
  '(("RMSecBusResetEnable" . 1) ("RMForcePcieConfigSave" . 1) ("RMDevidCheckIgnore" . 1)))

;;; ------------------------------------------------------------------
;;; The boot, end to end

(defun nv-gsp-boot (&key gsp-file bootloader-file booter-file scrubber-file rom (ms 4000))
  "Boot GSP-RM on the card NV-TAKE took.  The three firmware files and
the VBIOS ROM are octet vectors (GSP-FILE also (ADDRESS . SIZE)).  GSP_INIT_DONE's payload, or an error
naming the step that failed."
  (unless *nv* (error "nv: no card (NV-TAKE)"))
  (unless *nv-dma* (nv-dma-arena))
  (unless (nv-gfw-wait) (error "nv: the VBIOS's init (GFW) never finished"))
  (nv-sysmem-flush-page)
  (when (/= 0 (nv-r #x1FA828))
    (error "nv: WPR2 is already up: FRTS runs once per reset -- reset the card first"))
  (let* ((chip (getf *nv* :chipset))
         (gsp (nv-fw-gsp gsp-file chip))
         (img (getf gsp :image)) (sig (getf gsp :signature))
         (bl (nv-fw-riscv-desc bootloader-file))
         (bl-data (nv-fw-data bootloader-file))
         ;; GSP-RM's image, its radix3 map, its signature, the bootloader: sysmem the booter reads
         (img-pa (nv-dma-alloc (cdr img)))
         (r3-pa (nv-dma-alloc (nv-radix3-bytes (cdr img))))
         (sig-pa (nv-dma-alloc (* 256 (ceiling (cdr sig) 256)) 256))
         (bl-pa (nv-dma-alloc (cdr bl-data)))
         (meta-pa (nv-dma-alloc #x1000))
         (layout (nv-fb-layout (ash (nv-r #x1183A4) 20) (nv-r #x625F04)
                               (cdr bl-data) (cdr img))))
    (nv-copy-in img-pa gsp-file (car img) (+ (car img) (cdr img)))
    (nv-radix3 img-pa (cdr img) r3-pa #'%nvg-w64)
    (nv-copy-in sig-pa gsp-file (car sig) (+ (car sig) (cdr sig)))
    (nv-copy-in bl-pa bootloader-file (car bl-data) (+ (car bl-data) (cdr bl-data)))
    (nv-wpr-meta meta-pa layout #'%nvg-w64
                 :radix3 r3-pa :bootloader bl-pa :bootloader-size (cdr bl-data)
                 :code-offset (getf bl :monitor-code-offset)
                 :data-offset (getf bl :monitor-data-offset)
                 :manifest-offset (getf bl :manifest-offset)
                 :signature sig-pa :signature-size (cdr sig))
    (setf (getf *nv* :layout) layout)
    (%nv-say "VRAM ~D MB; WPR2 ~X..~X, GSP heap ~D MB"
             (ash (getf layout :fb-size) -20) (getf layout :wpr2)
             (+ (getf layout :frts) (getf layout :frts-size)) (ash (getf layout :heap-size) -20))
    ;; the queues, and the two messages GSP reads first
    (nv-gsp-areas)
    (nv-gsp-send 72 (nv-gsp-system-info))
    (nv-gsp-send 73 (nv-gsp-registry *nv-gsp-registry*))
    ;; FWSEC-FRTS opens WPR2 around FRTS
    (multiple-value-bind (ok lo hi err halted)
        (nv-fwsec-run rom :frts-addr (getf layout :frts) :frts-size (getf layout :frts-size))
      (%nv-say "FWSEC-FRTS: ~:[FAILED~;ok~], error ~X, WPR2 ~X..~X" ok err lo hi)
      (unless (and ok (/= hi 0))
        (error "nv: FWSEC-FRTS failed (~:[did not halt~;halted~], error ~X, WPR2 hi ~X)" halted err hi)))
    ;; GSP into RISC-V, its mailboxes naming libos; then the booter on SEC2 starts it
    (nv-gsp-riscv-reset (getf *nvgsp* :libos))
    (%nv-say "memory scrubber: ~(~A~)" (nv-scrub scrubber-file))
    (multiple-value-bind (m0 m1 halted)
        (nv-hs-run :sec2 booter-file :mbox0 (logand meta-pa #xFFFFFFFF) :mbox1 (ash meta-pa -32))
      (%nv-say "booter_load: mailbox ~X ~X~:[, did not halt~;~]" m0 m1 halted)
      (unless (and halted (zerop m0)) (error "nv: booter_load failed: mailbox ~X ~X" m0 m1)))
    (nvfa-w :gsp #x80 (getf bl :app-version))
    (setf (getf *nvgsp* :app-version) (getf bl :app-version))
    (setf (getf *nvgsp* :rom) rom)
    (unless (eq (nv-gsp-riscv-state) :running)
      (error "nv: GSP's RISC-V is ~A after the booter" (nv-gsp-riscv-state)))
    (prog1 (nv-gsp-wait #x1001 ms)
      (%nv-say "GSP-RM is up (LOGINIT at ~D)" (nv-gsp-log-put)))))

;;; ------------------------------------------------------------------
;;; Shutdown, as nouveau's tu102_gsp_fini: GSP-RM told the driver is going (UNLOADING_GUEST_DRIVER),
;;; its halt awaited, the falcon reset, FWSEC-SB, then the booter's unload image on SEC2 takes WPR2
;;; down.  A card left this way is quiet when the host resets it (a VM's stop).

(defun nv-gsp-down (&key booter-unload-file (ms 2000))
  "Stop GSP-RM and take WPR2 down.  A plist of what each step saw."
  (unless *nvgsp* (error "nv: GSP-RM is not up"))
  (let ((out '()))
    (flet ((note (k v) (push k out) (push v out) (%nv-say "down: ~(~A~) ~A" k v)))
      ;; 1. UNLOADING_GUEST_DRIVER (47): not a power transition, level 0
      (handler-case (progn (nv-gsp-rpc 47 (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0) ms)
                           (note :unload-rpc "answered"))
        (serious-condition (e) (note :unload-rpc (princ-to-string e))))
      ;; 2. GSP says it is done: mailbox 0 = 0x80000000
      (note :gsp-halt (if (%nv-wait (lambda () (= (nvfa-r :gsp #x40) #x80000000)) ms)
                          "mailbox0 80000000"
                          (format nil "mailbox0 ~X after ~D ms" (nvfa-r :gsp #x40) ms)))
      ;; 3. the falcon reset
      (nvfa-reset :gsp)
      ;; 4. FWSEC-SB (command #x19); its error in 0x1454's low half
      (let ((rom (getf *nvgsp* :rom)))
        (if (null rom)
            (note :fwsec-sb "no ROM kept")
            (multiple-value-bind (ok lo hi err halted) (nv-fwsec-run rom :cmd #x19)
              (declare (ignore ok lo hi err))
              (note :fwsec-sb (format nil "~:[did not halt~;halted~], error ~X" halted
                                      (logand (nv-r #x1454) #xFFFF))))))
      ;; 5. booter_unload on SEC2, mailboxes 0xFF; WPR2 gone after
      (cond ((zerop (nv-r #x1FA828)) (note :booter-unload "WPR2 already down"))
            ((null booter-unload-file) (note :booter-unload "no MEDIA/BOOTERU.BIN"))
            (t (multiple-value-bind (m0 m1 halted) (nv-hs-run :sec2 booter-unload-file :mbox0 #xFF :mbox1 #xFF)
                 (note :booter-unload (format nil "mailbox ~X ~X~:[, did not halt~;~]; WPR2 hi ~X"
                                              m0 m1 halted (nv-r #x1FA828))))))
      (setq *nvgsp* nil)
      (nreverse out))))
