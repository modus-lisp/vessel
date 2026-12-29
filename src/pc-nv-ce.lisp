;;; pc-nv-ce.lisp -- after GSP-RM is up: RM objects, a VA space, a channel, the copy engine
;;;
;;; In GSP mode the CPU owns VRAM allocation, the GPU page tables, instance blocks and USERD;
;;; GSP-RM is told physical addresses.  So the RM objects are only a client, a device, a
;;; subdevice, an externally owned VA space, a GPFIFO channel and a copy object, and the work
;;; itself (GPFIFO entries, pushbuffers, the doorbell) never goes through GSP.  Layouts and
;;; steps: nv/docs/gsp-rpc-channel-ce-ga102.md Part A, checked against
;;; open-gpu-kernel-modules 570.144 and nouveau's rm/r535 + r570.

(defun %nvc-octets (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 0))
(defun %nvc-put64 (v o x) (%nvf-put32 v o (logand x #xFFFFFFFF)) (%nvf-put32 v (+ o 4) (ash x -32)))

(defparameter *nv-status-names*
  '((#x03 . "BUSY_RETRY") (#x17 . "IN_USE") (#x1A . "INSUFFICIENT_RESOURCES")
    (#x1B . "INSUFFICIENT_PERMISSIONS") (#x1F . "INVALID_ARGUMENT") (#x22 . "INVALID_CLASS")
    (#x29 . "INVALID_FLAGS") (#x33 . "INVALID_OBJECT_HANDLE") (#x36 . "INVALID_OBJECT_PARENT")
    (#x3A . "INVALID_PARAM_STRUCT") (#x40 . "INVALID_STATE") (#x56 . "NOT_SUPPORTED")
    (#x57 . "OBJECT_NOT_FOUND")))

(defun nv-status-name (s)
  (or (cdr (assoc s *nv-status-names*)) (format nil "status ~X" s)))

;;; ------------------------------------------------------------------
;;; GSP's static configuration: where VRAM is ours

(defun nv-gsp-static-info ()
  "GET_GSP_STATIC_INFO (RPC 65): the FB regions, the internal handles, the BAR PDE bases."
  (let* ((p (nv-gsp-rpc 65 (%nvc-octets #x678)))
         (n (%nvf-u32 p #x158))
         (regions (loop for i below (min n 16)
                        for e = (+ #x160 (* i #x30))
                        collect (list :base (%nvf-u64 p e) :limit (%nvf-u64 p (+ e 8))
                                      :reserved (%nvf-u64 p (+ e #x10))
                                      :compressed (aref p (+ e #x1C)) :iso (aref p (+ e #x1D))
                                      :protected (aref p (+ e #x1E))))))
    (list :regions regions
          :internal (list (%nvf-u32 p #x640) (%nvf-u32 p #x644) (%nvf-u32 p #x648))
          :bar1-pde (%nvf-u64 p #x600) :bar2-pde (%nvf-u64 p #x608))))

(defun nv-vram-usable (static)
  "The FB regions nouveau would use (rm/r535/gsp.c): not reserved or protected, compressible, ISO."
  (remove-if-not (lambda (r) (and (zerop (getf r :reserved)) (zerop (getf r :protected))
                                  (plusp (getf r :compressed)) (plusp (getf r :iso))))
                 (getf static :regions)))

;;; ------------------------------------------------------------------
;;; VRAM: a top-down bump heap (the scanout sits at the bottom), reached through PRAMIN

(defun nv-vram-r64 (pa) (logior (nv-vram-r32 pa) (ash (nv-vram-r32 (+ pa 4)) 32)))

;;; ------------------------------------------------------------------
;;; RM objects over RPC

(defun nv-rm-alloc (client parent object class params)
  "GSP_RM_ALLOC (RPC 103) of OBJECT of CLASS under PARENT with PARAMS (octets): the params RM
returns, or an error naming RM's status."
  (let ((v (%nvc-octets (+ #x20 (length params)))))
    (%nvf-put32 v 0 client) (%nvf-put32 v 4 parent) (%nvf-put32 v 8 object)
    (%nvf-put32 v #xC class) (%nvf-put32 v #x14 (length params))
    (replace v params :start1 #x20)
    (let* ((r (nv-gsp-rpc 103 v)) (status (%nvf-u32 r #x10)))
      (unless (zerop status)
        (error "nv: RM_ALLOC of ~X (class ~X): ~A" object class (nv-status-name status)))
      (%nv-say "RM object ~X of class ~X" object class)
      (subseq r #x20))))

(defvar *nv-card-name* nil)
(defparameter *nv-card-names*
  '((#x0FC1 . "GeForce GT 640") (#x0FC2 . "GeForce GT 630") (#x0FC6 . "GeForce GTX 650") (#x0FC8 . "GeForce GT 740")
    (#x1180 . "GeForce GTX 680") (#x1183 . "GeForce GTX 660 Ti") (#x1184 . "GeForce GTX 770") (#x1187 . "GeForce GTX 760")
    (#x1188 . "GeForce GTX 690") (#x1189 . "GeForce GTX 670")
    (#x11C0 . "GeForce GTX 660") (#x11C2 . "GeForce GTX 650 Ti Boost") (#x11C4 . "GeForce GTX 645") (#x11C6 . "GeForce GTX 650 Ti"))
  "Kepler cards by their PCI device: nothing in them says the name.")
(defun nv-card-name ()
  "What the card calls itself (\"NVIDIA GeForce RTX 4060\"), asked once; by its number where there is no RM to ask
(Kepler) or RM will not say."
  (or *nv-card-name*
      (setq *nv-card-name*
            (or (let ((internal (getf (getf *nvc* :static) :internal)))
                  (when internal
                    (handler-case (let ((r (nv-rm-control (first internal) (third internal) #x20800110 (%nvc-params #x84))))
                                    (map 'string #'code-char (subseq r 4 (position 0 r :start 4))))
                      (error (c) (%nv-say "the card's name: ~A" c) nil))))
                (let* ((device (ldb (byte 16 16) (nv-r #x88000))) (name (cdr (assoc device *nv-card-names*)))) ; its PCI configuration
                  (if name (concatenate 'string "NVIDIA " name) (format nil "NVIDIA ~4,'0X" device)))))))

(defun nv-rm-control (client object cmd params)
  "GSP_RM_CONTROL (RPC 76) CMD on OBJECT: the params RM returns."
  (let ((v (%nvc-octets (+ #x18 (length params)))))
    (%nvf-put32 v 0 client) (%nvf-put32 v 4 object) (%nvf-put32 v 8 cmd)
    (%nvf-put32 v #x10 (length params))
    (replace v params :start1 #x18)
    ;; a reply that comes after its caller gave up waiting is not this one's
    (let* ((r (loop for r = (nv-gsp-rpc 76 v 10000) then (nv-gsp-wait 76)
                    until (loop for o from 0 below 12 always (= (aref r o) (aref v o)))
                    do (%nv-say "a late answer to RM_CONTROL ~X, dropped" (%nvf-u32 r 8))
                    finally (return r)))
           (status (%nvf-u32 r #xC)))
      (unless (zerop status)
        (error "nv: RM_CONTROL ~X on ~X: ~A" cmd object (nv-status-name status)))
      (subseq r #x18))))

(defun nv-rm-free (client object)
  "RPC FREE of OBJECT."
  (let ((v (%nvc-octets #x10)))
    (%nvf-put32 v 0 client) (%nvf-put32 v 8 object)
    (let ((status (%nvf-u32 (nv-gsp-rpc 10 v) #xC)))
      (unless (zerop status) (%nv-say "RM free of ~X: ~A" object (nv-status-name status)))
      status)))

(defun %nvc-params (size &rest fields)
  "SIZE zero octets with FIELDS, (offset value [bytes]) each, little-endian."
  (let ((v (%nvc-octets size)))
    (dolist (f fields v)
      (destructuring-bind (o x &optional (n 4)) f
        (dotimes (i n) (setf (aref v (+ o i)) (ldb (byte 8 (* 8 i)) x)))))))

;;; ------------------------------------------------------------------
;;; The copy engines GSP-RM knows

(defun nv-device-info (client subdevice)
  "NV2080_CTRL_CMD_FIFO_GET_DEVICE_INFO_TABLE, every page: (:type :runlist :name) per engine."
  (let ((out '()) (base 0))
    (loop
      (let* ((p (nv-rm-control client subdevice #x20801112 (%nvc-params #xC8C (list 0 base))))
             (n (%nvf-u32 p 4)))
        (dotimes (i (min n 32))
          (let ((e (+ #xC (* i #x64))))
            (push (list :type (%nvf-u32 p (+ e 8)) :runlist (%nvf-u32 p (+ e 12))
                        :name (%nvf-cstring p (+ e #x54) 16))
                  out)))
        (incf base n)
        (when (or (zerop (aref p 8)) (zerop n)) (return))))
    (nreverse out)))

(defun nv-rm-engine->nv2080 (type)
  "RM's internal engine type (COPYn = #x09+n) as the public NV2080_ENGINE_TYPE (COPY10+ = #x34+)."
  (let ((n (- type #x09)))
    (if (< n 10) type (+ #x34 (- n 10)))))

(defun nv-pick-ce (engines)
  "An async copy engine: a COPYn on a runlist GR0 does not use.  (nv2080-type runlist name)."
  (let* ((gr (find 1 engines :key (lambda (e) (getf e :type))))
         (gr-runlist (and gr (getf gr :runlist)))
         (ce (find-if (lambda (e) (and (<= #x09 (getf e :type) #x1C)
                                       (not (eql (getf e :runlist) gr-runlist))))
                      engines)))
    (when ce (list (nv-rm-engine->nv2080 (getf ce :type)) (getf ce :runlist) (getf ce :name)))))

;;; ------------------------------------------------------------------
;;; The VA space: GMMU v2, 4 KB pages, one page table covering 2 MB at +VA

(defun %nv-pde (pa) (logior (ash pa -4) 2))               ; vidmem, not volatile
(defun %nv-pte-vid (pa) (logior (ash pa -4) 1))           ; valid, aperture 0 = vidmem
(defun %nv-pte-sys (pa) (logior (ash pa -4) #xD))         ; valid, aperture 2 = coherent sysmem, volatile

(defun nv-vas-tables ()
  "PD3 -> PD2 -> PD1[128] -> PD0[0].hi -> one 4K PT, in VRAM: (pd3 pd0 pt pd1).  The rest of PD0's
256 entries (2 MB each) get their tables from NV-VAS-MAP as it needs them."
  (let ((pd3 (nv-vram-alloc #x1000)) (pd2 (nv-vram-alloc #x1000)) (pd1 (nv-vram-alloc #x1000))
        (pd0 (nv-vram-alloc #x1000)) (pt (nv-vram-alloc #x1000)) (va +nv-va+))
    (nv-vram-w64 (+ pd3 (* 8 (ldb (byte 2 47) va))) (%nv-pde pd2))
    (nv-vram-w64 (+ pd2 (* 8 (ldb (byte 9 38) va))) (%nv-pde pd1))
    (nv-vram-w64 (+ pd1 (* 8 (ldb (byte 9 29) va))) (%nv-pde pd0))
    (nv-vram-w64 (+ pd0 (* 16 (ldb (byte 8 21) va)) 8) (%nv-pde pt))   ; the 4K half of a dual PDE
    (list pd3 pd0 pt pd1)))

(defun %nv-vas-pd0 (i)
  "Where PD0's entry I is (VA +NV-VA+ + I * 2 MB), its table made when it is first wanted: each is 256 entries, 512 MB."
  (multiple-value-bind (k i) (floor i 256)
    (let ((table (if (zerop k) (getf *nvc* :pd0) (cdr (assoc k (getf *nvc* :pd0s))))))
      (unless table
        (when (>= k 64) (error "nv: past the 32 GB address space"))
        (setq table (nv-vram-alloc #x1000))
        (nv-vram-w64 (+ (getf *nvc* :pd1) (* 8 (+ k (ldb (byte 9 29) +nv-va+)))) (%nv-pde table))
        (push (cons k table) (getf *nvc* :pd0s)))
      (+ table (* 16 i)))))

(defun %nv-vas-pt (i)
  "The 4K page table of PD0 entry I, made when it is first wanted."
  (let ((pts (getf *nvc* :pts)))
    (or (aref pts i)
        (let ((pt (nv-vram-alloc #x1000)))                 ; zeroed: no page valid
          (nv-vram-w64 (+ (%nv-vas-pd0 i) 8) (%nv-pde pt))
          (setf (aref pts i) pt)))))

(defun nv-mmu-invalidate ()
  "Have the GPU's MMU drop what it cached of the VA space's tables: NV_VIRTUAL_FUNCTION_PRIV_
MMU_INVALIDATE (BAR0 0xB830A0 PDB, 0xB830A4 its upper bits, 0xB830B0 the trigger), every VA,
every level, as nouveau's tu102_vmm_flush.  T when it finished."
  (let ((pdb (getf *nvc* :pd3)))
    (nv-w #xB830A0 (ash pdb -8))                ; ADDR 31:4 = PDB >> 12; aperture 0, VRAM
    (nv-w #xB830A4 (ash pdb -40))
    (nv-w #xB830B0 (logior (ash 1 31) 1))       ; TRIGGER, ALL_VA, CACHE_LEVEL_ALL
    (or (%nv-wait (lambda () (not (logbitp 31 (nv-r #xB830B0)))) 2000)
        (progn (%nv-say "MMU invalidate did not finish (~8,'0X)" (nv-r #xB830B0)) nil))))

(defun nvr-vas-map (offset pa bytes sysmem &optional (bits 0))
  "Map BYTES at PA (VRAM, or system memory when SYSMEM) at +VA+OFFSET: 4K pages, so a system
memory buffer need only be contiguous a page at a time.  Once the channel runs, its MMU may hold
the old entries: they are invalidated after.  BITS: more of each entry's (#x20 only for the engines' own use, #x40 read-only)."
  (loop for o from 0 below bytes by #x1000
        for va = (+ offset o)
        do (nv-vram-w64 (+ (%nv-vas-pt (ash va -21)) (* 8 (logand (ash va -12) 511)))
                        (logior bits (if sysmem (%nv-pte-sys (+ pa o)) (%nv-pte-vid (+ pa o))))))
  (when (getf *nvc* :ce) (nv-mmu-invalidate))
  (+ +nv-va+ offset))

(defun nvr-vas-alloc (bytes &key sysmem (align #x1000))
  "BYTES of fresh memory (VRAM, not zeroed, or the DMA arena when SYSMEM) mapped at the next
free VA: (pa va)."
  (let* ((pa (if sysmem (nv-dma-alloc bytes align) (nv-vram-alloc bytes align nil)))
         (off (* #x10000 (ceiling (getf *nvc* :va-next) #x10000))) (line (ash (+ +nv-va+ off) -32)))
    ;; not across a multiple of 4 GB: a program adds to the lower half of an address only
    (unless (= line (ash (+ +nv-va+ off bytes -1) -32)) (setq off (- (ash (+ line 1) 32) +nv-va+)))
    (setf (getf *nvc* :va-next) (+ off bytes))
    (list pa (nvr-vas-map off pa bytes sysmem))))

;;; ------------------------------------------------------------------
;;; Bring-up: objects, VA space, channel, CE

(defun nv-ce-up (&key (chid 1) (gpfifo-entries 1024))
  "After NV-GSP-BOOT: the RM objects, a VA space with the test buffers mapped, a channel on an
async copy engine with its CE object.  *NVC*."
  (let* ((static (nv-gsp-static-info))
         (usable (nv-vram-usable static))
         (top (first (last usable)))
         (client #xC1D00001) (device #xDE1D0000) (subdevice #x5D1D0000)
         (vas #x90F10000) (channel (logior #xF1F00000 chid)) (copy #xC7B50000))
    (unless top (error "nv: GSP reports no usable VRAM: ~S" (getf static :regions)))
    (setq *nvc* (list :rm t :static static :window nil :client client
                      :vram-top (+ (getf top :limit) 1)
                      :vram-floor (max (getf top :base) (+ (getf top :base) #x4000000))))
    (%nv-say "VRAM heap ~X..~X (~D regions usable)" (getf *nvc* :vram-floor) (getf *nvc* :vram-top)
             (length usable))
    ;; client, device, subdevice
    (nv-rm-alloc client client client 0
                 (%nvc-params #x78 (list 0 client) (list 4 #xFFFFFFFF)))
    (nv-rm-alloc client client device #x80 (%nvc-params #x38 (list 4 client)))
    (nv-rm-alloc client device subdevice #x2080 (%nvc-params 4))
    ;; the copy engine and its method buffer size
    (let* ((engines (nv-device-info client subdevice))
           (ce (or (nv-pick-ce engines) (error "nv: no async copy engine in ~S" engines)))
           (mthd-size (%nvf-u32 (nv-rm-control client subdevice #x20802A08 (%nvc-params 4)) 0)))
      (%nv-say "copy engine ~A: NV2080 type ~X, runlist ~D; method buffer ~D bytes"
               (third ce) (first ce) (second ce) mthd-size)
      ;; VA space, page tables, buffers
      (nv-rm-alloc client device vas #x90F1 (%nvc-params #x30 (list 4 8)))   ; IS_EXTERNALLY_OWNED
      (destructuring-bind (pd3 pd0 pt pd1) (nv-vas-tables)
        (setf (getf *nvc* :pd3) pd3 (getf *nvc* :pd0) pd0 (getf *nvc* :pt) pt (getf *nvc* :pd1) pd1
              (getf *nvc* :pts) (let ((v (make-array 16384 :initial-element nil))) (setf (aref v 0) pt) v)
              (getf *nvc* :va-next) #x200000)
        (let* ((pb (nv-dma-alloc #x10000)) (gpfifo (nv-dma-alloc (* 8 gpfifo-entries)))
               (sem (nv-dma-alloc #x1000)) (a (nv-vram-alloc #x40000)) (b (nv-vram-alloc #x40000))
               (rb (nv-dma-alloc #x40000))
               (inst (nv-vram-alloc #x1000)) (userd (nv-vram-alloc #x1000))
               (mthd (nv-dma-alloc (max #x1000 (* #x1000 (ceiling mthd-size #x1000))))))
          (setf (getf *nvc* :pb) (list pb (nvr-vas-map 0 pb #x10000 t))
                (getf *nvc* :gpfifo) (list gpfifo (nvr-vas-map #x10000 gpfifo (* 8 gpfifo-entries) t)
                                           gpfifo-entries)
                (getf *nvc* :sem) (list sem (nvr-vas-map #x12000 sem #x1000 t))
                (getf *nvc* :a) (list a (nvr-vas-map #x40000 a #x40000 nil))
                (getf *nvc* :b) (list b (nvr-vas-map #x80000 b #x40000 nil))
                (getf *nvc* :rb) (list rb (nvr-vas-map #xC0000 rb #x40000 t))
                (getf *nvc* :inst) inst (getf *nvc* :userd) userd (getf *nvc* :put) 0)
          (nv-rm-control client device #x00801813
                         (%nvc-params #x20 (list 0 pd3 8) (list 8 4) (list #x10 vas)))
          ;; the PDB in the instance block, as nouveau writes it (GSP-RM writes it too)
          (nv-vram-w64 (+ inst #x200) (logior pd3 (ash 1 10) (ash 1 11)))
          (nv-vram-w64 (+ inst #x208) (- (ash 1 49) 1))
          (nv-vram-w32 (+ inst #x298) 1)
          (nv-vram-w64 (+ inst #x2A0) (logior pd3 (ash 1 10) (ash 1 11)))
          (loop for i from 1 below 64 do (nv-vram-w64 (+ inst #x2A0 (* i #x10)) #x100000001))
          ;; the channel
          (nv-rm-alloc client device channel #xC56F
                       (%nvc-params #x170
                                    (list #x008 (second (getf *nvc* :gpfifo)) 8)
                                    (list #x010 gpfifo-entries)
                                    (list #x014 (logior (ash 1 5) (ash (logand chid 7) 8)
                                                        (ash (ash chid -3) 12) (ash 1 21)))
                                    (list #x01C vas)
                                    (list #x080 (first ce))
                                    (list #x090 inst 8) (list #x098 #x1000 8) (list #x0A0 2) (list #x0A4 1)
                                    (list #x0A8 userd 8) (list #x0B0 #x200 8) (list #x0B8 2) (list #x0BC 1)
                                    (list #x0C0 inst 8) (list #x0C8 #x200 8) (list #x0D0 2) (list #x0D4 1)
                                    (list #x0D8 mthd 8) (list #x0E0 mthd-size 8)
                                    (list #x0E8 1) (list #x0EC 0)
                                    (list #x0F4 #x15)))
          (nv-rm-control client channel #xA06F0104 (%nvc-params 4 (list 0 (first ce))))
          (nv-rm-control client channel #xA06F0103 (%nvc-params 2 (list 0 1 1)))
          (nv-rm-alloc client channel copy #xC7B5 (%nvc-params 8 (list 0 1) (list 4 (first ce))))
          (setf (getf *nvc* :ce) ce (getf *nvc* :chid) chid
                (getf *nvc* :handles) (list copy channel vas subdevice device client)
                (getf *nvc* :token) (logior (ash (second ce) 16) chid))
          (%nv-say "channel ~D up on ~A: doorbell token ~X" chid (third ce) (getf *nvc* :token))
          *nvc*)))))

;;; ------------------------------------------------------------------
;;; Pushbuffers, the GPFIFO, the doorbell

(defun nvr-ce-kick (words)
  "Put WORDS (dwords) in the pushbuffer, a GPFIFO entry for them, GPPut in USERD, ring the
doorbell.  The entry's index."
  (destructuring-bind (pb pb-va) (getf *nvc* :pb)
    (destructuring-bind (gp gp-va n) (getf *nvc* :gpfifo)
      (declare (ignore gp-va))
      (when (> (length words) #x4000) (error "nv: ~D dwords is past the 64 KB pushbuffer" (length words)))
      ;; the pushbuffer is a ring: past its end, wait until the GPU is done with all of it
      (let ((off (or (getf *nvc* :pb-off) 0)) (put (getf *nvc* :put)))
        (when (> (+ off (* 4 (length words))) #x10000)
          (nvr-ce-sync)
          (setq off 0))
        (when (= (mod (+ put 1) n) (nv-vram-r32 (+ (getf *nvc* :userd) #x88)))   ; GPFIFO full
          (nvr-ce-sync))
        (loop for w in words for o from off by 4 do (%nvg-w32 (+ pb o) w))
        (setf (getf *nvc* :pb-off) (+ off (* 4 (length words))))
        (%nvg-w32 (+ gp (* 8 put)) (logand (+ pb-va off) #xFFFFFFFF))
        (%nvg-w32 (+ gp (* 8 put) 4) (logior (logand (ash (+ pb-va off) -32) #xFF) (ash (length words) 10)))
        (setf (getf *nvc* :put) (mod (+ put 1) n))
        (setf (getf *nvc* :window) nil)
        (nv-vram-w32 (+ (getf *nvc* :userd) #x8C) (getf *nvc* :put))
        (nv-vram-r32 (+ (getf *nvc* :userd) #x8C))    ; flush the posted write
        (nv-w #xBB0090 (getf *nvc* :token))
        put))))

(defun nv-ce-test (&key (pattern #xDEADBEEF) (bytes #x10000) (ms 2000))
  "Fill buffer A (VRAM) with PATTERN, copy it to the readback buffer (system memory), fence.
A plist: the three semaphores seen, GPGet, and whether the readback holds PATTERN."
  (let* ((a (second (getf *nvc* :a))) (rb (second (getf *nvc* :rb)))
         (sem (first (getf *nvc* :sem))) (sem-va (second (getf *nvc* :sem)))
         (hi (lambda (x) (logand (ash x -32) #x1FFFF))) (lo (lambda (x) (logand x #xFFFFFFFF))))
    (dotimes (i 3) (%nvg-w32 (+ sem (* 4 i)) 0))
    (dotimes (i 4) (%nvg-w32 (+ (first (getf *nvc* :rb)) (* 4 i)) 0))
    (nvr-ce-kick
     (append (nv-mthd 4 #x000 #xC7B5)
             ;; fill A
             (nv-mthd 4 #x700 pattern 0 #x00030004)
             (nv-mthd 4 #x408 (funcall hi a) (funcall lo a))
             (nv-mthd 4 #x418 (floor bytes 4))
             (nv-mthd 4 #x240 (funcall hi sem-va) (funcall lo sem-va) 1)
             (nv-mthd 4 #x300 #x58E)
             ;; copy A -> readback
             (nv-mthd 4 #x400 (funcall hi a) (funcall lo a) (funcall hi rb) (funcall lo rb)
                      bytes bytes bytes 1)
             (nv-mthd 4 #x240 (funcall hi sem-va) (funcall lo (+ sem-va 4)) 2)
             (nv-mthd 4 #x300 #x18E)
             ;; host fence (subchannel 0), as nouveau's gv100 fence
             (nv-mthd 0 #x5C (funcall lo (+ sem-va 8)) (logand (ash sem-va -32) #xFF) 3)
             (nv-mthd 0 #x6C #x100001)
             (nv-mthd 0 #x28 0 0 0 #x28000000)))
    (let* ((done (%nv-wait (lambda () (= (%nvg-r32 (+ sem 8)) 3)) ms))
           (rbp (first (getf *nvc* :rb)))
           (same (loop for o from 0 below bytes by 4 always (= (%nvg-r32 (+ rbp o)) pattern))))
      (list :fence (and done t) :sems (list (%nvg-r32 sem) (%nvg-r32 (+ sem 4)) (%nvg-r32 (+ sem 8)))
            :gpget (nv-vram-r32 (+ (getf *nvc* :userd) #x88)) :readback same))))

(defun nv-ce-down ()
  "Free the RM objects in reverse order, unsetting the page directory before the VA space."
  (let ((client (getf *nvc* :client)))
    (destructuring-bind (copy channel vas subdevice device client*) (getf *nvc* :handles)
      (declare (ignore client*))
      (nv-rm-free client copy)
      (nv-rm-free client channel)
      (nv-rm-control client device #x00801814 (%nvc-params 8 (list 0 vas)))
      (dolist (h (list vas subdevice device client)) (nv-rm-free client h)))
    (setq *nvc* nil)))

;;; ------------------------------------------------------------------
;;; Queued work: each submission ends in a fence (a host semaphore release after the engine is
;;; idle, then a system membar, as nouveau's gv100 fence); rectangles in pitch-linear surfaces
;;; of 4-byte pixels.  A surface: (:pa :va :pitch :w :h :sysmem).


(defun nvr-ce-sync (&optional (seq (getf *nvc* :seq)) (ms 2000))
  "Wait for submission SEQ (the last one, by default) to be done."
  (when (and seq (not (nv-ce-done-p seq)))
    (unless (%nv-wait (lambda () (nv-ce-done-p seq)) ms)
      (ignore-errors (nv-gsp-drain))
      (error "nv: copy engine fence stuck at ~D, waiting for ~D (GPGet ~D, GPPut ~D)"
             (%nvg-r32 (%nv-fence-pa)) seq (nv-vram-r32 (+ (getf *nvc* :userd) #x88)) (getf *nvc* :put))))
  seq)

(defun nvr-ce-submit (words)
  "WORDS (CE methods on subchannel 4, host methods on 0) and a fence: the fence's value."
  (let* ((seq (logand (+ (or (getf *nvc* :seq) 0) 1) #xFFFFFFFF))
         (fva (+ (second (getf *nvc* :sem)) #x10)))
    (nvr-ce-kick (append (unless (getf *nvc* :ce-bound) (setf (getf *nvc* :ce-bound) t)
                          (nv-mthd 4 #x000 #xC7B5))
                        words
                        (nv-mthd 0 #x5C (%nvc-lo fva) (logand (ash fva -32) #xFF) seq)
                        (nv-mthd 0 #x6C #x100001)
                        (nv-mthd 0 #x28 0 0 0 #x28000000)))
    (setf (getf *nvc* :seq) seq)))


(defun nv-scroll (surf x y w h dy &optional (fill 0))
  "Move the W x H rectangle at X,Y up by DY rows (down when DY < 0) and fill what it leaves."
  (let ((n (- h (abs dy))))
    (nvr-ce-submit
     (if (<= n 0)
         (nv-fill-words surf x y w h fill)
         (append (if (plusp dy)
                     (nv-copy-words surf x (+ y dy) surf x y w n)
                     (nv-copy-words surf x y surf x (- y dy) w n))
                 (if (plusp dy)
                     (nv-fill-words surf x (+ y n) w dy fill)
                     (nv-fill-words surf x y w (- dy) fill)))))))

(defun nv-2d-init (&key (scratch-w 3840) (scratch-h 2160))
  "After NV-CE-UP: the scratch surface overlapping copies use."
  (setf (getf *nvc* :scratch) (nv-surface scratch-w scratch-h))
  *nvc*)

(defun %nv-ms-since (t0) (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))

(defun nv-2d-test (&key (w 1024) (h 768) (reps 20))
  "Fill, rectangle fill, overlapping copy (a scroll) and copy-out on a W x H VRAM surface, then
every pixel of the copy in system memory checked against what they should give; and timings:
REPS full-surface fills, VRAM to VRAM copies, system memory to VRAM copies.  A plist."
  (let* ((s (nv-surface w h)) (r (nv-surface w h :sysmem t)) (bad 0) (first-bad nil)
         (bg #xFF102030) (fg #xFFE0C040) (bx 100) (by 50) (bw 300) (bh 200) (dy 16))
    (nv-fill-rect s 0 0 w h bg)
    (nv-fill-rect s bx by bw bh fg)
    (nv-scroll s 0 0 w h dy #xFF000000)                      ; everything up DY rows, black below
    (nv-copy-rect s 0 0 r 0 0 w h)
    (nvr-ce-sync)
    (flet ((want (x y)
             (cond ((>= y (- h dy)) #xFF000000)
                   ((and (<= bx x) (< x (+ bx bw)) (<= by (+ y dy)) (< (+ y dy) (+ by bh))) fg)
                   (t bg))))
      (dotimes (y h)
        (let ((row (+ (getf r :pa) (* y (getf r :pitch)))))
          (dotimes (x w)
            (let ((v (mem-ref (+ row (* 4 x)) :u32)))
              (unless (= v (want x y))
                (incf bad) (unless first-bad (setq first-bad (list x y v (want x y))))))))))
    (let* ((bytes (* w h 4))
           (t0 (get-internal-real-time))
           (fill-ms (progn (dotimes (i reps) (nv-fill-rect s 0 0 w h i)) (nvr-ce-sync) (%nv-ms-since t0)))
           (t1 (get-internal-real-time))
           (s2 (nv-surface w h))
           (copy-ms (progn (setq t1 (get-internal-real-time))
                           (dotimes (i reps) (nv-copy-rect s 0 0 s2 0 0 w h)) (nvr-ce-sync) (%nv-ms-since t1)))
           (t2 (get-internal-real-time))
           (up-ms (progn (dotimes (i reps) (nv-copy-rect r 0 0 s 0 0 w h)) (nvr-ce-sync) (%nv-ms-since t2)))
           (mbs (lambda (ms) (if (plusp ms) (round (* reps bytes) (* 1000 ms)) :fast))))
      (list :pixels (* w h) :bad bad :first-bad first-bad
            :fill-mb/s (funcall mbs fill-ms) :vram-copy-mb/s (funcall mbs copy-ms)
            :upload-mb/s (funcall mbs up-ms) :reps reps :bytes bytes))))

;;; ------------------------------------------------------------------
;;; The console the card's own UEFI driver left lit: window 0 of the display, a pitch-linear
;;; surface at VRAM 0 (on the 3090: 1280x800 A8R8G8B8, 8192-byte rows, scaled onto a 3840x2160
;;; head).  After GSP-RM's boot BAR1 no longer reaches it (BAR1 is virtual, its tables RM's),
;;; but the copy engine does: the desk draws into system memory and the copy engine copies each
;;; frame there.  Window state: NVC67E methods in the window channel's assembly area at
;;; 0x690000 (dev_disp v03_00's NV_UDISP_FE_CHN_ASSY_BASEADR_WIN).

(defun nv-console-state ()
  "Window 0's surface as the display has it: (:w :h :pitch :format :offset), or NIL."
  (let* ((w0 #x690000) (size (nv-r (+ w0 #x224))) (fmt (nv-r (+ w0 #x22C)))
         (pitch (ash (logand (nv-r (+ w0 #x230)) #x1FFF) 6)) (off (nv-r (+ w0 #x260))))
    (when (and (/= (logand size #xFFFF0000) #xBADF0000) (plusp (logand size #xFFFF)) (plusp pitch))
      (list :w (logand size #xFFFF) :h (ash size -16) :pitch pitch :format (logand fmt #xFF) :offset off))))

(defun nv-console-surface ()
  "The console's VRAM mapped in the channel's VA space, as a surface; NIL when there is none or
it is not 4 bytes a pixel (A8R8G8B8 #xCF, X8R8G8B8 #xE6)."
  (let ((c (nv-console-state)))
    (when (and c (member (getf c :format) '(#xCF #xE6)))
      (let* ((bytes (* (getf c :pitch) (getf c :h)))
             (off (* #x10000 (ceiling (getf *nvc* :va-next) #x10000)))
             (pa (ash (getf c :offset) 8)))           ; SET_OFFSET is in 256-byte units
        (setf (getf *nvc* :va-next) (+ off bytes))
        (list :pa pa :va (nvr-vas-map off pa bytes nil) :pitch (getf c :pitch)
              :w (getf c :w) :h (getf c :h) :sysmem nil)))))

(defvar *nv-mirror* nil "(:src SURFACE :dst SURFACE :seq FENCE :frames N :skipped N) while the desk is mirrored.")

(defun nv-mirror-frame ()
  "A frame hook: copy the desk's frame to the card's console, unless the last copy is still going."
  (let ((m *nv-mirror*))
    (when m
      (if (and (getf m :seq) (not (nv-ce-done-p (getf m :seq))))
          (incf (getf *nv-mirror* :skipped))
          (let ((src (getf m :src)) (dst (getf m :dst)))
            (setf (getf *nv-mirror* :seq)
                  (nv-copy-rect src 0 0 dst 0 0 (min (getf src :w) (getf dst :w)) (min (getf src :h) (getf dst :h))))
            (incf (getf *nv-mirror* :frames)))))))

(defun nv-desk-to-sysmem ()
  "Move the desk's screen, with what it has drawn so far, into system memory the copy engine can
read: the surface.  The desk draws there from now on."
  (let ((src (nv-surface *t4-w* *t4-h* :sysmem t)))
    (dotimes (y *t4-h*)
      (let ((from (+ *t4-base* (* y *t4-pitch*))) (to (+ (getf src :pa) (* y (getf src :pitch)))))
        (dotimes (x *t4-w*) (setf (mem-ref (+ to (* 4 x)) :u32) (mem-ref (+ from (* 4 x)) :u32)))))
    (setq *t4-base* (getf src :pa) *t4-pitch* (getf src :pitch))
    src))

(defun nv-mirror-start ()
  "Move the desk's screen into system memory the copy engine reads and copy it to the card's
console every frame.  The firmware's screen (the one the desk drew on) keeps the last frame."
  (let ((dst (nv-console-surface)))
    (unless dst (error "nv: no 4-byte console surface on the card's display (~S)" (nv-console-state)))
    (let* ((w (min *t4-w* (getf dst :w))) (h (min *t4-h* (getf dst :h)))
           (src (nv-desk-to-sysmem)))
      (setq *nv-mirror* (list :src src :dst dst :seq nil :frames 0 :skipped 0))
      (pushnew 'nv-mirror-frame *kiln-frame-hooks*)
      (nv-mirror-frame)
      (nvr-ce-sync)
      (format nil "desk ~Dx~D mirrored to the card's ~Dx~D console at VRAM ~X (pitch ~D)"
              w h (getf dst :w) (getf dst :h) (getf dst :pa) (getf dst :pitch)))))

(defun nv-mirror-stop ()
  "Stop copying the desk to the card (the desk keeps drawing into system memory)."
  (setq *kiln-frame-hooks* (remove 'nv-mirror-frame *kiln-frame-hooks*))
  (when *nv-mirror* (ignore-errors (nvr-ce-sync (getf *nv-mirror* :seq))))
  (setq *nv-mirror* nil))
