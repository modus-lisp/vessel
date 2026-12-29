;;; pc-nv-fw.lisp -- NVIDIA's GSP firmware files, read
;;;
;;; The files come from linux-firmware (nvidia/<chip>/gsp/*-<version>.bin)
;;; and arrive as octet vectors.  Nothing here touches the card: these
;;; are the shapes a boot needs, checked offline against the real files.
;;;
;;;   bootloader-V.bin   bin header -> RM_RISCV_UCODE_DESC + the RISC-V
;;;                      loader (monitor code/data, manifest)
;;;   booter_load-V.bin  bin header -> HS header v2 -> load header v2;
;;;                      a heavy-secure falcon image run on SEC2, with one
;;;                      signature per fuse version
;;;   gsp-V.bin          ELF64; .fwimage is GSP-RM, .fwsignature_<chip>
;;;                      its signature, .fwversion the version string
;;;
;;; The layouts are those of nouveau's nvfw/fw.h, nvfw/hs.h and
;;; RM_RISCV_UCODE_DESC in open-gpu-kernel-modules.

;;; A file is a vector of octets, or (ADDRESS . SIZE) where the first stage put it in memory: GSP-RM's
;;; 60 MB are read there and never come into the heap.

(declaim (inline %nvf-u8 %nvf-size))
(defun %nvf-u8 (v off) (if (consp v) (mem-ref (+ (car v) off) :u8) (aref v off)))
(defun %nvf-size (v) (if (consp v) (cdr v) (length v)))

(defun %nvf-u16 (v off)
  (logior (%nvf-u8 v off) (ash (%nvf-u8 v (+ off 1)) 8)))

(defun %nvf-u32 (v off)
  (logior (%nvf-u8 v off) (ash (%nvf-u8 v (+ off 1)) 8)
          (ash (%nvf-u8 v (+ off 2)) 16) (ash (%nvf-u8 v (+ off 3)) 24)))

(defun %nvf-u64 (v off)
  (logior (%nvf-u32 v off) (ash (%nvf-u32 v (+ off 4)) 32)))

(defun %nvf-fields (v off names)
  "A plist of consecutive u32 fields NAMES from OFF."
  (let ((out '()))
    (dolist (n names (nreverse out))
      (push n out)
      (push (%nvf-u32 v off) out)
      (setq off (+ off 4)))))

(defun %nvf-cstring (v off &optional (limit 256))
  (let ((end off))
    (loop while (and (< end (%nvf-size v)) (< (- end off) limit)
                     (/= (%nvf-u8 v end) 0))
          do (setq end (+ end 1)))
    (let ((s (make-string (- end off))))
      (dotimes (i (- end off) s)
        (setf (char s i) (code-char (%nvf-u8 v (+ off i))))))))

;;; ------------------------------------------------------------------
;;; nvfw_bin_hdr: magic #x10DE, then where the header and the data are

(defun nv-fw-bin-hdr (v)
  (let ((h (%nvf-fields v 0 '(:magic :version :size :header :data :data-size))))
    (unless (= (getf h :magic) #x10DE)
      (error "not an NVIDIA firmware file (magic ~X)" (getf h :magic)))
    (when (> (+ (getf h :data) (getf h :data-size)) (length v))
      (error "firmware data runs past the file (~D + ~D > ~D)"
             (getf h :data) (getf h :data-size) (length v)))
    h))

(defun nv-fw-data (v)
  "The payload of a bin-header file, as (offset . size) into V."
  (let ((h (nv-fw-bin-hdr v)))
    (cons (getf h :data) (getf h :data-size))))

;;; ------------------------------------------------------------------
;;; bootloader: RM_RISCV_UCODE_DESC at the bin header's header offset

(defparameter +nv-riscv-desc-fields+
  '(:version :bootloader-offset :bootloader-size
    :bootloader-param-offset :bootloader-param-size
    :elf-offset :elf-size :app-version
    :manifest-offset :manifest-size
    :monitor-data-offset :monitor-data-size
    :monitor-code-offset :monitor-code-size :monitor-enabled
    :swbrom-code-offset :swbrom-code-size
    :swbrom-data-offset :swbrom-data-size
    :fb-reserved-size :signed-as-code))

(defun nv-fw-riscv-desc (v)
  (let* ((h (nv-fw-bin-hdr v))
         (d (%nvf-fields v (getf h :header) +nv-riscv-desc-fields+))
         (size (getf h :data-size)))
    ;; Everything the desc points at must sit inside the payload.
    (loop for (o s) in '((:monitor-code-offset :monitor-code-size)
                         (:monitor-data-offset :monitor-data-size)
                         (:manifest-offset :manifest-size))
          do (when (> (+ (getf d o) (getf d s)) size)
               (error "bootloader ~A runs past its payload" o)))
    d))

;;; ------------------------------------------------------------------
;;; booter / FWSEC-style heavy-secure images: HS header v2 + load header

(defun nv-fw-hs (v)
  "The heavy-secure layout of V: signatures, the patch location, the
metadata (fuse version, engine, ucode id) and the code/data split."
  (let* ((h (nv-fw-bin-hdr v))
         (hs (%nvf-fields v (getf h :header)
                          '(:sig-prod-offset :sig-prod-size :patch-loc-at
                            :patch-sig-at :meta-offset :meta-size
                            :num-sig-at :load-offset :load-size)))
         (nsig (%nvf-u32 v (getf hs :num-sig-at)))
         (lo (getf hs :load-offset))
         (napps (%nvf-u32 v (+ lo 16)))
         (apps (loop for i below napps
                     for a = (+ lo 20 (* i 16))
                     collect (%nvf-fields v a '(:offset :size
                                                 :data-offset :data-size)))))
    (when (or (zerop nsig) (/= 0 (mod (getf hs :sig-prod-size) nsig)))
      (error "~D signatures do not divide ~D bytes" nsig
             (getf hs :sig-prod-size)))
    (list :data (getf h :data) :data-size (getf h :data-size)
          :patch-loc (%nvf-u32 v (getf hs :patch-loc-at))
          :patch-sig (%nvf-u32 v (getf hs :patch-sig-at))
          :num-sig nsig
          :sig-size (floor (getf hs :sig-prod-size) nsig)
          :sig-offset (+ (getf hs :sig-prod-offset)
                         (%nvf-u32 v (getf hs :patch-sig-at)))
          :fuse-ver (%nvf-u32 v (getf hs :meta-offset))
          :engine-id (%nvf-u32 v (+ (getf hs :meta-offset) 4))
          :ucode-id (%nvf-u32 v (+ (getf hs :meta-offset) 8))
          :os-code-offset (%nvf-u32 v lo)
          :os-code-size (%nvf-u32 v (+ lo 4))
          :os-data-offset (%nvf-u32 v (+ lo 8))
          :os-data-size (%nvf-u32 v (+ lo 12))
          :apps apps)))

(defun nv-fw-hs-signature (hs i)
  "Signature I (0-based) of heavy-secure image HS (from NV-FW-HS), as (offset . size)."
  (unless (< -1 i (getf hs :num-sig))
    (error "signature ~D of ~D" i (getf hs :num-sig)))
  (let ((s (getf hs :sig-size)))
    (cons (+ (getf hs :sig-offset) (* i s)) s)))

;;; ------------------------------------------------------------------
;;; gsp-V.bin: an ELF64 holding the image and per-chip signatures

(defun nv-elf-sections (v)
  "Every section of ELF64 V as (name offset size)."
  (unless (and (= (%nvf-u8 v 0) #x7F) (= (%nvf-u8 v 1) 69) (= (%nvf-u8 v 2) 76)
               (= (%nvf-u8 v 3) 70) (= (%nvf-u8 v 4) 2))
    (error "not an ELF64 image"))
  (let* ((shoff (%nvf-u64 v #x28))
         (shentsize (%nvf-u16 v #x3A))
         (shnum (%nvf-u16 v #x3C))
         (shstrndx (%nvf-u16 v #x3E))
         (names (%nvf-u64 v (+ shoff (* shstrndx shentsize) #x18))))
    (loop for i below shnum
          for sh = (+ shoff (* i shentsize))
          collect (list (%nvf-cstring v (+ names (%nvf-u32 v sh)))
                        (%nvf-u64 v (+ sh #x18))
                        (%nvf-u64 v (+ sh #x20))))))

(defun nv-elf-section (v name)
  "(offset . size) of section NAME in ELF64 V, or NIL."
  (let ((s (assoc name (nv-elf-sections v) :test #'string=)))
    (when s (cons (second s) (third s)))))

(defparameter *nv-gsp-sig-sections*
  '((#x172 . ".fwsignature_ga10x") (#x173 . ".fwsignature_ga10x")
    (#x174 . ".fwsignature_ga10x") (#x176 . ".fwsignature_ga10x")
    (#x177 . ".fwsignature_ga10x") (#x170 . ".fwsignature_ga100")
    (#x192 . ".fwsignature_ad10x") (#x193 . ".fwsignature_ad10x")
    (#x194 . ".fwsignature_ad10x") (#x196 . ".fwsignature_ad10x")
    (#x197 . ".fwsignature_ad10x") (#x180 . ".fwsignature_gh100"))
  "Which signature section of gsp-V.bin a chip boots with.  The file
for a chip family carries only its own and later families' sections.")

(defun nv-fw-gsp (v chipset)
  "The GSP-RM image of gsp-V.bin for CHIPSET: (:image (off . size)
:signature (off . size) :version string)."
  (let* ((sig-name (or (cdr (assoc chipset *nv-gsp-sig-sections*))
                       (error "no GSP signature section known for ~X"
                              chipset)))
         (img (or (nv-elf-section v ".fwimage")
                  (error "gsp image has no .fwimage")))
         (sig (or (nv-elf-section v sig-name)
                  (error "gsp image has no ~A" sig-name)))
         (ver (nv-elf-section v ".fwversion")))
    (list :image img :signature sig
          :version (and ver (%nvf-cstring v (car ver) (cdr ver))))))

;;; ------------------------------------------------------------------
;;; VBIOS: FWSEC lives in the card's ROM, not in linux-firmware.
;;;
;;; The ROM is a chain of PCI expansion images (PC-AT x86, EFI, then
;;; NVIDIA's #xE0 FWSEC images), maybe behind an IFR header ("NVGI").
;;; The PC-AT image holds the BIT table; its falcon-data token points
;;; into the FWSEC images at the PMU lookup table, whose #x85 entry is
;;; the production FWSEC ucode.  Both pointers count the PC-AT image
;;; and the FWSEC images as one contiguous run, skipping EFI.  Layout
;;; as in nova-core's vbios.rs.

(defun %nvf-tag-p (v off tag)
  (and (<= (+ off (length tag)) (length v))
       (dotimes (i (length tag) t)
         (unless (= (aref v (+ off i)) (char-code (char tag i)))
           (return nil)))))

(defun nv-vbios-rom-offset (v)
  "Where the PCI option ROM starts in flash image V: after the IFR
header if there is one, else 0."
  (if (not (%nvf-tag-p v 0 "NVGI"))
      0
      (let ((ver (ldb (byte 8 8) (%nvf-u32 v 4))))
        (case ver
          ((1 2) (%nvf-u32 v (+ (ldb (byte 15 16) (%nvf-u32 v 4)) 4)))
          (3 (let* ((total (ldb (byte 20 0) (%nvf-u32 v 8)))
                    (dir (+ (%nvf-u32 v total) 4096)))
               (unless (%nvf-tag-p v dir "RFRD")
                 (error "IFR v3 without a ROM directory"))
               (%nvf-u32 v (+ dir 8))))
          (t (error "IFR header version ~D" ver))))))

(defun nv-vbios-images (v)
  "The PCI images of ROM V as plists (:offset :size :type :last)."
  (let ((off (nv-vbios-rom-offset v)) (out '()))
    (loop
      (when (or (>= off (length v)) (> off #x200000)) (return))
      (let ((sig (%nvf-u16 v off)))
        (unless (or (= sig #xAA55) (= sig #x4E56))
          (error "no ROM image at ~X (signature ~X)" off sig)))
      (let* ((pcir (+ off (%nvf-u16 v (+ off #x18))))
             (plen (%nvf-u16 v (+ pcir #x0A)))
             (type (aref v (+ pcir #x14)))
             (npde (logand (+ pcir plen 15) (lognot 15)))
             (np (and (/= type #x70) (%nvf-tag-p v npde "NPDE")
                      (/= 0 (%nvf-u16 v (+ npde 8)))))
             (size (* 512 (if np (%nvf-u16 v (+ npde 8))
                              (%nvf-u16 v (+ pcir #x10)))))
             (last (cond ((= type #x70) t)
                         (np (logbitp 7 (aref v (+ npde #x0A))))
                         (t (logbitp 7 (aref v (+ pcir #x15)))))))
        (unless (or (%nvf-tag-p v pcir "PCIR") (%nvf-tag-p v pcir "NPDS"))
          (error "image at ~X has no PCI data structure" off))
        (when (zerop size) (error "image at ~X has size 0" off))
        (push (list :offset off :size size :type type :last last) out)
        (setq off (* 512 (ceiling (+ off size) 512)))
        (when last (return))))
    (nreverse out)))

(defun %nvf-find (v pattern start end)
  (loop for i from start to (- end (length pattern))
        when (loop for j below (length pattern)
                   always (= (aref v (+ i j)) (aref pattern j)))
          return i))

(defun nv-vbios-fwsec (v)
  "FWSEC from ROM V: (:pciat-size n :desc plist :ucode (off . size)
:sigs ((off . size) ...)) with offsets into V.  Only the production
image (#x85), descriptor version 3 (Ampere and later)."
  (let* ((imgs (nv-vbios-images v))
         (pciat (or (find 0 imgs :key (lambda (i) (getf i :type)))
                    (error "ROM has no PC-AT image")))
         (fws (member #xE0 imgs :key (lambda (i) (getf i :type))))
         (pa (getf pciat :offset))
         (pa-size (getf pciat :size)))
    (unless fws (error "ROM has no FWSEC image"))
    (labels ((fw-at (rel)
               ;; REL counts from the start of the first FWSEC image,
               ;; across the FWSEC images as if they were contiguous.
               (dolist (i fws (error "FWSEC offset ~X past the ROM" rel))
                 (if (< rel (getf i :size))
                     (return (+ (getf i :offset) rel))
                     (setq rel (- rel (getf i :size)))))))
      (let* ((bit (or (%nvf-find v #(#xFF #xB8 66 73 84 0) pa (+ pa pa-size))
                      (error "PC-AT image has no BIT table")))
             (hsize (aref v (+ bit 8)))
             (tsize (aref v (+ bit 9)))
             (ntok (aref v (+ bit 10)))
             (tok (loop for i below ntok
                        for e = (+ bit hsize (* i tsize))
                        when (= (aref v e) #x70) return e)))
        (unless tok (error "BIT table has no falcon-data token"))
        (let* ((ptr (%nvf-u32 v (+ pa (%nvf-u16 v (+ tok 4)))))
               (pmu (fw-at (- ptr pa-size)))
               (hl (aref v (+ pmu 1)))
               (el (aref v (+ pmu 2)))
               (n (aref v (+ pmu 3)))
               (entry (loop for i below n
                            for e = (+ pmu hl (* i el))
                            when (= (aref v e) #x85) return e)))
          (unless entry (error "PMU lookup table has no FWSEC (#x85)"))
          (let* ((d (fw-at (- (%nvf-u32 v (+ entry 2)) pa-size)))
                 (hdr (%nvf-u32 v d))
                 (ver (ldb (byte 8 8) hdr))
                 (dsize (ldb (byte 16 16) hdr)))
            (unless (logbitp 0 hdr) (error "FWSEC descriptor not valid"))
            (unless (= ver 3) (error "FWSEC descriptor version ~D" ver))
            (let* ((desc (append
                          (%nvf-fields v d '(:hdr :stored-size :pkc-data-offset
                                             :interface-offset :imem-phys-base
                                             :imem-load-size :imem-virt-base
                                             :dmem-phys-base :dmem-load-size))
                          (list :engine-id-mask (%nvf-u16 v (+ d 36))
                                :ucode-id (aref v (+ d 38))
                                :signature-count (aref v (+ d 39))
                                :signature-versions (%nvf-u16 v (+ d 40)))))
                   (size (+ (getf desc :imem-load-size)
                            (getf desc :dmem-load-size))))
              ;; The ucode must not cross into another image: then
              ;; it would need copying out, which no ROM has needed.
              (unless (= (fw-at (- (+ d dsize size -1)
                                   (getf (first fws) :offset)))
                         (+ d dsize size -1))
                (error "FWSEC ucode crosses an image boundary"))
              (list :pciat-size pa-size :desc desc
                    :ucode (cons (+ d dsize) size)
                    :sigs (loop for i below (getf desc :signature-count)
                                collect (cons (+ d 44 (* i 384)) 384))))))))))
