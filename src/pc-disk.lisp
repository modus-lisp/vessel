;;;; pc-disk.lisp -- the disk the desk was booted from: which one it is, and what is written to it (x64 desk).
;;;;
;;;; A PC's disks hold somebody's data, so nothing is guessed.  The first stage (modus
;;;; boot/efi-first/first.c) leaves the boot volume's own entry in the firmware's device path -- its
;;;; partition's number, first sector, size, the disk's signature (an MBR's) or the partition's (a
;;;; GPT's), and the bus it is on -- in the table at #x1D288.  The disk taken is the one whose
;;;; partition table says exactly that; every other is read (its first sectors) and closed again.
;;;; Booted by a loader that leaves no such entry, the desk takes none here.
;;;;
;;;; WHAT IS WRITTEN.  Sectors inside LOG.TXT, SEED.BIN and DATA.IMG of that partition's root
;;;; directory (pc-files.lisp finds them), and no others: %PCD-WRITE, the only caller of a drive's
;;;; write function, checks each one.  So the filesystem the machine boots from, and every other
;;;; partition, is never changed by the desk (but one CONFIG.TXT names to be written: pc-volumes.lisp; and by
;;;; what somebody asks for over SSH: pc-update.lisp, pc-linux.lisp, pc-partition.lisp).
;;;; DATA.IMG is a FAT volume in a file, one run of sectors: the data volume (t420-data.lisp), which the rig's Zero serves as its disk's second logical unit.
;;;; Here that is logical unit 1 too, and the disk itself is unit 0, so t420-usb-disk.lisp's T4D-
;;;; functions are the one interface to both.
;;;;
;;;; A DRIVER is a file of its own: pc-ata.lisp (IDE), pc-ahci.lisp, pc-nvme.lisp, pc-usb-disk.lisp (a
;;;; stick on xHCI).  It puts a function on *PCD-DRIVERS* that answers what it could open, and what
;;;; it opens is a plist with three functions: :READ and :WRITE (LBA NSEC), between the disk and the
;;;; desk's buffer at #x30000, up to 64 sectors of 512 bytes, T when it all went; and :FLUSH, T when
;;;; everything written is on the disk.  Each has made its own tries again before it answers NIL.
;;;; It may have :STRAIGHT (:READ or :WRITE, LBA NSEC ADDRESS) too: up to 1024 sectors at once between the disk
;;;; and memory where a page begins, past that buffer; :NO, this driver cannot reach that memory.
;;;; A write that fails is said once and is the last: each costs seconds, and the log alone asks for
;;;; one every two.

(in-package :cl-user)

(defvar *pcd* nil
  "The disk taken, or NIL: a plist (:model :where :sectors :read :write :flush :close :why, then
   :dirty :read-only of this file's).")
(defvar *pcd-drivers* nil
  "((BUS ...) . FUNCTION) each, in the order asked.  BUS as the firmware's device path has it: 1 ATAPI,
   #x12 SATA, #x17 NVMe, 5 USB.  FUNCTION answers a list of thunks, each opening one disk: its plist,
   or NIL.")

(defun pcd-driver (buses function)
  (setq *pcd-drivers* (append (remove function *pcd-drivers* :key #'cdr) (list (cons buses function)))))

(defun %pcd-say (fmt &rest args) (t4-log "disk: ~A" (apply #'format nil fmt args)))

;;; ---- the one path to the disk ----------------------------------------------------------------------
(defun %pcd-read (lba nsec)
  (and *pcd* (<= 0 lba) (<= 1 nsec 64) (<= (+ lba nsec) (getf *pcd* :sectors))
       (funcall (getf *pcd* :read) lba nsec)))

(defvar *pcd-also* nil "((LBA SECTORS) ...): what an update may write while it runs (pc-update.lisp), else NIL.")
(defvar *pc-volumes*)                           ; pc-volumes.lisp: a partition CONFIG.TXT says may be written
(defun %pcd-ours-p (lba nsec)
  "Whether the NSEC sectors at LBA are all inside one of the files the desk may write."
  (or (some (lambda (x) (and (member (first x) '(:log :seed :data)) (<= (second x) lba)
                             (<= (+ lba nsec) (+ (second x) (third x)))))
            *pcf-extents*)
      (and (boundp '*pc-volumes*)
           (some (lambda (x) (and (third x) (<= (fourth x) lba) (<= (+ lba nsec) (+ (fourth x) (fifth x))))) *pc-volumes*))
      (some (lambda (x) (and (<= (first x) lba) (<= (+ lba nsec) (+ (first x) (second x))))) *pcd-also*)))

(defun %pcd-give-up (what)
  (unless (getf *pcd* :read-only)
    (setf (getf *pcd* :read-only) t)
    (%pcd-say "~A failed~@[ (~A)~]: nothing more is written until a restart" what
              (let ((why (getf *pcd* :why))) (and why (ignore-errors (funcall why))))))
  nil)

(defun %pcd-write (lba nsec)
  (and *pcd* (not (getf *pcd* :read-only)) (<= 1 nsec 64) (<= (+ lba nsec) (getf *pcd* :sectors))
       (if (%pcd-ours-p lba nsec) t (progn (incf *pcf-refused*) nil))
       (progn (setf (getf *pcd* :dirty) t)
              (or (funcall (getf *pcd* :write) lba nsec)
                  (%pcd-give-up (format nil "writing ~D sector~:P at ~D" nsec lba))))))

(defun %pcd-straight (what lba nsec address)
  "As %PCD-READ and %PCD-WRITE, but with the memory at ADDRESS, and up to 1024 sectors.  :NO: do it their way."
  (let ((f (getf *pcd* :straight)))
    (cond ((or (null f) (logtest address 4095)) :no)
          ((not (and (<= 0 lba) (<= 1 nsec 1024) (<= (+ lba nsec) (getf *pcd* :sectors)))) nil)
          ((eq what :read) (funcall f :read lba nsec address))
          ((getf *pcd* :read-only) nil)
          ((not (%pcd-ours-p lba nsec)) (incf *pcf-refused*) nil)
          (t (setf (getf *pcd* :dirty) t)
             (or (funcall f :write lba nsec address) (%pcd-give-up (format nil "writing ~D sectors at ~D" nsec lba)))))))

(defun pc-disk-sync ()
  "What was written is on the disk when this answers T."
  (cond ((or (null *pcd*) (not (getf *pcd* :dirty))) t)
        ((getf *pcd* :read-only) nil)
        ((funcall (getf *pcd* :flush)) (setf (getf *pcd* :dirty) nil) t)
        (t (%pcd-give-up "the cache flush"))))

;;; ---- the units T420-USB-DISK's functions reach ------------------------------------------------------
(defun %pcd-data () (cdr (assoc :data *pcf-extents*)))              ; (LBA SECTORS BYTES)
(defun pc-disk-lun-read (lun lba nsec)
  (case lun
    (0 (%pcd-read lba nsec))
    (1 (let ((x (%pcd-data))) (and x (<= 0 lba) (<= (+ lba nsec) (second x)) (%pcd-read (+ (first x) lba) nsec))))))
(defun pc-disk-lun-write (lun lba nsec)
  (case lun
    (0 (and (%pcd-write lba nsec) (pc-disk-sync)))                   ; the log and the seed: at once
    (1 (let ((x (%pcd-data))) (and x (<= 0 lba) (<= (+ lba nsec) (second x)) (%pcd-write (+ (first x) lba) nsec))))))
(defun pc-disk-lun-sectors (lun)
  (case lun (0 (getf *pcd* :sectors)) (1 (second (%pcd-data)))))

;;; ---- which one --------------------------------------------------------------------------------------
(defun pc-boot-partition ()
  "The boot volume's entry in the firmware's device path, as the first stage left it: (NUMBER FIRST-SECTOR
   SECTORS KIND ID BUS) -- KIND :MBR, ID the disk's signature (a list of one u32); or :GPT, ID the
   partition's GUID (four); BUS the device path's kind of the disk's bus, 0 when it was not left -- or
   NIL: no such entry."
  (when (and (= (mem-ref #x1D280 :u32) #x454C4946) (zerop (mem-ref #x1D28C :u32)))
    (let ((at (mem-ref #x1D288 :u32)))
      (when (and (> at #x100000) (= (mem-ref at :u32) #x55444F4D) (= (mem-ref (+ at 16) :u32) #x56524448))   ; "HDRV"
        (flet ((u32 (o) (mem-ref (+ at o) :u32)))
          (let ((kind (cond ((and (= (mem-ref (+ at 56) :u8) 1) (= (mem-ref (+ at 57) :u8) 1)) :mbr)
                            ((and (= (mem-ref (+ at 56) :u8) 2) (= (mem-ref (+ at 57) :u8) 2)) :gpt))))
            (when kind
              (list (u32 20) (+ (u32 24) (ash (u32 28) 32)) (+ (u32 32) (ash (u32 36) 32)) kind
                    (if (eq kind :mbr) (list (u32 40)) (list (u32 40) (u32 44) (u32 48) (u32 52)))
                    (mem-ref (+ at 58) :u8)))))))))

(defun %pcd-u32 (o) (mem-ref (+ #x30000 o) :u32))
(defun %pcd-u64 (o) (+ (%pcd-u32 o) (ash (%pcd-u32 (+ o 4)) 32)))

(defun pc-boot-disk-p (part read)
  "Whether the disk READ reads (a function of LBA and NSEC, to #x30000) has PART (PC-BOOT-PARTITION's) in
   its partition table, as it was when the firmware read it."
  (destructuring-bind (number start sectors kind id &optional bus) part
    (declare (ignore bus))
    (if (eq kind :mbr)
        (and (<= 1 number 4) (funcall read 0 1)
             (let ((e (+ 446 (* 16 (- number 1)))))
               (and (= (mem-ref #x301FE :u16) #xAA55) (= (%pcd-u32 #x1B8) (first id))
                    (= (%pcd-u32 (+ e 8)) start) (= (%pcd-u32 (+ e 12)) sectors))))
        (and (<= 1 number 128) (funcall read 1 1)
             (= (%pcd-u32 0) #x20494645) (= (%pcd-u32 4) #x54524150)                 ; "EFI PART"
             (let* ((size (%pcd-u32 84)) (count (%pcd-u32 80)) (o (* (- number 1) size)) (lba (%pcd-u64 72)))
               (and (<= number count) (<= 128 size 512) (zerop (mod 512 size))
                    (funcall read (+ lba (floor o 512)) 1)
                    (let ((e (mod o 512)))
                      (and (loop for k below 4 for x in id always (= (%pcd-u32 (+ e 16 (* 4 k))) x))
                           (= (%pcd-u64 (+ e 32)) start) (= (%pcd-u64 (+ e 40)) (+ start sectors -1))))))))))

(defun %pcd-try (open part)
  "*PCD* the disk OPEN opens, if it is the one booted from and holds the desk's files: T; :NOT-OURS when
   it is the one and has none; else NIL, *PCD* NIL and the disk closed."
  (let ((d (handler-case (funcall open) (error (e) (%pcd-say "~A" e) nil))) (r nil))
    (when d
      (setq *pcd* d)
      (setq r (handler-case
                  (cond ((not (pc-boot-disk-p part #'%pcd-read)) nil)
                        ((pc-card-find) t)
                        (t :not-ours))
                (error (e) (%pcd-say "~A: ~A" (getf d :model) e) nil)))
      (case r
        ((t) (%pcd-say "~A on ~A, ~D MB: booted from its partition ~D; the desk's log~:[~;, data volume (~:*~D MB)~] there"
                       (getf d :model) (getf d :where) (floor (getf d :sectors) 2048) (first part)
                       (and (%pcd-data) (floor (second (%pcd-data)) 2048))))
        (:not-ours (%pcd-say "~A on ~A: booted from, but no LOG.TXT on its partition ~D: not written to"
                             (getf d :model) (getf d :where) (first part)))
        (t (%pcd-say "~A on ~A: not what this desk was booted from, left alone" (getf d :model) (getf d :where))))
      (unless (eq r t)
        (setq *pcd* nil *pcf-extents* nil)
        (when (getf d :close) (ignore-errors (funcall (getf d :close))))))
    r))

(defun pc-disk-take ()
  "Take the disk the desk was booted from, if one of *PCD-DRIVERS* has it and it holds the desk's files
   (pc-files.lisp PC-CARD-FIND).  T, or NIL with *PCD* NIL."
  (setq *pcd* nil)
  (let ((part (pc-boot-partition)))
    (when part
      (let ((bus (sixth part)))
        (dolist (d *pcd-drivers* nil)
          (when (or (zerop bus) (member bus (car d)))
            (dolist (open (handler-case (funcall (cdr d)) (error (e) (%pcd-say "~A" e) nil)))
              (let ((r (%pcd-try open part)))
                (when r (return-from pc-disk-take (eq r t)))))))))))

;;; ---- what the drivers share ---------------------------------------------------------------------------
;;; Their tables are at #x0F548000 and up, past pc-hda.lisp's rings and pc-xhci.lisp's page tables: RAM the
;;; firmware's map must call free (t420-x64.lisp *PC-FIXED-RANGES*).
(defconstant +pcd-ahci-area+ #x0F548000)        ; 4 KB
(defconstant +pcd-nvme-area+ #x0F550000)        ; 32 KB

(defun pc-pci-find (classes)
  "The PCI functions whose class code (24 bits) is in CLASSES: (BUS DEV FN ID CLASS) each."
  (let ((out nil))
    (dotimes (bus 256 (nreverse out))
      (dotimes (dev 32)
        (unless (= (logand (modus-int::pci-config-read bus dev 0 0) #xFFFF) #xFFFF)
          (dotimes (fn (if (logbitp 23 (modus-int::pci-config-read bus dev 0 #xC)) 8 1))
            (let ((id (modus-int::pci-config-read bus dev fn 0)))
              (unless (= (logand id #xFFFF) #xFFFF)
                (let ((class (ash (modus-int::pci-config-read bus dev fn 8) -8)))
                  (when (member class classes) (push (list bus dev fn id class) out)))))))))))

(defun pc-pci-bar (bus dev fn n bytes)
  "Memory BAR N of BUS:DEV.FN, reachable (mapped when it is above 4 GB), memory and bus mastering on.
   Its address, or NIL."
  (let* ((r (+ #x10 (* 4 n))) (lo (modus-int::pci-config-read bus dev fn r))
         (hi (if (= (logand lo 7) 4) (modus-int::pci-config-read bus dev fn (+ r 4)) 0))
         (base (+ (logand lo #xFFFFFFF0) (ash hi 32))))
    (when (and (zerop (logand lo 1)) (plusp base) (or (zerop hi) (%px-map-high base bytes)))
      (modus-int::pci-config-write bus dev fn 4 (logior (logand (modus-int::pci-config-read bus dev fn 4) #xFFFF) 6))
      base)))

(defun %pcd-text (at n &optional swap)
  "N octets of ASCII at AT, trimmed; SWAP: ATA's order, each pair turned round."
  (string-trim " " (let ((s (make-string n :initial-element #\Space)))
                     (dotimes (i n s)
                       (let ((c (mem-ref (+ at (if swap (logxor i 1) i)) :u8)))
                         (when (< 31 c 127) (setf (char s i) (code-char c))))))))

(defun %pcd-tries (thunk again)
  "THUNK up to three times, AGAIN called after each that failed."
  (dotimes (k 3 nil)
    (when (funcall thunk) (return t))
    (funcall again)))
