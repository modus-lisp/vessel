;;;; pc-ata.lisp -- the machine's own disk, when the desk was booted from it (x64 desk).
;;;;
;;;; WHICH MACHINES.  A disk behind an IDE-programmed controller (PCI class 01/01): every PC to about
;;;; 2008, and later ones whose firmware runs its SATA ports "in compatibility mode" -- the ThinkPad
;;;; T420 here, whose setup is locked that way.  An AHCI controller is not driven.
;;;;
;;;; ONLY THE DISK IT BOOTED FROM.  A PC's internal disk holds somebody's data, so nothing is guessed:
;;;; the first stage (modus boot/efi-first/first.c) leaves the boot volume's own entry in the
;;;; firmware's device path -- its partition's number, first sector, size and the disk's signature --
;;;; in the table at #x1D288, and the disk taken is the one whose partition table says exactly that.
;;;; Booted from a stick, or by a loader that leaves no such entry, the desk does not touch it.
;;;;
;;;; WHAT IT WRITES.  Sectors inside LOG.TXT, SEED.BIN and DATA.IMG of that partition's root directory,
;;;; and no others: %PCA-WRITE, the only way to the drive's write commands, checks each one.  So the
;;;; filesystem the machine boots from, and every other partition, is never changed by the desk.
;;;; DATA.IMG is a FAT volume in a file, one run of sectors: the data volume (t420-data.lisp), which
;;;; the rig's Zero serves as its disk's second logical unit.  Here that is logical unit 1 too, and
;;;; the disk itself is unit 0, so t420-usb-disk.lisp's T4D- functions are the one interface to both.
;;;;
;;;; THE DRIVE (ATA-6 on).  48-bit addressed PIO, polled, through the desk's disk buffer at #x30000
;;;; (64 sectors).  16 bits at a time: the T420's controller (8086:1C01) reads its data port 32 bits
;;;; wide but ignores a 32-bit write to it -- the drive kept waiting for the sector (QEMU's takes both).
;;;; A write is durable at PC-ATA-SYNC (FLUSH CACHE EXT), which fs-fat asks for at each of its
;;;; barriers.  A write that fails its three tries is said once and is the last: each costs seconds,
;;;; and the log alone asks for one every two.

(in-package :cl-user)

(defvar *pca* nil "The disk taken: (:base :ctl :unit :sectors :model :dirty :failed :read-only :bdf), :FAILED (count :status s :error e) of the last, or NIL.")

(defun %pca-say (fmt &rest args) (t4-log "ata: ~A" (apply #'format nil fmt args)))

;;; ---- ports known only at run time (as pc-uhci.lisp's) ----------------------------------------------
;;; Arguments at #x0F4FF100: +0 port, +4 value or count of words, +8 address, +12 the byte read.
;;;   push rdx,rbx,rcx,rsi,rdi; mov ebx,block; mov edx,[rbx]; <op>; pop ...; xor eax,eax; ret
(defconstant +pca-args+ #x0F4FF100)
(defparameter *pca-io-code*
  (flet ((wrap (op) (append '(#x52 #x53 #x51 #x56 #x57 #xBB #x00 #xF1 #x4F #x0F #x8B #x13) op
                            '(#x5F #x5E #x59 #x5B #x5A #x31 #xC0 #xC3))))
    (list (wrap '(#x31 #xC0 #xEC #x89 #x43 #x0C))                              ; in al,dx; mov [rbx+12],eax
          (wrap '(#x8B #x43 #x04 #xEE))                                        ; mov eax,[rbx+4]; out dx,al
          (wrap '(#x8B #x4B #x04 #x8B #x7B #x08 #xFC #x66 #xF3 #x6D))          ; mov ecx,[rbx+4]; mov edi,[rbx+8]; cld; rep insw
          (wrap '(#x8B #x4B #x04 #x8B #x73 #x08 #xFC #x66 #xF3 #x6F)))))       ; ... mov esi,[rbx+8]; cld; rep outsw
(defvar *pca-io* nil "The four routines: in8 out8 insw outsw.")
(defun %pca-io (i)
  (aref (or *pca-io* (setq *pca-io* (map 'vector #'%t4x-install-code *pca-io-code*))) i))
(defun %pca-in (port)
  (setf (mem-ref +pca-args+ :u32) port) (funcall (%pca-io 0)) (logand (mem-ref (+ +pca-args+ 12) :u32) #xFF))
(defun %pca-out (port v)
  (setf (mem-ref +pca-args+ :u32) port (mem-ref (+ +pca-args+ 4) :u32) (logand v #xFF)) (funcall (%pca-io 1)))
(defun %pca-move (i port address words)
  (setf (mem-ref +pca-args+ :u32) port (mem-ref (+ +pca-args+ 4) :u32) words (mem-ref (+ +pca-args+ 8) :u32) address)
  (funcall (%pca-io i)))

;;; ---- commands -------------------------------------------------------------------------------------
(defun %pca-status (base) (%pca-in (+ base 7)))
(defun %pca-settle (ctl) (dotimes (i 4) (%pca-in ctl)))              ; 400 ns: the status is not yet good
(defun %pca-wait (base mask want ms)
  "Wait until the status under MASK is WANT, with BSY clear.  The status, or NIL: an error, or MS passed."
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop
      (let ((s (%pca-status base)))
        (unless (logbitp 7 s)
          (when (logtest s #x21) (return nil))                                   ; DF or ERR
          (when (= (logand s mask) want) (return s))))
      (when (> (get-internal-real-time) end) (return nil)))))

(defun %pca-idle (base ms)
  "Wait until the drive is neither busy nor in a transfer (what its last command answered does not matter)."
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (unless (logtest (%pca-status base) #x88) (return t))
          (when (> (get-internal-real-time) end) (return nil)))))

(defun %pca-select (base ctl unit)
  (%pca-out (+ base 6) (logior #xE0 (ash unit 4))) (%pca-settle ctl)
  (%pca-idle base 1000))

(defun %pca-reset (base ctl)
  "A software reset of the channel, after a command that failed."
  (%pca-out ctl 6) (modus-int::%sleep-ms 1) (%pca-out ctl 2) (modus-int::%sleep-ms 5)
  (%pca-idle base 10000))

(defun %pca-command (base ctl unit lba nsec command)
  "Issue a 48-bit COMMAND.  T once the drive has been given it, NIL when it is not free."
  (when (%pca-select base ctl unit)
    (flet ((pair (reg old new) (%pca-out (+ base reg) old) (%pca-out (+ base reg) new)))
      (pair 2 (ash nsec -8) nsec)
      (pair 3 (ash lba -24) lba)
      (pair 4 (ash lba -32) (ash lba -8))
      (pair 5 (ash lba -40) (ash lba -16)))
    (%pca-out (+ base 7) command) (%pca-settle ctl)
    t))

(defun %pca-pio (d command lba nsec routine)
  "NSEC sectors at LBA of drive D between #x30000 and the data port, ROUTINE insw or outsw.  T when it all went."
  (let ((base (getf d :base)))
    (and (%pca-command base (getf d :ctl) (getf d :unit) lba nsec command)
         (dotimes (k nsec t)
           (unless (%pca-wait base #x08 #x08 5000) (return nil))                 ; DRQ
           (%pca-move routine base (+ #x30000 (* 512 k)) 256)
           (%pca-settle (getf d :ctl)))
         (%pca-wait base #x08 0 5000)
         t)))

(defun %pca-tries (d thunk)
  (dotimes (k 3 nil)
    (when (funcall thunk) (return t))
    (setf (getf d :failed) (list (+ 1 (or (first (getf d :failed)) 0)) :status (%pca-status (getf d :base)) :error (%pca-in (+ (getf d :base) 1))))
    (%pca-reset (getf d :base) (getf d :ctl))))

(defun %pca-read (lba nsec)
  (and *pca* (<= 0 lba) (<= 1 nsec 64) (<= (+ lba nsec) (getf *pca* :sectors))
       (%pca-tries *pca* (lambda () (%pca-pio *pca* #x24 lba nsec 2)))))              ; READ SECTORS EXT

(defun %pca-ours-p (lba nsec)
  "Whether the NSEC sectors at LBA are all inside one of the files the desk may write."
  (some (lambda (x) (and (member (first x) '(:log :seed :data)) (<= (second x) lba)
                         (<= (+ lba nsec) (+ (second x) (third x)))))
        *pcf-extents*))

(defun %pca-give-up (what)
  (unless (getf *pca* :read-only)
    (setf (getf *pca* :read-only) t)
    (%pca-say "~A failed (~S): nothing more is written until a restart" what (getf *pca* :failed)))
  nil)

(defun %pca-write (lba nsec)
  (and *pca* (not (getf *pca* :read-only)) (<= 1 nsec 64) (<= (+ lba nsec) (getf *pca* :sectors))
       (if (%pca-ours-p lba nsec) t (progn (incf *pcf-refused*) nil))
       (progn (setf (getf *pca* :dirty) t)
              (or (%pca-tries *pca* (lambda () (%pca-pio *pca* #x34 lba nsec 3)))     ; WRITE SECTORS EXT
                  (%pca-give-up (format nil "writing ~D sector~:P at ~D" nsec lba))))))

(defun pc-ata-sync ()
  "What was written is on the disk when this answers T."
  (or (null *pca*) (not (getf *pca* :dirty))
      (and (getf *pca* :read-only) (return-from pc-ata-sync nil))
      (let ((base (getf *pca* :base)) (ctl (getf *pca* :ctl)))
        (and (or (%pca-tries *pca* (lambda () (and (%pca-command base ctl (getf *pca* :unit) 0 0 #xEA)  ; FLUSH CACHE EXT
                                                   (%pca-wait base #x40 #x40 30000))))
                 (%pca-give-up "the cache flush"))
             (progn (setf (getf *pca* :dirty) nil) t)))))

;;; ---- the units T420-USB-DISK's functions reach ------------------------------------------------------
(defun %pca-data () (cdr (assoc :data *pcf-extents*)))              ; (LBA SECTORS BYTES)
(defun pc-ata-lun-read (lun lba nsec)
  (case lun
    (0 (%pca-read lba nsec))
    (1 (let ((x (%pca-data))) (and x (<= 0 lba) (<= (+ lba nsec) (second x)) (%pca-read (+ (first x) lba) nsec))))))
(defun pc-ata-lun-write (lun lba nsec)
  (case lun
    (0 (and (%pca-write lba nsec) (pc-ata-sync)))                    ; the log and the seed: at once
    (1 (let ((x (%pca-data))) (and x (<= 0 lba) (<= (+ lba nsec) (second x)) (%pca-write (+ (first x) lba) nsec))))))
(defun pc-ata-lun-sectors (lun)
  (case lun (0 (getf *pca* :sectors)) (1 (second (%pca-data)))))

;;; ---- finding it --------------------------------------------------------------------------------------
(defun pc-boot-partition ()
  "The boot volume's entry in the firmware's device path, as the first stage left it: (NUMBER FIRST-SECTOR
   SECTORS SIGNATURE), SIGNATURE the MBR's (a u32) -- or NIL: no such entry, or a GPT disk's."
  (when (and (= (mem-ref #x1D280 :u32) #x454C4946) (zerop (mem-ref #x1D28C :u32)))
    (let ((at (mem-ref #x1D288 :u32)))
      (when (and (> at #x100000) (= (mem-ref at :u32) #x55444F4D) (= (mem-ref (+ at 16) :u32) #x56524448)   ; "HDRV"
                 (= (mem-ref (+ at 56) :u8) 1) (= (mem-ref (+ at 57) :u8) 1))                       ; an MBR, signed by it
        (flet ((u64 (o) (+ (mem-ref (+ at o) :u32) (* 4294967296 (mem-ref (+ at o 4) :u32)))))
          (list (mem-ref (+ at 20) :u32) (u64 24) (u64 32) (mem-ref (+ at 40) :u32)))))))

(defun %pca-channels ()
  "The IDE channels of the PCI bus's controllers: (BDF COMMAND-BLOCK CONTROL-BLOCK) each."
  (let ((out nil))
    (flet ((cfg (b d f r) (modus-int::pci-config-read b d f r)))
      (dotimes (bus 8 (nreverse out))
        (dotimes (dev 32)
          (unless (= (logand (cfg bus dev 0 0) #xFFFF) #xFFFF)
            (dotimes (fn (if (logbitp 23 (cfg bus dev 0 #xC)) 8 1))
              (when (and (/= (logand (cfg bus dev fn 0) #xFFFF) #xFFFF) (= (ash (cfg bus dev fn 8) -16) #x0101))
                (let ((prog-if (ldb (byte 8 8) (cfg bus dev fn 8))))
                  (modus-int::pci-config-write bus dev fn 4 (logior (logand (cfg bus dev fn 4) #xFFFF) 1))
                  (dotimes (ch 2)
                    (if (logbitp (* 2 ch) prog-if)                             ; native: BARs; else the PC's own ports
                        (let ((a (logand (cfg bus dev fn (+ #x10 (* 8 ch))) #xFFFC))
                              (c (logand (cfg bus dev fn (+ #x14 (* 8 ch))) #xFFFC)))
                          (when (and (plusp a) (plusp c)) (push (list (list bus dev fn) a (+ c 2)) out)))
                        (push (list (list bus dev fn) (if (zerop ch) #x1F0 #x170) (if (zerop ch) #x3F6 #x376)) out))))))))))))

(defun %pca-identify (bdf base ctl unit)
  "The disk that is UNIT on a channel, as *PCA* would hold it, or NIL: nothing there, or not a 48-bit disk."
  (%pca-out ctl 2)                                                        ; no interrupts: polled
  (%pca-out (+ base 6) (logior #xA0 (ash unit 4))) (%pca-settle ctl)
  (unless (member (%pca-status base) '(0 #x7F #xFF))                          ; no drive, or no wires
    (when (%pca-idle base 1000)
      (dolist (r '(2 3 4 5)) (%pca-out (+ base r) 0))
      (%pca-out (+ base 7) #xEC) (%pca-settle ctl)                          ; IDENTIFY DEVICE
      (when (and (plusp (%pca-status base)) (%pca-wait base #x08 #x08 5000)
                 (zerop (logior (%pca-in (+ base 4)) (%pca-in (+ base 5)))))  ; else a CD drive's signature
        (%pca-move 2 base #x30000 256)
        (flet ((w (i) (mem-ref (+ #x30000 (* 2 i)) :u16)))
          (let ((model (string-right-trim " " (let ((s (make-string 40)))
                                                (dotimes (i 20 s)
                                                  (setf (char s (* 2 i)) (code-char (ash (w (+ 27 i)) -8))
                                                        (char s (+ 1 (* 2 i))) (code-char (logand (w (+ 27 i)) 255)))))))
                (big (logbitp 10 (w 83))) (sectors (+ (w 100) (* 65536 (w 101)) (* 4294967296 (w 102)))))
            (%pca-settle ctl)
            (and big (plusp sectors)
                 (list :base base :ctl ctl :unit unit :sectors sectors :model model :dirty nil :failed nil :read-only nil :bdf bdf))))))))

(defun %pca-boot-disk-p (part)
  "Whether *PCA*'s partition table has PART (PC-BOOT-PARTITION's) as it was when the firmware read it."
  (destructuring-bind (number start sectors signature) part
    (and (<= 1 number 4) (%pca-read 0 1)
         (let ((e (+ #x30000 446 (* 16 (- number 1)))))
           (and (= (mem-ref #x301FE :u16) #xAA55) (= (%pca-u32 #x301B8) signature)
                (= (%pca-u32 (+ e 8)) start) (= (%pca-u32 (+ e 12)) sectors))))))
(defun %pca-u32 (a) (+ (mem-ref a :u8) (ash (mem-ref (+ a 1) :u8) 8) (ash (mem-ref (+ a 2) :u8) 16) (ash (mem-ref (+ a 3) :u8) 24)))

(defun pc-ata-take ()
  "Take the disk the desk was booted from, if an IDE controller has it and it holds the desk's files
   (pc-files.lisp PC-CARD-FIND).  T, or NIL with *PCA* NIL."
  (setq *pca* nil)
  (let ((part (pc-boot-partition)))
    (when part
      (dolist (c (%pca-channels))
        (dotimes (unit 2)
          (setq *pca* (%pca-identify (first c) (second c) (third c) unit))
          (when *pca*
            (cond ((not (%pca-boot-disk-p part))
                   (%pca-say "~A on ~X, unit ~D: not what this desk was booted from, left alone" (getf *pca* :model) (second c) unit))
                  ((pc-card-find)
                   (%pca-say "~A on ~X, unit ~D, ~D MB: booted from its partition ~D; the desk's log~:[~;, data volume (~:*~D MB)~] there"
                             (getf *pca* :model) (second c) unit (floor (getf *pca* :sectors) 2048) (first part)
                             (and (%pca-data) (floor (second (%pca-data)) 2048)))
                   (return-from pc-ata-take t))
                  (t (%pca-say "~A: booted from, but no LOG.TXT and SEED.BIN on its partition ~D: not written to"
                               (getf *pca* :model) (first part))
                     (setq *pca* nil *pcf-extents* nil)
                     (return-from pc-ata-take nil)))
            (setq *pca* nil)))))
    nil))
