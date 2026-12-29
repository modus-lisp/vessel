;;;; pc-ata.lisp -- a disk behind an IDE-programmed controller, for pc-disk.lisp (x64 desk).
;;;;
;;;; WHICH MACHINES.  PCI class 01/01: every PC to about 2008, and later ones whose firmware runs its
;;;; SATA ports "in compatibility mode" -- the ThinkPad T420 here, whose setup is locked that way.
;;;;
;;;; THE DRIVE (ATA-6 on).  48-bit addressed PIO, polled, through the desk's disk buffer at #x30000
;;;; (64 sectors).  16 bits at a time: the T420's controller (8086:1C01) reads its data port 32 bits
;;;; wide but ignores a 32-bit write to it -- the drive kept waiting for the sector (QEMU's takes both).
;;;; That is 3 MB/s, so where the controller can be a bus master and proves it, a transfer is DMA
;;;; (READ / WRITE DMA EXT), polled as well, to and from the same buffer.  PROVES IT: the first read, and
;;;; the first write, are done both ways and compared; one that differs or fails leaves the disk to PIO for good.
;;;; A write is durable after FLUSH CACHE EXT, which fs-fat asks for at each of its barriers.

(in-package :cl-user)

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
          (wrap '(#x8B #x4B #x04 #x8B #x73 #x08 #xFC #x66 #xF3 #x6F))          ; ... mov esi,[rbx+8]; cld; rep outsw
          (wrap '(#x8B #x43 #x04 #xEF)))))                                     ; mov eax,[rbx+4]; out dx,eax
(defvar *pca-io* nil "The routines: in8 out8 insw outsw out32.")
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

;;; ---- DMA --------------------------------------------------------------------------------------------
;;; The bus master's ports, eight for a channel: +0 command (1 start, 8 to memory), +2 status (1 active, 2 error, 4
;;; interrupt; written ones clear), +4 the table of pieces: address, then length, bit 31 on the last.
(defconstant +pca-prd+ #x0F4FF120)                                        ; 8 bytes, beside the arguments above
(defconstant +pca-check+ #x0F558000)                                       ; 32 KB: what the other way brought

(defun %pca-out32 (port v)
  (setf (mem-ref +pca-args+ :u32) port (mem-ref (+ +pca-args+ 4) :u32) v) (funcall (%pca-io 4)))

(defun %pca-dma (d command lba nsec write)
  "NSEC sectors at LBA of drive D from or to #x30000 by DMA.  T when it all went."
  (let ((base (getf d :base)) (bm (getf d :bm)))
    (setf (mem-ref +pca-prd+ :u32) #x30000 (mem-ref (+ +pca-prd+ 4) :u32) (logior #x80000000 (* 512 nsec)))
    (%pca-out bm 0) (%pca-out32 (+ bm 4) +pca-prd+) (%pca-out (+ bm 2) 6)
    (and (%pca-command base (getf d :ctl) (getf d :unit) lba nsec command)
         (let ((end (+ (get-internal-real-time) (* 5 internal-time-units-per-second))) (ok nil))
           (%pca-out bm (if write 1 9))
           (loop
             (let ((b (%pca-in (+ bm 2))) (s (%pca-in (getf d :ctl))))
               (when (or (logtest b 2) (and (not (logbitp 7 s)) (logtest s #x21))) (return))
               (when (and (not (logtest b 1)) (not (logtest s #x88))) (setq ok t) (return)))
             (when (> (get-internal-real-time) end) (return)))
           (%pca-out bm 0)
           (%pca-status base)                                              ; and its interrupt is seen
           ok))))

(defun %pca-same-p (nsec)
  "Whether the buffer has what +PCA-CHECK+ has."
  (dotimes (i (* 128 nsec) t) (unless (= (mem-ref (+ #x30000 (* 4 i)) :u32) (mem-ref (+ +pca-check+ (* 4 i)) :u32)) (return nil))))
(defun %pca-keep (nsec) (dotimes (i (* 128 nsec)) (setf (mem-ref (+ +pca-check+ (* 4 i)) :u32) (mem-ref (+ #x30000 (* 4 i)) :u32))))

(defun %pca-transfer (d lba nsec write)
  "NSEC sectors at LBA, by DMA once it has been seen to work, else by PIO."
  (flet ((pio () (if write (%pca-pio d #x34 lba nsec 3) (%pca-pio d #x24 lba nsec 2)))
         (dma () (if write (%pca-dma d #x35 lba nsec t) (%pca-dma d #x25 lba nsec nil)))
         (state (new) (setf (cdr (assoc write (getf d :dma))) new)
           (%pcd-say "~A by ~A" (if write "writes" "reads") (if (eq new :yes) "DMA" "PIO: its DMA did not do"))))
    (case (and (getf d :bm) (cdr (assoc write (getf d :dma))))
      (:yes (or (dma) (progn (state :no) nil)))                         ; tried again (%PCA-TRIES), by PIO
      (:new
       (cond ((not write)
              (and (pio)
                   (progn (%pca-keep nsec)
                          (dotimes (i (* 128 nsec)) (setf (mem-ref (+ #x30000 (* 4 i)) :u32) #x5AA5F00F))
                          (cond ((and (dma) (%pca-same-p nsec)) (state :yes) t) (t (state :no) nil)))))
             (t (%pca-keep nsec)
                (let ((went (and (dma) (%pca-pio d #x24 lba nsec 2) (%pca-same-p nsec))))
                  (dotimes (i (* 128 nsec)) (setf (mem-ref (+ #x30000 (* 4 i)) :u32) (mem-ref (+ +pca-check+ (* 4 i)) :u32)))
                  (state (if went :yes :no))
                  went))))                                                ; what was to be written is in the buffer again
      (t (pio)))))

(defun %pca-tries (d thunk)
  (%pcd-tries thunk
              (lambda ()
                (setf (cdr (getf d :failed)) (list :status (%pca-status (getf d :base)) :error (%pca-in (+ (getf d :base) 1))))
                (%pca-reset (getf d :base) (getf d :ctl)))))

;;; ---- finding it --------------------------------------------------------------------------------------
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
  "The disk that is UNIT on a channel, opened, or NIL: nothing there, or not a 48-bit disk."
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
                 (%pca-disk bdf base ctl unit sectors model))))))))

(defun %pca-bus-master (bdf base)
  "The bus master's ports for the channel at BASE, or NIL: the controller at BDF has none."
  (destructuring-bind (b d f) bdf
    (let ((bar (modus-int::pci-config-read b d f #x20)))
      (when (and (logbitp 15 (modus-int::pci-config-read b d f 8)) (logbitp 0 bar) (plusp (logand bar #xFFF0)))
        (modus-int::pci-config-write b d f 4 (logior (logand (modus-int::pci-config-read b d f 4) #xFFFF) 5))
        ;; the second channel's: of the two at the PC's own ports, #x170; of two with BARs, the third BAR's
        (+ (logand bar #xFFF0)
           (if (or (= base #x170) (and (/= base #x1F0) (= base (logand (modus-int::pci-config-read b d f #x18) #xFFFC)))) 8 0))))))

(defun %pca-disk (bdf base ctl unit sectors model)
  "The disk as pc-disk.lisp has it."
  (let ((d (list :base base :ctl ctl :unit unit :failed (list :last) :bm (%pca-bus-master bdf base) :dma (list (cons nil :new) (cons t :new)))))
    (list :model model :sectors sectors :where (format nil "~{~X:~X.~X~} port ~X, unit ~D" bdf base unit)
          :read (lambda (lba n) (%pca-tries d (lambda () (%pca-transfer d lba n nil))))
          :write (lambda (lba n) (%pca-tries d (lambda () (%pca-transfer d lba n t))))
          :flush (lambda ()
                   (%pca-tries d (lambda () (and (%pca-command base ctl unit 0 0 #xEA)         ; FLUSH CACHE EXT
                                                 (%pca-wait base #x40 #x40 30000)))))
          :why (lambda () (format nil "~(~{~A ~X~^, ~}~)" (rest (getf d :failed)))))))

(defun %pca-disks ()
  (loop for c in (%pca-channels)
        append (loop for unit below 2 collect (let ((c c) (unit unit)) (lambda () (%pca-identify (first c) (second c) (third c) unit))))))
(pcd-driver '(1 #x12) '%pca-disks)
