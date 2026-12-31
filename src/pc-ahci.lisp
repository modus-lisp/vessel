;;;; pc-ahci.lisp -- a disk behind an AHCI controller, for pc-disk.lisp (x64 desk).
;;;;
;;;; PCI class 01/06/01: the SATA ports of nearly every PC from about 2008 on.  The controller's
;;;; registers are BAR5: a global block, then #x80 bytes a port.  A port reads a command list (up to
;;;; 32 headers) from memory, each header naming a table with the command as the drive will get it (a
;;;; "FIS") and the places its data goes; the drive's answers are written to memory too.  One command
;;;; at a time here, polled: bit 0 of PxCI set to start it, clear when it is done.
;;;;
;;;; ONLY THE PORTS WITH A DISK ON THEM ARE TOUCHED, one after another (pc-disk.lisp opens a disk, looks at
;;;; its partition table and closes it when it is not the one booted from), and the controller is not
;;;; reset: the firmware has just been using it.
;;;;
;;;; MEMORY: 4 KB at +PCD-AHCI-AREA+: +0 the command list (1 KB), +#x400 the drive's answers (256
;;;; bytes), +#x500 the one command table (the command, and at +#x580 its one place for data: 4 MB at most).

(in-package :cl-user)

(defun %ahc-r (a) (modus-int::%mmio-read32 a))
(defun %ahc-w (a v) (modus-int::%mmio-write32 a (logand v #xFFFFFFFF)))

(defun %ahc-stop (p)
  "Port P (its registers' address) neither starting commands nor writing answers.  T, or NIL: it hangs."
  (%ahc-w (+ p #x18) (logand (%ahc-r (+ p #x18)) (lognot 1)))                  ; PxCMD.ST
  (and (%px-wait (lambda () (not (logbitp 15 (%ahc-r (+ p #x18))))) 500)        ; CR
       (progn (%ahc-w (+ p #x18) (logand (%ahc-r (+ p #x18)) (lognot #x10)))      ; FRE
              (%px-wait (lambda () (not (logbitp 14 (%ahc-r (+ p #x18))))) 500))))  ; FR

(defun %ahc-start (p)
  "Port P running on our memory.  T once the drive is ready for a command."
  (let ((m +pcd-ahci-area+))
    (loop for o from 0 below 4096 by 4 do (%ahc-w (+ m o) 0))
    (%ahc-w p m) (%ahc-w (+ p 4) 0) (%ahc-w (+ p 8) (+ m #x400)) (%ahc-w (+ p #xC) 0)
    (%ahc-w (+ p #x30) #xFFFFFFFF) (%ahc-w (+ p #x10) #xFFFFFFFF) (%ahc-w (+ p #x14) 0)   ; errors and events cleared, no interrupts
    (%ahc-w (+ p #x18) (logior (%ahc-r (+ p #x18)) #x10))
    (and (%px-wait (lambda () (zerop (logand (%ahc-r (+ p #x20)) #x88))) 10000)      ; neither busy nor in a transfer
         (progn (%ahc-w (+ p #x18) (logior (%ahc-r (+ p #x18)) 1)) t))))

(defun %ahc-command (p command lba nsec bytes write &optional (ms 10000) (at #x30000))
  "COMMAND (48-bit) on port P, BYTES of data at AT.  T when the drive says it went well."
  (let* ((m +pcd-ahci-area+) (f (+ m #x500)))
    (%ahc-w f (logior #x8027 (ash command 16)))                                ; host to device, a command
    (%ahc-w (+ f 4) (logior (logand lba #xFFFFFF) (ash #x40 24)))
    (%ahc-w (+ f 8) (logand (ash lba -24) #xFFFFFF))
    (%ahc-w (+ f 12) nsec) (%ahc-w (+ f 16) 0)
    (%ahc-w (+ m #x580) at) (%ahc-w (+ m #x584) (ash at -32)) (%ahc-w (+ m #x588) 0) (%ahc-w (+ m #x58C) (max 0 (- bytes 1)))
    (%ahc-w (+ m 4) 0) (%ahc-w (+ m 8) f) (%ahc-w (+ m 12) 0)
    (%ahc-w m (logior 5 (if write #x40 0) (if (plusp bytes) #x10000 0)))         ; five words of command, one place
    (%ahc-w (+ p #x10) #xFFFFFFFF)
    (%ahc-w (+ p #x38) 1)
    (and (%px-wait (lambda () (or (zerop (logand (%ahc-r (+ p #x38)) 1)) (logbitp 30 (%ahc-r (+ p #x10))))) ms)
         (not (logbitp 30 (%ahc-r (+ p #x10))))
         (zerop (logand (%ahc-r (+ p #x20)) #x21))                               ; neither ERR nor DF
         (or (zerop bytes) (= (%ahc-r (+ m 4)) bytes)))))

(defun %ahc-again (p d)
  "After a command that failed: what the port said kept, the link reset if the drive still has it, running again."
  (setf (cdr d) (list :status (%ahc-r (+ p #x20)) :events (%ahc-r (+ p #x10)) :link (%ahc-r (+ p #x30))))
  (%ahc-stop p)
  (when (logtest (%ahc-r (+ p #x20)) #x88)
    (%ahc-w (+ p #x2C) (logior (logand (%ahc-r (+ p #x2C)) #xFF0) 1)) (%px-sleep 2)          ; COMRESET
    (%ahc-w (+ p #x2C) (logand (%ahc-r (+ p #x2C)) #xFF0))
    (%px-wait (lambda () (= (logand (%ahc-r (+ p #x28)) 15) 3)) 1000))
  (%ahc-start p))

(defun %ahc-open (bdf n p far)
  "The disk on port N (its registers at P), as pc-disk.lisp has it, or NIL.  FAR: the controller reaches memory past 4 GB."
  (when (and (%ahc-stop p) (%ahc-start p) (%ahc-command p #xEC 0 0 512 nil))        ; IDENTIFY DEVICE
    (flet ((w (i) (mem-ref (+ #x30000 (* 2 i)) :u16)))
      (let ((sectors (+ (w 100) (ash (w 101) 16) (ash (w 102) 32))) (d (list :last)))
        ;; 48-bit addresses, sectors of 512 bytes as addressed (word 106: bit 12, longer ones)
        (when (and (logbitp 10 (w 83)) (plusp sectors) (not (= (logand (w 106) #xD000) #x5000)))
          (list :model (%pcd-text #x30036 40 t) :sectors sectors :where (format nil "~{~X:~X.~X~} SATA port ~D" bdf n)
                :read (lambda (lba k) (%pcd-tries (lambda () (%ahc-command p #x25 lba k (* 512 k) nil)) (lambda () (%ahc-again p d))))
                :write (lambda (lba k) (%pcd-tries (lambda () (%ahc-command p #x35 lba k (* 512 k) t)) (lambda () (%ahc-again p d))))
                :straight (lambda (what lba k at)
                            (if (and (not far) (> (+ at (* 512 k)) #xFFFFFFFF)) :no
                                (%pcd-tries (lambda () (%ahc-command p (if (eq what :read) #x25 #x35) lba k (* 512 k) (eq what :write) 10000 at)) (lambda () (%ahc-again p d)))))
                :flush (lambda () (%pcd-tries (lambda () (%ahc-command p #xEA 0 0 0 nil 30000)) (lambda () (%ahc-again p d))))
                :close (lambda () (%ahc-stop p))
                :why (lambda () (format nil "~(~{~A ~X~^, ~}~)" (cdr d)))))))))

(defun %ahc-disks ()
  "Each AHCI port with an ATA disk on it."
  (loop for (bus dev fn) in (pc-pci-find '(#x010601))
        append (let ((b (pc-pci-bar bus dev fn 5 #x1100)) (bdf (list bus dev fn)))
                 (when b
                   (%ahc-w (+ b 4) (logior (%ahc-r (+ b 4)) #x80000000))                      ; AHCI, not IDE emulation
                   (when (and (>= (%ahc-r (+ b #x10)) #x10200) (logbitp 0 (%ahc-r (+ b #x24))))     ; the firmware's handoff (1.2)
                     (%ahc-w (+ b #x28) (logior (%ahc-r (+ b #x28)) 2))
                     (%px-wait (lambda () (not (logbitp 0 (%ahc-r (+ b #x28))))) 100)
                     (%px-wait (lambda () (not (logbitp 4 (%ahc-r (+ b #x28))))) 2000))
                   (loop for n below 32
                         for p = (+ b #x100 (* #x80 n))
                         when (and (logbitp n (%ahc-r (+ b #xC)))                          ; a port here
                                   (= (logand (%ahc-r (+ p #x28)) 15) 3)                    ; a drive, talking
                                   (= (%ahc-r (+ p #x24)) #x101))                           ; a disk, not a CD drive
                           collect (let ((n n) (p p)) (lambda () (%ahc-open bdf n p (logbitp 31 (%ahc-r b))))))))))
(pcd-driver '(#x12 1) '%ahc-disks)
