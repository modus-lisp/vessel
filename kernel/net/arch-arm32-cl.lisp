;;;; arch-arm32-cl.lisp -- the network adapter for the BARE-METAL arm32 CL image
;;;; (mvm/build-arm32-cl-repl.lisp, boot/boot-arm32-cl.lisp): QEMU virt's PCI and its E1000.
;;;;
;;;; The i386 adapter's contract (arch-i386-cl.lisp), on a 30-bit arm32 tower.  Spliced AFTER
;;;; e1000.lisp, as i386's is: under last-defun-wins only a later definition replaces the
;;;; driver's identity seams (E1000-MAP-BAR, E1000-DMA-ADDR, %MMIO-READ32 / -WRITE32).
;;;;
;;;; MEMORY.  Nothing a device can reach may move, and MEM-REF names only addresses below 2^29:
;;;;   - THE NET BLOCK, VA #x03800000 .. #x03C00000 (+ARM32-NET-BLOCK+), RAM inside the image's
;;;;     own mapping (VA = PA - R), which the boot stub keeps out of its page pool in a network
;;;;     build -- so a buffer's DMA address is its VA plus the board's RAM base;
;;;;   - QEMU virt's PCI ECAM, bus 0 (PA #x3F000000 with highmem=off), at VA #x0E000000, and the
;;;;     PCI memory window's first megabyte (PA #x10000000), where PCI-ASSIGN-BARS puts the
;;;;     E1000's registers, at VA #x0E100000 -- the virt board's :LOW-MAPS.
;;;; REGISTERS are one 32-bit access each (a :U32 MEM-REF store is two halves here): the MMIO
;;;; traps through the stub page's scratch words, as the iPhone's kernel does (%IP-OUT32).

(in-package :modus.board)

;; QEMU virt's RAM base R #x40000000; ECAM bus 0 at VA #x0E000000; the PCI window's PA
;; #x10000000 at VA #x0E100000 (the board's :LOW-MAPS).  Literals: constants of these names
;; collided with the kernel's in the build's global-package check.


(defun %arm32-in32 (va)
  (setf (mem-ref #x1300 :u32) va)
  (mmio-do-read32)
  (mem-ref #x1308 :u32))
(defun %arm32-out32 (va val)
  (setf (mem-ref #x1300 :u32) va)
  (setf (mem-ref #x1308 :u32) val)
  (mmio-do-write32)
  val)

;; ============================================================
;; PCI: ECAM bus 0, and the BARs no firmware assigned
;; ============================================================
(defun %ecam (dev fn reg) (+ #x0E000000 (logior (ash dev 15) (ash fn 12) (logand reg #xFFC))))
(defun pci-config-read (bus dev fn reg)
  (if (zerop bus) (%arm32-in32 (%ecam dev fn reg)) #xFFFFFFFF))
(defun pci-config-write (bus dev fn reg val)
  (when (zerop bus) (%arm32-out32 (%ecam dev fn reg) val)))

(declaim (overridable pci-assign-bars))
(defun pci-assign-bars ()
  "BAR 0 of every device on bus 0, from the PCI window's start, memory decoding on."
  (let ((next #x10000000))
    (dotimes (dev 32)
      (unless (eql (pci-config-read 0 dev 0 0) #xFFFFFFFF)
        (pci-config-write 0 dev 0 #x10 #xFFFFFFFF)
        (let ((mask (pci-config-read 0 dev 0 #x10)))
          (unless (or (zerop mask) (logtest mask 1))           ; an I/O BAR: none here
            (let* ((size (+ (logxor (logand mask #xFFFFFFF0) #xFFFFFFFF) 1))
                   (at (* size (ceiling next size))))
              (pci-config-write 0 dev 0 #x10 at)
              (pci-config-write 0 dev 0 4 (logior (pci-config-read 0 dev 0 4) 6))
              (setq next (+ at size)))))))))

;; ============================================================
;; The E1000's seams (e1000.lisp)
;; ============================================================
(defun e1000-map-bar (phys) (+ #x0E100000 (- phys #x10000000)))
(defun e1000-dma-addr (addr) (+ addr #x40000000))
(defun %mmio-read32 (addr) (%arm32-in32 addr))
(defun %mmio-write32 (addr val) (%arm32-out32 addr val))

;; THE NET BLOCK (VA #x03800000, 4 MB): the E1000's rings and buffers, then the state
(defun e1000-rx-desc-base () #x03800000)   ; 128 x 16
(defun e1000-tx-desc-base () #x03801000)   ; 64 x 16
(defun e1000-rx-buf-base ()  #x03810000)   ; 128 x 2048
(defun e1000-tx-buf-base ()  #x03850000)   ; 64 x 1536
(declaim (overridable e1000-state-base))
(defun e1000-state-base ()   #x03860000)
(declaim (overridable fe-scratch-base))
(defun fe-scratch-base ()    #x03860900)
(declaim (overridable ssh-conn-base))
(defun ssh-conn-base ()      #x03880000)
(declaim (overridable ssh-ipc-base))
(defun ssh-ipc-base ()       #x03900000)

;; ============================================================
;; Timing / serial / entropy
;; ============================================================
;; About 100 us of real time, on the board's clock (GET-INTERNAL-REAL-TIME: microseconds).
(defun io-delay ()
  (let ((t0 (get-internal-real-time)))
    (loop (when (>= (- (get-internal-real-time) t0) 100) (return nil)))))
(defun %serial-byte (b) (write-char-serial b))
(defun arch-seed-random ()
  (let ((s (logand (get-internal-real-time) #xFFFFFF)))
    (if (zerop s) 42 s)))
(defun print-hex-digit (n)
  (if (< n 10) (%serial-byte (+ n 48)) (%serial-byte (+ n 55))))
(defun print-hex-byte (b)
  (print-hex-digit (logand (ash b -4) 15))
  (print-hex-digit (logand b 15)))
(defun print-hex32 (n)
  (print-hex-byte (logand (ash n -24) 255))
  (print-hex-byte (logand (ash n -16) 255))
  (print-hex-byte (logand (ash n -8) 255))
  (print-hex-byte (logand n 255)))
