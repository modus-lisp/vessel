;;;; pc-nv.lisp -- NVIDIA cards: finding one on PCI, its registers, its name, and memory it can read.
;;;;
;;;; REGISTERS are BAR0 (16 MB, 32-bit non-prefetchable on every card so far, so below 4 GB and in
;;;; the UEFI stub's identity map, where the firmware's MTRRs make it uncached).  BAR1 (the
;;;; framebuffer aperture) and BAR3 (instance memory) are 64-bit prefetchable and may be above
;;;; 4 GB: mapped through NV-MAP.
;;;;
;;;; DMA MEMORY is the firmware's free RAM above 4 GB (the sized heap only takes RAM below it),
;;;; identity-mapped write-back by NV-MAP from its own page-table pool.  Only Conventional (type 7)
;;;; runs: the stub's own pages above 4 GB (a saved core read there) are LoaderData.

(in-package :cl-user)

(defun %nv-wait (pred ms)
  "Poll PRED until true or MS milliseconds pass: its value, or NIL."
  (let ((end (+ (get-internal-real-time)
                (ceiling (* ms internal-time-units-per-second) 1000))))
    (loop
      (let ((v (funcall pred)))
        (when v (return v)))
      (when (> (get-internal-real-time) end) (return nil)))))

(defun %nvg-w32 (pa v) (modus-int::%mmio-write32 pa (logand v #xFFFFFFFF)))

(defvar *nvq* nil "The graphics engine's channel on a card GSP-RM runs (pc-nv-gr.lisp), or NIL.")

(defun %nvg-r32 (pa) (mem-ref pa :u32))

(defvar *nv* nil "The card in use: a plist (:bdf :id :bar0 :bar1 :bar3 :boot0 :boot42 :chipset :name).")
(defvar *nv-log* nil "What bring-up said, newest first.")

(defvar *nv-echo* nil "True: bring-up's lines go to the serial console too (NV-BRINGUP).")

(defun %nv-say (fmt &rest args)
  (let ((s (apply #'format nil fmt args)))
    (push s *nv-log*)
    (when (fboundp 't4-log) (funcall 't4-log "nv: ~A" s))
    (when *nv-echo* (format t "~&nv: ~A~%" s) (finish-output))
    s))

(defun nv-r (off) (modus-int::%mmio-read32 (+ (getf *nv* :bar0) off)))
(defun nv-w (off v) (modus-int::%mmio-write32 (+ (getf *nv* :bar0) off) (logand v #xFFFFFFFF)))
(defun nv-mask (off clear set) (nv-w off (logior (logand (nv-r off) (lognot clear)) set)))

;;; Chipset codes: BOOT_42's architecture (bits 29:24) and implementation (23:20), as one number
;;; (Nova's NV_PMC_BOOT_42::chipset; the same values as nouveau's device table).
(defparameter *nv-chipsets*
  '((#x0E4 . "GK104") (#x0E6 . "GK106") (#x0E7 . "GK107") (#x0F0 . "GK110") (#x0F1 . "GK110B")
    (#x106 . "GK208B") (#x108 . "GK208")
    (#x162 . "TU102") (#x164 . "TU104") (#x166 . "TU106") (#x167 . "TU117") (#x168 . "TU116")
    (#x170 . "GA100") (#x172 . "GA102") (#x173 . "GA103") (#x174 . "GA104") (#x176 . "GA106")
    (#x177 . "GA107") (#x180 . "GH100")
    (#x192 . "AD102") (#x193 . "AD103") (#x194 . "AD104") (#x196 . "AD106") (#x197 . "AD107")))

(defun %nv-bar (bus dev fn reg)
  "The BAR at config offset REG: (address size 64-bit-p), the size found by the usual all-ones
   write (memory decoding off meanwhile), or NIL for an I/O or empty BAR."
  (let* ((lo (modus-int::pci-config-read bus dev fn reg))
         (wide (= (logand lo 6) 4))
         (hi (if wide (modus-int::pci-config-read bus dev fn (+ reg 4)) 0)))
    (unless (logbitp 0 lo)
      (let ((cmd (modus-int::pci-config-read bus dev fn 4)))
        (modus-int::pci-config-write bus dev fn 4 (logand cmd (lognot 2)))
        (modus-int::pci-config-write bus dev fn reg #xFFFFFFFF)
        (when wide (modus-int::pci-config-write bus dev fn (+ reg 4) #xFFFFFFFF))
        (let* ((slo (logand (modus-int::pci-config-read bus dev fn reg) (lognot #xF)))
               (shi (if wide (modus-int::pci-config-read bus dev fn (+ reg 4)) #xFFFFFFFF))
               (mask (logior slo (ash shi 32))))
          (modus-int::pci-config-write bus dev fn reg lo)
          (when wide (modus-int::pci-config-write bus dev fn (+ reg 4) hi))
          (modus-int::pci-config-write bus dev fn 4 cmd)
          (let ((size (1+ (logand (lognot mask) (if wide #xFFFFFFFFFFFFFFFF #xFFFFFFFF))))
                (addr (logior (logand lo (lognot #xF)) (ash hi 32))))
            ;; the whole address: a 64-bit BAR can sit on a 4 GB boundary (the 3090's BAR1 at 0x30000000000)
            (when (plusp addr)
              (list addr size wide))))))))

(defun nv-find ()
  "Every NVIDIA display controller (class 03xx) on the PCI bus: (bus dev fn id) each."
  (let ((out nil))
    (dotimes (bus 256)
      (dotimes (dev 32)
        (let ((id0 (modus-int::pci-config-read bus dev 0 0)))
          (unless (= (logand id0 #xFFFF) #xFFFF)
            (let ((fns (if (logbitp 23 (modus-int::pci-config-read bus dev 0 #xC)) 8 1)))
              (dotimes (fn fns)
                (let ((id (modus-int::pci-config-read bus dev fn 0)))
                  (when (and (= (logand id #xFFFF) #x10DE)
                             (= (ash (modus-int::pci-config-read bus dev fn 8) -24) 3))
                    (push (list bus dev fn id) out)))))))))
    (nreverse out)))

(defconstant +nv-pt-area+ #x0F540000 "32 pages of page tables: each maps 1 GB in 2 MB pages.")
(defvar *nv-pt-next* 0)

(defun %nv-pt-page ()
  (when (< *nv-pt-next* 8)         ; the rest of the area is the AHCI and NVMe drivers'
    (let ((pg (+ +nv-pt-area+ (* #x1000 *nv-pt-next*))))
      (setq *nv-pt-next* (+ *nv-pt-next* 1))
      (dotimes (i 1024) (modus-int::%mmio-write32 (+ pg (* 4 i)) 0))
      pg)))

(defun nv-map (pa bytes &key (cached nil))
  "Identity-map [PA, PA+BYTES) in 2 MB pages: write-back when CACHED, else uncached (registers,
   apertures).  T, or NIL when it could not (out of table pages, or a 1 GB page in the way)."
  (let ((pml4 #x10000) (flags (if cached #x83 #x9B)))              ; P RW PS, + PWT PCD uncached
    (loop for a from (logand pa (lognot #x1FFFFF)) below (+ pa bytes) by #x200000
          do (flet ((next (table index)
                      (let* ((e (+ table (* 8 index))) (v (mem-ref e :u32)))
                        (if (logbitp 0 v)
                            (if (logbitp 7 v) (return-from nv-map nil)
                                (logand (logior v (ash (mem-ref (+ e 4) :u32) 32)) #xFFFFFFFFFF000))
                            (let ((pg (%nv-pt-page)))
                              (unless pg (return-from nv-map nil))
                              (modus-int::%mmio-write32 (+ e 4) 0)
                              (modus-int::%mmio-write32 e (logior pg 3))
                              pg)))))
               (let* ((pdpt (next pml4 (logand (ash a -39) 511)))
                      (pd (next pdpt (logand (ash a -30) 511)))
                      (e (+ pd (* 8 (logand (ash a -21) 511)))))
                 (modus-int::%mmio-write32 (+ e 4) (ash a -32))
                 (modus-int::%mmio-write32 e (logior (logand a #xFFE00000) flags)))))
    t))

(defvar *nv-dma* nil "The DMA arena: (:lo :next :hi), physical = virtual.")

(defun nv-dma-arena (&optional (bytes (* 256 1024 1024)))
  "Take BYTES of free RAM above 4 GB (the largest Conventional run there), mapped write-back."
  (let ((best nil))
    (dolist (r (%pc-memmap))
      (destructuring-bind (ty lo hi) r
        (let ((lo (max lo (ash 1 32))))
          (when (and (= ty 7) (< lo hi) (or (null best) (> (- hi lo) (- (cdr best) (car best)))))
            (setq best (cons lo hi))))))
    (cond ((null best) (%nv-say "no free RAM above 4 GB for DMA") nil)
          (t (let* ((lo (* #x200000 (ceiling (car best) #x200000)))
                    (hi (min (+ lo bytes) (* #x200000 (floor (cdr best) #x200000)))))
               (cond ((< (- hi lo) (* 96 1024 1024))
                      (%nv-say "only ~D MB free above 4 GB" (ash (- hi lo) -20)) nil)
                     ((not (nv-map lo (- hi lo) :cached t))
                      (%nv-say "could not map the DMA arena at ~X" lo) nil)
                     (t (%nv-say "DMA arena ~X..~X (~D MB)" lo hi (ash (- hi lo) -20))
                        (setq *nv-dma* (list :lo lo :next lo :hi hi)))))))))

(defun nv-dma-alloc (bytes &optional (align #x1000))
  "BYTES of zeroed DMA memory from the arena, ALIGN-aligned: its physical address."
  (let* ((at (* align (ceiling (getf *nv-dma* :next) align))) (end (+ at bytes)))
    (when (> end (getf *nv-dma* :hi)) (error "nv: DMA arena full (~D more bytes)" bytes))
    (setf (getf *nv-dma* :next) end)
    (loop for o from 0 below bytes by 4 do (modus-int::%mmio-write32 (+ at o) 0))
    at))

(defun nv-copy-in (pa v &optional (start 0) (end (length v)))
  "Octets START..END of V into memory at PA (word-aligned), four at a time; a last partial word
   is padded with zeros.  V may be (ADDRESS . SIZE), a file in memory (pc-nv-fw.lisp): START and END given."
  (when (consp v)
    (let* ((from (+ (car v) start)) (n (- end start)) (whole (logand n -4)))
      (loop for i from 0 below whole by 4
            do (modus-int::%mmio-write32 (+ pa i) (mem-ref (+ from i) :u32)))
      (when (< whole n)
        (let ((w 0))
          (loop for i from whole below n do (setq w (logior w (ash (mem-ref (+ from i) :u8) (* 8 (- i whole))))))
          (modus-int::%mmio-write32 (+ pa whole) w))))
    (return-from nv-copy-in pa))
  (loop for j from start below end by 4
        for a from pa by 4
        do (modus-int::%mmio-write32
            a (logior (aref v j)
                      (if (< (+ j 1) end) (ash (aref v (+ j 1)) 8) 0)
                      (if (< (+ j 2) end) (ash (aref v (+ j 2)) 16) 0)
                      (if (< (+ j 3) end) (ash (aref v (+ j 3)) 24) 0))))
  pa)

(defun nv-take (&optional (found (first (nv-find))))
  "Enable the card at FOUND (from NV-FIND), map BAR0, name the chip.  *NV*, or NIL."
  (when found
    (destructuring-bind (bus dev fn id) found
      (let ((bar0 (%nv-bar bus dev fn #x10))
            (bar1 (%nv-bar bus dev fn #x14))
            (bar3 (%nv-bar bus dev fn #x1C)))
        (unless bar0 (%nv-say "~X:~X.~X: no BAR0" bus dev fn) (return-from nv-take nil))
        ;; memory decoding and bus mastering on (GSP and its booters DMA from system memory)
        (modus-int::pci-config-write bus dev fn 4 (logior (modus-int::pci-config-read bus dev fn 4) 6))
        (when (and (>= (first bar0) (ash 1 32)) (not (nv-map (first bar0) (second bar0))))
          (%nv-say "~X:~X.~X: BAR0 at ~X could not be mapped" bus dev fn (first bar0))
          (return-from nv-take nil))
        (setq *nv* (list :bdf (list bus dev fn) :id id :bar0 (first bar0)
                         :bar0-size (second bar0) :bar1 bar1 :bar3 bar3))
        (let* ((boot0 (nv-r 0)) (boot42 (nv-r #xA00))
               (chipset (if (zerop (logand boot42 #x3F000000))         ; Kepler: BOOT_0 alone names it
                            (logand (ash boot0 -20) #x1FF)
                            (logior (ash (logand (ash boot42 -24) #x3F) 4) (logand (ash boot42 -20) #xF))))
               (name (or (cdr (assoc chipset *nv-chipsets*)) (format nil "chipset ~X" chipset))))
          (setf (getf *nv* :boot0) boot0 (getf *nv* :boot42) boot42
                (getf *nv* :chipset) chipset (getf *nv* :name) name)
          (flet ((bar (b) (if b (format nil "~X (~D MB)" (first b) (ash (second b) -20)) "none")))
            (%nv-say "~X:~X.~X ~4,'0X:~4,'0X: ~A (boot0 ~8,'0X, boot42 ~8,'0X, rev ~X.~X); BAR0 ~A, BAR1 ~A, BAR3 ~A"
                     bus dev fn (logand id #xFFFF) (ash id -16) name boot0 boot42
                     (logand (ash boot42 -16) #xF) (logand (ash boot42 -12) #xF)
                     (bar bar0) (bar bar1) (bar bar3)))
          *nv*)))))
