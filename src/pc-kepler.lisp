;;;; pc-kepler.lisp -- NVIDIA Kepler (GK104..GK208: GTX 6xx/7xx) without firmware: the card is
;;;; driven by its registers, as nouveau's gk104 code does (nvkm/engine/fifo/gk104.c,
;;;; subdev/mmu/vmmgf100.c, engine/ce/gk104.c).  The card's own UEFI driver has already set up
;;;; clocks, memory and the screen.  This file: a GPU address space, a channel, a copy engine and its
;;;; queue; the rectangles above it are pc-nv-2d.lisp's.

(in-package :cl-user)

(defun nvk-kepler-p () (<= #xE0 (logand (ash (nv-r 0) -20) #x1FF) #x108))

(defun nvk-engines ()
  "The card's own table of engines (0x22700, nouveau's gk104_top_parse): (type engine runlist reset) each."
  (let ((out nil) (type nil) (engine nil) (runlist nil) (reset nil))
    (dotimes (i 64 (nreverse out))
      (let ((d (nv-r (+ #x22700 (* 4 i)))))
        (case (logand d 3)
          (2 (when (logbitp 5 d) (setq engine (ldb (byte 4 26) d)))
             (when (logbitp 4 d) (setq runlist (ldb (byte 4 21) d)))
             (when (logbitp 2 d) (setq reset (ldb (byte 5 9) d))))
          (3 (setq type (ldb (byte 29 2) d))))
        (unless (or (zerop (logand d 3)) (logbitp 31 d))
          (push (list type engine runlist reset) out)
          (setq type nil engine nil runlist nil reset nil))))))

;;; Page tables: a 40-bit space, 128 MB a directory entry (big pages of 128 KB: 0x100C80 bit 0
;;; clear), 32768 4 KB pages or 1024 big ones below it.  An entry of a table is 8 bytes.  The size of
;;; its page decides how the card lays a line out in memory, and the display reads only what big pages
;;; made: pictures are mapped with those.
(defun %nvk-pte (pa sysmem) (logior (ash pa -8) 1 (if sysmem (logior (ash 1 32) (ash 2 33)) 0)))

(defun %nvk-table (vas va big)
  "The page table (its VRAM address) for VA in VAS = (PGD . alist of (entry small big)), made when missing."
  (let* ((i (ash va -27)) (e (or (assoc i (cdr vas)) (car (push (list i nil nil) (cdr vas))))))
    (or (if big (third e) (second e))
        (let ((pt (if big (nv-vram-alloc #x2000) (nv-vram-alloc #x40000))))
          (if big (setf (third e) pt) (setf (second e) pt))
          (nv-vram-w64 (+ (car vas) (* 8 i))
                       (logior (if (second e) (logior (ash 1 32) (ash (second e) 24)) 0)
                               (if (third e) (logior 1 (ash (third e) -8)) 0)))
          pt))))

(defun nvk-map (vas va pa bytes sysmem)
  (let* ((big (and (not sysmem) (zerop (logand #x1FFFF (logior va pa bytes))))) (step (if big #x20000 #x1000)))
    (loop for o from 0 below bytes by step
          for a = (+ va o)
          do (nv-vram-w64 (+ (%nvk-table vas a big) (* 8 (if big (ldb (byte 10 17) a) (ldb (byte 15 12) a))))
                          (%nvk-pte (+ pa o) sysmem))))
  va)

(defun nvk-map* (vas va pa bytes flags)
  "VRAM PA at VA in 4 KB pages with the entry's FLAGS (2: only the engine itself may use it).  What the CPU writes
   by NV-VRAM-W32 and an engine reads must be mapped so: memory in big pages lies across the card's channels in
   another order than the register window sees."
  (loop for o from 0 below bytes by #x1000 for a = (+ va o)
        do (nv-vram-w64 (+ (%nvk-table vas a nil) (* 8 (ldb (byte 15 12) a))) (logior flags (%nvk-pte (+ pa o) nil))))
  va)

(defun nvk-flush (vas &optional hub-only)
  "Have the MMU drop what it cached of VAS (gf100_vmm_invalidate)."
  (%nv-wait (lambda () (plusp (logand (nv-r #x100C80) #x00FF0000))) 2000)
  (nv-w #x100CB8 (ash (ash (car vas) -12) 4))
  (nv-w #x100CBC (logior #x80000001 (if hub-only 4 0)))
  (%nv-wait (lambda () (logbitp 15 (nv-r #x100C80))) 2000))

(defun %nvk-vas (limit)
  "A new address space and the instance block naming it: (VAS . INST)."
  (let ((pgd (nv-vram-alloc #x10000 #x10000)) (inst (nv-vram-alloc #x1000)))
    (nv-vram-w64 (+ inst #x200) pgd)
    (nv-vram-w64 (+ inst #x208) (- limit 1))
    (cons (list pgd) inst)))

(defun nvk-state ()
  "The registers that say why a channel does not run."
  (flet ((r (o) (format nil "~X=~8,'0X" o (nv-r o))))
    (let* ((units (nv-r #x259C)) (e (getf *nvc* :engine)))
      (list :intr (r #x2100) :bind (r #x252C) :sched (r #x254C) :chsw (r #x256C) :engine (and e (r (+ #x2640 (* 8 e))))
            :chan (list (r #x800008) (r #x80000C))
            :faults (loop for u below 32 when (logbitp u units)
                          collect (cons u (loop for k below 4 collect (r (+ #x2800 (* 16 u) (* 4 k))))))
            :pbdma (loop for p in (getf *nvc* :pbdmas) for b = (* p #x2000)
                         collect (list p (r (+ #x40108 b)) (r (+ #x40148 b)) (r (+ #x40120 b)) (r (+ #x400C0 b)) (r (+ #x400C4 b))))
            :ce (let ((c (getf *nvc* :ce-base))) (and c (list (r (+ c #x908)) (r (+ c #xF14)))))
            :get (nv-gp-get)))))

(defun nv-gp-get () (modus-int::%mmio-read32 (+ (getf *nvc* :bar1-userd) #x88)))

(defun %nvk-channel (chid inst userd gpfifo entries runl rl &optional others)
  "Channel CHID described in its instance block INST, and run: its queue of ENTRIES at the engine's address GPFIFO,
   with the OTHERS on run list RL, which is written at RUNL (gk104_chan_ramfc_write and what follows)."
  (loop for (o v) in (list (list #x08 userd) (list #x0C (ash userd -32)) '(#x10 #xFACE) '(#x30 #xFFFFF902)
                           (list #x48 gpfifo) (list #x4C (logior (ash gpfifo -32) (ash (- (integer-length entries) 1) 16)))
                           '(#x84 #x20400000) '(#x94 #x30000FFF) '(#x9C #x100) '(#xAC #x1F) '(#xE4 #x20)
                           (list #xE8 chid) '(#xB8 #xF8000000) '(#xF8 #x10003080) '(#xFC #x10000010))
        do (nv-vram-w32 (+ inst o) v))
  (loop for c in (cons chid others) for a from runl by 8 do (nv-vram-w32 a c) (nv-vram-w32 (+ a 4) 0))
  (nv-vram-r32 runl)
  (let ((c (+ #x800000 (* 8 chid))))
    (nv-mask (+ c 4) #x000F0000 (ash rl 16))
    (nv-w c (logior #x80000000 (ash inst -12)))
    (nv-mask (+ c 4) 0 #x400)
    (nv-mask #x2630 (ash 1 rl) 0)
    (nv-w #x2270 (ash runl -12))
    (nv-w #x2274 (+ (ash rl 20) 1 (length others)))
    (unless (%nv-wait (lambda () (not (logbitp 20 (nv-r (+ #x2284 (* 8 rl)))))) 2000)
      (%nv-say "run list ~D was not taken" rl))))

(defun nvk-vram-top ()
  "The end of the memory that is in one piece from address 0: what each partition has as much as the smallest, less the
   last megabyte, the firmware's (gf100_ram_oneinit)."
  (- (ash (* (nv-r #x22438) (loop for i below (nv-r #x22438) minimize (nv-r (+ #x11020C (* i #x1000))))) 20) #x100000))

(defun nvk-ce-up (&key (gpfifo-entries 1024) (chid 1))
  "After NV-TAKE and NV-DMA-ARENA: PFIFO on, BAR1 virtual with the channel's USERD in it, one
channel on a copy engine's own run list.  *NVC*."
  (unless (nvk-kepler-p) (error "nv: not a Kepler card (~8,'0X)" (nv-r 0)))
  (let* ((ces (remove-if-not (lambda (e) (member (first e) '(1 2))) (nvk-engines)))
         (ce (or (first ces) (error "nv: no copy engine with its own run list")))
         (bar1 (first (getf *nv* :bar1))))
    (setq *nvc* (list :kepler t :window nil :vram-top (nvk-vram-top) :vram-floor #x08000000   ; the firmware's screen is at the bottom
                      :va-next #x200000 :engine (second ce) :ce-base (+ #x104000 (* #x1000 (- (first ce) 1)))))
    (nv-mask #x100C80 1 0)                                 ; big pages of 128 KB: the tables' shape (the firmware left 64)
    ;; the page the card's flushes of system memory go to; PFIFO reset, the copy engine on
    (nv-w #x100C10 (ash (nv-dma-alloc #x1000) -8))
    (nv-mask #x200 (logior #x100 (ash 1 (fourth ce))) 0) (nv-r #x200)
    (nv-mask #x200 0 (logior #x100 (ash 1 (fourth ce)))) (nv-r #x200)
    (let* ((n (progn (nv-w #x204 #xFFFFFFFF) (logcount (nv-r #x204))))
           (chan (%nvk-vas (ash 1 40))) (vas (car chan)) (inst (cdr chan))
           (bar (%nvk-vas (second (getf *nv* :bar1))))
           (users (nv-vram-alloc #x1000)) (userd (+ users (* #x200 chid)))   ; a write's place in BAR1 names the channel
           (pb (nv-dma-alloc #x10000)) (gpfifo (nv-dma-alloc (* 8 gpfifo-entries))) (sem (nv-dma-alloc #x1000))
           (runl (nv-vram-alloc #x1000)))
      (setf (getf *nvc* :vas) vas (getf *nvc* :inst) inst (getf *nvc* :userd) userd
            (getf *nvc* :pbdmas) (loop for p below n when (logbitp (third ce) (nv-r (+ #x2390 (* 4 p)))) collect p)
            (getf *nvc* :bar1-userd) (+ bar1 (* #x200 chid)) (getf *nvc* :put) 0)
      (nv-w #x204 (- (ash 1 n) 1))
      (nv-mask #x2A04 #xBFFFFFFF #xBFFFFFFF)
      (dotimes (p n)
        (let ((b (* p #x2000)))
          (nv-mask (+ #x4013C b) #x10000100 0)
          (nv-w (+ #x40108 b) #xFFFFFFFF) (nv-w (+ #x4010C b) #xFFFFFEFF)
          (nv-w (+ #x40148 b) #xFFFFFFFF) (nv-w (+ #x4014C b) #xFFFFFFFF)))
      ;; BAR1: virtual, USERD at its start; PFIFO watches writes there
      (nvk-map (car bar) 0 users #x1000 nil)
      (setf (getf *nvc* :bar1-vas) (car bar))
      (nv-w #x1704 (logior #x80000000 (ash (cdr bar) -12)))
      (nvk-flush (car bar) t)
      (nv-w #x2254 #x10000000)
      (nv-w #x2100 #xFFFFFFFF) (nv-w #x2140 #x7FFFFFFF)
      ;; the channel's buffers
      (setf (getf *nvc* :pb) (list pb (nvk-map vas (+ +nv-va+ 0) pb #x10000 t))
            (getf *nvc* :gpfifo) (list gpfifo (nvk-map vas (+ +nv-va+ #x10000) gpfifo (* 8 gpfifo-entries) t) gpfifo-entries)
            (getf *nvc* :sem) (list sem (nvk-map vas (+ +nv-va+ #x20000) sem #x1000 t)))
      (nvk-flush vas)
      (%nvk-channel chid inst userd (+ +nv-va+ #x10000) gpfifo-entries runl (third ce))
      (setf (getf *nvc* :ce) ce)
      (%nv-say "Kepler channel ~D on copy engine ~D: run list ~D, ~D PBDMAs, its own ~A"
               chid (- (first ce) 1) (third ce) n (getf *nvc* :pbdmas))
      *nvc*)))

;;; What pc-nv-2d.lisp needs of a driver: this one's, or, for a card NVIDIA's own firmware runs (*NVC*'s :RM),
;;; pc-nv-ce.lisp's
(defun nv-vas-alloc (bytes &key sysmem (align #x1000))
  "BYTES of fresh memory (VRAM in big pages, not zeroed, or the DMA arena when SYSMEM) at the next free VA: (pa va)."
  (when (getf *nvc* :rm) (return-from nv-vas-alloc (funcall 'nvr-vas-alloc bytes :sysmem sysmem :align align)))
  (let* ((n (if sysmem bytes (* #x20000 (ceiling bytes #x20000))))
         (pa (if sysmem (nv-dma-alloc n align) (nv-vram-alloc n #x20000 nil)))
         (off (* #x20000 (ceiling (getf *nvc* :va-next) #x20000))))
    (setf (getf *nvc* :va-next) (+ off n))
    (list pa (nv-vas-map off pa n sysmem))))

(defun nv-vas-map (offset pa bytes sysmem)
  (when (getf *nvc* :rm) (return-from nv-vas-map (funcall 'nvr-vas-map offset pa bytes sysmem)))
  (prog1 (nvk-map (getf *nvc* :vas) (+ +nv-va+ offset) pa bytes sysmem)
    (nvk-flush (getf *nvc* :vas))))

(defun nv-ce-kick (words)
  (when (getf *nvc* :rm) (return-from nv-ce-kick (funcall 'nvr-ce-kick words)))
  (destructuring-bind (pb pb-va) (getf *nvc* :pb)
    (destructuring-bind (gp gp-va n) (getf *nvc* :gpfifo)
      (declare (ignore gp-va))
      (when (> (length words) #x4000) (error "nv: ~D dwords is past the 64 KB pushbuffer" (length words)))
      (let ((off (or (getf *nvc* :pb-off) 0)) (put (getf *nvc* :put)) (next nil))
        (setq next (mod (+ put 1) n))
        (when (> (+ off (* 4 (length words))) #x10000) (nv-ce-sync) (setq off 0))
        (when (= next (nv-gp-get)) (nv-ce-sync))
        (loop for w in words for o from off by 4 do (%nvg-w32 (+ pb o) w))
        (setf (getf *nvc* :pb-off) (+ off (* 4 (length words))))
        (%nvg-w32 (+ gp (* 8 put)) (logand (+ pb-va off) #xFFFFFFFF))
        (%nvg-w32 (+ gp (* 8 put) 4) (logior (logand (ash (+ pb-va off) -32) #xFF) (ash (length words) 10)))
        (setf (getf *nvc* :put) next)
        (modus-int::%mmio-write32 (+ (getf *nvc* :bar1-userd) #x8C) next)
        put))))

(defun nv-ce-submit (words)
  "WORDS and a fence (a host semaphore release once the engine is idle, nvc0_fence_emit32): its value."
  (when (getf *nvc* :rm) (return-from nv-ce-submit (funcall 'nvr-ce-submit words)))
  (let* ((seq (logand (+ (or (getf *nvc* :seq) 0) 1) #xFFFFFFFF))
         (fva (+ (second (getf *nvc* :sem)) #x10)))
    (nv-ce-kick (append (unless (getf *nvc* :ce-bound) (setf (getf *nvc* :ce-bound) t)
                          (nv-mthd 4 #x000 #xA0B5))
                        words
                        (nv-mthd 0 #x10 (logand (ash fva -32) #xFF) (%nvc-lo fva) seq #x01000002)))
    (setf (getf *nvc* :seq) seq)))

(defun nv-ce-sync (&optional (seq (getf *nvc* :seq)) (ms 2000))
  (when (getf *nvc* :rm) (return-from nv-ce-sync (funcall 'nvr-ce-sync seq ms)))
  (when (and seq (not (nv-ce-done-p seq)))
    (unless (%nv-wait (lambda () (nv-ce-done-p seq)) ms)
      (error "nv: fence stuck at ~D, waiting for ~D: ~S" (%nvg-r32 (%nv-fence-pa)) seq (nvk-state))))
  seq)
