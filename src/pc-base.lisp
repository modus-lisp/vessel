;;;; pc-base.lisp -- what a 64-bit program on a PC started by UEFI stands on, a desk or not: the wait for the
;;;; next interrupt, caught faults, the screen the firmware left, the disk it came from, a place for machine
;;;; code, and the firmware's memory map.  The desk (t420-x64.lisp, t420-desk.lisp) and the bootstrap
;;;; (pc-bootstrap.lisp) both do.  After t420.lisp and t420-usb-disk.lisp, whose functions some of these replace.

(in-package :cl-user)

(defun %t4-idle-pause ()
  "Halt until the next interrupt: the PIT's 1000 Hz tick, which every bare x64 image takes (the
   thread layer's and bare-perf's ISRs chain on it; the boot masks every other IRQ), so a
   millisecond at most -- the keyboard and mice are polled each time it ends."
  (sti-hlt))

;;; A CAUGHT FAULT IS SAID.  A hardware fault inside a HANDLER-CASE is a Lisp error, and code that
;;; ignores errors goes on without a word; where it was is in the word the fault handler leaves
;;; (modus :X64-BARE-FAULT-RIP), for the log.
(defvar *t4-faults-said* 0)
(defun %t4-fault-watch ()
  "An idle hook: the last caught fault's address into the log, the first twenty of them."
  (let ((lo (mem-ref #x10000CD8 :u32)) (hi (mem-ref #x10000CDC :u32)))
    (unless (and (eql lo 0) (eql hi 0))
      (setf (mem-ref #x10000CD8 :u32) 0 (mem-ref #x10000CDC :u32) 0)
      (when (< *t4-faults-said* 20)
        (incf *t4-faults-said*)
        (t4-log "kiln t420: a fault was caught at ~X" (+ (* hi 4294967296) lo))
        (t4-log-flush)))))

;;; BOOT SQUARES: the UEFI stub draws white ones along the top of GOP's screen and the restore
;;; green ones (modus boot-uefi-x64.lisp EMIT-UEFI-SQUARE, build-cl-repl-common's restore); each
;;; desk phase (%T4-PHASE) adds a blue one after them, until the desk draws over them all.  A
;;; machine with no console and no serial port (a Mac) shows how far its boot got.
(defvar *t4-boot-squares* 0)
(defun %t4-boot-square ()
  (when (= (mem-ref #x1B020 :u32) 1)
    (let* ((pitch (* 4 (mem-ref #x1B008 :u32)))
           (b (+ (mem-ref #x1B000 :u64) (* 8 pitch) (* 4 (+ 8 (* 20 (+ 16 *t4-boot-squares*)))))))
      (dotimes (y 14) (dotimes (x 14) (setf (mem-ref (+ b (* y pitch) (* 4 x)) :u32) #x3070FF)))))
  (incf *t4-boot-squares*))

;;; WHERE THE SCREEN IS, AND HOW FAR APART ITS ROWS ARE.  The stub (modus boot-uefi-x64.lisp,
;;; EMIT-UEFI-SCREEN-MARKER) filled column 0 of every row with #x121314 through the firmware's Blt
;;; before ExitBootServices; #x1B0B4 = 1 when it did, and under GOP it measured the rows there
;;; and then (#x1B0D0, pixels a row), since its console writes over the marker after.  The next marked pixel after row 0's is
;;; row 1's, so the distance is the pitch -- which GOP reports wrongly on the 11" MacBook Air
;;; (1366 pixels a row where memory has 2048), and which UGA, all a Mac before late 2008 offers,
;;; does not report at all, nor where the screen is.  There the marker is looked for in each
;;; display controller's memory BARs, 64 KB steps into the first MB, as GRUB's efi_uga does.

(defun %t4-marker-p (a)
  "The stub's marker pixel at A, as GOP's blue-green-red or as red-green-blue."
  (let ((v (logand (mem-ref a :u32) #xFFFFFF)))
    (or (= v #x121314) (= v #x141312))))

(defun %t4-marker-pitch (base w)
  "Bytes a row on a screen at BASE whose column 0 is marked, W pixels wide; NIL if unmarked."
  (when (%t4-marker-p base)
    (loop for j from (max 1 w) to 8192
          when (and (%t4-marker-p (+ base (* 4 j))) (%t4-marker-p (+ base (* 8 j))))
            return (* 4 j))))

(defun %t4-display-bars ()
  "Each display controller's prefetchable memory BARs below 4 GB -- its framebuffer aperture, not
   its registers, which are not read blind: ((bdf . base) ...)."
  (let ((pre nil))
    (dotimes (bus 256)
      (dotimes (dev 32)
        (unless (= (logand (modus-int::pci-config-read bus dev 0 0) #xFFFF) #xFFFF)
          (dotimes (fn (if (logbitp 23 (modus-int::pci-config-read bus dev 0 #xC)) 8 1))
            (when (and (/= (logand (modus-int::pci-config-read bus dev fn 0) #xFFFF) #xFFFF)
                       (= (ash (modus-int::pci-config-read bus dev fn 8) -24) 3))
              (let ((i 0))
                (loop while (< i 6)
                      do (let* ((v (modus-int::pci-config-read bus dev fn (+ #x10 (* 4 i))))
                                (wide (and (not (logbitp 0 v)) (= (ldb (byte 2 1) v) 2)))
                                (hi (if wide (modus-int::pci-config-read bus dev fn (+ #x14 (* 4 i))) 0))
                                (base (logand v #xFFFFFFF0)))
                           (when (and (not (logbitp 0 v)) (logbitp 3 v) (zerop hi) (plusp base))
                             (push (cons (list bus dev fn) base) pre))
                           (setq i (+ i (if wide 2 1)))))))))))
    (nreverse pre)))

(defun %t4-uga-find (w)
  "(BASE PITCH) of a UGA screen W pixels wide, from the marker; NIL when no BAR shows it."
  (dolist (b (%t4-display-bars))
    (loop for off from 0 below #x100000 by #x10000
          do (let ((p (%t4-marker-pitch (+ (cdr b) off) w)))
               (when p
                 (t4-log "x64: UGA screen at #x~X (~{~D:~D.~D~} BAR #x~X + #x~X), pitch ~D"
                         (+ (cdr b) off) (car b) (cdr b) off p)
                 (return-from %t4-uga-find (list (+ (cdr b) off) p))))))
  (t4-log "x64: UGA ~Dx~D, but no display BAR shows the marker: ~{~A~^ ~}"
          w (mem-ref #x1B028 :u32)
          (mapcar (lambda (b) (format nil "~{~D:~D.~D~}=#x~X" (car b) (cdr b))) (%t4-display-bars)))
  nil)

(defun %t4-screen-up (&optional max-w max-h)
  "Take the screen UEFI left: GOP's framebuffer, as the stub recorded it (boot-uefi-x64.lisp:
   base at #x1B000, pixels a scanline at #x1B008, width and height at #x1B024 / #x1B028), its
   pitch checked against the marker; or UGA's, found by the marker (#x1B0B0 = 2).  (W H), or NIL
   when the firmware had neither, or UGA's screen was not found."
  (declare (ignore max-w max-h))
  (let ((source (mem-ref #x1B0B0 :u32)) (marked (= (mem-ref #x1B0B4 :u32) 1))
        (w (mem-ref #x1B024 :u32)) (h (mem-ref #x1B028 :u32)))
    (cond
      ((= (mem-ref #x1B020 :u32) 1)
       (setf *t4-w* w *t4-h* h
             *t4-base* (mem-ref #x1B000 :u64)          ; stored pre-tagged: the value is the address
             *t4-pitch* (* 4 (mem-ref #x1B008 :u32)))
       ;; the stub measured GOP's rows itself (#x1B0D0): by now its console has written over
       ;; the marker
       (let ((p (* 4 (mem-ref #x1B0D0 :u32))))
         (cond ((zerop p) (t4-log "x64: GOP pitch ~D (~:[no marker~;the marker not found~])"
                                  *t4-pitch* marked))
               ((/= p *t4-pitch*)
                (t4-log "x64: GOP says ~D bytes a row, the screen has ~D" *t4-pitch* p)
                (setf *t4-pitch* p)))))
      ((and (= source 2) marked (plusp w) (plusp h))
       (let ((found (%t4-uga-find w)))
         (unless found (t4-log-flush) (return-from %t4-screen-up nil))
         (setf *t4-w* w *t4-h* h *t4-base* (first found) *t4-pitch* (second found))
         ;; what the stub's console reads (pc-console.lisp): the screen is valid now
         (setf (mem-ref #x1B000 :u64) (first found)      ; pre-tagged, as the stub stores it
               (mem-ref #x1B008 :u32) (floor (second found) 4)
               (mem-ref #x1B020 :u32) 1)))
      (t (t4-log "x64: no screen (GOP none, UGA ~:[none~;~Dx~D, ~:[not marked~;marked~]~])"
                 (= source 2) w h marked)
         (t4-log-flush)
         (return-from %t4-screen-up nil)))
    ;; the console off the screen (2: VGA text memory, which nobody sees under GOP)
    (setf (mem-ref #x1B078 :u32) 2)
    (t4-log "x64: ~:[UGA~;GOP~] ~Dx~D at #x~X, pitch ~D, pixel format ~D"
            (/= source 2) *t4-w* *t4-h* *t4-base* *t4-pitch* (mem-ref #x1B00C :u32))
    (list *t4-w* *t4-h*)))

(defun %t4-panel-mm ()
  "The panel's width and height in millimetres and its own width and height in pixels, from the EDID the
   loader left (modus boot/efi-first/first.c: four u16 at +72 of its table), or NIL."
  (when (and (= (mem-ref #x1D280 :u32) #x454C4946) (zerop (mem-ref #x1D28C :u32)))
    (let ((at (mem-ref #x1D288 :u32)))
      (when (and (> at #x100000) (= (mem-ref at :u32) #x55444F4D))
        (let ((mm (loop for o from 72 to 78 by 2 collect (mem-ref (+ at o) :u16))))
          (and (> (first mm) 60) (> (second mm) 60) mm))))))

(defun %t4-screen-scale ()
  "Screen pixels to a point of the desk: CONFIG.TXT's scale; else 2 on a panel of 150 dots an inch or more
   -- or, its size unknown, of 1600 rows or more -- that still has 1200 by 750 points at that.  A 14 inch
   laptop of 2560x1600 is 2; one of 1920x1080, and a desk's 27 inch 2560x1440, stay 1."
  (let* ((mm (%t4-panel-mm)) (w (max *t4-w* *t4-h*)) (h (min *t4-w* *t4-h*))
         (dpi (and mm (floor (* w 254) (* 10 (max (first mm) (second mm))))))
         (k (or *t4-scale-asked*
                (if (and (>= w 2400) (>= h 1500) (if dpi (>= dpi 150) (>= h 1600))) 2 1))))
    (t4-log "x64: scale ~D~:[~; (CONFIG.TXT)~]~@[, the panel ~{~D x ~D mm, ~D x ~D~}~]~@[, ~D dots an inch~]"
            k *t4-scale-asked* mm dpi)
    k))

;;; No BIOS: the disk is the desk's once T4D-TAKE has run, and KILN-T420-MAIN reads the command
;;; channel's baseline before it takes the disk.  So the baseline takes it, and taking it twice
;;; is the first time's answer (a second take would reset a controller in use).
(defvar *t4x-take* (symbol-function 't4d-take))
(defvar *t4x-taken* nil)
(defun t4d-take ()
  ;; (a disk found and not ours is an answer too, and so is none: NIL, and its bus keeps its keyboard)
  (unless *t4x-taken* (setq *t4x-taken* t) (funcall *t4x-take*))
  (and *t4-disk-own* *t4d*))
(defvar *t4x-baseline* (symbol-function 't4-cmd-baseline))
(defun t4-cmd-baseline ()
  (unless *t4-disk-own* (handler-case (t4d-take) (error (c) (t4-log "disk: ~A" c))))
  (funcall *t4x-baseline*))

(defun %t4x-install-code (bytes)
  "BYTES into a page of the JIT's exec arena, as a function; NIL where there is no arena."
  (let ((a (ignore-errors (modus-int::%jit-ovf-or (modus-int::%mmap-exec-page 4096) 4096))) (i 0))
    (when (and (integerp a) (> a 4096))
      (dolist (b bytes) (setf (mem-ref (+ a i) :u8) b) (setq i (+ i 1)))
      (modus-int::%word->val (logior a 3)))))

;;; --- the firmware's memory map against the image's fixed addresses ------------------------------
;;; The image keeps some things at fixed physical addresses (below); the heap and the JIT's overflow
;;; region go only where the firmware's map says RAM is free (modus %X64-HEAP-LAYOUT, mvm-eval
;;; %JIT-OVF-SCAN).  On a machine whose firmware keeps something of its own at one of the fixed
;;; addresses -- runtime services, ACPI NVS, reserved RAM, a hole -- the image would overwrite it or
;;; write to nothing.  So the map the stub saved (#x70000) is read at the desk's start, and what
;;; collides is logged and kept in *PC-MEMMAP-CONFLICTS*: (name lo hi why) each.
(defparameter *pc-fixed-ranges*
  '(("page tables and boot block" #x10000 #x20000)
    ("sync cells" #x50000 #x58000)
    ("network rings" #x0C000000 #x0C600000)
    ("USB and network block" #x0F000000 #x0F500000)
    ("HD Audio rings and samples" #x0F500000 #x0F540000)
    ("page tables, SATA and NVMe queues" #x0F540000 #x0F560000)   ; pc-xhci.lisp, pc-disk.lisp
    ("Realtek network rings" #x0F560000 #x0F590000)                ; pc-rtl8169.lisp
    ("handler frames, I/O scratch" #x0FD00000 #x10000000)
    ("stack" #x2E000000 #x30000000))
  ;; Not here: the JIT arena (#x30000000..#x38000000) and the saved core (from #x38000000).
  ;; The stub backs both with pages the firmware gives it and maps them there (boot-uefi-x64:
  ;; the arena page by page, the core -- when the firmware will not give #x38000000 -- read
  ;; above 4 GB and mapped), so reserved RAM under them is never written.
  "The image's fixed physical ranges: (name lo hi), hi exclusive.")
(defvar *pc-memmap-conflicts* nil)

(defun %pc-memmap (&optional (at #x70000))
  "The saved UEFI map at AT (the stub's copy: size +0, descriptor size +8, descriptors from
   +#x20): (type lo hi) each, or NIL when there is none."
  (let* ((bytes (mem-ref at :u32)) (dsz (mem-ref (+ at 8) :u32)) (out nil))
    (when (and (>= dsz 40) (<= bytes 65536))
      (dotimes (i (floor bytes dsz))
        (let* ((d (+ at #x20 (* i dsz)))
               (lo (logior (mem-ref (+ d 8) :u32) (ash (mem-ref (+ d 12) :u32) 32)))
               (n (logior (mem-ref (+ d 24) :u32) (ash (mem-ref (+ d 28) :u32) 32))))
          (push (list (mem-ref d :u32) lo (+ lo (* 4096 n))) out))))
    (nreverse out)))

(defun pc-memmap-check (&optional (at #x70000))
  "The image's fixed ranges the firmware's map does not leave to it: (name lo hi why) each."
  (let ((map (%pc-memmap at)) (out nil))
    (when map
      (dolist (r *pc-fixed-ranges*)
        (destructuring-bind (name lo hi) r
          ;; usable: loader code/data (the image's own), boot services (free after the exit),
          ;; conventional; ACPI reclaimable too (the desk reads no ACPI tables)
          (dolist (e map)
            (destructuring-bind (ty elo ehi) e
              (when (and (< elo hi) (> ehi lo) (not (member ty '(1 2 3 4 7 9))))
                (push (list name (max lo elo) (min hi ehi)
                            (case ty (0 "reserved") (5 "runtime code") (6 "runtime data")
                              (8 "unusable") (10 "ACPI NVS") (11 "MMIO") (12 "MMIO ports")
                              (t (format nil "type ~D" ty))))
                      out))))
          ;; and a hole: bytes of the range in no entry at all
          (let ((covered 0))
            (dolist (e map)
              (let ((a (max lo (second e))) (b (min hi (third e))))
                (when (> b a) (incf covered (- b a)))))
            (when (< covered (- hi lo))
              (push (list name lo hi (format nil "~D KB not in the map" (floor (- (- hi lo) covered) 1024)))
                    out))))))
    (setq *pc-memmap-conflicts* (nreverse out))))

(defun pc-ram-free-p (lo hi)
  "Whether the firmware's map calls all of [LO, HI) RAM free for us (or there is no map to ask)."
  (let ((map (%pc-memmap)) (covered 0))
    (or (null map)
        (dolist (e map (>= covered (- hi lo)))
          (when (member (first e) '(1 2 3 4 7))
            (let ((a (max lo (second e))) (b (min hi (third e)))) (when (> b a) (incf covered (- b a)))))))))

(defun pc-memmap-log ()
  (let ((c (pc-memmap-check)))
    (if c
        (dolist (x c)
          (t4-log "memory map: ~A at #x~X..#x~X: ~A -- this machine's firmware keeps it" (first x) (second x) (third x) (fourth x)))
        (t4-log "memory map: the image's fixed ranges are all free RAM"))
    c))
