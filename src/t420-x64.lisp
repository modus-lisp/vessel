;;;; t420-x64.lisp -- the 64-bit T420 image's start, until the desk itself runs on x64.
;;;;
;;;; The x64 image boots through UEFI from the rig's disk and restores a core the build saved
;;;; under QEMU (\CORE.BIN on the ESP; boot/boot-uefi-x64.lisp).  The core's restart hook is
;;;; T420-X64-MAIN: it takes the boot disk's controller (t420-usb-disk.lisp: there is no BIOS
;;;; after ExitBootServices, so the desk's own driver is the only way to the disk), starts the
;;;; log and the disk command channel (t420.lisp), and serves the channel until a key arrives
;;;; on the PS/2 keyboard or COM1.  Then it returns, and the image's REPL takes the keyboard.

(in-package :cl-user)

(defun %t4x-key-waiting-p ()
  "A byte waiting on the 8042 (keyboard or aux) or on COM1: somebody wants the REPL."
  (or (logbitp 0 (%t4-status))
      (logbitp 0 (modus-int::io-in-byte #x3FD))))

(defun t420-x64-main ()
  (t4-log "kiln t420 (x64): restored, ~D MHz TSC" (floor (modus-int::%pc-tsc-hz) 1000000))
  (handler-case (t4d-take)
    (error (c) (t4-log "disk: ~A" c)))
  (unless *t4-disk-own*
    (t4-log "x64: no disk of our own: no log, no command channel")
    (return-from t420-x64-main nil))
  (t4-cmd-baseline)
  (t4-log-flush)
  (loop
    (when (%t4x-key-waiting-p)
      (t4-log "x64: a key: the REPL")
      (t4-log-flush)
      (return nil))
    (handler-case (%t4-cmd-poll)
      (error (c) (t4-log "cmd poll: ~A" c)))
    (modus-int::%sleep-ms 50)))

;;; --- the desk on x64 ---------------------------------------------------------------------------
;;; Loaded after the whole desk (kiln t420 --x64 puts this file last), so these replace the i386
;;; platform calls they name.  What is not here works unchanged: the 8042, the desk's own USB
;;; drivers, the network (the same e1000 driver), the CMOS clock, the GPU's registers (PC-MMIO-MAP
;;; is the identity).  What is i386-only and stays off: the native blit routine and the
;;; write-combining code (both need i386's code area: without it the blit is the Lisp loop, which
;;; the x64 JIT makes native, and write-combining installs nothing).  The native copy and
;;; write-combining have x64 versions below, and so does the panel fitter switch.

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

;;; THE PANEL'S OWN RESOLUTION, UNDER UEFI.  GOP on the T420 offers nothing past 1024x768 (the
;;; stub takes its largest mode; measured on the machine), the panel is 1366x768, and the panel
;;; fitter stretches the 4:3 picture -- the BIOS's picture exactly (t420.lisp's %T4-NATIVE-PANEL,
;;; whose register sequence this is).  There is no VBE EDID here, so the panel's size is pipe A's
;;; ACTIVE TIMINGS, which with the fitter scaling are the panel's own.  Read over the disk channel
;;; on the T420 with GOP at 1024x768: device #x0126, BAR0 #xF0000000, HTOTAL active 1366, VTOTAL
;;; active 768, PIPEASRC 1024x768, PF_CTL #x80800000 (on), PF_WIN_SZ 1366x768, DSPASURF 0.  The
;;; framebuffer stays at GOP's base (DSPASURF 0 is the aperture's start).
(defun %t4-native-panel ()
  "Switch an Intel GPU's pipe A from a fitted GOP mode to the panel's size.  (W H) when it did."
  (ignore-errors
   (let* ((pcr (lambda (r) (modus-int::pci-config-read 0 2 0 r)))
          (id (funcall pcr 0)))
     (when (and (= (logand id #xFFFF) #x8086) (zerop (funcall pcr #x14)))
       (let* ((bar (logand (funcall pcr #x10) (lognot 15)))
              (rd (lambda (o) (mem-ref (+ bar o) :u32)))
              (wr (lambda (o v) (setf (mem-ref (+ bar o) :u32) v)))
              (ew (1+ (logand (funcall rd #x60000) #xFFF)))
              (eh (1+ (logand (funcall rd #x6000C) #xFFF))))
         (when (and (logbitp 31 (funcall rd #x68080))            ; the fitter is scaling
                    (>= ew *t4-w*) (>= eh *t4-h*) (not (and (= ew *t4-w*) (= eh *t4-h*)))
                    (<= ew 4096) (<= eh 4096))
           (let ((pitch (* 64 (ceiling (* ew 4) 64))))
             ;; The wider plane reads PITCH x EH bytes from GOP's base: past GOP's own
             ;; framebuffer (1024x768, 3 MB) that is memory nobody has written, which showed on the
             ;; T420 as a band of static over the bottom quarter until the desk's first frame,
             ;; 1.5 s later (USB enumeration comes between).  So the tail takes the colour already
             ;; on the screen first.
             (let ((px (mem-ref *t4-base* :u32)))
               (loop for a from (+ *t4-base* (* *t4-h* *t4-pitch*)) below (+ *t4-base* (* pitch eh)) by 4
                     do (setf (mem-ref a :u32) px)))
             (funcall wr #x68080 0)                                    ; PF_CTL
             (funcall wr #x68070 0)                                    ; PF_WIN_POS
             (funcall wr #x68074 0)                                    ; PF_WIN_SZ: arms the change
             (funcall wr #x6001C (logior (ash (1- ew) 16) (1- eh)))    ; PIPEASRC
             (funcall wr #x70188 pitch)                                ; DSPASTRIDE
             (funcall wr #x70180 (logior (funcall rd #x70180) #x4000)) ; DSPACNTR: trickle feed off
             (funcall wr #x7019C (funcall rd #x7019C))                 ; DSPASURF: latch
             (setf *t4-w* ew *t4-h* eh *t4-pitch* pitch
                   (mem-ref #x1B024 :u32) ew (mem-ref #x1B028 :u32) eh
                   (mem-ref #x1B008 :u32) (floor pitch 4) (mem-ref #x1B0D0 :u32) (floor pitch 4))
             (t4-log "x64: panel ~Dx~D, fitter off, pitch ~D" ew eh pitch)
             (list ew eh))))))))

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

;;; GENERATIONAL GC: not on bare x64.  The desk's %KILN-GEN-GC-START makes a thread first, so a
;;; hosted image carves its lock arena before tenuring (app.lisp), and bare x64 has no OS
;;; threads; nor does its image carry the generational write barrier, which is built into the
;;; hosted x86-64 and AArch64 images (modus docs/generational-gc.md).  The plain collector, then,
;;; and said once.
(defun %kiln-gen-gc-start ()
  (t4-log "kiln: gc plain (no generational collector on bare x64)")
  nil)

;;; --- the native copy, x64 ------------------------------------------------------------------------
;;; t420.lisp's routine is i386 code in i386's code area; without it the copy was the Lisp loop,
;;; 1.41 s for a 1280x780 screen under QEMU (1.4 us a pixel).  This is the same routine for x86-64,
;;; in a page of the JIT's exec arena (which a saved core carries): ROWS x COLS tagged pixel words
;;; (8 bytes each, value << 1) to 32-bit pixels, its arguments in a block at #x0F4FF000 (it was
;;; #x58000: a page the firmware keeps reserved in ~1200 of 6000 machines' maps, linuxhw dmesg) --
;;;   +0 source address  +8 cols  +12 rows  +16 source stride  +20 dest pitch  +24 destination (u64: a
;;;   screen may be above 4 GB)
;;; -- saving every register it touches (RBX RSI RDI RCX RDX R8) and answering fixnum 0 in RAX:
;;;   push rbx,rsi,rdi,rcx,rdx,r8; mov ebx,0x0F4FF000; mov esi,[rbx]; mov rdi,[rbx+0x18]; mov r8d,[rbx+12]
;;;   row: test r8,r8; jz done; push rsi; push rdi; mov ecx,[rbx+8]
;;;   col: test ecx,ecx; jz rowend; mov rax,[rsi]; shr rax,1; mov [rdi],eax
;;;        add rsi,8; add rdi,4; dec ecx; jmp col
;;;   rowend: pop rdi; pop rsi; mov eax,[rbx+16]; add rsi,rax; mov eax,[rbx+20]; add rdi,rax
;;;        dec r8; jmp row
;;;   done: pop r8,rdx,rcx,rdi,rsi,rbx; xor eax,eax; ret
;;; Measured under QEMU: 5.9 ms for the whole screen (240x), the copied pixels checked against the
;;; vector.  A vector's payload is at its word + 7 on x64 (i386: - 5), 8 bytes a slot.
;;; *T4X-BLIT*, not t420.lisp's *T4-BLIT*: a core saved under QEMU may hold :LISP there.
(defparameter *t4x-blit-code*
  '(#x53 #x56 #x57 #x51 #x52 #x41 #x50 #xBB #x00 #xF0 #x4F #x0F #x8B #x33 #x48 #x8B #x7B #x18 #x44
    #x8B #x43 #x0C #x4D #x85 #xC0 #x0F #x84 #x30 #x00 #x00 #x00 #x56 #x57 #x8B #x4B #x08 #x85
    #xC9 #x74 #x14 #x48 #x8B #x06 #x48 #xD1 #xE8 #x89 #x07 #x48 #x83 #xC6 #x08 #x48 #x83 #xC7
    #x04 #xFF #xC9 #xEB #xE8 #x5F #x5E #x8B #x43 #x10 #x48 #x01 #xC6 #x8B #x43 #x14 #x48 #x01
    #xC7 #x49 #xFF #xC8 #xEB #xC7 #x41 #x58 #x5A #x59 #x5F #x5E #x5B #x31 #xC0 #xC3))
;;; A PIXEL VECTOR IS 8 BYTES A PIXEL (above) OR 4: since modus 95c115ec bare x64 packs its
;;; (UNSIGNED-BYTE 32) vectors, a raw word each (app.lisp %KILN-PX-BYTES says which PX is).  Read as
;;; the other, the desk was shown at half size, twice side by side, in the wrong colours, over
;;; whatever memory followed the vector (the T420, 2026-12-25).  The packed copy is the routine above with
;;; its column loop REP MOVSD: ... mov ecx,[rbx+8]; rep movsd; pop rdi; pop rsi ...
(defparameter *t4x-blit4-code*
  '(#x53 #x56 #x57 #x51 #x52 #x41 #x50 #xBB #x00 #xF0 #x4F #x0F #x8B #x33 #x48 #x8B #x7B #x18 #x44
    #x8B #x43 #x0C #x4D #x85 #xC0 #x0F #x84 #x1A #x00 #x00 #x00 #x56 #x57 #x8B #x4B #x08 #xF3
    #xA5 #x5F #x5E #x8B #x43 #x10 #x48 #x01 #xC6 #x8B #x43 #x14 #x48 #x01 #xC7 #x49 #xFF #xC8
    #xEB #xDD #x41 #x58 #x5A #x59 #x5F #x5E #x5B #x31 #xC0 #xC3))
(defvar *t4x-blit* nil "The copy of 8-byte pixels: a function, or :LISP.")
(defvar *t4x-blit4* nil "The copy of packed pixels: a function, or :LISP.")

(defun %t4x-blit-call (f px bytes first stride cols rows dst pitch)
  "F over PX, a vector of BYTES-byte pixels, from pixel FIRST, STRIDE pixels a row.  Nothing between
   taking the address and the call allocates."
  (setf (mem-ref #x0F4FF000 :u32) (+ (modus-int::%val->word px) 7 (* bytes first))
        (mem-ref #x0F4FF018 :u32) (logand dst #xFFFFFFFF) (mem-ref #x0F4FF01C :u32) (ash dst -32)
        (mem-ref #x0F4FF008 :u32) cols
        (mem-ref #x0F4FF00C :u32) rows
        (mem-ref #x0F4FF010 :u32) (* bytes stride)
        (mem-ref #x0F4FF014 :u32) pitch)
  (funcall f)
  nil)

(defun %t4x-blit-right-p (f bytes)
  "Whether F copies what AREF reads: two rows of three pixels out of a small vector, to scratch."
  (let ((v (make-array 12 :element-type '(unsigned-byte 32) :initial-element 0)) (at #x0F4FF140))
    (dotimes (i 12) (setf (aref v i) (logxor #xFF804020 (* i #x01030507))))
    (dotimes (i 8) (setf (mem-ref (+ at (* 4 i)) :u32) 0))
    (%t4x-blit-call f v bytes 1 5 3 2 at 16)
    (dotimes (r 2 t)
      (dotimes (c 4)
        (unless (= (mem-ref (+ at (* 16 r) (* 4 c)) :u32) (if (< c 3) (aref v (+ 1 (* 5 r) c)) 0))
          (return-from %t4x-blit-right-p nil))))))

(defun %t4x-blit-made (code bytes)
  "The routine CODE as a function, tried on this image's vectors first; or :LISP, the slow copy, which
   is right whatever the layout."
  (let ((f (%t4x-install-code code)))
    (cond ((null f) :lisp)
          ((%t4x-blit-right-p f bytes) f)
          (t (t4-log "x64: the native copy of ~D-byte pixels is wrong for this image: copying in Lisp" bytes)
             :lisp))))

(defun %t4x-blit-fn (bytes)
  "The native copy for vectors of BYTES-byte pixels, or :LISP."
  (if (= bytes 4)
      (or *t4x-blit4* (setf *t4x-blit4* (%t4x-blit-made *t4x-blit4-code* 4)))
      (or *t4x-blit* (setf *t4x-blit* (%t4x-blit-made *t4x-blit-code* 8)))))

(defun %t4-copy (px pw sx sy cols rows dx dy)
  (let* ((bytes (%kiln-px-bytes px)) (f (%t4x-blit-fn bytes)))
    (if (eq f :lisp)
        (dotimes (r rows)
          (let ((src (+ (* (+ sy r) pw) sx)) (dst (%t4-px-addr dx (+ dy r))))
            (dotimes (c cols)
              (setf (mem-ref dst :u32) (aref px src))
              (setq src (+ src 1) dst (+ dst 4)))))
        (%t4x-blit-call f px bytes (+ (* sy pw) sx) pw cols rows (%t4-px-addr dx dy) *t4-pitch*))
    nil))

(defun %t4-row-to (px pw y cols dst)
  "t420.lisp's, natively: desk row Y to raw memory at DST, one row of the blit above."
  (let* ((bytes (%kiln-px-bytes px)) (f (%t4x-blit-fn bytes)))
    (if (eq f :lisp)
        (let ((src (* y pw)))
          (dotimes (c cols) (setf (mem-ref (+ dst (* 4 c)) :u32) (aref px (+ src c)))))
        (%t4x-blit-call f px bytes (* y pw) pw cols 1 dst (* 4 cols)))
    nil))

;;; --- an :I420 desk shown natively, x64 ------------------------------------------------------------
;;; A Y'CbCr desk is converted to the screen's X8R8G8B8 as it is shown, only what changed -- but the
;;; Lisp converter (GLASS:FB-I420-ROW-XRGB, ~24 ns a pixel) made that most of the desk's time: a
;;; Station Clock and an Activity window redrawn every frame were 75-100% of a MacBook's CPU.  This
;;; routine converts a row straight into the screen with SSE2 (0.6 ns a pixel on the build host),
;;; bit-exact with glass's %YCC-RGB -- pmaddwd keeps every product and sum in 32 bits.  Built from
;;; native/yuv-row/ (conv.c with SSE2 intrinsics, tramp.S saving every register but RAX and all of
;;; XMM0-15; build.sh makes the flat blob below, test.c checks it against the formula on 20000 random
;;; rows).  Its arguments in the block at #x0F4FF0C0 (u32):
;;;   +0 Y of the first pixel  +4 the chroma row's U  +8 its V  +12 x of the first pixel
;;;   +16 pixels  +20 destination  +24 K, each pixel K times across
;;;   +28 bytes a destination pixel: 4, a raw word (the screen); 8, a pixel vector's slot (value << 1)
;;;   or 2: a whole frame to packed YUYV (the video plane's): +0 Y +4 U +8 V +12 width +16 height
;;;   +20 destination +24 Y's stride +32 U's and V's +36 the destination's
(defparameter *t4x-yuv-code*
  '(#x53 #x51 #x52 #x56 #x57 #x55 #x41 #x50 #x41 #x51 #x41 #x52 #x41 #x53 #x41 #x54 #x41 #x55
    #x41 #x56 #x41 #x57 #x48 #x89 #xE5 #x48 #x83 #xE4 #xF0 #x48 #x81 #xEC #x00 #x01 #x00 #x00
    #xF3 #x0F #x7F #x04 #x24 #xF3 #x0F #x7F #x4C #x24 #x10 #xF3 #x0F #x7F #x54 #x24 #x20 #xF3
    #x0F #x7F #x5C #x24 #x30 #xF3 #x0F #x7F #x64 #x24 #x40 #xF3 #x0F #x7F #x6C #x24 #x50 #xF3
    #x0F #x7F #x74 #x24 #x60 #xF3 #x0F #x7F #x7C #x24 #x70 #xF3 #x44 #x0F #x7F #x84 #x24 #x80
    #x00 #x00 #x00 #xF3 #x44 #x0F #x7F #x8C #x24 #x90 #x00 #x00 #x00 #xF3 #x44 #x0F #x7F #x94
    #x24 #xA0 #x00 #x00 #x00 #xF3 #x44 #x0F #x7F #x9C #x24 #xB0 #x00 #x00 #x00 #xF3 #x44 #x0F
    #x7F #xA4 #x24 #xC0 #x00 #x00 #x00 #xF3 #x44 #x0F #x7F #xAC #x24 #xD0 #x00 #x00 #x00 #xF3
    #x44 #x0F #x7F #xB4 #x24 #xE0 #x00 #x00 #x00 #xF3 #x44 #x0F #x7F #xBC #x24 #xF0 #x00 #x00
    #x00 #xE8 #xA8 #x00 #x00 #x00 #xF3 #x0F #x6F #x04 #x24 #xF3 #x0F #x6F #x4C #x24 #x10 #xF3
    #x0F #x6F #x54 #x24 #x20 #xF3 #x0F #x6F #x5C #x24 #x30 #xF3 #x0F #x6F #x64 #x24 #x40 #xF3
    #x0F #x6F #x6C #x24 #x50 #xF3 #x0F #x6F #x74 #x24 #x60 #xF3 #x0F #x6F #x7C #x24 #x70 #xF3
    #x44 #x0F #x6F #x84 #x24 #x80 #x00 #x00 #x00 #xF3 #x44 #x0F #x6F #x8C #x24 #x90 #x00 #x00
    #x00 #xF3 #x44 #x0F #x6F #x94 #x24 #xA0 #x00 #x00 #x00 #xF3 #x44 #x0F #x6F #x9C #x24 #xB0
    #x00 #x00 #x00 #xF3 #x44 #x0F #x6F #xA4 #x24 #xC0 #x00 #x00 #x00 #xF3 #x44 #x0F #x6F #xAC
    #x24 #xD0 #x00 #x00 #x00 #xF3 #x44 #x0F #x6F #xB4 #x24 #xE0 #x00 #x00 #x00 #xF3 #x44 #x0F
    #x6F #xBC #x24 #xF0 #x00 #x00 #x00 #x48 #x89 #xEC #x41 #x5F #x41 #x5E #x41 #x5D #x41 #x5C
    #x41 #x5B #x41 #x5A #x41 #x59 #x41 #x58 #x5D #x5F #x5E #x5A #x59 #x5B #x31 #xC0 #xC3 #x66
    #x2E #x0F #x1F #x84 #x00 #x00 #x00 #x00 #x00 #x0F #x1F #x00 #x41 #x57 #x41 #x56 #x41 #x55
    #x41 #x54 #x55 #x53 #x48 #x83 #xEC #x18 #x8B #x04 #x25 #xDC #xF0 #x4F #x0F #x83 #xF8 #x02
    #x0F #x84 #x06 #x07 #x00 #x00 #x8B #x2C #x25 #xC0 #xF0 #x4F #x0F #x44 #x8B #x2C #x25 #xC4
    #xF0 #x4F #x0F #x45 #x31 #xC0 #x44 #x8B #x34 #x25 #xC8 #xF0 #x4F #x0F #x44 #x8B #x14 #x25
    #xCC #xF0 #x4F #x0F #x8B #x04 #x25 #xD0 #xF0 #x4F #x0F #x8B #x14 #x25 #xD8 #xF0 #x4F #x0F
    #x8B #x34 #x25 #xDC #xF0 #x4F #x0F #x8B #x3C #x25 #xD4 #xF0 #x4F #x0F #x83 #xFE #x08 #x41
    #x0F #x94 #xC0 #x46 #x8D #x04 #x85 #x04 #x00 #x00 #x00 #x83 #xFA #x01 #x0F #x84 #x34 #x01
    #x00 #x00 #x85 #xC0 #x0F #x84 #x18 #x01 #x00 #x00 #x4C #x8D #x24 #x28 #x8D #x42 #xFF #x4D
    #x63 #xC0 #x41 #x29 #xEA #x48 #x83 #xC0 #x01 #x49 #x0F #xAF #xC0 #x48 #x89 #x44 #x24 #x08
    #x66 #x2E #x0F #x1F #x84 #x00 #x00 #x00 #x00 #x00 #x41 #x8D #x04 #x2A #x44 #x0F #xB6 #x5D
    #x00 #x41 #xBF #xFF #x00 #x00 #x00 #xD1 #xE8 #x41 #x0F #xB6 #x1C #x06 #x41 #x83 #xEB #x10
    #x45 #x0F #xB6 #x4C #x05 #x00 #x45 #x69 #xDB #x2A #x01 #x00 #x00 #x83 #xC3 #x80 #x41 #x83
    #xC1 #x80 #x69 #xC3 #x99 #x01 #x00 #x00 #x41 #x8D #x8C #x03 #x80 #x00 #x00 #x00 #xB8 #xFF
    #x00 #x00 #x00 #xC1 #xF9 #x08 #x39 #xC1 #x0F #x4F #xC8 #x31 #xC0 #x85 #xC9 #x0F #x48 #xC8
    #x41 #x69 #xC1 #x04 #x02 #x00 #x00 #xC1 #xE1 #x10 #x41 #x8D #x84 #x03 #x80 #x00 #x00 #x00
    #xC1 #xF8 #x08 #x44 #x39 #xF8 #x41 #x0F #x4F #xC7 #x45 #x31 #xFF #x85 #xC0 #x41 #x0F #x48
    #xC7 #x45 #x6B #xC9 #x9C #x69 #xDB #x30 #xFF #xFF #xFF #x09 #xC8 #x45 #x01 #xD9 #x41 #x8D
    #x8C #x19 #x80 #x00 #x00 #x00 #x41 #xB9 #xFF #x00 #x00 #x00 #xC1 #xF9 #x08 #x44 #x39 #xC9
    #x41 #x0F #x4F #xC9 #x45 #x31 #xC9 #x85 #xC9 #x41 #x0F #x48 #xC9 #xC1 #xE1 #x08 #x09 #xC8
    #x85 #xD2 #x74 #x39 #x41 #x89 #xC3 #x49 #x89 #xF9 #x31 #xC9 #x4D #x01 #xDB #xEB #x12 #x0F
    #x1F #x44 #x00 #x00 #x83 #xC1 #x01 #x41 #x89 #x01 #x4D #x01 #xC1 #x39 #xCA #x74 #x12 #x83
    #xFE #x08 #x75 #xEE #x83 #xC1 #x01 #x4D #x89 #x19 #x4D #x01 #xC1 #x39 #xCA #x75 #xEE #x48
    #x8B #x44 #x24 #x08 #x48 #x01 #xC7 #x48 #x83 #xC5 #x01 #x4C #x39 #xE5 #x0F #x85 #x0C #xFF
    #xFF #xFF #x48 #x83 #xC4 #x18 #x5B #x5D #x41 #x5C #x41 #x5D #x41 #x5E #x41 #x5F #xC3 #x0F
    #x1F #x44 #x00 #x00 #x85 #xC0 #x74 #x0A #x41 #xF6 #xC2 #x01 #x0F #x85 #x8A #x04 #x00 #x00
    #x41 #xBB #x10 #x00 #x00 #x00 #x31 #xD2 #x44 #x39 #xD8 #x0F #x82 #x7F #x03 #x00 #x00 #x83
    #xFE #x08 #xB9 #x20 #x00 #x00 #x00 #x66 #x45 #x0F #xEF #xC9 #x44 #x89 #xC3 #x41 #xBC #x10
    #x00 #x00 #x00 #x66 #x45 #x0F #xEF #xDB #x46 #x8D #x0C #xC5 #x00 #x00 #x00 #x00 #x66 #x44
    #x0F #x6F #x3D #x6D #x06 #x00 #x00 #x4C #x0F #x44 #xE1 #x4D #x63 #xC9 #xC1 #xE3 #x04 #x66
    #x45 #x0F #xEF #xED #x66 #x44 #x0F #x6F #x15 #x95 #x06 #x00 #x00 #x48 #x63 #xDB #x49 #x01
    #xF9 #xE9 #xB0 #x01 #x00 #x00 #x66 #x2E #x0F #x1F #x84 #x00 #x00 #x00 #x00 #x00 #x66 #x0F
    #x6F #xE3 #x66 #x41 #x0F #x6A #xDD #x66 #x0F #x73 #xF3 #x01 #x66 #x41 #x0F #x62 #xE5 #x0F
    #x11 #x5F #x10 #x66 #x0F #x6F #xD9 #x66 #x41 #x0F #x6A #xCD #x66 #x0F #x73 #xF4 #x01 #x66
    #x0F #x73 #xF1 #x01 #x66 #x41 #x0F #x62 #xDD #x66 #x0F #x73 #xF3 #x01 #x0F #x11 #x27 #x0F
    #x11 #x5F #x20 #x0F #x11 #x4F #x30 #x66 #x41 #x0F #x68 #xC1 #x66 #x44 #x0F #x6F #xC2 #x66
    #x0F #x6F #xFA #x66 #x0F #xFD #x05 #xFB #x05 #x00 #x00 #x66 #x0F #x69 #x3D #x03 #x06 #x00
    #x00 #x66 #x44 #x0F #x61 #x05 #xFA #x05 #x00 #x00 #x66 #x0F #xF5 #x3D #x32 #x06 #x00 #x00
    #x66 #x0F #x6F #xE0 #x66 #x0F #x6F #xD8 #x66 #x0F #x6F #xF0 #x66 #x0F #x61 #xE5 #x66 #x0F
    #x69 #xC5 #x66 #x0F #x61 #xDA #x66 #x0F #x69 #xF2 #x66 #x0F #x6F #xD4 #x66 #x0F #xF5 #x15
    #xFA #x05 #x00 #x00 #x66 #x0F #x6F #xE8 #x66 #x0F #x6F #xC8 #x66 #x0F #xF5 #x2D #xEA #x05
    #x00 #x00 #x66 #x44 #x0F #xF5 #x05 #xF1 #x05 #x00 #x00 #x66 #x0F #xF5 #x25 #xF9 #x05 #x00
    #x00 #x66 #x0F #xF5 #x0D #xF1 #x05 #x00 #x00 #x66 #x0F #xF5 #x1D #xA9 #x05 #x00 #x00 #x66
    #x0F #xF5 #x35 #xA1 #x05 #x00 #x00 #x66 #x41 #x0F #xFE #xD2 #x66 #x0F #x72 #xE2 #x08 #x66
    #x41 #x0F #xFE #xEA #x66 #x41 #x0F #xFE #xE0 #x66 #x0F #xFE #xCF #x66 #x0F #x6F #xC2 #x66
    #x41 #x0F #xFE #xDA #x66 #x0F #x72 #xE5 #x08 #x66 #x0F #x72 #xE4 #x08 #x66 #x41 #x0F #xFE
    #xF2 #x66 #x0F #x72 #xE1 #x08 #x66 #x0F #x72 #xE3 #x08 #x66 #x0F #x6B #xC5 #x66 #x0F #x72
    #xE6 #x08 #x66 #x0F #x6B #xE1 #x66 #x41 #x0F #x67 #xC3 #x66 #x0F #x6B #xDE #x66 #x41 #x0F
    #x67 #xE3 #x66 #x0F #x60 #xC4 #x66 #x41 #x0F #x67 #xDB #x66 #x41 #x0F #x60 #xD9 #x66 #x0F
    #x6F #xD0 #x66 #x0F #x61 #xD3 #x66 #x0F #x69 #xC3 #x83 #xFE #x08 #x0F #x85 #xD1 #x01 #x00
    #x00 #x66 #x0F #x6F #xCA #x66 #x41 #x0F #x6A #xD5 #x66 #x41 #x0F #x62 #xCD #x66 #x0F #x73
    #xF2 #x01 #x66 #x0F #x73 #xF1 #x01 #x41 #x0F #x11 #x51 #x10 #x41 #x0F #x11 #x09 #x66 #x0F
    #x6F #xC8 #x66 #x41 #x0F #x6A #xC5 #x66 #x41 #x0F #x62 #xCD #x66 #x0F #x73 #xF0 #x01 #x66
    #x0F #x73 #xF1 #x01 #x41 #x0F #x11 #x41 #x30 #x41 #x0F #x11 #x49 #x20 #x41 #x8D #x4B #x10
    #x41 #x83 #xC2 #x10 #x48 #x01 #xDF #x49 #x01 #xD9 #x44 #x89 #xDA #x39 #xC8 #x0F #x82 #x8D
    #x01 #x00 #x00 #x41 #x89 #xCB #x44 #x89 #xD1 #xF3 #x0F #x6F #x44 #x15 #x00 #xD1 #xE9 #xF3
    #x41 #x0F #x7E #x6C #x0D #x00 #xF3 #x41 #x0F #x7E #x14 #x0E #x66 #x0F #x6F #xC8 #x66 #x41
    #x0F #x60 #xC9 #x66 #x0F #xFD #x0D #x81 #x04 #x00 #x00 #x66 #x0F #x60 #xED #x66 #x0F #x60
    #xD2 #x66 #x0F #x6F #xDD #x66 #x44 #x0F #x6F #xE2 #x66 #x44 #x0F #x6F #xF1 #x66 #x41 #x0F
    #x60 #xD9 #x66 #x45 #x0F #x60 #xE1 #x66 #x0F #x6F #xE1 #x66 #x41 #x0F #xFD #xDF #x66 #x45
    #x0F #xFD #xE7 #x66 #x44 #x0F #x6F #xC1 #x66 #x44 #x0F #x61 #xF3 #x66 #x0F #x69 #xCB #x66
    #x41 #x0F #x61 #xE4 #x66 #x45 #x0F #x69 #xC4 #x66 #x41 #x0F #x6F #xF4 #x66 #x0F #x6F #xF9
    #x66 #x41 #x0F #x6F #xDE #x66 #x0F #x61 #x35 #x35 #x04 #x00 #x00 #x66 #x44 #x0F #x69 #x25
    #x2C #x04 #x00 #x00 #x66 #x0F #xF5 #x1D #x54 #x04 #x00 #x00 #x66 #x0F #xF5 #x35 #x5C #x04
    #x00 #x00 #x66 #x41 #x0F #x68 #xE9 #x66 #x44 #x0F #xF5 #x35 #x5E #x04 #x00 #x00 #x66 #x0F
    #xF5 #x0D #x56 #x04 #x00 #x00 #x66 #x41 #x0F #x68 #xD1 #x66 #x44 #x0F #xF5 #x25 #x38 #x04
    #x00 #x00 #x66 #x41 #x0F #xFE #xDA #x66 #x41 #x0F #xFE #xF6 #x66 #x0F #x72 #xE3 #x08 #x66
    #x41 #x0F #xFD #xEF #x66 #x41 #x0F #xFE #xCC #x66 #x0F #x72 #xE6 #x08 #x66 #x41 #x0F #xFD
    #xD7 #x66 #x0F #xF5 #x3D #xFD #x03 #x00 #x00 #x66 #x0F #xF5 #x25 #xD5 #x03 #x00 #x00 #x66
    #x0F #x72 #xE1 #x08 #x66 #x44 #x0F #xF5 #x05 #xC7 #x03 #x00 #x00 #x66 #x0F #x6B #xF1 #x66
    #x0F #x6F #xCB #x66 #x41 #x0F #xFE #xFA #x66 #x41 #x0F #xFE #xE2 #x66 #x41 #x0F #x67 #xF3
    #x66 #x0F #x72 #xE7 #x08 #x66 #x0F #x72 #xE4 #x08 #x66 #x45 #x0F #xFE #xC2 #x66 #x41 #x0F
    #x72 #xE0 #x08 #x66 #x0F #x6B #xCF #x66 #x41 #x0F #x6B #xE0 #x66 #x41 #x0F #x67 #xCB #x66
    #x0F #x60 #xCE #x66 #x41 #x0F #x67 #xE3 #x66 #x41 #x0F #x60 #xE1 #x66 #x0F #x6F #xD9 #x66
    #x0F #x61 #xDC #x66 #x0F #x69 #xCC #x83 #xFE #x08 #x0F #x84 #xFA #xFC #xFF #xFF #x0F #x11
    #x1F #x0F #x11 #x4F #x10 #xE9 #x2D #xFD #xFF #xFF #x66 #x0F #x1F #x44 #x00 #x00 #x41 #x0F
    #x11 #x11 #x43 #x0F #x11 #x04 #x21 #xE9 #x64 #xFE #xFF #xFF #x41 #x89 #xD3 #x0F #x1F #x80
    #x00 #x00 #x00 #x00 #x41 #x39 #xC3 #x0F #x83 #x3B #xFC #xFF #xFF #x45 #x89 #xD9 #x44 #x01
    #xD0 #x4D #x63 #xC0 #x49 #x01 #xE9 #x44 #x29 #xD8 #xEB #x1C #x66 #x0F #x1F #x44 #x00 #x00
    #x89 #x0F #x41 #x83 #xC2 #x01 #x4C #x01 #xC7 #x49 #x83 #xC1 #x01 #x44 #x39 #xD0 #x0F #x84
    #x0E #xFC #xFF #xFF #x44 #x89 #xD2 #x41 #x0F #xB6 #x19 #xB9 #xFF #x00 #x00 #x00 #x41 #xBC
    #xFF #x00 #x00 #x00 #xD1 #xEA #x41 #x0F #xB6 #x2C #x16 #x83 #xEB #x10 #x45 #x0F #xB6 #x5C
    #x15 #x00 #x69 #xDB #x2A #x01 #x00 #x00 #x83 #xC5 #x80 #x41 #x83 #xC3 #x80 #x69 #xD5 #x99
    #x01 #x00 #x00 #x8D #x94 #x13 #x80 #x00 #x00 #x00 #xC1 #xFA #x08 #x39 #xCA #x0F #x4F #xD1
    #x31 #xC9 #x85 #xD2 #x0F #x48 #xD1 #xC1 #xE2 #x10 #x89 #xD1 #x41 #x69 #xD3 #x04 #x02 #x00
    #x00 #x8D #x94 #x13 #x80 #x00 #x00 #x00 #xC1 #xFA #x08 #x44 #x39 #xE2 #x41 #x0F #x4F #xD4
    #x45 #x31 #xE4 #x85 #xD2 #x41 #x0F #x48 #xD4 #x45 #x6B #xDB #x9C #x69 #xED #x30 #xFF #xFF
    #xFF #x09 #xD1 #x41 #x01 #xDB #x41 #x8D #x94 #x2B #x80 #x00 #x00 #x00 #x41 #xBB #xFF #x00
    #x00 #x00 #xC1 #xFA #x08 #x44 #x39 #xDA #x41 #x0F #x4F #xD3 #x45 #x31 #xDB #x85 #xD2 #x41
    #x0F #x48 #xD3 #xC1 #xE2 #x08 #x09 #xD1 #x83 #xFE #x08 #x0F #x85 #x3B #xFF #xFF #xFF #x48
    #x01 #xC9 #x48 #x89 #x0F #xE9 #x32 #xFF #xFF #xFF #x45 #x89 #xD3 #x67 #x0F #xB6 #x5D #x00
    #x41 #xBF #xFF #x00 #x00 #x00 #x41 #xD1 #xEB #x47 #x0F #xB6 #x24 #x1E #x83 #xEB #x10 #x47
    #x0F #xB6 #x5C #x1D #x00 #x69 #xDB #x2A #x01 #x00 #x00 #x41 #x83 #xC4 #x80 #x41 #x83 #xC3
    #x80 #x45 #x69 #xCC #x99 #x01 #x00 #x00 #x46 #x8D #x8C #x0B #x80 #x00 #x00 #x00 #x41 #xC1
    #xF9 #x08 #x45 #x39 #xF9 #x45 #x0F #x4F #xCF #x45 #x31 #xFF #x45 #x85 #xC9 #x45 #x0F #x48
    #xCF #x41 #xBF #xFF #x00 #x00 #x00 #x41 #xC1 #xE1 #x10 #x44 #x89 #x4C #x24 #x08 #x45 #x69
    #xCB #x04 #x02 #x00 #x00 #x46 #x8D #x8C #x0B #x80 #x00 #x00 #x00 #x41 #xC1 #xF9 #x08 #x45
    #x39 #xF9 #x45 #x0F #x4F #xCF #x45 #x31 #xFF #x45 #x85 #xC9 #x45 #x0F #x48 #xCF #x45 #x6B
    #xDB #x9C #x44 #x8B #x7C #x24 #x08 #x45 #x69 #xE4 #x30 #xFF #xFF #xFF #x45 #x09 #xF9 #x41
    #x01 #xDB #xBB #xFF #x00 #x00 #x00 #x47 #x8D #x9C #x23 #x80 #x00 #x00 #x00 #x41 #xC1 #xFB
    #x08 #x41 #x39 #xDB #x44 #x0F #x4F #xDB #x31 #xDB #x45 #x85 #xDB #x44 #x0F #x48 #xDB #x41
    #xC1 #xE3 #x08 #x45 #x09 #xD9 #x83 #xFE #x08 #x0F #x84 #x3F #x01 #x00 #x00 #x67 #x44 #x89
    #x0F #x49 #x63 #xC8 #x41 #x83 #xC2 #x01 #x41 #xBB #x11 #x00 #x00 #x00 #x48 #x01 #xCF #xE9
    #x9A #xFA #xFF #xFF #x8B #x34 #x25 #xC0 #xF0 #x4F #x0F #x44 #x8B #x34 #x25 #xC4 #xF0 #x4F
    #x0F #x45 #x31 #xD2 #x44 #x8B #x2C #x25 #xC8 #xF0 #x4F #x0F #x44 #x8B #x04 #x25 #xCC #xF0
    #x4F #x0F #x44 #x8B #x3C #x25 #xD0 #xF0 #x4F #x0F #x44 #x8B #x24 #x25 #xD8 #xF0 #x4F #x0F
    #x41 #x83 #xE0 #xFE #x8B #x2C #x25 #xE0 #xF0 #x4F #x0F #x8B #x1C #x25 #xE4 #xF0 #x4F #x0F
    #x44 #x8B #x1C #x25 #xD4 #xF0 #x4F #x0F #x45 #x85 #xFF #x0F #x84 #x1B #xFA #xFF #xFF #x4C
    #x89 #x74 #x24 #x08 #x66 #x90 #x44 #x89 #xD7 #x48 #x8B #x44 #x24 #x08 #xD1 #xEF #x48 #x0F
    #xAF #xFD #x4C #x8D #x0C #x38 #x4C #x01 #xEF #x4C #x89 #xD8 #x41 #x83 #xF8 #x0F #x0F #x86
    #xA4 #x00 #x00 #x00 #xB9 #x10 #x00 #x00 #x00 #x66 #x0F #x1F #x84 #x00 #x00 #x00 #x00 #x00
    #x8D #x51 #xF0 #x48 #x83 #xC0 #x20 #x41 #x89 #xD6 #x41 #xD1 #xEE #xF3 #x42 #x0F #x7E #x04
    #x37 #xF3 #x43 #x0F #x7E #x0C #x31 #x66 #x0F #x60 #xC8 #xF3 #x0F #x6F #x04 #x16 #x89 #xCA
    #x83 #xC1 #x10 #x66 #x0F #x6F #xD0 #x66 #x0F #x68 #xC1 #x66 #x0F #x60 #xD1 #x0F #x11 #x40
    #xF0 #x0F #x11 #x50 #xE0 #x41 #x39 #xC8 #x73 #xC0 #x44 #x39 #xC2 #x73 #x39 #x0F #x1F #x00
    #x89 #xD1 #x48 #x83 #xC0 #x04 #x0F #xB6 #x0C #x0E #x88 #x48 #xFC #x89 #xD1 #xD1 #xE9 #x45
    #x0F #xB6 #x34 #x09 #x44 #x88 #x70 #xFD #x44 #x8D #x72 #x01 #x83 #xC2 #x02 #x46 #x0F #xB6
    #x34 #x36 #x44 #x88 #x70 #xFE #x0F #xB6 #x0C #x0F #x88 #x48 #xFF #x44 #x39 #xC2 #x72 #xCA
    #x41 #x83 #xC2 #x01 #x49 #x01 #xDB #x4C #x01 #xE6 #x45 #x39 #xD7 #x0F #x85 #x3F #xFF #xFF
    #xFF #xE9 #x4E #xF9 #xFF #xFF #x31 #xD2 #xEB #xDF #x4D #x01 #xC9 #x67 #x4C #x89 #x0F #xE9
    #xB9 #xFE #xFF #xFF #x66 #x2E #x0F #x1F #x84 #x00 #x00 #x00 #x00 #x00 #x80 #xFF #x80 #xFF
    #x80 #xFF #x80 #xFF #x80 #xFF #x80 #xFF #x80 #xFF #x80 #xFF #xF0 #xFF #xF0 #xFF #xF0 #xFF
    #xF0 #xFF #xF0 #xFF #xF0 #xFF #xF0 #xFF #xF0 #xFF #x01 #x00 #x01 #x00 #x01 #x00 #x01 #x00
    #x01 #x00 #x01 #x00 #x01 #x00 #x01 #x00 #x2A #x01 #x99 #x01 #x2A #x01 #x99 #x01 #x2A #x01
    #x99 #x01 #x2A #x01 #x99 #x01 #x80 #x00 #x00 #x00 #x80 #x00 #x00 #x00 #x80 #x00 #x00 #x00
    #x80 #x00 #x00 #x00 #x2A #x01 #x04 #x02 #x2A #x01 #x04 #x02 #x2A #x01 #x04 #x02 #x2A #x01
    #x04 #x02 #x30 #xFF #x80 #x00 #x30 #xFF #x80 #x00 #x30 #xFF #x80 #x00 #x30 #xFF #x80 #x00
    #x2A #x01 #x9C #xFF #x2A #x01 #x9C #xFF #x2A #x01 #x9C #xFF #x2A #x01 #x9C #xFF))
(defvar *t4x-yuv* nil)
(defun %t4-yuv-fn ()
  (or *t4x-yuv*
      (setf *t4x-yuv*
            (let ((a (ignore-errors (modus-int::%jit-ovf-or (modus-int::%mmap-exec-page 4096) 4096))) (i 0))
              (if (and (integerp a) (> a 4096))
                  (progn (dolist (b *t4x-yuv-code*) (setf (mem-ref (+ a i) :u8) b) (setq i (+ i 1)))
                         (modus-int::%word->val (logior a 3)))
                  :lisp)))))

(defvar *t4x-copy-i420-lisp* (symbol-function '%t4-copy-i420))
(defun %t4-copy-i420-native (f fb k sx0 sy0 x y w h)
  "%T4-COPY-I420 through native routine F."
  (let* ((fw (glass:fb-width fb)) (fh (glass:fb-height fb)) (cw (glass:fb-chroma-width fb))
         (w (min w (- fw x))) (h (min h (- fh y)))
         (n (min w (floor (- *t4-w* sx0) k))))
    (when (and (> n 0) (> h 0))
      (dotimes (r h)
        (let ((yy (+ y r)))
          (dotimes (j k)
            (let ((sy (+ sy0 (* r k) j)))
              (when (< -1 sy *t4-h*)
                (setf (mem-ref #x0F4FF0C0 :u32) (+ (modus-int::%val->word (glass:fb-y fb)) 7 (* yy fw) x)
                      (mem-ref #x0F4FF0C4 :u32) (+ (modus-int::%val->word (glass:fb-u fb)) 7 (* (ash yy -1) cw))
                      (mem-ref #x0F4FF0C8 :u32) (+ (modus-int::%val->word (glass:fb-v fb)) 7 (* (ash yy -1) cw))
                      (mem-ref #x0F4FF0CC :u32) x
                      (mem-ref #x0F4FF0D0 :u32) n
                      (mem-ref #x0F4FF0D4 :u32) (%t4-px-addr sx0 sy)
                      (mem-ref #x0F4FF0D8 :u32) k
                      (mem-ref #x0F4FF0DC :u32) 4)
                (funcall f))))))))
  nil)

(defun %t4-i420-row-hook (fb y x0 n out k start)
  "GLASS:*I420-ROW-XRGB-HOOK* on x64: FB-I420-ROW-XRGB by *T4X-YUV-CODE*, into pixel vector OUT --
   how an :I420 surface (Media's video) is composited onto the X8R8G8B8 desk.  NIL (glass converts
   in Lisp) when there is no native routine.  Nothing between taking addresses and the call
   allocates."
  (let ((f (%t4-yuv-fn)))
    (unless (eq f :lisp)
      (let ((bpp (%kiln-px-bytes out)) (cw (glass:fb-chroma-width fb)))
        (setf (mem-ref #x0F4FF0C0 :u32) (+ (modus-int::%val->word (glass:fb-y fb)) 7 (* y (glass:fb-width fb)) x0)
              (mem-ref #x0F4FF0C4 :u32) (+ (modus-int::%val->word (glass:fb-u fb)) 7 (* (ash y -1) cw))
              (mem-ref #x0F4FF0C8 :u32) (+ (modus-int::%val->word (glass:fb-v fb)) 7 (* (ash y -1) cw))
              (mem-ref #x0F4FF0CC :u32) x0
              (mem-ref #x0F4FF0D0 :u32) n
              (mem-ref #x0F4FF0D4 :u32) (+ (modus-int::%val->word out) 7 (* bpp start))
              (mem-ref #x0F4FF0D8 :u32) k
              (mem-ref #x0F4FF0DC :u32) bpp)
        (funcall f)
        t))))

(defun %t4-copy-i420 (fb k sx0 sy0 x y w h)
  "t420-desk.lisp's, natively: desk rectangle (X,Y,W,H) of :I420 FB to the screen at (SX0,SY0), each
   desk pixel K x K, clipped to the screen -- each screen row converted into the screen by
   *T4X-YUV-CODE*.  Nothing between taking the planes' addresses and the call allocates.  (Two
   functions: as one, the image's compiler refused it with a PROGRAM-ERROR.)"
  (let ((f (%t4-yuv-fn)))
    ;; its destination is 32 bits: to a screen above 4 GB a row goes by way of a vector
    (if (or (eq f :lisp) (> *t4-base* #xFFFFFFFF))
        (funcall *t4x-copy-i420-lisp* fb k sx0 sy0 x y w h)
        (%t4-copy-i420-native f fb k sx0 sy0 x y w h))))

;;; --- the native compare, x64 --------------------------------------------------------------------
;;; A viewer's compare of the rows it copied with those it last sent (zero-rfbs.lisp), which was
;;; 105 ns a pixel through MEM-REF -- the clock's face, redrawn whole every frame, 6 ms of every
;;; frame a viewer watched.  Arguments and results in the block at #x0F4FF040:
;;;   +0 row A  +4 row B  +8 from  +12 to  ->  +16 first differing pixel  +20 last one + 1
;;; (both TO when the rows agree), saving every register it touches (RBX RSI RDI RCX RDX):
;;;   push rbx,rsi,rdi,rcx,rdx; mov ebx,0x0F4FF040; mov esi,[rbx]; mov edi,[rbx+4]; mov ecx,[rbx+8]
;;;   mov edx,[rbx+12]
;;;   fwd: cmp ecx,edx; jae same; mov eax,[rsi+rcx*4]; cmp eax,[rdi+rcx*4]; jne found; inc ecx
;;;        jmp fwd
;;;   found: mov [rbx+16],ecx
;;;   back: dec edx; mov eax,[rsi+rdx*4]; cmp eax,[rdi+rdx*4]; je back
;;;        inc edx; mov [rbx+20],edx; jmp done
;;;   same: mov [rbx+16],edx; mov [rbx+20],edx
;;;   done: pop rdx,rcx,rdi,rsi,rbx; xor eax,eax; ret
(defparameter *t4x-diff-code*
  '(#x53 #x56 #x57 #x51 #x52 #xBB #x40 #xF0 #x4F #x0F #x8B #x33 #x8B #x7B #x04 #x8B #x4B #x08
    #x8B #x53 #x0C #x39 #xD1 #x73 #x20 #x8B #x04 #x8E #x3B #x04 #x8F #x75 #x04 #xFF #xC1 #xEB
    #xF0 #x89 #x4B #x10 #xFF #xCA #x8B #x04 #x96 #x3B #x04 #x97 #x74 #xF6 #xFF #xC2 #x89 #x53
    #x14 #xEB #x06 #x89 #x53 #x10 #x89 #x53 #x14 #x5A #x59 #x5F #x5E #x5B #x31 #xC0 #xC3))
(defvar *t4x-diff* nil)
(defun %t4-row-diff (a b from to)
  "t420.lisp's, natively: (values FIRST LAST+1), the pixels FROM..TO-1 where the 32-bit rows at
   raw addresses A and B differ, or NIL."
  (let ((f (or *t4x-diff* (setf *t4x-diff* (or (%t4x-install-code *t4x-diff-code*) :lisp)))))
    (if (eq f :lisp)
        (loop for k from from below to
              unless (eql (mem-ref (+ a (* 4 k)) :u32) (mem-ref (+ b (* 4 k)) :u32))
                return (values k (1+ (loop for j from (1- to) downto k
                                           unless (eql (mem-ref (+ a (* 4 j)) :u32)
                                                       (mem-ref (+ b (* 4 j)) :u32))
                                             return j))))
        (progn
          (setf (mem-ref #x0F4FF040 :u32) a (mem-ref #x0F4FF044 :u32) b
                (mem-ref #x0F4FF048 :u32) from (mem-ref #x0F4FF04C :u32) to)
          (funcall f)
          (let ((lo (mem-ref #x0F4FF050 :u32)))
            (when (< lo to) (values lo (mem-ref #x0F4FF054 :u32))))))))

;;; --- write-combining for the framebuffer, x64 ---------------------------------------------------
;;; t420.lisp's is i386's: PAT via i386 code, PTEs in i386's window tables at #x20000.  On x64 the
;;; framebuffer is mapped by the UEFI stub's identity map (PML4 at #x10000, 2 MB pages, flags #x83):
;;; its page-directory entries get PWT, which selects PAT entry 1, and this routine makes entry 1
;;; write-combining, then WBINVD and a CR3 reload put the entries in force:
;;;   push rax,rcx,rdx; mov ecx,0x277; rdmsr; and eax,0xFFFF00FF; or eax,0x100; wrmsr; wbinvd
;;;   mov rax,cr3; mov cr3,rax; pop rdx,rcx,rax; xor eax,eax; ret
;;; Under QEMU: 2 entries for a 1280x800 framebuffer, the desk drawing on after it (QEMU does not
;;; model caching, so the gain is the T420's: i386 measured 17.5 ms -> under 0.5 ms a drag frame).
(defparameter *t4x-wc-code*
  '(#x50 #x51 #x52 #xB9 #x77 #x02 #x00 #x00 #x0F #x32 #x25 #xFF #x00 #xFF #xFF #x0D #x00 #x01
    #x00 #x00 #x0F #x30 #x0F #x09 #x0F #x20 #xD8 #x0F #x22 #xD8 #x5A #x59 #x58 #x31 #xC0 #xC3))
(defun %t4x-install-code (bytes)
  "BYTES into a page of the JIT's exec arena, as a function; NIL where there is no arena."
  (let ((a (ignore-errors (modus-int::%jit-ovf-or (modus-int::%mmap-exec-page 4096) 4096))) (i 0))
    (when (and (integerp a) (> a 4096))
      (dolist (b bytes) (setf (mem-ref (+ a i) :u8) b) (setq i (+ i 1)))
      (modus-int::%word->val (logior a 3)))))
(defun %t4-wc-range (lo hi)
  "Make physical LO..HI write-combining where the UEFI stub's identity map has it in 2 MB pages
   (PWT on each page-directory entry, PAT entry 1 WC, then WBINVD and a CR3 reload).  The entries
   that are, or NIL when a page in the range is not mapped that way."
  (ignore-errors
    (let ((n 0))
      (loop for a from (logand lo (lognot #x1FFFFF)) below hi by #x200000
            do (let* ((pdpt (logand (mem-ref (+ #x10000 (* 8 (logand (ash a -39) 511))) :u32) (lognot #xFFF)))
                      (pd (logand (mem-ref (+ pdpt (* 8 (logand (ash a -30) 511))) :u32) (lognot #xFFF)))
                      (pe (+ pd (* 8 (logand (ash a -21) 511))))
                      (e (mem-ref pe :u32)))
                 (unless (and (logbitp 0 e) (logbitp 7 e) (= (logand e (lognot #xFFF)) (logand a #xFFE00000)))
                   (return-from %t4-wc-range nil))
                 (unless (logbitp 3 e) (setf (mem-ref pe :u32) (logior e 8)))
                 (setq n (+ n 1))))
      (let ((f (%t4x-install-code *t4x-wc-code*)))
        (when f (funcall f)))
      n)))

(defun %t4-write-combining ()
  "Make the framebuffer write-combining (%T4-WC-RANGE).  The entries changed, 0 when it could not."
  (or (%t4-wc-range *t4-base* (+ *t4-base* (* *t4-pitch* *t4-h*))) 0))

;;; --- the video plane: Sandy Bridge's sprite, under Media's picture ------------------------------
;;; Pipe A's sprite (the "DVS" plane) shows a YUYV picture of its own over the primary, scaled by the
;;; display engine, and -- with destination keying -- only where the primary's pixel is the key: so
;;; a film is never drawn into the desk at all.  The player (warp-media) offers each frame through
;;; GLASS:*VIDEO-PLANE-HOOK* (%T4P-FRAME: converted to YUYV by *T4X-YUV-CODE*'s frame mode into one
;;; of two buffers in stolen memory, the one not on the screen) and paints the key where the
;;; picture goes; the window manager says where on the desk that is through
;;; GLASS:*VIDEO-PLANE-PLACE-HOOK* (%T4P-PLACE), which is where the plane is put.  The registers
;;; (Intel's SNB display documentation, checked on the T420 2026-12-19: YUYV order, scaling
;;; 640x360 -> 960x540, the key):
;;;   DVSCNTR #x72180  31 on, 14 trickle feed off, 2 destination key; format 0 YUV 4:2:2, order 0 YUYV
;;;   DVSLINOFF #x72184  DVSSTRIDE #x72188  DVSPOS #x7218C (y<<16|x)  DVSSIZE #x72190 ((h-1)<<16|(w-1))
;;;   DVSKEYVAL #x72194  DVSKEYMSK #x72198  DVSSURF #x7219C (the write arms the rest, at vertical
;;;   blank)  DVSSURFLIVE #x721AC  DVSSCALE #x72204 (31 on | (source w-1)<<16 | (source h-1))
;;; It declines (NIL: the player draws the frame itself) on other GPUs, for a frame larger than its
;;; buffers, and while a remote viewer watches -- a viewer is sent the desk, which has the key there.

(defparameter *t4p-max-w* 1920)
(defparameter *t4p-max-h* 1088)
(defparameter *t4p-key* #xFF00FF "The key the player paints (X8R8G8B8): a colour nothing else uses.")
(defvar *t4p* nil "NIL until tried; :NONE where there is no plane; else (BUFFER0 BUFFER1 STRIDE), GPU addresses.")
(defvar *t4p-buf* nil "The buffer holding the newest frame.")
(defvar *t4p-src* nil "(W H) of the frame in the buffers.")
(defvar *t4p-off* 0 "The byte offset in a buffer of the placed picture's first pixel.")
(defvar *t4p-placed* nil "The registers last placed (a list), or NIL while the plane is off.")
(defvar *t4p-frames* 0)
(defvar *t4p-at* 0 "GET-INTERNAL-REAL-TIME of the last frame.")
(defvar *t4p-probe* nil "(X Y KEY): the middle of the placed picture on the desk, and the key there.")

(defun %t4p-snb-p ()
  (let ((id (ignore-errors (modus-int::pci-config-read 0 2 0 0))))
    (and id (= (logand id #xFFFF) #x8086)
         (member (ash id -16) '(#x0102 #x0106 #x010A #x0112 #x0116 #x0122 #x0126)))))

(defun %t4p-buffers ()
  "(BUFFER0 BUFFER1 STRIDE), made the first time, or NIL."
  (when (null *t4p*)
    (setq *t4p* :none)
    (when (and (%t4p-snb-p) (fboundp 't4g-alloc) (not (eq (%t4-yuv-fn) :lisp)))
      (let* ((stride (* 64 (ceiling (* 2 *t4p-max-w*) 64)))
             (bytes (* stride *t4p-max-h*))
             (b0 (t4g-alloc bytes :align 65536 :map nil))
             (b1 (t4g-alloc bytes :align 65536 :map nil)))
        (if (%t4-wc-range (+ *t4-base* b0) (+ *t4-base* b1 bytes))
            (setq *t4p* (list b0 b1 stride))
            (t4-log "video plane: the buffers are not mapped; none")))))
  (and (consp *t4p*) *t4p*))

(defun %t4p-viewers-p ()
  "Whether a remote viewer is attached (zero-rfbs.lisp's clients, while remote access is on)."
  (let ((s (find-symbol "*CLIENTS*" "KILN-ZERO-RFBS")))
    (and *t4-remote-on* s (boundp s) (symbol-value s) t)))

(defun t4p-off ()
  "Turn the video plane off."
  (when *t4p-placed*
    (setq *t4p-placed* nil)
    (t4-gpu-set #x72180 0)
    (t4-gpu-set #x7219C 0))
  nil)

(defun %t4p-convert (y u v w h ys cs dst stride)
  "Frame planes Y U V (W x H, strides YS and CS) to YUYV at physical DST.  Nothing between taking
   the addresses and the call allocates."
  (let ((f (%t4-yuv-fn)))
    (setf (mem-ref #x0F4FF0C0 :u32) (+ (modus-int::%val->word y) 7)
          (mem-ref #x0F4FF0C4 :u32) (+ (modus-int::%val->word u) 7)
          (mem-ref #x0F4FF0C8 :u32) (+ (modus-int::%val->word v) 7)
          (mem-ref #x0F4FF0CC :u32) w
          (mem-ref #x0F4FF0D0 :u32) h
          (mem-ref #x0F4FF0D4 :u32) dst
          (mem-ref #x0F4FF0D8 :u32) ys
          (mem-ref #x0F4FF0DC :u32) 2
          (mem-ref #x0F4FF0E0 :u32) cs
          (mem-ref #x0F4FF0E4 :u32) stride)
    (funcall f)))

(defun %t4p-frame (y u v fw fh ys cs w h)
  "GLASS:*VIDEO-PLANE-HOOK*: the frame into the buffer not on the screen; the key, or NIL."
  (let ((p (%t4p-buffers)) (sw (logandc2 fw 1)))
    (if (or (null p) (< sw 4) (< fh 2) (> sw *t4p-max-w*) (> fh *t4p-max-h*) (< w 4) (< h 2)
            (%t4p-viewers-p))
        (t4p-off)
        (destructuring-bind (b0 b1 stride) p
          (let* ((live (t4-gpu-reg #x721AC))
                 (buf (if (and *t4p-placed* (<= b0 live) (< live (+ b0 (* stride *t4p-max-h*)))) b1 b0)))
            (%t4p-convert y u v sw fh ys cs (+ *t4-base* buf) stride)
            (setq *t4p-buf* buf *t4p-src* (list sw fh) *t4p-at* (get-internal-real-time))
            (incf *t4p-frames*)
            (when *t4p-placed*             ; the next vertical blank shows it
              (t4-gpu-set #x72184 (logand *t4p-off* 4095))
              (t4-gpu-set #x7219C (+ buf (logandc2 *t4p-off* 4095))))
            *t4p-key*)))))

(defun %t4p-place (fb x y w h clip key)
  "GLASS:*VIDEO-PLANE-PLACE-HOOK*: the picture is at X Y, W x H on the desk's framebuffer FB, CLIP
   its visible part, KEY the desk's pixel there."
  (when (and *t4p-buf* *t4p-src* (eq fb (%t4-desk-fb)))
    (destructuring-bind (mag x0 y0) *kiln-desk-place*
      (destructuring-bind (cx cy cw ch) clip
        (let* ((vx0 (max x cx 0)) (vy0 (max y cy 0))
               (vx1 (min (+ x w) (+ cx cw) (glass:fb-width fb))) (vy1 (min (+ y h) (+ cy ch) (glass:fb-height fb)))
               ;; on the screen: the picture P*, its visible part S*
               (px (+ x0 (* x mag))) (py (+ y0 (* y mag))) (pw (* w mag)) (ph (* h mag))
               (sx0 (max 0 (+ x0 (* vx0 mag)))) (sy0 (max 0 (+ y0 (* vy0 mag))))
               (sx1 (min *t4-w* (+ x0 (* vx1 mag)))) (sy1 (min *t4-h* (+ y0 (* vy1 mag)))))
          (if (or (< (- sx1 sx0) 2) (< (- sy1 sy0) 2))
              (t4p-off)
              (destructuring-bind (fw fh) *t4p-src*
                (let* ((stride (third *t4p*))
                       (dw (logandc2 (- sx1 sx0) 1)) (dh (- sy1 sy0))      ; YUYV: whole pairs
                       ;; the frame's part that shows there, on whole YUYV pairs
                       (fx0 (logandc2 (floor (* (- sx0 px) fw) pw) 1)) (fy0 (floor (* (- sy0 py) fh) ph))
                       (fx1 (min fw (ceiling (* (- sx1 px) fw) pw))) (fy1 (min fh (ceiling (* (- sy1 py) fh) ph)))
                       (srcw (max 2 (logandc2 (- fx1 fx0) 1))) (srch (max 1 (- fy1 fy0)))
                       (off (+ (* fy0 stride) (* 2 fx0)))
                       (regs (list sx0 sy0 dw dh srcw srch off stride (logand key #xFFFFFF))))
                  (setq *t4p-probe* (list (floor (+ vx0 vx1) 2) (floor (+ vy0 vy1) 2) key))
                  (unless (equal regs *t4p-placed*)
                    (setq *t4p-off* off *t4p-placed* regs)
                    (t4-gpu-set #x72188 stride)
                    (t4-gpu-set #x7218C (logior (ash sy0 16) sx0))
                    (t4-gpu-set #x72190 (logior (ash (1- dh) 16) (1- dw)))
                    (t4-gpu-set #x72204 (if (and (= srcw dw) (= srch dh)) 0
                                            (logior (ash 1 31) (ash (1- srcw) 16) (1- srch))))
                    (t4-gpu-set #x72194 (logand key #xFFFFFF))
                    (t4-gpu-set #x72198 #xFFFFFF)
                    (t4-gpu-set #x72184 (logand off 4095))
                    (t4-gpu-set #x72180 (logior (ash 1 31) (ash 1 14) 4))
                    (t4-gpu-set #x7219C (+ *t4p-buf* (logandc2 off 4095)))))))))))
  nil)

(defun %t4p-idle ()
  "*T4-FRAME-HOOK*: the plane off once no frame has come for a second and the desk no longer
   shows the key where the picture was (the film ended, its window closed or covered) -- a
   paused film keeps it.  The plane is shown only through the key, so this is the display
   engine's reads saved, not a picture."
  (when (and *t4p-placed* (> (- (get-internal-real-time) *t4p-at*) internal-time-units-per-second))
    (let ((fb (%t4-desk-fb)) (p *t4p-probe*))
      (unless (and fb p (< (first p) (glass:fb-width fb)) (< (second p) (glass:fb-height fb))
                   (eql (logand (glass:fb-get fb (first p) (second p)) #xFFFFFF) (logand (third p) #xFFFFFF)))
        (t4p-off)))))

(defun t4p-install ()
  "Offer Media's video to the plane, where there is one (on the first frame it is tried)."
  (when (%t4p-snb-p)
    (setf glass:*video-plane-hook* '%t4p-frame
          glass:*video-plane-place-hook* '%t4p-place
          *t4-frame-hook* '%t4p-idle)
    t))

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
