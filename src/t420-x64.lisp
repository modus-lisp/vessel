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
                   (mem-ref #x1B008 :u32) (floor pitch 4))
             (t4-log "x64: panel ~Dx~D, fitter off, pitch ~D" ew eh pitch)
             (list ew eh))))))))

;;; No BIOS: the disk is the desk's once T4D-TAKE has run, and KILN-T420-MAIN reads the command
;;; channel's baseline before it takes the disk.  So the baseline takes it, and taking it twice
;;; is the first time's answer (a second take would reset a controller in use).
(defvar *t4x-take* (symbol-function 't4d-take))
(defun t4d-take ()
  ;; (a disk found and not ours is an answer too: NIL, and its bus keeps its keyboard)
  (if *t4d* (and *t4-disk-own* *t4d*) (funcall *t4x-take*)))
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
;;;   +0 source address  +4 destination  +8 cols  +12 rows  +16 source stride  +20 dest pitch
;;; -- saving every register it touches (RBX RSI RDI RCX RDX R8) and answering fixnum 0 in RAX:
;;;   push rbx,rsi,rdi,rcx,rdx,r8; mov ebx,0x0F4FF000; mov esi,[rbx]; mov edi,[rbx+4]; mov r8d,[rbx+12]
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
  '(#x53 #x56 #x57 #x51 #x52 #x41 #x50 #xBB #x00 #xF0 #x4F #x0F #x8B #x33 #x8B #x7B #x04 #x44
    #x8B #x43 #x0C #x4D #x85 #xC0 #x0F #x84 #x30 #x00 #x00 #x00 #x56 #x57 #x8B #x4B #x08 #x85
    #xC9 #x74 #x14 #x48 #x8B #x06 #x48 #xD1 #xE8 #x89 #x07 #x48 #x83 #xC6 #x08 #x48 #x83 #xC7
    #x04 #xFF #xC9 #xEB #xE8 #x5F #x5E #x8B #x43 #x10 #x48 #x01 #xC6 #x8B #x43 #x14 #x48 #x01
    #xC7 #x49 #xFF #xC8 #xEB #xC7 #x41 #x58 #x5A #x59 #x5F #x5E #x5B #x31 #xC0 #xC3))
(defvar *t4x-blit* nil)
(defun %t4-blit-fn ()
  (or *t4x-blit*
      (setf *t4x-blit*
            (let ((a (ignore-errors (modus-int::%mmap-exec-page 4096))) (i 0))
              (if (and (integerp a) (> a 4096))
                  (progn (dolist (b *t4x-blit-code*) (setf (mem-ref (+ a i) :u8) b) (setq i (+ i 1)))
                         (modus-int::%word->val (logior a 3)))
                  :lisp)))))
(defun %t4-copy (px pw sx sy cols rows dx dy)
  (let ((f (%t4-blit-fn)))
    (if (eq f :lisp)
        (dotimes (r rows)
          (let ((src (+ (* (+ sy r) pw) sx)) (dst (%t4-px-addr dx (+ dy r))))
            (dotimes (c cols)
              (setf (mem-ref dst :u32) (aref px src))
              (setq src (+ src 1) dst (+ dst 4)))))
        (progn
          (setf (mem-ref #x0F4FF000 :u32) (+ (modus-int::%val->word px) 7 (* 8 (+ (* sy pw) sx)))
                (mem-ref #x0F4FF004 :u32) (%t4-px-addr dx dy)
                (mem-ref #x0F4FF008 :u32) cols
                (mem-ref #x0F4FF00C :u32) rows
                (mem-ref #x0F4FF010 :u32) (* 8 pw)
                (mem-ref #x0F4FF014 :u32) *t4-pitch*)
          (funcall f)))
    nil))

(defun %t4-row-to (px pw y cols dst)
  "t420.lisp's, natively: desk row Y to raw memory at DST, one row of the blit above (its
   source address and strides are this layout's)."
  (let ((f (%t4-blit-fn)))
    (if (eq f :lisp)
        (let ((src (* y pw)))
          (dotimes (c cols) (setf (mem-ref (+ dst (* 4 c)) :u32) (aref px (+ src c)))))
        (progn
          (setf (mem-ref #x0F4FF000 :u32) (+ (modus-int::%val->word px) 7 (* 8 y pw))
                (mem-ref #x0F4FF004 :u32) dst
                (mem-ref #x0F4FF008 :u32) cols
                (mem-ref #x0F4FF00C :u32) 1
                (mem-ref #x0F4FF010 :u32) (* 8 pw)
                (mem-ref #x0F4FF014 :u32) (* 4 cols))
          (funcall f)))
    nil))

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
  (let ((a (ignore-errors (modus-int::%mmap-exec-page 4096))) (i 0))
    (when (and (integerp a) (> a 4096))
      (dolist (b bytes) (setf (mem-ref (+ a i) :u8) b) (setq i (+ i 1)))
      (modus-int::%word->val (logior a 3)))))
(defun %t4-write-combining ()
  "Make the framebuffer write-combining: its 2 MB page-directory entries (the UEFI stub's tables,
   PML4 at #x10000) get PWT, and PAT entry 1 becomes WC.  The entries changed."
  (ignore-errors
    (let* ((lo (logand *t4-base* (lognot #x1FFFFF)))
           (hi (+ *t4-base* (* *t4-pitch* *t4-h*)))
           (pdpt (logand (mem-ref #x10000 :u32) (lognot #xFFF)))
           (n 0))
      (loop for a from lo below hi by #x200000
            do (let* ((pd (logand (mem-ref (+ pdpt (* 8 (ash a -30))) :u32) (lognot #xFFF)))
                      (pe (+ pd (* 8 (logand (ash a -21) 511))))
                      (e (mem-ref pe :u32)))
                 (when (and (logbitp 0 e) (logbitp 7 e) (= (logand e (lognot #xFFF)) (logand a #xFFE00000)))
                   (setf (mem-ref pe :u32) (logior e 8))
                   (setq n (+ n 1)))))
      (when (> n 0)
        (let ((f (%t4x-install-code *t4x-wc-code*)))
          (when f (funcall f))))
      n)))

;;; THE VIDEO ACTION'S CLIP ON THE x64 DISK.  i386's rig writes the clip at LBA 144000, past its
;;; small image; on the x64 disk that is inside the ESP (LBAs 2048..247807, the EFI image and
;;; \CORE.BIN), so Video decoded core bytes: "video: 0 pictures in 0.0 s".  Between the ESP and the
;;; log (kiln's --log-lba, 640000) nothing is written, and the rig puts the clip at 600000:
;;;   dd if=mandel.h264 of=IMAGE bs=512 seek=600000 conv=notrunc
(setq *t4v-clip* (cons 600000 693507))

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

(defun pc-memmap-log ()
  (let ((c (pc-memmap-check)))
    (if c
        (dolist (x c)
          (t4-log "memory map: ~A at #x~X..#x~X: ~A -- this machine's firmware keeps it" (first x) (second x) (third x) (fourth x)))
        (t4-log "memory map: the image's fixed ranges are all free RAM"))
    c))
