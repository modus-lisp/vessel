;;;; kindle-bare.lisp -- the Kindle desk on bare metal (MODUS_ARM32_BOARD=kindle): glass's
;;;; station clock with the time and date beside it, and the serial REPL's transcript below, on the
;;;; panel's 8-bit grey frame -- no Linux under it.
;;;;
;;;;     y   0..72     "Modus", "bare metal"
;;;;        84..496    the dial, 412 pixels; the time and the date to its right
;;;;       508..       the console: every character the REPL writes, wrapped at 53 columns
;;;;
;;;; Built after kindle-fb.lisp, glass's station-clock.lisp (KDFB- for GLASS:), the fonts (the build
;;;; defines KD-FONT-SMALL-HEX and KD-FONT-BIG-HEX: KFNT atlases as hex) and kindle-draw.lisp
;;;; (mvm/build-cl-repl-common.lisp %KINDLE-TEXT).
;;;;
;;;; OUTPUT: the build sets the compiler's write-char-serial hook, so every WRITE-CHAR-SERIAL reaches
;;;; %CONSOLE-WRITE-CHAR: the UART always, the screen's console once the desk is up.  "Up" is a
;;;; magic word beyond the frame, not a variable, because the hook runs from the first line of boot,
;;;; before any DEFVAR's initform (the Nokia desk's rule).  Characters only queue; the screen is
;;;; redrawn when the REPL next waits for input.
;;;; INPUT: lib/serial-repl.lisp reads through %CONSOLE-READ-CHAR, which takes a byte from UART1 and,
;;;; while none waits, runs the desk -- the console redrawn, the clock when the minute turns, the
;;;; e-ink queue pumped -- and then SLEEPS: WFI until UART1 has a byte or the GPT's compare fires
;;;; (at the next minute, or in 20 ms while e-ink updates are in flight).
;;;; INTERRUPTS WAKE, THEY DO NOT RUN.  IRQs stay masked in the CPSR, so no Lisp is ever interrupted
;;;; mid-form (nothing for the collector to fear); the GIC passes UART1 (ID 58) and GPT1 (ID 87) to
;;;; the core, and WFI wakes on a pending interrupt whatever the CPSR says.  The desk then does what
;;;; the interrupt was for, in order, and clears its source (the UART by being read, the GPT's
;;;; compare by SR.OF1).  IDs and addresses: the i.MX6SLL's (mainline imx6sll.dtsi), which QEMU's
;;;; sabrelite (an i.MX6Q, the same Cortex-A9 MPCore) shares.  GPT1 is also the clock.
;;;; TIME: the SNVS's secure RTC (LP SRTC, a 32768 Hz count since 1970) when it is running; QEMU's
;;;; i.MX6UL has none, so there (SET-UNIVERSAL-TIME N) sets it.
;;;; THE PANEL: KD-UPDATE goes to the EPDC driver (kindle-epdc.lisp, built before this file), and
;;;; leaves its rectangle at +KB-UPD+ for the harness (tools/kindle/bare-harness.py), which
;;;; photographs the frame and replays the EPDC's register trace from QEMU's memory.

(defconstant +kb-aips+ #x0E000000 "VA of PA #x02000000, AIPS-1's first MB.")
(defconstant +kb-uart+ (+ #x0E000000 #x20000) "UART1.")
(defconstant +kb-snvs+ (+ #x0E000000 #xCC000) "SNVS: LPSRTCMR at +#x50, LPSRTCLR at +#x54.")
(defconstant +kb-gpt+ (+ #x0E000000 #x98000) "GPT1: CR +0, PR +4, SR +8, IR +#xC, OCR1 +#x10, CNT +#x24.")
(defconstant +kb-gicd+ #x0EC01000 "The GIC's distributor (PA #x00A01000).")
(defconstant +kb-irq-uart1+ 58)
(defconstant +kb-irq-gpt1+ 87)
(defconstant +kb-gpt-hz+ 1024
  "GPT1's rate: the system clock, started by the boot stub (board :CLOCK (:GPT PA 1024)) on the 32 kHz
   reference prescaled by 32 -- running in WAIT and STOP, so it can wake the core.  The board's
   +KB-GICC+ and +KB-SNVS-P+ come from the build (mvm/build-cl-repl-common.lisp %KINDLE-TEXT).")
(defvar *kb-irq-ready* nil "T once the GIC, UART1's receive interrupt and the GPT are set up.")
(defvar *kb-sleeps* 0)
(defconstant +kb-frame+ #x0E100000 "The frame: PA #x9F000000 (kindle-epdc.lisp MEMORY).")
;;; +KB-W+, +KB-H+, +KB-STRIDE+: the panel, from the build (the PW4's 1072 x 1448, the KT3's 600 x 800).
(defconstant +kb-on-addr+ #x0E2FF000 "Two u16s, #x5A5A #xC10C, once the desk is up.")
(defconstant +kb-upd+ #x0E2FF010
  "The last update, u32s: count, x, y, w, h, waveform, full -- for the harness.")

(defvar *kb-cur* "" "The console line being written.")
(defvar *kb-dirty* nil)

(defun kb-on-p ()
  (and (= (mem-ref +kb-on-addr+ :u16) #x5A5A) (= (mem-ref (+ +kb-on-addr+ 2) :u16) #xC10C)))

(defun kb-put32 (addr v)
  (setf (mem-ref addr :u16) (logand v #xFFFF)
        (mem-ref (+ addr 2) :u16) (logand (ash v -16) #xFFFF)))

(defun kd-update (x y w h &key (wf +kd-wf-auto+) full)
  "Show (X Y W H) on the panel: the EPDC seam (see THE PANEL)."
  (let ((x (max 0 x)) (y (max 0 y)))
    (setq w (min w (- *kd-w* x)) h (min h (- *kd-h* y)))
    (when (and (> w 0) (> h 0))
      (cond (full (setq *kd-updates* 0)) ((/= wf +kd-wf-du+) (incf *kd-updates*)))
      (setq *kd-marker* (if (> *kd-marker* 100000) 1 (1+ *kd-marker*)))
      (kb-put32 +kb-upd+ *kd-marker*)
      (kb-put32 (+ +kb-upd+ 4) x) (kb-put32 (+ +kb-upd+ 8) y)
      (kb-put32 (+ +kb-upd+ 12) w) (kb-put32 (+ +kb-upd+ 16) h)
      (kb-put32 (+ +kb-upd+ 20) wf) (kb-put32 (+ +kb-upd+ 24) (if full 1 0))
      (kb-epdc-update x y w h wf full))))

(defun kd-update-all () (kd-update 0 0 *kd-w* *kd-h* :wf +kd-wf-gc16+ :full t))

(defun kb-hex-bytes (s)
  (let ((v (make-array (floor (length s) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length v) v)
      (setf (aref v i) (+ (* 16 (digit-char-p (char s (* 2 i)) 16))
                          (digit-char-p (char s (1+ (* 2 i))) 16))))))

(defun kb-rtc-seconds ()
  "Seconds since 1970 from the SNVS LP SRTC, or 0 when it is not counting or not there (QEMU's
   sabrelite has none: reading it would fault)."
  (if (not +kb-snvs-p+) 0
  (let* ((hi (logand (mem-ref (+ +kb-snvs+ #x50) :u16) #x7FFF))
         (lo (+ (mem-ref (+ +kb-snvs+ #x54) :u16) (* 65536 (mem-ref (+ +kb-snvs+ #x56) :u16)))))
    (floor (+ (* hi 4294967296) lo) 32768))))

(defun kb-layout ()
  (let ((ch (kfont-ch *kd-font*)))
    (setq *kd-header-h* (+ ch 24)
          ;; the dial: two-fifths of the width on a big panel (412 on the PW4), a fifth of the height
          ;; on a small one (160 on the KT3, whose keyboard then still leaves the console room)
          *kd-clock-size* (* 2 (floor (if (< *kd-h* 1000)
                                          (floor *kd-h* 5)
                                          (min (floor (* *kd-w* 2) 5) (floor (* *kd-h* 2) 7)))
                                      2))
          *kd-clock-x* *kd-margin*
          *kd-clock-y* (+ *kd-header-h* 12)
          *kd-panel-h* (+ *kd-clock-size* 24)
          *kd-trans-y* (+ *kd-header-h* *kd-panel-h* 12)
          ;; the on-screen keyboard (kindle-keys.lisp) at the bottom, five rows; the line being
          ;; typed just above it
          *kd-key-h* (max 64 (floor (* *kd-h* 13) 200))
          *kd-kb-top* (- *kd-h* (* 5 *kd-key-h*) *kd-margin*)
          *kd-input-y* (- *kd-kb-top* ch 20)
          *kd-trans-rows* (floor (- *kd-input-y* 8 *kd-trans-y*) ch)
          *kd-cols* (floor (- *kd-w* (* 2 *kd-margin*)) (kfont-cw *kd-font*)))))

(defun kb-draw-header ()
  (kd-fill 0 0 *kd-w* *kd-header-h* 255)
  (kd-text *kd-margin* 12 "Modus")
  (let ((s "bare metal"))
    (kd-text (- *kd-w* *kd-margin* (kd-text-width s)) 12 s))
  (kd-fill 0 (- *kd-header-h* 3) *kd-w* 3 0))

(defun kb-draw-current ()
  (let* ((text (concatenate 'string *kb-cur* "_"))
         (shown (if (> (length text) *kd-cols*) (subseq text (- (length text) *kd-cols*)) text)))
    (kd-fill 0 (- *kd-input-y* 4) *kd-w* (+ (kfont-ch *kd-font*) 8) 255)
    (kd-text *kd-margin* *kd-input-y* shown)))

(defvar *kb-keyq* '() "Characters typed on the screen's keyboard or a USB keyboard, oldest first.")

(defun kd-key-typed (k)
  "kindle-keys.lisp's seam: a typed key becomes characters for the REPL's line editor, which echoes
   them (and so draws them, through %CONSOLE-WRITE-CHAR)."
  (setq *kb-keyq*
        (append *kb-keyq*
                (cond ((stringp k) (map 'list #'char-code k))
                      ((eq k :space) (list 32))
                      ((eq k :del) (list 127))
                      ((eq k :enter) (list 10))
                      (t '())))))

(defun kb-input-tick ()
  "The USB devices' reports (the simulator's tablet and keyboard: kindle-usb.lisp) into taps and
   characters."
  (when +kb-usb-p+
    (kbu-poll)
    (loop while *kbu-chars* do (setq *kb-keyq* (append *kb-keyq* (list (pop *kbu-chars*)))))
    (loop while *kbu-taps*
          do (let ((tap (pop *kbu-taps*)))
               (if (eq (first tap) :down)
                   (let ((e (kd-key-at (second tap) (third tap))))
                     (when e (kd-press-key e)))
                   (kd-release-key))))))

;;; THE KEY TABLE, for the harness (tools/kindle/bare-harness.py taps keys by where they are):
;;; +KB-KEYTAB+ holds a count, a serial (one more each layout), then per key X Y W H CODE, u32s; CODE
;;; is a string's characters (first + 256 * second) or 1001.. for SHIFT DEL SYM ABC ENTER SPACE.
(defconstant +kb-keytab+ #x0E2F4000)

(defun kb-report-keys (keys)
  (let ((a (+ +kb-keytab+ 8)))
    (dolist (e keys)
      (destructuring-bind (x y w h k) e
        (kb-put32 a x) (kb-put32 (+ a 4) y) (kb-put32 (+ a 8) w) (kb-put32 (+ a 12) h)
        (kb-put32 (+ a 16)
                  (if (stringp k)
                      (+ (char-code (char k 0)) (if (> (length k) 1) (* 256 (char-code (char k 1))) 0))
                      (+ 1001 (position k '(:shift :del :sym :abc :enter :space)))))
        (incf a 20)))
    (kb-put32 +kb-keytab+ (length keys))
    (kb-put32 (+ +kb-keytab+ 4) (1+ (kd-u32-at (+ +kb-keytab+ 4))))))

(defun kb-redraw-console ()
  (setq *kb-dirty* nil)
  (kd-draw-transcript)
  (kb-draw-current)
  (if (>= *kd-updates* 24)
      (kd-update-all)
      (kd-update 0 *kd-trans-y* *kd-w* (- (kd-keyboard-top) *kd-trans-y*))))

(defun kb-console-char (code)
  (cond ((= code 10)
         (kd-add-output *kb-cur*)
         (setq *kb-cur* ""))
        ((or (= code 8) (= code 127))
         (when (plusp (length *kb-cur*))
           (setq *kb-cur* (subseq *kb-cur* 0 (1- (length *kb-cur*))))))
        ((and (>= code 32) (< code 127))
         (setq *kb-cur* (concatenate 'string *kb-cur* (string (code-char code))))))
  (setq *kb-dirty* t))

(defun kb-gic-enable (id)
  "ID enabled in the distributor, priority #xA0, to CPU 0 (an SPI's target)."
  (kb-reg-w32 (+ +kb-gicd+ #x100 (* 4 (floor id 32))) (ash 1 (mod id 32)))   ; ISENABLERn: write-1-to-set
  (setf (mem-ref (+ +kb-gicd+ #x400 id) :u8) #xA0)
  (setf (mem-ref (+ +kb-gicd+ #x800 id) :u8) 1))

(defun kb-irq-init ()
  "The wake-up sources: GPT1's compare interrupt (the GPT itself is the clock, already running),
   UART1's receive interrupt (UCR1.RRDYEN), both through the GIC to the core.  The CPSR keeps
   IRQs masked."
  (kb-reg-w32 (+ +kb-gpt+ 8) 1)                               ; SR.OF1 clear
  (kb-reg-w32 (+ +kb-gpt+ #xC) 1)                             ; IR.OF1IE
  ;; UART1: an interrupt while a byte waits
  (kb-reg-w32 (+ +kb-uart+ #x80) (logior (kb-reg-r32 (+ +kb-uart+ #x80)) #x200))
  ;; the GIC: both sources, the distributor and the CPU interface on, every priority let through
  (kb-gic-enable +kb-irq-uart1+)
  (kb-gic-enable +kb-irq-gpt1+)
  (kb-reg-w32 +kb-gicd+ 3)
  (kb-reg-w32 (+ +kb-gicc+ 4) #xF8)
  (kb-reg-w32 +kb-gicc+ 3)
  (setq *kb-irq-ready* t))

(defun kb-gpt-count () (kb-reg-r32 (+ +kb-gpt+ #x24)))

(defun kb-rx-ready-p () (/= 0 (logand (mem-ref (+ +kb-uart+ #x98) :u16) 1)))

(defun kb-sleep (ms)
  "Sleep until a byte arrives on UART1 or MS milliseconds pass (WFI, the GPT's compare to wake).
   Without the interrupts set up, return at once (the caller polls)."
  (when *kb-irq-ready*
    (let ((ticks (max 2 (floor (* ms +kb-gpt-hz+) 1000))))
      (kb-reg-w32 (+ +kb-gpt+ #x10) (logand (+ (kb-gpt-count) ticks) #xFFFFFFFF))
      (kb-reg-w32 (+ +kb-gpt+ 8) 1)                           ; SR.OF1 cleared (write 1)
      (unless (kb-rx-ready-p)
        (incf *kb-sleeps*)
        (wfi))
      (kb-reg-w32 (+ +kb-gpt+ 8) 1))))

(defun kb-ms-to-next-minute ()
  (* 1000 (- 60 (mod (get-universal-time) 60))))

(defun %console-init ()
  "The desk: the frame, the fonts, the time, the clock started, everything drawn once."
  (setq *kd-fb* +kb-frame+ *kd-w* +kb-w+ *kd-h* +kb-h+ *kd-stride* +kb-stride+ *kd-invert* nil
        *kd-updates* 0 *kd-marker* 0 *kd-lines* '() *kb-cur* "" *kb-dirty* nil
        *kd-update-source* "desk")
  (setq *kd-font* (kd-make-font (kb-hex-bytes (kd-font-small-hex)))
        *kd-big* (kd-make-font (kb-hex-bytes (kd-font-big-hex))))
  (let ((rtc (kb-rtc-seconds)))
    (when (> rtc 1000000000)
      (set-universal-time (+ rtc 2208988800))))
  (kb-layout)
  (setq *kb-keyq* '() *kd-layer* :abc *kd-shift* nil *kd-pressed* nil
        *kd-key-report* #'kb-report-keys)
  (kb-put32 (+ +kb-keytab+ 4) 0)
  (kd-fill 0 0 *kd-w* *kd-h* 255)
  ;; the EPDC: reset, programmed, the panel flashed white -- or, with no waveform or panel table,
  ;; said so on the console and the desk drawn all the same (the frame is still photographable)
  (handler-case (kb-epdc-init)
    (error (c) (format t "~&;; e-ink: ~A~%" c)))
  (kb-draw-header)
  (kd-add-output "Modus on a Kindle, bare metal.  The REPL is on UART1.")
  (kd-draw-transcript)
  (kb-draw-current)
  (kd-draw-keyboard)
  (kd-clock-start)
  (kd-clock-tick t)
  (kd-update-all)
  (kb-irq-init)
  ;; the simulator's touch and keyboard: USB devices (kindle-usb.lisp), found and polled
  (when +kb-usb-p+
    (handler-case (progn (kbu-init)
                         (dolist (m (reverse *kbu-log*)) (kd-add-output m))
                         (setq *kb-dirty* t))
      (error (c) (kd-add-output (format nil "usb: ~A" c)))))
  (setf (mem-ref +kb-on-addr+ :u16) #x5A5A
        (mem-ref (+ +kb-on-addr+ 2) :u16) #xC10C)
  t)

(defun %console-write-char (code)
  "The write-char-serial hook: the UART always, the screen's console once the desk is up."
  (write-char-serial code)
  (when (kb-on-p) (kb-console-char code)))

(defun %console-read-char ()
  "A character for the REPL: one typed on the screen's keyboard or the USB keyboard (queued), else a
   byte from UART1 (USR2.RDR, bit 0) -- the desk running while none waits: taps, the console, the
   clock, the e-ink queue, then WFI.  Return arrives as 13, which the REPL's line reader wants as 10."
  (loop
    (when *kb-keyq*
      (return (pop *kb-keyq*)))
    (when (kb-rx-ready-p)
      (let ((c (logand (mem-ref +kb-uart+ :u16) 255)))
        (return (if (= c 13) 10 c))))
    (when (kb-on-p)
      (kb-input-tick)
      (unless *kb-keyq*
        (when *kb-dirty* (kb-redraw-console))
        (kd-clock-tick)
        (let ((busy (kb-epdc-pump)))
          (kb-sleep (if busy 20 (kb-ms-to-next-minute))))))))
