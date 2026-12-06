;;;; kindle-epdc.lisp -- the i.MX6SLL's EPDC (electrophoretic display controller, "EPDC v2"),
;;;; bare metal: the panel shows what KD-UPDATE asks for.
;;;;
;;;; SOURCES.  The register map, the bit fields, the reset handshake, the update and completion
;;;; protocol and the waveform file's layout are NXP's (linux-imx lf-6.1.y,
;;;; drivers/video/fbdev/mxc/epdc_v2_regs.h, read in full, and mxc_epdc_v2_fb.c's
;;;; epdc_init_settings head, epdc_submit_update, the LUT helpers and mxc_epdc_fb_fw_handler).
;;;; MARKED INFERRED below: what came only from a summary of the rest of that driver, and the
;;;; choices a driver without the PxP has to make for itself (UPD_ADDR / UPD_STRIDE fed with
;;;; the 8-bit frame directly; no byte swizzle).
;;;;
;;;; WHAT IS NOT HERE, ON PURPOSE.  The PW4's panel timings (TCE_*), the clock gates that feed
;;;; the EPDC on the i.MX6SLL, and its panel power chip's sequence are not published.  They come
;;;; from the device: kual/probe.sh reads back what Lab126's kernel programmed (read-only), and
;;;; that table becomes *KB-PANEL*.  Until it exists, :HARDWARE mode refuses to start -- an e-ink
;;;; panel driven with guessed timings and voltages is not an experiment to run blind.
;;;;
;;;; MODES (*KB-EPDC-MODE*):
;;;;   :TRACE     every register access goes to a register file in RAM that behaves like the
;;;;              EPDC as far as this driver asks (SET/CLR/TOG aliases, the reset handshake, a
;;;;              LUT that completes at once), and is logged to a ring the harness reads
;;;;              (tools/kindle/bare-harness.py replays it through an EPDC model and draws the
;;;;              panel).  QEMU's i.MX6UL has no EPDC, so this is the mode there.
;;;;   :HARDWARE  the real block at PA #x020F4000 (VA +KB-EPDC-HW+), *KB-PANEL* required.
;;;;
;;;; MEMORY: the top 16 MB of RAM (board kindle, MODUS_ARM32_RAM_MB=496), physical, as the EPDC
;;;; reads it by DMA:
;;;;   #x9F000000  2 MB  the frame: 1088-byte rows of 8-bit grey (kindle-bare.lisp draws here)
;;;;   #x9F200000  4 MB  the working buffer: xres * yres * 2 bytes, every u16 #x00F0
;;;;   #x9F600000  5 MB  the waveform: a loader (QEMU -device loader; a bootloader on the device)
;;;;                     puts "KWBF", the file's length (u32), 8 reserved bytes, then the .wbf;
;;;;                     the driver moves the waveform data down to #x9F600000 itself.

(defconstant +kb-epdc-hw+ (+ #x0E000000 #xF4000) "VA of the EPDC's registers (PA #x020F4000).")
(defconstant +kb-frame-pa+ #x9F000000)
(defconstant +kb-wb-pa+ #x9F200000)
(defconstant +kb-wb-va+ #x0E300000)
(defconstant +kb-wv-pa+ #x9F600000)
(defconstant +kb-wv-va+ #x0E700000)
(defconstant +kb-wv-max+ #x500000)
(defconstant +kb-shadow+ #x0E290000 "TRACE: the register file (4 KB), in the frame's spare tail.")
(defconstant +kb-trace+ #x0E291000 "TRACE: u32 count, then (offset value) u32 pairs; R for reads.")
(defconstant +kb-trace-max+ 50000)

;;; registers (epdc_v2_regs.h); each X has X_SET at +4, X_CLR at +8, X_TOG at +#xC
(defconstant +ep-ctrl+ #x000)     (defconstant +ep-wb-addr-tce+ #x010)
(defconstant +ep-wvaddr+ #x020)   (defconstant +ep-wb-addr+ #x030)
(defconstant +ep-res+ #x040)      (defconstant +ep-format+ #x050)
(defconstant +ep-wb-field3+ #x090) (defconstant +ep-fifoctrl+ #x0A0)
(defconstant +ep-upd-addr+ #x100) (defconstant +ep-upd-stride+ #x110)
(defconstant +ep-upd-cord+ #x120) (defconstant +ep-upd-size+ #x140)
(defconstant +ep-upd-ctrl+ #x160) (defconstant +ep-upd-fixed+ #x180)
(defconstant +ep-temp+ #x1A0)
(defconstant +ep-tce-ctrl+ #x200) (defconstant +ep-tce-sdcfg+ #x220) (defconstant +ep-tce-gdcfg+ #x240)
(defconstant +ep-tce-hscan1+ #x260) (defconstant +ep-tce-hscan2+ #x280) (defconstant +ep-tce-vscan+ #x2A0)
(defconstant +ep-tce-oe+ #x2C0) (defconstant +ep-tce-polarity+ #x2E0)
(defconstant +ep-tce-timing1+ #x300) (defconstant +ep-tce-timing2+ #x310) (defconstant +ep-tce-timing3+ #x320)
(defconstant +ep-irq-mask+ #x400) (defconstant +ep-irq+ #x420)
(defconstant +ep-irq1+ #x3E0) (defconstant +ep-irq2+ #x3F0)
(defconstant +ep-status-luts+ #x440) (defconstant +ep-status-luts2+ #x450)
(defconstant +ep-status+ #x4A0) (defconstant +ep-gpio+ #x700) (defconstant +ep-version+ #x7F0)

;;; CTRL
(defconstant +ep-ctrl-sftrst-hi+ #x8000 "SFTRST is bit 31: written as its high half (see KB-EPDC-W32).")
(defconstant +ep-ctrl-clkgate-hi+ #x4000 "CLKGATE, bit 30.")
;;; UPD_CTRL: USE_FIXED bit 31, LUT_SEL 21:16, WAVEFORM_MODE 15:8, UPDATE_MODE_FULL bit 0
;;; STATUS: WB_BUSY bit 0, LUTS_BUSY bit 1

;;; ---- device registers: one 32-bit access each ----------------------------------
;;; On this 32-bit target a :U32 MEM-REF store is two 16-bit stores (and a read two 16-bit loads):
;;; fine for RAM, wrong for a peripheral (QEMU's trace showed an i.MX GPT zeroing its control
;;; register on the second half, a GIC rejecting the high halves).  A register value is built in
;;; RAM with 16-bit stores and moved by %MEM-COPY-U32 -- one LDR, one STR (mvm/compiler.lisp).
(defconstant +kb-regword+ (+ #x0E290000 #xFF0) "A RAM word for a register's value in transit.")

(defun kb-reg-w (addr hi lo)
  "Write HI:LO (u16 halves) to the 32-bit register at ADDR, in one access."
  (setf (mem-ref +kb-regword+ :u16) lo (mem-ref (+ +kb-regword+ 2) :u16) hi)
  (%mem-copy-u32 addr +kb-regword+))

(defun kb-reg-w32 (addr value)
  "VALUE (0 <= VALUE < 2^32) to the register at ADDR, in one access."
  (kb-reg-w addr (logand (ash value -16) #xFFFF) (logand value #xFFFF)))

(defun kb-reg-r (addr)
  "The register at ADDR, read in one access, as (values HI LO)."
  (%mem-copy-u32 +kb-regword+ addr)
  (values (mem-ref (+ +kb-regword+ 2) :u16) (mem-ref +kb-regword+ :u16)))

(defun kb-reg-r32 (addr)
  (multiple-value-bind (hi lo) (kb-reg-r addr) (+ lo (* 65536 hi))))

(defvar *kb-epdc-mode* :trace)
(defvar *kb-epdc-ready* nil)
(defvar *kb-panel* nil
  "The PW4's panel: a plist of TCE register values read back from the device (kual/probe.sh),
   :TCE-CTRL :TCE-SDCFG :TCE-GDCFG :TCE-HSCAN1 :TCE-HSCAN2 :TCE-VSCAN :TCE-OE :TCE-POLARITY
   :TCE-TIMING1 :TCE-TIMING2 :TCE-TIMING3 :FIFOCTRL, plus the power chip's sequence.  NIL until
   that table exists; :HARDWARE refuses to run without it.")
(defvar *kb-wv-trc* 0)
(defvar *kb-wv-bounds* nil "The waveform's temperature range bounds (TRT), degrees C.")
(defvar *kb-epdc-temp* 20)
(defvar *kb-epdc-timeouts* 0)
(defvar *kb-pending* '() "Requests not yet submitted, oldest first: (x y w h wf full).")
(defvar *kb-inflight* '() "Submitted updates: (lut x y w h).")
(defvar *kb-trace-due* nil "TRACE: per LUT, the internal time its update completes, or NIL.")

(defconstant +ep-irq-wb-cmplt-hi+ 1 "WB_CMPLT is IRQ bit 16: bit 0 of the high half.")

;;; The harness's panel: values only for the TRACE register file to hold, never for a panel.
(defparameter +kb-trace-panel+
  '(:tce-ctrl #x00040006 :tce-sdcfg #x00310430 :tce-gdcfg #x10 :tce-hscan1 #x000C0430
    :tce-hscan2 #x044C000C :tce-vscan #x00050402 :tce-oe #x0A140A14 :tce-polarity #x16
    :tce-timing1 0 :tce-timing2 #x020C0147 :tce-timing3 #x00000013 :fifoctrl #x0064C864))

;;; ---- register access ----------------------------------------------------------
;;; A register's value is a u32, which a fixnum cannot always hold (bit 31): values travel as
;;; (HI LO) u16 halves at the bottom, and as integers only where they fit (all but CTRL's top
;;; bits and UPD_CTRL's USE_FIXED, which are written as halves).

(defun kb-trace-log (off hi lo)
  (let ((n (kd-u32-at +kb-trace+)))
    (when (< n +kb-trace-max+)
      (let ((e (+ +kb-trace+ 4 (* 8 n))))
        (kb-put32 e off)
        (setf (mem-ref (+ e 4) :u16) lo (mem-ref (+ e 6) :u16) hi))
      (kb-put32 +kb-trace+ (1+ n)))))

(defun kd-u32-at (addr) (+ (mem-ref addr :u16) (* 65536 (mem-ref (+ addr 2) :u16))))

(defun kb-shadow-write (off hi lo)
  "TRACE: the write's effect on the register file, aliases and the few behaviours the driver
   waits on included."
  (let* ((base (logand off #xFF0)) (alias (logand off #xC))
         (a (+ +kb-shadow+ base))
         (ohi (mem-ref (+ a 2) :u16)) (olo (mem-ref a :u16)))
    (multiple-value-bind (nhi nlo)
        (case alias
          (0 (values hi lo))
          (4 (values (logior ohi hi) (logior olo lo)))
          (8 (values (logand ohi (logxor hi #xFFFF)) (logand olo (logxor lo #xFFFF))))
          (t (values (logxor ohi hi) (logxor olo lo))))
      ;; CTRL: a soft reset gates the clock, as the block does (the driver waits for CLKGATE)
      (when (and (= base +ep-ctrl+) (logtest nhi +ep-ctrl-sftrst-hi+))
        (setq nhi (logior nhi +ep-ctrl-clkgate-hi+)))
      (setf (mem-ref (+ a 2) :u16) nhi (mem-ref a :u16) nlo)
      ;; UPD_CTRL: the block takes the region at once (WB_CMPLT, IRQ bit 16); the panel finishes
      ;; when the update's time has passed (KB-TRACE-ADVANCE sets IRQ1 bit n)
      (when (and (= base +ep-upd-ctrl+) (= alias 0))
        (setf (mem-ref (+ +kb-shadow+ +ep-irq+ 2) :u16)
              (logior (mem-ref (+ +kb-shadow+ +ep-irq+ 2) :u16) +ep-irq-wb-cmplt-hi+))))))

(defun kb-epdc-w32 (off hi lo)
  "Write HI:LO (u16 halves) to the register at OFF."
  (if (eq *kb-epdc-mode* :hardware)
      (kb-reg-w (+ +kb-epdc-hw+ off) hi lo)
      (progn (kb-trace-log off hi lo)
             (kb-shadow-write off hi lo))))

(defun kb-u32-store-ok-p ()
  "KB-REG-W's path moves words with bit 31 (the buffers' addresses, SFTRST, USE_FIXED) whole: a
   word copied RAM to RAM by it and read back by halves, before any register is touched.  (That
   it is ONE access is the compiler's promise, seen in QEMU's GIC trace: size 4.)"
  (let ((a (+ +kb-shadow+ #xFF8)))
    (dolist (v (list #x9F600000 #x80000000 #xFFFFFFFF #x0050462E) t)
      (kb-reg-w32 a v)
      (unless (and (= (mem-ref a :u16) (logand v #xFFFF))
                   (= (mem-ref (+ a 2) :u16) (logand (ash v -16) #xFFFF)))
        (return nil)))))

(defun kb-epdc-w (off value)
  "Write VALUE (< 2^31, non-negative) to the register at OFF."
  (kb-epdc-w32 off (logand (ash value -16) #xFFFF) (logand value #xFFFF)))

(defun kb-epdc-r-hi (off)
  (if (eq *kb-epdc-mode* :hardware)
      (nth-value 0 (kb-reg-r (+ +kb-epdc-hw+ off)))
      (mem-ref (+ +kb-shadow+ off 2) :u16)))
(defun kb-epdc-r-lo (off)
  (if (eq *kb-epdc-mode* :hardware)
      (nth-value 1 (kb-reg-r (+ +kb-epdc-hw+ off)))
      (mem-ref (+ +kb-shadow+ off) :u16)))

(defun kb-wait (test limit)
  "Poll TEST up to LIMIT times; T when it held, NIL (counted) when it never did."
  (dotimes (i limit (progn (incf *kb-epdc-timeouts*) nil))
    (when (funcall test) (return t))))

;;; ---- the waveform -------------------------------------------------------------
(defun kb-load-waveform ()
  "Find the loader's \"KWBF\" block, read the .wbf's header (NXP's waveform_data_header: 48
   bytes; trc at byte 38; the TRT, trc+1 bytes, from byte 48; the data from byte trc+50) and move
   the data to the buffer's start.  T, or NIL when no waveform was loaded."
  (let ((v +kb-wv-va+))
    (when (and (= (mem-ref v :u8) 75) (= (mem-ref (+ v 1) :u8) 87)
               (= (mem-ref (+ v 2) :u8) 66) (= (mem-ref (+ v 3) :u8) 70))
      (let* ((len (kd-u32-at (+ v 4)))
             (file (+ v 16))
             (trc (mem-ref (+ file 38) :u8))
             (data (+ trc 50)))
        (when (and (> len data) (<= (+ len 16) +kb-wv-max+))
          (setq *kb-wv-trc* trc
                *kb-wv-bounds* (loop for i from 0 to trc collect (mem-ref (+ file 48 i) :u8)))
          ;; down to the buffer's start, a byte at a time (the regions overlap, dest below src)
          (let ((n (- len data)) (src (+ file data)))
            (dotimes (i n) (setf (mem-ref (+ v i) :u8) (mem-ref (+ src i) :u8))))
          t)))))

(defun kb-temp-index (temp)
  "The TRT range holding TEMP (NXP's mxc_epdc_fb_get_temp_index -- INFERRED from a summary:
   bounds[i] <= temp < bounds[i+1]), 0 when none does."
  (let ((b *kb-wv-bounds*))
    (or (loop for i from 0 for (lo hi) on b while hi
              when (and (<= lo temp) (< temp hi)) return i)
        0)))

;;; ---- init and updates ---------------------------------------------------------
(defun kb-epdc-init ()
  "Reset the EPDC and program it for the frame: T when it is ready for updates."
  (setq *kb-epdc-ready* nil)
  (setq *kb-pending* '() *kb-inflight* '()
        *kb-trace-due* (and (eq *kb-epdc-mode* :trace) (make-array 16 :initial-element nil)))
  (when (eq *kb-epdc-mode* :trace)
    (dotimes (i 1024) (kb-put32 (+ +kb-shadow+ (* 4 i)) 0))
    (kb-put32 +kb-trace+ 0)
    (kb-put32 (+ +kb-shadow+ +ep-version+) #x02000000))     ; TRACE answers as a v2.0 block
  (unless (kb-u32-store-ok-p)
    (error "EPDC: a register word does not move whole on this image; no register is written"))
  (let ((panel (if (eq *kb-epdc-mode* :hardware) *kb-panel* +kb-trace-panel+)))
    (when (null panel)
      (error "EPDC: no panel table for this Kindle -- run kual/probe.sh on it first (see kindle-epdc.lisp)"))
    (unless (kb-load-waveform)
      (error "EPDC: no waveform at PA #x~X (the loader puts \"KWBF\", the length, then the .wbf)" +kb-wv-pa+))
    ;; reset: SFTRST set, wait for CLKGATE, SFTRST clear; then the clock on (CLKGATE clear) and
    ;; wait for both to read 0 (epdc_init_settings)
    (kb-epdc-w32 (+ +ep-ctrl+ 4) +ep-ctrl-sftrst-hi+ 0)
    (kb-wait (lambda () (logtest (kb-epdc-r-hi +ep-ctrl+) +ep-ctrl-clkgate-hi+)) 100000)
    (kb-epdc-w32 (+ +ep-ctrl+ 8) +ep-ctrl-sftrst-hi+ 0)
    (kb-epdc-w32 (+ +ep-ctrl+ 8) +ep-ctrl-clkgate-hi+ 0)
    (kb-wait (lambda () (zerop (logand (kb-epdc-r-hi +ep-ctrl+)
                                       (logior +ep-ctrl-sftrst-hi+ +ep-ctrl-clkgate-hi+))))
             100000)
    ;; no swizzle (INFERRED: the 8-bit frame is fed directly, not the PxP's 32-bit output);
    ;; FORMAT: 2-bit TFT pixels, an external 16-bit working buffer, P4N buffer pixels
    (kb-epdc-w32 (+ +ep-ctrl+ 8) 0 #xF0)
    (kb-epdc-w +ep-format+ (logior #x0 #x2000 #x400))
    (kb-epdc-w +ep-wb-field3+ 0)
    (kb-epdc-w +ep-fifoctrl+ (getf panel :fifoctrl))
    (setq *kb-epdc-temp* 20)
    (kb-epdc-w +ep-temp+ (kb-temp-index *kb-epdc-temp*))
    (kb-epdc-w +ep-res+ (+ (* 65536 *kd-h*) *kd-w*))
    (dolist (r (list (cons +ep-tce-ctrl+ :tce-ctrl) (cons +ep-tce-sdcfg+ :tce-sdcfg)
                     (cons +ep-tce-gdcfg+ :tce-gdcfg) (cons +ep-tce-hscan1+ :tce-hscan1)
                     (cons +ep-tce-hscan2+ :tce-hscan2) (cons +ep-tce-vscan+ :tce-vscan)
                     (cons +ep-tce-oe+ :tce-oe) (cons +ep-tce-polarity+ :tce-polarity)
                     (cons +ep-tce-timing1+ :tce-timing1) (cons +ep-tce-timing2+ :tce-timing2)
                     (cons +ep-tce-timing3+ :tce-timing3)))
      (let ((v (getf panel (cdr r))))
        (kb-epdc-w32 (car r) (logand (ash v -16) #xFFFF) (logand v #xFFFF))))
    (kb-epdc-w +ep-irq-mask+ 0)                 ; polled, not interrupt-driven
    (kb-epdc-w +ep-gpio+ 0)
    ;; the buffers (physical): waveform, working buffer -- the TCE's copy too
    (kb-epdc-w32 +ep-wvaddr+ (ash +kb-wv-pa+ -16) 0)
    (kb-epdc-w32 +ep-wb-addr+ (ash +kb-wb-pa+ -16) 0)
    (kb-epdc-w32 +ep-wb-addr-tce+ (ash +kb-wb-pa+ -16) 0)
    ;; the working buffer: every pixel #x00F0 (the vendor's probe fills it so)
    (let ((n (* *kd-w* *kd-h*)))
      (dotimes (i n) (setf (mem-ref (+ +kb-wb-va+ (* 2 i)) :u16) #xF0)))
    (setq *kb-epdc-ready* t)
    ;; the first update: the whole panel through the INIT waveform (mode 0), LUT 0, the fixed
    ;; new-pixel value #xFF -- white (mode0 init's test path)
    (kb-epdc-submit 0 0 *kd-w* *kd-h* 0 t 0 #xFF)
    t))

;;; ---- the update queue ---------------------------------------------------------
;;; Updates are not waited for.  The EPDC runs one update per LUT, several at once; what it cannot
;;; do is two updates on the same pixels at once (a collision).  So a request first joins the
;;; PENDING queue -- merged with any pending request it overlaps: their bounding box, the better
;;; waveform (GC16 over DU), FULL if either was -- and KB-EPDC-PUMP submits each pending update
;;; that overlaps nothing in flight, on a free LUT (1..15; 0 is the init flash's), waiting only
;;; for the block to take it into the working buffer (WB_CMPLT, IRQ bit 16), not for the panel.
;;; The pump runs on every request and whenever the desk wakes (kindle-bare.lisp: a timer every
;;; 20 ms while anything is in flight); it reaps the LUTs that completed (IRQ1 bit n).
;;; The frame is read when an update is SUBMITTED, so a pending update shows the latest pixels.

(defun kb-trace-advance ()
  "TRACE: the updates whose panel time has passed complete (IRQ1 bit n)."
  (when *kb-trace-due*
    (let ((now (get-internal-real-time)))
      (dotimes (lut 16)
        (let ((due (aref *kb-trace-due* lut)))
          (when (and due (>= now due))
            (setf (aref *kb-trace-due* lut) nil)
            (setf (mem-ref (+ +kb-shadow+ +ep-irq1+) :u16)
                  (logior (mem-ref (+ +kb-shadow+ +ep-irq1+) :u16) (ash 1 lut)))))))))

(defun kb-lut-done-p (lut)
  (when (eq *kb-epdc-mode* :trace) (kb-trace-advance))
  (logbitp lut (kb-epdc-r-lo +ep-irq1+)))

(defun kb-lut-clear (lut)
  (kb-epdc-w32 (+ +ep-irq1+ 8) 0 (ash 1 lut)))

(defun kb-overlap-p (ax ay aw ah bx by bw bh)
  (and (< ax (+ bx bw)) (< bx (+ ax aw)) (< ay (+ by bh)) (< by (+ ay ah))))

(defun kb-epdc-program (x y w h wf full lut fixed-np)
  "The registers of one update, then UPD_CTRL: it starts."
  (kb-epdc-w +ep-temp+ (kb-temp-index *kb-epdc-temp*))
  ;; INFERRED: the frame's own address and stride (the non-standard path NXP's v2 driver keeps
  ;; compiled out; a driver without the PxP has nothing else to give the block)
  (let ((pa (+ +kb-frame-pa+ (* y *kd-stride*) x)))
    (kb-epdc-w32 +ep-upd-addr+ (ash pa -16) (logand pa #xFFFF)))
  (kb-epdc-w +ep-upd-stride+ *kd-stride*)
  (kb-epdc-w +ep-upd-cord+ (+ (* 65536 y) x))
  (kb-epdc-w +ep-upd-size+ (+ (* 65536 h) w))
  (if fixed-np
      (kb-epdc-w32 +ep-upd-fixed+ #x8000 (ash fixed-np 8))       ; FIXNP_EN, FIXNP
      (kb-epdc-w +ep-upd-fixed+ 0))
  (kb-lut-clear lut)
  (when (eq *kb-epdc-mode* :trace)
    ;; the panel's time for this waveform: DU ~250 ms, the grey ones ~600 ms
    (setf (aref *kb-trace-due* lut)
          (+ (get-internal-real-time)
             (floor (* (if (= wf 1) 250 600) internal-time-units-per-second) 1000))))
  ;; UPD_CTRL: USE_FIXED (bit 31) for a fixed update, LUT_SEL, WAVEFORM_MODE, FULL
  (kb-epdc-w32 +ep-upd-ctrl+ (logior (if fixed-np #x8000 0) lut)
               (logior (ash (logand wf #xFF) 8) (if full 1 0)))
  ;; the block takes the region into the working buffer before it takes another update
  (kb-wait (lambda () (logtest (kb-epdc-r-hi +ep-irq+) +ep-irq-wb-cmplt-hi+)) 200000)
  (kb-epdc-w32 (+ +ep-irq+ 8) (logior +ep-irq-wb-cmplt-hi+ 2) 0))   ; clear WB_CMPLT, LUT_COL

(defun kb-epdc-submit (x y w h wf full lut &optional fixed-np)
  "One update, waited for (the init flash).  T when it completed."
  (kb-epdc-program x y w h wf full lut fixed-np)
  (prog1 (kb-wait (lambda () (kb-lut-done-p lut)) 20000000)
    (kb-lut-clear lut)))

(defun kb-epdc-pump ()
  "Reap the updates that completed; submit what can go.  T while anything is pending or in flight."
  (when *kb-epdc-ready*
    (setq *kb-inflight*
          (remove-if (lambda (u) (when (kb-lut-done-p (first u)) (kb-lut-clear (first u)) t))
                     *kb-inflight*))
    (let ((left '()))
      (dolist (p *kb-pending*)
        (destructuring-bind (x y w h wf full) p
          (let ((lut (loop for l from 1 below 16
                           unless (find l *kb-inflight* :key #'first) return l)))
            (if (and lut
                     (notany (lambda (u) (destructuring-bind (l ux uy uw uh) u
                                           (declare (ignore l))
                                           (kb-overlap-p x y w h ux uy uw uh)))
                             *kb-inflight*)
                     ;; and nothing older still waiting on the same pixels goes after it
                     (notany (lambda (q) (destructuring-bind (qx qy qw qh qwf qfull) q
                                           (declare (ignore qwf qfull))
                                           (kb-overlap-p x y w h qx qy qw qh)))
                             left))
                (progn (kb-epdc-program x y w h wf full lut nil)
                       (push (list lut x y w h) *kb-inflight*))
                (push p left)))))
      (setq *kb-pending* (nreverse left)))
    (or *kb-pending* *kb-inflight*)))

(defun kb-epdc-update (x y w h wf full)
  "KD-UPDATE's work: queued, merged, submitted when it can go (see THE UPDATE QUEUE).  AUTO (257)
   becomes GC16 (2) -- this driver has no AUTOWV table."
  (when *kb-epdc-ready*
    (let ((wf (if (> wf 255) 2 wf)))
      (loop
        ;; merge with every pending request this one overlaps, until it overlaps none
        (let ((hit (find-if (lambda (p) (destructuring-bind (px py pw ph pwf pfull) p
                                          (declare (ignore pwf pfull))
                                          (kb-overlap-p x y w h px py pw ph)))
                            *kb-pending*)))
          (unless hit (return))
          (destructuring-bind (px py pw ph pwf pfull) hit
            (let ((x1 (max (+ x w) (+ px pw))) (y1 (max (+ y h) (+ py ph))))
              (setq x (min x px) y (min y py) w (- x1 (min x px)) h (- y1 (min y py))
                    wf (if (or (= wf 2) (= pwf 2)) 2 (max wf pwf)) full (or full pfull))))
          (setq *kb-pending* (remove hit *kb-pending* :count 1))))
      (setq *kb-pending* (append *kb-pending* (list (list x y w h wf full))))
      (kb-epdc-pump))))
