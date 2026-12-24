;;;; palm-input.lisp -- the Palm Tungsten|E2's buttons and pen, for a bare arm32 image (board
;;;; palmte2).  Linux's arch/arm/mach-pxa/palmte2.c has the wiring, drivers/input/touchscreen/
;;;; wm9712.c and sound/arm/pxa2xx-ac97-lib.c the protocol; vessel's QEMU machine palmte2
;;;; (tools/palm/qemu-palmte2.patch) models both.
;;;;
;;;; THE BUTTONS are GPIOs, low while pressed: the 5-way's left 19, right 20, down 21, up 22 and
;;;; centre 14; the four application buttons (contacts 13, calendar 11, tasks 7, notes 5); HotSync 4.
;;;; GPLR0 (GPIO block +0, mapped at +PM-GPIO+) has them all.
;;;;
;;;; THE PEN is a resistive panel on a Wolfson WM9712, an AC97 codec, so every register access is a
;;;; trip over the AC97 link through the PXA255's controller (PA #x40500000, mapped at +PM-AC97+): the
;;;; primary codec's register R is the word at +#x200 + 2R.  A read is two-phase on the PXA255 -- the
;;;; first load starts the slot and returns stale data, GSR.SDONE says the answer came, the second
;;;; load has it (and starts another read, whose SDONE is waited for too); a write waits for CDONE.
;;;; The digitiser is polled: DIGITISER1 (#x76) POLL with ADCSEL X or Y starts one conversion, POLL
;;;; clears when it is done, DIGITISER_RD (#x7A) has PEN_DOWN (bit 15), ADCSEL (14..12) and 12 bits.
;;;; PEN_DOWN is the pen at the last conversion, not now: a look at the pen starts one.
;;;; Palm OS leaves the controller's clock (CKEN bit 2) as Cocoboot left it -- off (its mask keeps
;;;; #x580200) -- so it is turned on here, the link's GPIOs set, and the link cold-reset.
;;;; Raw readings are the panel's, not the screen's: PM-CAL maps them, linearly, from two raw values
;;;; an axis at the screen's two edges; a calibration (the desk's Digitizer) measures them.

(defconstant +pm-ac97+ #x0E400000 "VA of the AC97 controller, PA #x40500000.")
(defconstant +pm-clk+  #x0E500000 "VA of the clock manager, PA #x41300000 (CKEN +4).")

(defconstant +pm-ost+   #x0E800000 "VA of the OS timer, PA #x40A00000.")
(defconstant +pm-intc+  #x0E900000 "VA of the interrupt controller, PA #x40D00000.")

(defun pm-idle (ticks)
  "The core stopped -- the PXA's idle mode, (WFI) on this board -- until OSMR1 matches TICKS of the
   3.6864 MHz OS timer from now (or another interrupt source asserts first).  No interrupt is taken:
   ICCR DIM 0 lets any source end idle whatever ICMR masks, and execution goes on after the MCR.
   OIER is left at OSMR1 alone meanwhile, its stale matches cleared, so that Palm OS's old tick
   cannot keep ending idle at once; it is 0 again after (Modus takes no timer interrupt)."
  (%ip-out32 (+ +pm-intc+ #x14) 0)                                   ; ICCR: DIM 0
  ;; the stub's PC sampler (FIQ on OSMR2, on while its flag at #x10C0 is set) keeps E2 and M2, and
  ;; the radio's ring (FIQ on OSMR3, its flag at #x10C8: palm-bt.lisp BT-RING-START) E3 and M3
  (let ((keep (logior (if (zerop (%ip-in32 #x10C0)) 0 4) (if (zerop (%ip-in32 #x10C8)) 0 8))))
    (%ip-out32 (+ +pm-ost+ #x1C) keep)                               ; OIER: none (or the sampler)
    (%ip-out32 (+ +pm-ost+ #x14) (- #xF keep))                       ; OSSR: M0-M3 cleared
    (%ip-out32 (+ +pm-ost+ #x04) (logand (+ (%ip-in32 (+ +pm-ost+ #x10)) ticks) #xFFFFFFFF))   ; OSMR1
    (%ip-out32 (+ +pm-ost+ #x1C) (logior 2 keep))                    ; OIER: E1
    (wfi)
    (%ip-out32 (+ +pm-ost+ #x1C) keep)
    (%ip-out32 (+ +pm-ost+ #x14) 2))
  nil)

(defconstant +pm-key-notes+ 5)    (defconstant +pm-key-tasks+ 7)
(defconstant +pm-key-calendar+ 11) (defconstant +pm-key-contacts+ 13)
(defconstant +pm-key-center+ 14)  (defconstant +pm-key-left+ 19)  (defconstant +pm-key-right+ 20)
(defconstant +pm-key-down+ 21)    (defconstant +pm-key-up+ 22)    (defconstant +pm-key-hotsync+ 4)
(defconstant +pm-key-mask+ #x0078E8B0 "The GPLR0 bits of all ten.")

(defvar *pm-touch-ok* nil "True once the WM9712 answered with its ID.")
(defvar *pm-cal* (list #x159 #xE6E #x0E7 #xB41)
  "Raw X at the screen's left and right edges, raw Y at its top and bottom: a Tungsten|E2's, as its
   Digitizer measured them (2026-12-09), until a calibration measures this one's.  Raw Y grows down
   the panel, which goes on below the screen over the silk-screen (Graffiti and the soft buttons), to
   about row 448 -- QEMU's model has the same panel.")

(defun pm-cal-ok-p (cal)
  "CAL (*PM-CAL*'s shape) could be this panel's: each edge within 400 raw counts, an eighth of the
   screen, of where a Tungsten|E2's was measured.  Two stray taps in the Digitizer made one that was not,
   and PM-PEN-ACCEPT then took nearly every touch for one off the panel: no pen to calibrate with."
  (and (consp cal) (= (length cal) 4)
       (every (lambda (a b) (and (integerp a) (<= (abs (- a b)) 400))) cal '(#x159 #xE6E #x0E7 #xB41))))

(defun pm-keys ()
  "The buttons held now: their GPIO bits (+PM-KEY-...+ are the bit numbers)."
  (logand (lognot (%ip-in32 +pm-gpio+)) +pm-key-mask+))

;;; ---- the AC97 link ---------------------------------------------------------------------------

(defun %pm-gsr-wait (bit)
  "True once GSR has BIT, NIL after a few thousand looks."
  (dotimes (i 4000 nil)
    (when (logtest (%ip-in32 (+ +pm-ac97+ #x1C)) bit) (return t))))

(defun pm-codec-read (reg)
  "The WM9712's register REG (even), or NIL if the link did not answer."
  (let ((a (+ +pm-ac97+ #x200 (* 2 reg))) (gsr (+ +pm-ac97+ #x1C)))
    (%ip-out32 gsr #xC0000)                      ; CDONE SDONE clear
    (%ip-in32 a)                                 ; the slot asked for
    (when (%pm-gsr-wait #x40000)
      (%ip-out32 gsr #xC0000)
      (let ((v (logand (%ip-in32 a) #xFFFF)))
        (%pm-gsr-wait #x40000)                   ; the read that load started
        v))))

(defun pm-codec-write (reg value)
  (%ip-out32 (+ +pm-ac97+ #x1C) #xC0000)
  (%ip-out32 (+ +pm-ac97+ #x200 (* 2 reg)) value)
  (%pm-gsr-wait #x80000))

(defvar *pm-touch-why* "not looked for" "What the pen's codec said at PM-TOUCH-INIT, for Info.")

(defun %pm-cold-reset ()
  "The AC97 link's cold reset (nACRESET low, then high), then up to ~10^5 looks for the primary
   codec ready (GSR PCR).  True if it came ready."
  (let ((gcr (+ +pm-ac97+ #x0C)) (gsr (+ +pm-ac97+ #x1C)))
    (%ip-out32 gcr 0)
    (dotimes (i 2000) (%ip-in32 gsr))
    (%ip-out32 gcr 2)
    (dotimes (i 25 nil) (when (%pm-gsr-wait #x100) (return t)))))

(defun pm-touch-init ()
  "The AC97 link up and the WM9712 found, its digitiser set for polling: detect and digitise on,
   wake on pen down, the pen pull-up Linux uses.  True if the codec answered; *PM-TOUCH-WHY* says.
   The controller's clock on (Cocoboot leaves it off), GPIOs 28-31 the link's (BITCLK and SDATA_IN
   in, AF1; SDATA_OUT and SYNC out, AF2, as Linux's palmte2.c has them), and the link always
   cold-reset: GSR's codec-ready can be Palm OS's stale one, with the codec powered down since."
  (%ip-out32 (+ +pm-clk+ 4) (logior (%ip-in32 (+ +pm-clk+ 4)) 4))
  (let ((gafr (+ +pm-gpio+ #x58)) (gpdr (+ +pm-gpio+ #x0C)))
    (%ip-out32 gafr (logior (logand (%ip-in32 gafr) #x00FFFFFF) #xA5000000))
    (%ip-out32 gpdr (logior (logand (%ip-in32 gpdr) (lognot #x30000000)) #xC0000000)))
  (let ((id nil) (ready nil))
    (dotimes (try 2)
      (setq ready (%pm-cold-reset) id (pm-codec-read #x7C))
      (when (eql id #x574D) (return)))
    (setq *pm-touch-ok* (eql id #x574D)
          *pm-touch-why* (cond (*pm-touch-ok* "WM9712 on AC97")
                               ((not ready) "AC97 codec not ready")
                               ((null id) "AC97 codec silent")
                               (t (format nil "codec #x~4,'0X, no WM9712" id)))))
  (when *pm-touch-ok*
    (pm-codec-write #x76 0)
    (pm-codec-write #x78 (logior #xC000 #x2000 8))
    (pm-codec-read #x7A))                         ; the stale sample cleared, as Linux does
  *pm-touch-ok*)

(defun %pm-convert (adcsel)
  "One polled conversion of ADCSEL (#x1000 X, #x2000 Y): its 12 bits, or NIL (the pen went up,
   or the codec gave another channel's sample)."
  (pm-codec-write #x76 (logior adcsel #x8000 #x30))         ; POLL, the settling delay Linux uses
  (dotimes (i 40)
    (let ((d1 (pm-codec-read #x76)))
      (when (and d1 (not (logtest d1 #x8000))) (return))))
  (let ((d (pm-codec-read #x7A)))
    (and d (logtest d #x8000) (= (logand d #x7000) adcsel) (logand d #xFFF))))

(defconstant +pm-pen-jitter+ 32 "Raw counts two readings of one place may differ by.")
(defconstant +pm-pen-margin+ 64 "Raw counts past the screen's calibrated sides and top a reading may be.")

(defun pm-pen-accept (x1 y1 x2 y2 cal)
  "Two readings of the pen, X1 Y1 then X2 Y2, as one point (two values, their means) if they agree
   and are on the panel by CAL (*PM-CAL*'s shape); else NIL.  A resistive panel touched lightly -- the
   pen landing or lifting -- reads garbage that still says pen down: drawn, it is a stroke to a far
   point (a line to the screen's edge).  Linux's wm97xx takes the same care."
  (when (and x1 y1 x2 y2
             (<= (abs (- x1 x2)) +pm-pen-jitter+) (<= (abs (- y1 y2)) +pm-pen-jitter+))
    (destructuring-bind (cx0 cx1 cy0 cy1) cal
      (let* ((x (floor (+ x1 x2) 2)) (y (floor (+ y1 y2) 2))
             (span (abs (- cy1 cy0)))
             (below (floor (* span 9) 20)))          ; the silk-screen: the panel is ~1.4 screens tall
        (when (and (<= (- (min cx0 cx1) +pm-pen-margin+) x (+ (max cx0 cx1) +pm-pen-margin+))
                   (if (< cy0 cy1)
                       (<= (- cy0 +pm-pen-margin+) y (+ cy1 below))
                       (<= (- cy1 below) y (+ cy0 +pm-pen-margin+))))
          (values x y))))))

(defun pm-pen-raw ()
  "The pen's raw X and Y (two values) while it is down and reads true; :UNSURE while it is down but
   the readings do not agree or are off the panel (no point -- not the pen up, which would end a
   stroke); NIL when it is up.  The WM9712's PEN_DOWN is the pen at the last conversion, not now, so
   each look converts: X, Y, X, Y -- the two readings to agree (PM-PEN-ACCEPT)."
  (when *pm-touch-ok*
    (let* ((x1 (%pm-convert #x1000)) (y1 (and x1 (%pm-convert #x2000)))
           (x2 (and y1 (%pm-convert #x1000))) (y2 (and x2 (%pm-convert #x2000))))
      (cond ((null x1) nil)                         ; the pen up at the first conversion
            ((multiple-value-bind (x y) (pm-pen-accept x1 y1 x2 y2 *pm-cal*)
               (when x (return-from pm-pen-raw (values x y)))))
            (t :unsure)))))

(defun pm-cal-map (raw lo hi n)
  "RAW on an axis whose edges read LO and HI, as a pixel 0 .. N-1 (outside: the silk-screen area
   below the screen reads past N)."
  (if (= hi lo) 0 (floor (* (- raw lo) n) (- hi lo))))

(defun pm-pen ()
  "The pen's screen X and Y (two values) while it is down, NIL when it is up."
  (multiple-value-bind (rx ry) (pm-pen-raw)
    (when (integerp rx)
      (destructuring-bind (x0 x1 y0 y1) *pm-cal*
        (values (pm-cal-map rx x0 x1 +ip-w+) (pm-cal-map ry y0 y1 +ip-h+))))))
