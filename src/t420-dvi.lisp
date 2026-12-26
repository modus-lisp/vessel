;;;; t420-dvi.lisp -- the desk on a monitor too: DVI or HDMI on an Intel GPU of the HD 3000's kind (Sandy
;;;; Bridge with a 6-series chipset; the T420, whose dock's DVI-D is HDMI port D).
;;;;
;;;; A MIRROR.  The panel is pipe A's and stays as the firmware set it.  Pipe B scans out the SAME surface,
;;;; its panel fitter stretches that to the monitor's own mode (its shape kept, black at the sides), and
;;;; the cursor and sprite planes are copied: T4-GPU-SET (t420.lisp) repeats every write to pipe A's planes
;;;; on pipe B's while *T4-MIRROR* is on, so the pointer, video and page flips are there with no copying.
;;;;
;;;; The way of a pixel: plane B -> pipe B -> fitter -> FDI (a serial link from the CPU to the chipset, trained
;;;; here) -> the chipset's transcoder B, clocked by its PLL B -> the port.  Register values and their order are
;;;; Linux's i915 (ILK/SNB/CPT), and were compared with what it left on this T420 in five modes (2026-12-26:
;;;; 1920x1200, 1920x1080, 1280x1024, 1024x768, 800x600).
;;;;
;;;; Not done: DisplayPort, VGA, monitors that need more than 165 MHz (single-link DVI), a second desk.

(defvar *t4-dvi* t "Whether a monitor on DVI or HDMI shows the desk (CONFIG.TXT: monitor = no).")
(defvar *dv-on* nil "The lit monitor: (PORT-REGISTER MODE), or NIL.")
(defvar *dv-due* 0 "When the ports are looked at next.")
(defvar *dv-seen* nil "The port last looked at with a monitor plugged in; a failure there is not tried again until it is unplugged.")
(defparameter *dv-ports*
  '((#xE1140 21 5) (#xE1150 22 4) (#xE1160 23 6))
  "HDMI B, C, D: the port's register, its bit in the chipset's live hot-plug state (#xC4000), its GMBUS pins.")

(defun %dv-r (o) (t4-gpu-reg o))
(defun %dv-w (o v) (t4-gpu-set o (logand v #xFFFFFFFF)) (t4-gpu-reg o))          ; the read posts the write
(defun %dv-sleep (ms) (modus-int::%sleep-ms ms))
(defun %dv-wait (pred ms)
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (when (funcall pred) (return t))
          (when (> (get-internal-real-time) end) (return (funcall pred))))))

(defun %dv-p ()
  "Whether this is the GPU and chipset these registers are (Sandy Bridge), the desk's screen is pipe A's
   through the chipset, and pipe B, transcoder B and PLL B are nobody's: a firmware that lit two screens
   has used them, and its picture is left alone."
  (let ((id (modus-int::pci-config-read 0 2 0 0)))
    (and (= (logand id #xFFFF) #x8086)
         (member (ash id -16) '(#x0102 #x0106 #x010A #x0112 #x0116 #x0122 #x0126))
         (logbitp 31 (%dv-r #x70008)) (not (logbitp 31 (%dv-r #x71008)))
         (= 8 (logand (%dv-r #xC7000) #xF9)))))

;;; ---- the monitor: its EDID over GMBUS, and a mode ------------------------------------------------

(defun %dv-edid (pins)
  "The monitor's first 128 EDID octets, over the port's DDC wires, or NIL: nobody there, or not an EDID."
  (%dv-w #xC5104 #x80000000) (%dv-w #xC5104 0)                       ; GMBUS1: the controller's error cleared
  (%dv-w #xC5100 pins)                                               ; GMBUS0: 100 kHz on these pins
  (%dv-w #xC5104 (logior (ash 1 30) (ash 3 25) (ash 128 16) #xA1))   ; index 0, 128 octets read from #x50
  (let ((e (make-array 128 :initial-element 0)) (ok t))
    (dotimes (k 32)
      (unless (and ok (%dv-wait (lambda () (plusp (logand (%dv-r #xC5108) #xC00))) 50)
                   (not (logbitp 10 (%dv-r #xC5108))))                ; ready, and not a NAK
        (setq ok nil) (return))
      (let ((w (%dv-r #xC510C))) (dotimes (i 4) (setf (aref e (+ (* 4 k) i)) (ldb (byte 8 (* 8 i)) w)))))
    (when ok (%dv-wait (lambda () (logbitp 14 (%dv-r #xC5108))) 10))
    (%dv-w #xC5104 (logior (ash 1 30) (ash 4 25)))                   ; stop
    (%dv-wait (lambda () (not (logbitp 9 (%dv-r #xC5108)))) 10)
    (unless ok (%dv-w #xC5104 #x80000000) (%dv-w #xC5104 0))
    (%dv-w #xC5100 0)
    (and ok (zerop (aref e 0)) (= 255 (aref e 1)) (= 255 (aref e 6)) (zerop (aref e 7))
         (zerop (mod (reduce #'+ e) 256))
         e)))

;;; A mode: (KHZ W HSYNC-START HSYNC-END HTOTAL H VSYNC-START VSYNC-END VTOTAL HSYNC+ VSYNC+).
(defparameter *dv-1080p* '(148500 1920 2008 2052 2200 1080 1084 1089 1125 t t))
(defparameter *dv-1024* '(65000 1024 1048 1184 1344 768 771 777 806 nil nil))

(defun %dv-edid-mode (e)
  "The EDID's preferred timing as a mode, or NIL: none, or interlaced."
  (flet ((b (i) (aref e (+ 54 i))))
    (let* ((khz (* 10 (+ (b 0) (* 256 (b 1)))))
           (w (+ (b 2) (* 16 (logand (b 4) #xF0)))) (hb (+ (b 3) (* 256 (logand (b 4) 15))))
           (h (+ (b 5) (* 16 (logand (b 7) #xF0)))) (vb (+ (b 6) (* 256 (logand (b 7) 15))))
           (hs (+ (b 8) (* 4 (logand (b 11) #xC0)))) (hw (+ (b 9) (* 16 (logand (b 11) #x30))))
           (vs (+ (ash (b 10) -4) (* 4 (logand (b 11) #x0C)))) (vw (+ (logand (b 10) 15) (* 16 (logand (b 11) 3)))))
      (and (plusp khz) (>= w 640) (>= h 400) (plusp hw) (plusp vw) (not (logbitp 7 (b 17)))
           (list khz w (+ w hs) (+ w hs hw) (+ w hb) h (+ h vs) (+ h vs vw) (+ h vb)
                 (logbitp 1 (b 17)) (logbitp 2 (b 17)))))))

(defun %dv-mode (e)
  "The mode for the monitor whose EDID is E: its own if one DVI link carries it, else 1080p or 1024x768."
  (let ((m (%dv-edid-mode e)))
    (cond ((and m (<= 25000 (first m) 165000)) m)
          ((and m (>= (second m) 1920)) *dv-1080p*)
          (t *dv-1024*))))

(defun %dv-pll (khz)
  "(values N M1 M2 P1 ERROR), as the PLL's registers take them, for KHZ from the 120 MHz reference:
   khz = 120000 (5 (M1+2) + M2+2) / (N+2) / (10 P1), the VCO between 1760 and 3510 MHz."
  (let (best (err 1000000))
    (loop for p1 from 1 to 8
          for vco = (* khz 10 p1)
          when (<= 1760000 vco 3510000)
          do (loop for n from 1 to 5
                   ;; M that comes nearest, then the M1 and M2 that make it
                   do (let ((m (round (* vco (+ n 2)) 120000)))
                        (when (<= 79 m 127)
                          (loop for m2 from 5 to 9
                                do (multiple-value-bind (q r) (floor (- m m2 2) 5)
                                     (let ((m1 (- q 2)))
                                       (when (and (zerop r) (<= 12 m1 22))
                                         (let ((d (abs (- khz (round (* 12000 m) (* (+ n 2) p1))))))
                                           (when (< d err) (setq err d best (list n m1 m2 p1))))))))))))
    (when best (values (first best) (second best) (third best) (fourth best) err))))

;;; ---- the FDI link: lanes, and training ------------------------------------------------------------

(defun %dv-lanes (khz)
  "How many 2.7 GHz lanes carry KHZ of 24-bit pixels with 5 % to spare."
  (ceiling (* khz 24 21) (* 20 270000 8)))

(defun %dv-train (tx rx)
  "Bit lock with pattern 1, then symbol lock with pattern 2, at whichever of four voltages works.
   TX and RX: the controls without a pattern.  The voltage, or NIL."
  (let ((lv 0))
    (flet ((try (tp rp bit)
             (%dv-w #x61100 (logior tx (ash lv 22) (ash tp 28) (ash 1 31)))
             (%dv-w #xF100C (logior rx (ash rp 8) (ash 1 31)))
             (%dv-sleep 1)
             (dolist (v (cons lv '(#x00 #x3A #x39 #x38)) nil)
               (setq lv v)
               (%dv-w #x61100 (logior tx (ash v 22) (ash tp 28) (ash 1 31)))
               (%dv-sleep 1)
               (when (%dv-wait (lambda () (logbitp bit (%dv-r #xF1014))) 1)
                 (%dv-w #xF1014 (ash 1 bit))
                 (return t)))))
      (and (try 0 0 8) (try 1 1 9) lv))))

;;; ---- on and off -------------------------------------------------------------------------------------

(defparameter *dv-planes*
  '((#x70080 #x7008B #x40) (#x70180 #x7019F #x1000) (#x72180 #x72207 #x1000))
  "Pipe A's cursor, primary and sprite registers: (FROM TO OFFSET-OF-B'S).")

(defun %dv-mirror-set (off v)
  "T4-GPU-SET's: what was written to a plane of pipe A, on pipe B's too."
  (when (<= #x70080 off #x72207)
    (dolist (p *dv-planes*)
      (when (<= (first p) off (second p))
        (modus-int::%mmio-write32 (+ (%t4-gpu-va) off (third p)) v)
        (return)))))

(defun %dv-off (port)
  "The monitor on PORT off, in the order that leaves nothing running with nothing to feed it."
  (setq *t4-mirror* nil)
  (%dv-w port (logand (%dv-r port) (lognot (ash 1 31))))
  (%dv-w #x73180 0) (%dv-w #x7319C 0)                                 ; sprite, cursor, plane
  (%dv-w #x700C0 0) (%dv-w #x700C4 0)
  (%dv-w #x71180 0) (%dv-w #x7119C 0)
  (%dv-sleep 20)
  (%dv-w #x71008 (logand (%dv-r #x71008) (lognot (ash 1 31))))
  (%dv-wait (lambda () (not (logbitp 30 (%dv-r #x71008)))) 100)
  (%dv-w #x68880 0) (%dv-w #x68870 0) (%dv-w #x68874 0)
  (%dv-w #x61100 (logand (%dv-r #x61100) (lognot (ash 1 31))))        ; FDI
  (%dv-w #xF100C (logand (%dv-r #xF100C) (lognot (ash 1 31)))) (%dv-sleep 1)
  (%dv-w #xF1008 (logand (%dv-r #xF1008) (lognot (ash 1 31))))        ; the transcoder
  (%dv-wait (lambda () (not (logbitp 30 (%dv-r #xF1008)))) 50)
  (%dv-w #xF1064 (logand (%dv-r #xF1064) (lognot (ash 1 31))))
  (%dv-w #xC7000 (logand (%dv-r #xC7000) (lognot (ash 9 4))))         ; its clock
  (%dv-w #xF100C (logand (%dv-r #xF100C) (lognot (ash 1 4))))
  (%dv-w #x61100 (logand (%dv-r #x61100) (lognot (ash 1 14)))) (%dv-sleep 1)
  (%dv-w #xF100C (logand (%dv-r #xF100C) (lognot (ash 1 13))))
  (%dv-w #xC6018 (logand (%dv-r #xC6018) (lognot (ash 1 31))))
  (setq *dv-on* nil))

(defun %dv-fit (sw sh w h)
  "(values X Y W H): SW x SH as large as it goes, its shape kept, in the middle of W x H.  Shapes within a
   pixel or two of each other (1366x768 on 1920x1080) fill it."
  (let ((fw (min w (round (* h sw) sh))) (fh (min h (round (* w sh) sw))))
    (when (<= (- w fw) 8) (setq fw w)) (when (<= (- h fh) 8) (setq fh h))
    (setq fw (logand fw -2) fh (logand fh -2))
    (values (floor (- w fw) 2) (floor (- h fh) 2) fw fh)))

(defun %dv-light (port mode)
  "Light the monitor on PORT in MODE with what the panel shows.  T, or a string that says what did not work."
  (destructuring-bind (khz w hss hse ht h vss vse vt hp vp) mode
    (multiple-value-bind (n m1 m2 p1 err) (%dv-pll khz)
      (unless (and n (< err (floor khz 100))) (return-from %dv-light (format nil "no clock of ~D kHz" khz)))
      (let* ((lanes (%dv-lanes khz)) (real (round (* 12000 (+ (* 5 (+ m1 2)) m2 2)) (* (+ n 2) p1)))
             (p (ash 1 (- p1 1))) (dpll (logior #x44000000 (ash p 16) p))    ; HDMI's high speed clock, p2 = 10
             (fp (logior (ash n 16) (ash m1 8) m2))
             (tx (logior #x44000 (ash (- lanes 1) 19)))                       ; enhanced framing, its PLL
             (rx (logior #x2000 (ash (- lanes 1) 19)))
             (src (%dv-r #x6001C)) (sw (+ 1 (ldb (byte 12 16) src))) (sh (+ 1 (ldb (byte 12 0) src))))
        (when *dv-on* (%dv-off (first *dv-on*)))
        ;; the chipset's reference without spread, for PLL B; the panel's, with spread, stays as it is
        (unless (logbitp 10 (%dv-r #xC6200)) (%dv-w #xC6200 (logior (%dv-r #xC6200) #x400)) (%dv-sleep 1))
        ;; clocks the chipset must not gate, or mode sets fail now and then (i915's cpt_init_clock_gating)
        (%dv-w #xC2020 (logior (%dv-r #xC2020) (ash 1 30) (ash 1 29) (ash 1 14)))
        (%dv-w #xF1060 (logior (%dv-r #xF1060) #x10))
        ;; PLL B
        (%dv-w #xC6048 fp) (%dv-w #xC604C fp)
        (%dv-w #xC6018 dpll) (%dv-w #xC6018 (logior dpll (ash 1 31))) (%dv-sleep 1)
        (%dv-w #xC6018 (logior dpll (ash 1 31))) (%dv-sleep 1)
        ;; pipe B: timings, the link's ratios (bytes of pixels to bytes of link; pixels to link symbols), source
        (loop for (o x y) in `((#x61000 ,ht ,w) (#x61004 ,ht ,w) (#x61008 ,hse ,hss)
                               (#x6100C ,vt ,h) (#x61010 ,vt ,h) (#x61014 ,vse ,vss) (#x6101C ,sw ,sh))
              do (%dv-w o (logior (ash (- x 1) 16) (- y 1))))
        (%dv-w #x61030 (logior #x7E000000 (floor (* #x800000 real 24) (* 270000 8 lanes)))) (%dv-w #x61034 #x800000)
        (%dv-w #x61040 (floor (* #x80000 real) 270000)) (%dv-w #x61044 #x80000)
        (%dv-w #x71008 0)                                                      ; 8 bits a colour
        ;; the link's PLLs, the chipset's end first
        (%dv-w #xF100C rx) (%dv-sleep 1) (%dv-w #xF100C (logior rx #x10)) (%dv-sleep 1)
        (%dv-w #x61100 tx) (%dv-sleep 1)
        (setq rx (logior rx #x10))
        ;; the fitter: the desk stretched to the mode
        (multiple-value-bind (fx fy fw fh) (%dv-fit sw sh w h)
          (let ((fit (not (and (= sw w) (= sh h)))))
            (%dv-w #x68880 (if fit #x80800000 0)) (%dv-w #x68870 (if fit (logior (ash fx 16) fy) 0))
            (%dv-w #x68874 (if fit (logior (ash fw 16) fh) 0))))
        (%dv-w #x71008 (ash 1 31))                 ; it runs when the link sends, not before: no waiting for it here
        ;; the link
        (%dv-w #xF1030 #x7E000000) (%dv-w #xF1010 #x200090)
        (%dv-w #xF1018 (logand (%dv-r #xF1018) (lognot #x300))) (%dv-sleep 1)  ; lock bits unmasked
        (let ((lv (%dv-train tx rx)))
          (unless lv
            (let ((iir (%dv-r #xF1014))) (%dv-off port) (return-from %dv-light (format nil "the link does not train (~X)" iir))))
          (unless (%dv-wait (lambda () (logbitp 30 (%dv-r #x71008))) 100)
            (%dv-off port) (return-from %dv-light "pipe B does not start"))
          ;; transcoder B: PLL B's clock, pipe B's timings
          (%dv-w #xC7000 (logior (logand (%dv-r #xC7000) (lognot (ash 15 4))) (ash 9 4)))
          (loop for (to from) in '((#xE1000 #x61000) (#xE1004 #x61004) (#xE1008 #x61008) (#xE100C #x6100C)
                                   (#xE1010 #x61010) (#xE1014 #x61014))
                do (%dv-w to (%dv-r from)))
          (%dv-w #x61100 (logior tx (ash lv 22) (ash 3 28) (ash 1 31)))        ; pixels, no pattern
          (%dv-w #xF100C (logior rx (ash 3 8) (ash 1 6) (ash 1 31))) (%dv-sleep 2)
          (%dv-w #xF1064 (logior (%dv-r #xF1064) (ash 1 31)))
          (%dv-w #xF1008 (ash 1 31))
          (unless (%dv-wait (lambda () (logbitp 30 (%dv-r #xF1008))) 100)
            (%dv-off port) (return-from %dv-light "transcoder B does not start"))
          ;; the planes, as pipe A's are
          (%dv-w #x71188 (%dv-r #x70188)) (%dv-w #x71184 (%dv-r #x70184)) (%dv-w #x711A4 (%dv-r #x701A4))
          (%dv-w #x71180 (logior (%dv-r #x70180) #x4000)) (%dv-w #x7119C (%dv-r #x7019C))
          (%dv-w #x700C0 (%dv-r #x70080)) (%dv-w #x700C8 (%dv-r #x70088)) (%dv-w #x700C4 (%dv-r #x70084))
          (dolist (o '(#x72184 #x72188 #x7218C #x72190 #x72194 #x72198 #x72204 #x72180 #x7219C))   ; a video already playing
            (%dv-w (+ o #x1000) (%dv-r o)))
          (setq *t4-mirror* '%dv-mirror-set)
          (%dv-sleep 20)
          ;; and the port: TMDS as DVI (no info frames), from transcoder B
          (%dv-w port (logior (logand (%dv-r port) 4) (ash 1 31) (ash 1 29) (ash 2 10) (if hp 8 0) (if vp 16 0)))
          (setq *dv-on* (list port mode))
          t)))))

(defun %dv-plugged ()
  "The first port with something plugged in, as *DV-PORTS* has it, or NIL.  Not one the firmware lit: that is
   the desk's own screen (a desktop PC's)."
  (let ((live (%dv-r #xC4000)))
    (find-if (lambda (p) (and (logbitp (second p) live)
                              (or (eql (first p) (first *dv-on*)) (not (logbitp 31 (%dv-r (first p)))))))
             *dv-ports*)))

(defun %dv-look ()
  "What is plugged in, against what is lit; a monitor that has come or gone."
  (let ((p (%dv-plugged)))
    (cond ((and *dv-on* (not (eql (first p) (first *dv-on*))))
           (%dv-off (first *dv-on*)) (setq *dv-seen* nil)
           (t4-log "monitor: unplugged"))
          ((null p) (setq *dv-seen* nil))
          ((or *dv-on* (eql *dv-seen* (first p))))
          (t (setq *dv-seen* (first p))
             (let ((e (%dv-edid (third p))))
               (if (null e)
                   (t4-log "monitor: something on port ~X, but no EDID from it" (first p))
                   (let* ((m (%dv-mode e)) (r (%dv-light (first p) m)))
                     (t4-log "monitor: ~Dx~D at ~D kHz on port ~X: ~:[~A~;the desk is on it~]"
                             (second m) (sixth m) (first m) (first p) (eq r t) r))))))))

(defun %dv-idle ()
  (when (> (get-internal-real-time) *dv-due*)
    (setq *dv-due* (+ (get-internal-real-time) (* 2 internal-time-units-per-second)))
    (when *t4-dvi* (%dv-look))))

(defun t4-dvi-start ()
  "At the desk's start, the panel up: the monitor, if one is plugged in, and one plugged in later."
  (when (and *t4-dvi* (%dv-p))
    (%dv-look)
    (pushnew '%dv-idle *t4-idle-hooks*)))
