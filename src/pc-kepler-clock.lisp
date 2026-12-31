;;;; pc-kepler-clock.lisp -- how fast a Kepler card runs, and what that takes: its temperature, its core voltage and
;;;; the clocks of its engines.  After pc-kepler-gr.lisp.  The order of work is nouveau's (clk/gk104.c, volt/gpio.c,
;;;; therm/g84.c); every number comes from the tables in the card's own BIOS.
;;;;
;;;; A card starts at its slowest, 324 MHz on a GTX 660, and stays there.  (nvp-speed F) with F from 0 to 1 takes the
;;;; BIOS's step nearest below that part of the way from the slowest to the rated speed: voltage first, then clocks, and
;;;; down again in the other order.  NVP-TICK, called by the desk whenever it is idle, does it by itself: fast from the
;;;; first work for the graphics engine until five seconds after the last.
;;;;
;;;; The fan is not touched.  The BIOS leaves a program running on the card's power processor that turns it after the
;;;; temperature, and all the way up when the sensor does not answer; twice a second it undoes what others say.  It goes on
;;;; when Lisp does not.
;;;;
;;;; A frequency in the BIOS's tables and here is in kHz and TWICE the clock an engine runs at (1960000 is 980 MHz).
;;;; The memory still runs at its slowest.

(in-package :cl-user)

(defvar *nvp* nil "The card's tables: a plist (:steps :states :boost :volt :vmap :vid :quality), and :at, the step it runs at.")

;;; ---- the BIOS ------------------------------------------------------------------------------------------------------

(defun %nvp-rom ()
  "The BIOS as octets: as long as its first image says, out of the card's own ROM."
  (let ((n (* 512 (ldb (byte 8 16) (nv-r #x300000)))))
    (unless (and (= (logand (nv-r #x300000) #xFFFF) #xAA55) (plusp n)) (error "the card shows no BIOS"))
    (let ((v (make-array n :element-type '(unsigned-byte 8))))
      (loop for a from 0 below n by 4 for w = (nv-r (+ #x300000 a)) do (dotimes (k 4) (setf (aref v (+ a k)) (ldb (byte 8 (* 8 k)) w))))
      v)))

(defun %nvp-b (rom at) (aref rom at))
(defun %nvp-h (rom at) (logior (aref rom at) (ash (aref rom (+ at 1)) 8)))
(defun %nvp-w (rom at) (logior (%nvp-h rom at) (ash (%nvp-h rom (+ at 2)) 16)))
(defun %nvp-s (rom at) (let ((w (%nvp-w rom at))) (if (logbitp 31 w) (- w (ash 1 32)) w)))

(defun %nvp-p-table (rom)
  "Where the BIOS keeps the places of its tables about speed (BIT's entry P)."
  (let ((bit (search #(#xFF #xB8 #x42 #x49 #x54 0) rom)))
    (unless bit (error "the card's BIOS has no BIT"))
    (loop repeat (%nvp-b rom (+ bit 10)) for e from (+ bit (%nvp-b rom (+ bit 8))) by (%nvp-b rom (+ bit 9))
          when (and (= (%nvp-b rom e) (char-code #\P)) (= (%nvp-b rom (+ e 1)) 2)) do (return (%nvp-h rom (+ e 4)))
          finally (error "the card's BIOS says nothing about speed"))))

(defun %nvp-table (rom p at version)
  (let ((table (%nvp-w rom (+ p at))))
    (unless (and (plusp table) (= (%nvp-b rom table) version)) (error "the BIOS's table at ~X is not one that is understood" at))
    table))

(defun nvp-tables (rom)
  "What the card's BIOS says of its speeds, voltages and fan: a plist."
  (flet ((b (at) (%nvp-b rom at)) (h (at) (%nvp-h rom at)) (w (at) (%nvp-w rom at)) (s (at) (%nvp-s rom at)))
    (let* ((p (%nvp-p-table rom))
           (volt (%nvp-table rom p #x0C #x50)) (vmap (%nvp-table rom p #x20 #x20)) (perf (%nvp-table rom p 0 #x40))
           (boost (%nvp-table rom p #x30 #x11)) (cstep (%nvp-table rom p #x34 #x10))
           (dcb (h #x36)) (gpio (h (+ dcb 10)))
           (first-step (+ cstep (b (+ cstep 1)) (* (b (+ cstep 3)) (b (+ cstep 2)))))
           (lines (loop for i below (b (+ gpio 2)) for e = (+ gpio (b (+ gpio 1)) (* i (b (+ gpio 3))))
                        collect (cons (b (+ e 1)) (logand (b e) 63)))))
      (list
       ;; (frequency voltage-id), slowest first
       :steps (loop for i below (b (+ cstep 5)) for e = (+ first-step (* i (b (+ cstep 4))))
                    unless (zerop (h e)) collect (list (* 1000 (h e)) (b (+ e 4))))
       ;; (state voltage-id frequency...), a frequency for each domain
       :states (loop with each = (+ (b (+ perf 2)) (* (b (+ perf 3)) (b (+ perf 4))))
                     for i below (b (+ perf 5)) for e = (+ perf (b (+ perf 1)) (* i each))
                     unless (= (b e) #xFF)
                       collect (list* (b e) (b (+ e 2))
                                      (loop for k below (b (+ perf 4)) collect (* 1000 (logand #x3FFF (h (+ e (b (+ perf 2)) (* k (b (+ perf 3))))))))))
       ;; (state (domain percent min max)...)
       :boost (loop with each = (+ (b (+ boost 2)) (* (b (+ boost 3)) (b (+ boost 4))))
                    for i below (b (+ boost 5)) for e = (+ boost (b (+ boost 1)) (* i each))
                    collect (cons (ldb (byte 4 5) (h e))
                                  (loop for k below (b (+ boost 4)) for d = (+ e (b (+ boost 2)) (* k (b (+ boost 3))))
                                        collect (list (b d) (b (+ d 1)) (* 1000 (h (+ d 2))) (* 1000 (h (+ d 4)))))))
       ;; base and step in uV, how many steps, the least and the most
       :volt (let ((step (h (+ volt #x16))))
               (when (logbitp 0 (b (+ volt 4))) (error "this card's voltage is not chosen by lines"))
               (list (logand (w (+ volt #x12)) #xFFFFFF) (if (logbitp 15 step) (- step #x10000) step) (b (+ volt 6)) (w (+ volt 10)) (w (+ volt 14))))
       ;; (mode link min max arguments...), and the entries no voltage may pass
       :vmap (coerce (loop for i below (b (+ vmap 3)) for e = (+ vmap (b (+ vmap 1)) (* i (b (+ vmap 2))))
                           collect (list* (b e) (b (+ e 1)) (w (+ e 2)) (w (+ e 6)) (loop for k below 6 collect (s (+ e 10 (* 4 k))))))
                     'vector)
       :most (list (b (+ vmap 7)) (b (+ vmap 8)))
       ;; the lines that choose the voltage, lowest bit first; NIL where the card has none
       :vid (loop for tag in '(#x04 #x05 #x06 #x1A #x73 #x74 #x75 #x76) collect (cdr (assoc tag lines)))
       ;; the line the fan's turns are counted on
       :tach (cdr (assoc #x3D lines))))))

;;; ---- temperature and fan -------------------------------------------------------------------------------------------

(defun nvp-temperature ()
  "Degrees Celsius; 999 when the sensor does not answer, for a card nobody can watch must be taken for a hot one."
  (let ((v (nv-r #x20400))) (if (< 0 v 200) v 999)))

(defun %nvp-bus-waits ()
  "How long the card's registers are waited for, in clocks of what joins the engines.  A start leaves 120: from about 700 MHz on the
   thermal unit, whose own clock is slow, no longer answers in that time, and there is no temperature (nouveau's privring/gk104.c)."
  (loop for (at clocks) in '((#x122318 #x1000) (#x12231C #x200) (#x122310 #x800) (#x122348 #x100) (#x1223B0 #xFFF) (#x122348 #x200) (#x122358 #x2880))
        do (nv-mask at #x3FFFF clocks)))

(defun nvp-fan () "The part of its time the fan is driven, 0 to 1."
  (let ((of (logand (nv-r #x200D8) #x1FFF))) (if (zerop of) 0 (/ (logand (nv-r #x200DC) #x1FFF) of))))

(defun nvp-fan-turns ()
  "How often the fan turns in a minute, or NIL before it has been counted for a second (the count is of the last whole one)."
  (cond ((logbitp 0 (nv-r #xE720)) (* 30 (logand (nv-r #xE728) #xFFFF)))
        ((null (getf *nvp* :tach)) nil)
        (t (let ((line (getf *nvp* :tach)))
             (nv-mask #xE720 3 2) (nv-mask #xD79C #xFF line) (nv-w #xE724 27000000) (nv-mask #xE720 1 1) (nv-mask #xE720 2 0) nil))))

;;; ---- voltage -------------------------------------------------------------------------------------------------------

(defun %nvp-fuse (at)
  (let ((a (nv-r #x22400)) (b (nv-r #x21000)))
    (nv-w #x22400 (logior a #x800)) (nv-w #x21000 (logior b 1))
    (prog1 (nv-r (+ #x21100 at)) (nv-w #x21000 b) (nv-w #x22400 a))))

(defun %nvp-quality ()
  "How good this very chip is, as it was measured when it was made: the better, the less voltage it needs."
  (nv-w #x122634 0) (prog1 (%nvp-fuse #x3A8) (nv-w #x122634 #x41)))

(defun nvp-needs (id quality temperature &optional (vmap (getf *nvp* :vmap)))
  "The voltage, uV, that entry ID of the BIOS's list asks for on a chip of this QUALITY and TEMPERATURE."
  (if (or (= id #xFF) (>= id (length vmap))) 0
      (destructuring-bind (mode link least most a b c d e f) (aref vmap id)
        (let ((v (ecase mode
                   (0 (+ (truncate a 10) (truncate (* b quality) 10) (truncate (* c quality quality) 100000)))
                   (1 (+ (ash (* a 15625) -18) (ash (* b quality 15625) -18) (ash (* c temperature 15625) -10)
                         (ash (* d quality temperature 15625) -18) (ash (* e quality quality 15625) -30) (ash (* f temperature temperature 15625) -18))))))
          (+ (max least (min most v)) (nvp-needs link quality temperature vmap))))))

(defun nvp-voltage ()
  "The core's voltage as it is asked for now, uV."
  (destructuring-bind (base step &rest r) (getf *nvp* :volt) (declare (ignore r))
    (+ base (* step (loop for line in (getf *nvp* :vid) for i from 0
                          sum (if (and line (logbitp 14 (nv-r (+ #xD610 (* 4 line))))) (ash 1 i) 0))))))

(defun nvp-voltage-set (uv)
  "The least voltage the card can make that is UV or more; one step at a time, so that it is never far from either."
  (destructuring-bind (base step mask least most) (getf *nvp* :volt)
    (unless (<= least uv most) (error "~D uV is outside what the BIOS allows (~D to ~D)" uv least most))
    (let ((to (if (minusp step) (floor (- uv base) step) (ceiling (- uv base) step))) (now (round (- (nvp-voltage) base) step)))
      (unless (<= 0 to mask) (error "~D uV is no step of the card's" uv))
      (loop until (= now to)
            do (incf now (signum (- to now)))
               (loop for line in (getf *nvp* :vid) for i from 0
                     when line do (nv-mask (+ #xD610 (* 4 line)) #x3000 (if (logbitp i now) #x3000 #x2000)))
               (nv-mask #xD604 1 1)                      ; all the lines at once
               (nv-r #xD604) (%nv-wait (lambda () nil) 1/5))
      (unless (= (nvp-voltage) (+ base (* step to))) (error "the voltage lines read ~D uV, not ~D" (nvp-voltage) (+ base (* step to))))
      (nvp-voltage))))

;;; ---- clocks --------------------------------------------------------------------------------------------------------

;;; An engine's clock is a divided 1620 MHz or a PLL's; engines 0 graphics, 1 pixels out, 2 7 8 what joins them, 12 the card's own
;;; processor, 14 video.  Each comes from one of the BIOS's domains.
(defparameter *nvp-engines* '((0 . 0) (1 . 2) (2 . 1) (7 . 4) (8 . 5) (12 . 7) (14 . 6)))

(defun %nvp-pll (at)
  (let* ((coef (nv-r (+ at 4))) (n (ldb (byte 8 8) coef)) (m (max 1 (ldb (byte 8 0) coef))) (p (max 1 (ldb (byte 6 16) coef))))
    (cond ((not (logbitp 0 (nv-r at))) 0)
          ((member at '(#xE800 #xE820)) (floor (* 27000 n) m))
          (t (floor (* n (%nvp-divided (ash (logand at #xFF) -5) #x137120 #x137140)) (* m p))))))
(defun %nvp-vco (source) (%nvp-pll (if (logbitp 8 (nv-r source)) #xE820 #xE800)))
(defun %nvp-divided (i sources dividers)
  (let* ((at (+ sources (* 4 i))) (source (nv-r at)) (divider (nv-r (+ dividers (* 4 i)))))
    (ecase (logand source 3)
      (0 (if (= (logand source #x30000) #x30000) 108000 27000))
      (2 100000)
      (3 (if (logbitp 31 divider) (floor (* 2 (%nvp-vco at)) (+ 2 (logand divider 63))) (%nvp-vco at))))))

(defun nvp-clock (engine)
  "ENGINE's clock as its registers have it, kHz, twice what it runs at."
  (let* ((last (nv-r (+ #x137250 (* 4 engine)))) (source (nv-r (+ #x137160 (* 4 engine))))
         (pll (if (< engine 7) (logbitp engine (nv-r #x137100)) (and (= (logand source 3) 3) (logbitp 8 source))))
         (f (cond ((and pll (< engine 7)) (%nvp-pll (+ #x137000 (* 32 engine))))
                  ((and pll (logbitp 30 source)) (%nvp-pll #x1370E0))
                  (t (%nvp-divided engine #x137160 #x1371D0)))))
    (if (logbitp 31 last) (floor (* 2 f) (+ 2 (if pll (ldb (byte 6 8) last) (ldb (byte 6 0) last)))) f)))

(defun nvp-pll-for (f reference)
  "The PLL's words for F kHz out of REFERENCE: (coefficients . what it makes)."
  ;; the BIOS's limits, the same on every GK10x: M 17 to 32, N 8 to 255, made at 1100 to 2404 MHz and divided by P
  (let ((p (max 1 (min 63 (floor 2404000 f)))) (best nil))
    (loop for m from 17 to 32 for n = (round (* f p m) reference) for made = (floor (floor (* reference n) m) p)
          when (and (<= 8 n 255) (or (null best) (< (abs (- made f)) (abs (- (cdr best) f)))))
            do (setf best (cons (logior (ash p 16) (ash n 8) m) made)))
    (or best (error "no PLL setting makes ~D kHz" f))))

(defun %nvp-plan (engine f joined)
  "How ENGINE gets F kHz: (engine source divider last pll-p coefficients makes).  JOINED: engine 7's F, whose PLL those above share."
  (flet ((near (from) (let ((d (max 2 (min 65 (floor (* 2 from) f))))) (values (- d 2) (floor (* 2 from) d)))))
    (multiple-value-bind (source made divider)
        (case f (27000 (values 0 f 0)) (108000 (values #x30000 f 0)) (100000 (values 2 f 0))
          (t (let ((vco (%nvp-vco (+ #x137160 (* 4 engine)))))
               (if (< engine 7) (multiple-value-bind (d made) (near vco) (values 3 made d)) (values 3 vco 0)))))
      (multiple-value-bind (last made) (near made)
        (or (when (and (/= made f) (logbitp engine #xFF87))
              (let ((pll (if (<= engine 7) (nvp-pll-for f (if (zerop engine) (%nvp-divided 0 #x137120 #x137140) (%nvp-divided engine #x137120 #x137140))) (cons nil joined))))
                (multiple-value-bind (last* made*) (near (cdr pll))
                  (when (< (abs (- made* f)) (abs (- made f)))
                    (list engine #x40000100 0 (if (zerop last*) 0 (logior #x80000000 (ash last* 8))) t (car pll) made*)))))
            (list engine source (if (zerop divider) 0 (logior #x80000000 divider)) (if (zerop last) 0 (logior #x80000000 last)) nil nil made))))))

(defun %nvp-until (what test) (or (%nv-wait test 200) (error "the clocks: ~A did not happen" what)))

(defun nvp-clocks-set (frequencies)
  "The engines' clocks from FREQUENCIES, kHz for each of the BIOS's domains.  What they then are: a list of (engine . kHz)."
  (let ((plans (loop for (engine . domain) in *nvp-engines* for f = (nth domain frequencies)
                     when (plusp f) collect (%nvp-plan engine f (nth 4 frequencies)))))
    (macrolet ((each ((lo hi) &body body)
                 `(loop for (e source divider last pll coefficients) in plans for at = (* 4 e)
                        when (<= ,lo e ,hi) do (progn source divider last pll coefficients at ,@body))))
      (each (0 6) (unless pll (nv-mask (+ #x1371D0 at) #x8000003F divider) (nv-w (+ #x137160 at) source)))
      (each (0 6) (nv-mask #x137100 (ash 1 e) 0) (%nvp-until "leaving the PLL" (lambda () (not (logbitp e (nv-r #x137100))))))
      (each (7 15) (nv-mask (+ #x137160 at) #x100 0))
      (each (0 7) (let ((a (+ #x137000 (* 32 e))))
                    (nv-mask a 4 0) (nv-mask a 1 0)
                    (when coefficients
                      (nv-w (+ a 4) coefficients) (nv-mask a 1 1) (nv-mask a #x10 0)
                      (%nvp-until "the PLL's lock" (lambda () (logbitp 17 (nv-r a))))
                      (nv-mask a #x10 #x10) (nv-mask a 4 4))))
      (each (7 15) (nv-mask (+ #x137250 at) (if pll #x3F00 #x3F) last))
      (each (0 6) (when pll (nv-mask #x137100 0 (ash 1 e)) (%nvp-until "going to the PLL" (lambda () (logbitp e (nv-r #x137100))))))
      (each (7 15) (when pll (nv-mask (+ #x137160 at) #x40000000 #x40000000) (nv-mask (+ #x137160 at) #x100 #x100))))
    (loop for (e nil nil nil nil nil made) in plans for is = (nvp-clock e)
          unless (<= (abs (- is made)) 2) do (error "engine ~D runs at ~D kHz, not ~D" e is made)
          collect (cons e is))))

;;; ---- a speed -------------------------------------------------------------------------------------------------------

(defun nvp-frequencies (step tables)
  "Every domain's frequency at STEP, (frequency voltage-id): what the BIOS's best state gives, the core's moved with it."
  (let* ((slow (= (first step) (first (first (getf tables :steps)))))
         (state (if slow (first (getf tables :states)) (car (last (getf tables :states)))))
         (boost (rest (assoc (first state) (getf tables :boost)))))
    (loop for f in (cddr state) for d from 0 for b = (assoc d boost)
          collect (cond ((= d 0) (first step))
                        (b (max (third b) (min (fourth b) (floor (* (first step) (second b)) 100))))
                        (t f)))))

(defun nvp-step-voltage (step tables quality temperature)
  "The voltage STEP needs: its own, or its state's if that is more; never above what the BIOS ever allows."
  (let* ((slow (= (first step) (first (first (getf tables :steps))))) (vmap (getf tables :vmap))
         (state (if slow (first (getf tables :states)) (car (last (getf tables :states)))))
         (v (max (nvp-needs (second step) quality temperature vmap) (nvp-needs (second state) quality temperature vmap)))
         (most (reduce #'min (loop for id in (getf tables :most) unless (= id #xFF) collect (nvp-needs id quality temperature vmap))
                       :initial-value (fifth (getf tables :volt)))))
    (when (> v most) (error "~D kHz needs ~D uV and the BIOS allows ~D" (first step) v most))
    v))

(defparameter *nvp-rated* 1960000 "The fastest step used, kHz, twice the clock: a GTX 660 is sold as 980 MHz.")
(defparameter *nvp-hot* 85 "Degrees at which the card is slowed to its slowest.")

(defun nvp-ready ()
  "The card's tables read, once: *NVP*."
  (or *nvp*
      (let ((tables (nvp-tables (%nvp-rom))))
        (setf *nvp* (list* :quality (%nvp-quality) tables))
        (%nvp-bus-waits)
        (nvp-fan-turns)
        *nvp*)))

(defun nvp-speed (part)
  "The card at PART, 0 to 1, of the way from its slowest to its rated speed: (:mhz M :uv V :fan F :degrees T)."
  (let* ((tables (nvp-ready)) (steps (remove-if (lambda (s) (> (first s) *nvp-rated*)) (getf tables :steps)))
         (low (first (first steps))) (high (first (car (last steps)))) (want (+ low (* (max 0 (min 1 part)) (- high low))))
         (step (car (last (remove-if (lambda (s) (> (first s) want)) steps))))
         (degrees (nvp-temperature)) (volts (nvp-step-voltage step tables (getf tables :quality) degrees)) (up (> (first step) (nvp-clock 0))))
    (when (and up (>= degrees *nvp-hot*)) (error "the card is too hot, ~D degrees, to go faster" degrees))
    (when (> volts (nvp-voltage)) (nvp-voltage-set volts))
    (nvp-clocks-set (nvp-frequencies step tables))
    (when (< volts (nvp-voltage)) (nvp-voltage-set volts))
    (setf (getf *nvp* :at) step)
    (list :mhz (floor (nvp-clock 0) 2000) :uv (nvp-voltage) :fan (float (nvp-fan)) :degrees degrees)))

;;; ---- by itself -----------------------------------------------------------------------------------------------------

(defvar *nvp-auto* t "Whether NVP-TICK changes the speed: NIL to leave it alone, or why it no longer can.")
(defvar *nvp-seen* 0 "The graphics engine's last work when NVP-TICK looked.")
(defvar *nvp-until* 0 "When the card may be slow again, and")
(defvar *nvp-look* 0 "when its temperature is looked at again.")

(defun %nvp-fast-p () (and *nvp* (getf *nvp* :at) (> (first (getf *nvp* :at)) (first (first (getf *nvp* :steps))))))

(defun %nvp-go (fast)
  "Core and memory to their rated speed or their slowest."
  (when fast (nvp-speed 1))
  (when (fboundp 'nvm-follow) (funcall 'nvm-follow fast))
  (unless fast (nvp-speed 0)))

(defun nvp-tick (&optional coming)
  "The speed after the work: the desk calls this whenever it is idle.  Too hot or unable to tell, and the card is slow.
COMING: work that the desk itself waits for is about to start, so it is not idle before that is over."
  (when (and (eq *nvp-auto* t) *nvg*)
    (handler-case
        (let ((now (get-internal-real-time)) (seq (getf *nvg* :seq)))
          (when (or coming (/= seq *nvp-seen*))
            (setf *nvp-seen* seq *nvp-until* (+ now (* 5 internal-time-units-per-second)))
            (when (and (not (%nvp-fast-p)) (>= now *nvp-look*))
              (if (progn (nvp-ready) (< (nvp-temperature) (- *nvp-hot* 10))) (%nvp-go t)
                  (setf *nvp-look* (+ now internal-time-units-per-second)))))
          (when (%nvp-fast-p)
            (cond ((> now *nvp-until*) (%nvp-go nil) (setf *nvp-look* 0))
                  ((>= now *nvp-look*)
                   (setf *nvp-look* (+ now internal-time-units-per-second))
                   (when (>= (nvp-temperature) *nvp-hot*)
                     (%nv-say "the card is at ~D degrees: slowed" (nvp-temperature))
                     (%nvp-go nil) (setf *nvp-look* (+ now (* 10 internal-time-units-per-second))))))))
      (error (c)
        (setf *nvp-auto* (format nil "~A" c))
        (%nv-say "the card's speed is left alone: ~A" c)
        (when (%nvp-fast-p) (ignore-errors (%nvp-go nil)))))))

(when (boundp '*t4-idle-hooks*) (pushnew 'nvp-tick (symbol-value '*t4-idle-hooks*)))
