;;;; pc-kepler-memory.lisp -- the clock of a Kepler card's GDDR5 memory.  After pc-kepler-clock.lisp and
;;;; pc-kepler-falcon.lisp.
;;;;
;;;; (nvm-speed KHZ) moves the memory to one of the BIOS's rates, 324000, 810000 or 3004000 on a GTX 660, twice its command
;;;; clock.  The BIOS says for each range of rates how the controller and the chips must be set; the order of the writes is
;;;; nouveau's (fb/ramgk104.c, fb/gddr5.c), and test/kepler-memory-test.lisp compares every one of them with what
;;;; nouveau's own code writes for the same BIOS and registers.
;;;;
;;;; While the clock changes nothing may use the memory: engines, processor and screen wait, some hundred microseconds.  So a
;;;; change is planned first, as words, and then carried out by a small program on the card's own power processor: the way in
;;;; from the host is shut as well, and a register read by the host meanwhile never comes back and brings the machine down.
;;;; That processor runs a program of the BIOS's, which turns the fan; it is kept, and put back afterwards.

(in-package :cl-user)

(defvar *nvm* nil "The memory's tables: a plist (:rom :rates :same :pll :ram :odd :parts), and :at, its rate in kHz.")

;;; ---- the BIOS ------------------------------------------------------------------------------------------------------

(defun %nvm-bit (rom letter)
  "Where BIT's entry LETTER points."
  (let ((bit (search #(#xFF #xB8 #x42 #x49 #x54 0) rom)))
    (loop repeat (%nvp-b rom (+ bit 10)) for e from (+ bit (%nvp-b rom (+ bit 8))) by (%nvp-b rom (+ bit 9))
          when (= (%nvp-b rom e) (char-code letter)) do (return (%nvp-h rom (+ e 4)))
          finally (error "the card's BIOS has no entry ~A" letter))))

(defun %nvm-pll-limits (rom type)
  "(reference lowest-input highest-input least-m most-m least-n most-n least-p most-p highest), kHz, of the PLL of this TYPE."
  (let ((table (%nvp-h rom (+ (%nvm-bit rom #\C) 8))))
    (unless (= (%nvp-b rom table) #x40) (error "the BIOS's table of PLLs is not one that is understood"))
    (loop for i below (%nvp-b rom (+ table 3)) for e = (+ table (%nvp-b rom (+ table 1)) (* i (%nvp-b rom (+ table 2))))
          when (= (%nvp-b rom e) type)
            do (let ((l (%nvp-h rom (+ e 1))))
                 (flet ((mhz (o) (* 1000 (%nvp-h rom (+ l o)))) (b (o) (%nvp-b rom (+ l o))))
                   (return (list (let ((r (%nvp-h rom (+ e 9)))) (if (zerop r) 27000 (* 1000 r))) (mhz 4) (mhz 6) (b 8) (b 9) (b 10) (b 11) (b 12) (b 13) (mhz 2)))))
          finally (error "the BIOS has no PLL ~X" type))))

(defun %nvm-memory-kind (rom strap)
  "Which of its descriptions of memory chips the BIOS means by the board's STRAP."
  (let ((table (%nvp-h rom (+ (%nvm-bit rom #\M) 3))))
    (unless (and (= (%nvp-b rom table) #x10) (zerop (%nvp-b rom (+ table 4)))) (error "the BIOS's table of memory kinds is not one that is understood"))
    (loop for i below (%nvp-b rom (+ table 3)) for e = (+ table (%nvp-b rom (+ table 1)) (* i (%nvp-b rom (+ table 2))))
          when (= (ldb (byte 4 4) (%nvp-b rom e)) strap)
            do (unless (= (ldb (byte 4 0) (%nvp-b rom e)) 3) (error "the card's memory is not GDDR5"))
               (return (ldb (byte 4 0) (%nvp-b rom (+ e 1))))
          finally (error "the BIOS does not know memory ~D" strap))))

;;; A rate is described in three places: the range it lies in, that range for these chips, and their timings.  A setting is
;;; (place byte low-bit bits).  (:last three are taken from where a change goes to, or comes from, also half way there.)
(defparameter *nvm-settings*
  '((:min :range 0 0 16) (:max :range 2 0 16) (:r8-01 :range 8 0 1) (:r8-0c :range 8 2 2) (:r8-10 :range 8 4 1)
    (:r9 :range 9 0 9) (:ra :range 9 9 9) (:ra-04 :range 9 18 1) (:ra-08 :range 9 19 1) (:rb :range 9 20 5) (:rb-02 :range 9 25 1)
    (:rb-04 :range 9 26 1) (:rb-08 :range 9 27 1) (:rd :range 13 0 8) (:re :range 14 0 8) (:rf :range 15 0 8) (:r11 :range 17 2 2)
    (:c1-01 :chips 1 0 1) (:c1-02 :chips 1 1 1) (:c1-04 :chips 1 2 1) (:c1-08 :chips 1 3 1) (:c1-10 :chips 1 4 1) (:dll-off :chips 1 5 1)
    (:c1-40 :chips 1 6 1) (:c1-80 :chips 1 7 1) (:c2-03 :chips 2 0 2) (:c2-04 :chips 2 2 1) (:c2-08 :chips 2 3 1) (:c2-10 :chips 2 4 1)
    (:c2-40 :chips 2 6 1) (:c2-80 :chips 2 7 1) (:c3-0f :chips 3 0 4) (:c3-30 :chips 3 4 2) (:c3-c0 :chips 3 6 2) (:c3-f0 :chips 3 4 4)
    (:c4 :chips 4 0 8) (:c6 :chips 6 0 8) (:c7-02 :chips 7 1 1) (:c7-04 :chips 7 2 1) (:c7-08 :chips 7 3 1) (:c7-10 :chips 7 4 1) (:c7-40 :chips 7 6 1)
    (:c7-80 :chips 7 7 1) (:c8-01 :chips 8 0 1) (:c8-02 :chips 8 1 1) (:c8-04 :chips 8 2 1) (:c8-08 :chips 8 3 1) (:c8-10 :chips 8 4 1) (:c8-20 :chips 8 5 1)
    (:c9 :chips 9 0 8)
    (:t2c-3f :times #x2C 0 6) (:t2c-1fc0 :times #x2C 6 7) (:t2e-03 :times #x2E 0 2) (:t2e-30 :times #x2E 4 2) (:t2e-c0 :times #x2E 6 2) (:t2f-03 :times #x2F 0 2)
    (:t30-07 :times #x30 0 3) (:t30-f8 :times #x30 3 5) (:t31-0007 :times #x31 0 3) (:t31-0078 :times #x31 3 4) (:t31-0780 :times #x31 7 4)
    (:t31-0800 :times #x31 11 1) (:t31-7000 :times #x31 12 3) (:t31-8000 :times #x31 15 1)))

(defun %nvm-rates (rom kind)
  "The BIOS's ranges of rates for memory of this KIND: a plist of settings each, :TIMING eleven words among them."
  (let* ((p (%nvp-p-table rom)) (ranges (%nvp-table rom p 4 #x11)) (timings (%nvp-table rom p 8 #x20)))
    (flet ((b (at) (%nvp-b rom at)))
      (let ((each (+ (b (+ ranges 2)) (* (b (+ ranges 3)) (b (+ ranges 4))))))
        (unless (and (>= (b (+ ranges 2)) #x12) (>= (b (+ ranges 3)) 10) (>= (b (+ timings 2)) #x33) (< kind (b (+ ranges 4)))) (error "the BIOS's memory tables are too short"))
        (loop for i below (b (+ ranges 5))
              for range = (+ ranges (b (+ ranges 1)) (* i each)) for chips = (+ range (b (+ ranges 2)) (* kind (b (+ ranges 3))))
              for times = (+ timings (b (+ timings 1)) (* (b chips) (+ (b (+ timings 2)) (* (b (+ timings 4)) (b (+ timings 3))))))
              unless (< (b chips) (b (+ timings 5))) do (error "the BIOS has no timings ~D" (b chips))
              collect (list* :timing (coerce (loop for k below 11 collect (%nvp-w rom (+ times (* 4 k)))) 'vector)
                             (loop for (name place byte low bits) in *nvm-settings*
                                   collect name collect (ldb (byte bits low) (%nvp-w rom (+ byte (ecase place (:range range) (:chips chips) (:times times))))))))))))

(defun %nvm-varies (rates)
  "The settings some two neighbouring ranges differ in.  One that is the same everywhere is left as the card has it: so does NVIDIA's driver."
  (loop for (name) in *nvm-settings* when (loop for (a b) on rates while b thereis (/= (getf a name) (getf b name))) collect name))

(defun %nvm-script (rom at kind)
  "The BIOS's script AT, run.  Those of the memory's ranges only write registers by the KIND of the memory's chips: nothing else is understood."
  (let ((kinds (%nvp-b rom (%nvm-bit rom #\M))))
    (loop (case (%nvp-b rom at)
            (#x71 (return))
            (#x8F (let ((to (%nvp-w rom (+ at 1))) (by (%nvp-b rom (+ at 5))) (n (%nvp-b rom (+ at 6))))
                    (incf at 7)
                    (loop repeat n do (nv-w to (%nvp-w rom (+ at (* 4 kind)))) (incf at (* 4 kinds)) (incf to by))))
            (t (error "the BIOS's script at ~X does what is not understood" at))))))

;;; ---- what the link between card and chips is trained with ------------------------------------------------------------

(defun %nvm-patterns (rom kind)
  "The BIOS's patterns, (type . 256 numbers) each."
  (let* ((m (%nvm-bit rom #\M)) (uses (%nvp-w rom (+ m 5))) (data (%nvp-w rom (+ m 9))) (out nil))
    (flet ((b (at) (%nvp-b rom at)))
      (unless (and (= (b uses) #x10) (= (b data) #x10)) (error "the BIOS's training tables are not ones that are understood"))
      (flet ((entry (i) (unless (< i (b (+ data 4))) (error "the BIOS has no pattern ~D" i)) (+ data (b (+ data 1)) (* i (+ (b (+ data 2)) (b (+ data 3)))))))
        (flet ((numbers (e)
                 (let* ((bits (logand (b e) 63)) (modulo (b (+ e 1))) (from (+ e (b (+ data 2)))))
                   (coerce (loop for i below 256 for at = (* (mod i modulo) bits)
                                 collect (ldb (byte bits 0) (ash (%nvp-w rom (+ from (floor at 8))) (- (mod at 8))))) 'vector))))
          (dotimes (i (b (+ uses 5)) out)
            (let* ((u (+ uses (b (+ uses 1)) (* i (+ (b (+ uses 2)) (* (b (+ uses 4)) (b (+ uses 3))))))) (type (logand (b u) 15)))
              (when (and (member type '(0 1 4 6 7 8 9)) (< kind (b (+ uses 4))))
                (let* ((e (entry (b (+ u (b (+ uses 2)) (* kind (b (+ uses 3))))))) (v (numbers e)))
                  (ecase (logand (b (+ e 2)) 7)
                    (1) (2 (let ((names (numbers (entry (b (+ e 3)))))) (setq v (map 'vector (lambda (x) (aref names x)) v)))))
                  (setq out (cons (cons type v) (remove type out :key #'car))))))))))))

(defun %nvm-patterns-in (patterns)
  (flet ((p (type i) (aref (or (cdr (assoc type patterns)) (error "the BIOS has no training pattern ~D" type)) i)))
    (dotimes (i #x30)
      (dolist (j '(0 4))
        (nv-w (+ #x10F968 j) (ash i 8))
        (nv-w (+ #x10F920 j) (logior (ash (p 8 i) 4) (p 6 i))) (nv-w (+ #x10F918 j) (p 0 i))
        (nv-w (+ #x10F920 j) (logior #x100 (ash (p 9 i) 4) (p 7 i))) (nv-w (+ #x10F918 j) (p 1 i))))
    (dolist (j '(0 4)) (dotimes (i 256) (nv-w (+ #x10F968 j) i) (nv-w (+ #x10F900 j) (p 4 i))))))

(defun nvm-ready ()
  "The memory's tables read and what a change needs put in the card, once: *NVM*."
  (or *nvm*
      (let* ((rom (%nvp-rom)) (kind (%nvm-memory-kind rom (ldb (byte 4 2) (nv-r #x101000)))) (rates (%nvm-rates rom kind))
             (ranges (%nvp-w rom (+ (%nvp-p-table rom) 4))) (scripts (%nvp-w rom (+ ranges #x10))) (was (logand (nv-r #x10F65C) #xF0))
             (parts (loop for i below (nv-r #x22438) unless (logbitp i (nv-r #x22554)) collect i))
             (first nil) (dcb (%nvp-h rom #x36)) (gpio (%nvp-h rom (+ dcb 10))) (patterns (%nvm-patterns rom kind)))
        (flet ((line (tag) (loop for i below (%nvp-b rom (+ gpio 2)) for e = (+ gpio (%nvp-b rom (+ gpio 1)) (* i (%nvp-b rom (+ gpio 3))))
                                 ;; (register, what to put in it for "off" and for "on")
                                 when (= (%nvp-b rom (+ e 1)) tag)
                                   do (let ((how (%nvp-b rom (+ e 4))))
                                        (return (list (+ #xD610 (* 4 (logand (%nvp-b rom e) 63)))
                                                      (ash (logxor 2 (ldb (byte 2 4) how)) 12) (ash (logxor 2 (ldb (byte 2 6) how)) 12)))))))
          (dotimes (i (%nvp-b rom (+ ranges #x14)))
            (unless (= i (ash was -4)) (nv-mask #x10F65C #xF0 (ash i 4)) (%nvm-script rom (%nvp-w rom (+ scripts (* 4 i))) kind)))
          (nv-mask #x10F65C #xF0 was)
          (nv-mask #x10F584 #x11000000 0) (nv-w #x10ECC0 #xFFFFFFFF) (nv-mask #x10F160 0 #x10)
          (%nvm-patterns-in patterns)
          (setq *nvm* (list :rates rates :varies (%nvm-varies rates) :parts parts
                            ;; parts of the memory that are built unlike the first one, set by themselves
                            :odd (loop for i in parts for c = (nv-r (+ #x110204 (* i #x1000)))
                                       if (or (null first) (= first c)) do (setq first c) else collect i)
                            :reference (%nvm-pll-limits rom #x0C) :volts (line #x18) :level (line #x2E)))))))

;;; ---- the PLLs ------------------------------------------------------------------------------------------------------

(defun %nvm-pll-makes (fraction m n p clock)
  (floor (+ (* clock n) (ash (* (logand (+ fraction 4096) #xFFFF) clock) -13)) (* m p)))

(defun %nvm-reference-for (khz limits)
  "(n fraction m p) of the first PLL alone for KHZ."
  (destructuring-bind (ref low high least-m most-m least-n most-n least-p most-p highest) limits
    (let* ((p (max least-p (min most-p (floor highest khz)))) (to (min most-m (floor (+ ref low) low))) (from (min to (max least-m (floor (+ ref high) high)))))
      (loop for m from from to to for want = (* khz p m)
            do (multiple-value-bind (n rest) (floor want ref)
                 (when (< rest (floor ref 2)) (decf n))
                 (when (> n most-n) (return nil))
                 (when (>= n least-n) (return (list n (logand (- (floor (+ (ash (- want (* n ref)) 13) (floor ref 2)) ref) 4096) #xFFFF) m p))))))))

(defun %nvm-both-for (khz)
  "((n fraction m p) n2) of the two PLLs, one behind the other, for KHZ."
  (let ((best khz) (out nil) (upper nil))
    (loop for p from 7 downto 5
          do (loop for n from #x25 to #x2B for clock = (%nvm-pll-makes 0 1 n p 27000) for n2 = (floor khz clock)
                   do (loop for (n3 above) in (list (list n2 nil) (list (+ n2 1) t))
                            for off = (* (if above 1 -1) (- (%nvm-pll-makes #xF000 1 n3 1 clock) khz))
                            when (< off best) do (setq best off out (list n p n3) upper above))))
    (destructuring-bind (n p n2) out
      (let ((f (logand (floor (ash (* (floor best n2) p) 13) 27000) #xFFFF)))
        (list (list n (if upper (logand (- 1 f) #xFFFF) f) 1 p) n2)))))

;;; ---- a change's plan -----------------------------------------------------------------------------------------------

(defvar *nvm-plan* nil "The words so far, last first: 0 at value; 1 at mask wanted microseconds, a wait; 2 microseconds;
3, all others kept from the memory; 4, let to it again.")
(defvar *nvm-shadow* nil "What the registers will hold, (at . value) each.")

(defun %nvm-get (at) (let ((s (assoc at *nvm-shadow*))) (if s (cdr s) (nv-r at))))
(defun %nvm-op (&rest words) (dolist (w words) (push w *nvm-plan*)))
(defun %nvm-put (at v) (push (cons at v) *nvm-shadow*) (%nvm-op 0 at v))
(defun %nvm-mask (at clear set &optional always)
  "What was there; written only when that changes something."
  (let* ((was (%nvm-get at)) (to (logior (logandc2 was clear) set))) (when (or always (/= to was)) (%nvm-put at to)) was))
(defun %nvm-us (n) (%nvm-op 2 n))
(defun %nvm-until (at mask wanted us) (%nvm-op 1 at mask wanted us))

(defun %nvm-odd (at clear set copy)
  "Register AT of the parts built otherwise: SET, and COPY's bits as all the others will have them."
  (dolist (i (getf *nvm* :odd))
    (let ((a (+ #x110000 (logand at #xFFF) (* i #x1000))))
      (%nvm-op 0 a (logior (logandc2 (nv-r a) (logior clear copy)) (logand set clear) (logand (%nvm-get at) copy))))))

(defun %nvm-train (mask set)
  (%nvm-mask #x10F910 mask set) (%nvm-mask #x10F914 mask set)
  (when (logbitp 31 set) (dolist (i (getf *nvm* :parts)) (%nvm-until (+ #x110974 (* i #x1000)) 15 0 500))))

(defun %nvm-chips (rate khz)
  "What the chips' own registers must hold at RATE: (number value) each, and what register 1 is in the parts built otherwise."
  (let* ((words (getf rate :timing)) (wl (ldb (byte 5 7) (aref words 1))) (cl (ldb (byte 5 0) (aref words 1))) (wr (ldb (byte 7 16) (aref words 2)))
         (odd (getf *nvm* :odd)) (one nil))
    (unless (and (<= 1 wl 7) (<= 5 cl 36) (<= 4 wr 35)) (error "timings no GDDR5 can have"))
    (decf cl 5) (decf wr 4)
    (flet ((f (name) (getf rate name)) (chip (at clear set) (logior (logandc2 (nv-r at) clear) set)))
      (setq one (chip #x10F330 #xBF (logior (ash (- 1 (f :dll-off)) 7) (ash (f :t2e-c0) 4) (ash (f :t2e-03) 2) (f :t2f-03))))
      (values
       (list (list 0 (chip #x10F300 #xF7F (logior (ash (logand wr 15) 8) (ash (logand cl 15) 3) wl)))
             (list 1 (if odd (logior (logandc2 one #x30) (ash (f :t2e-30) 4)) one))
             (list 3 (chip #x10F338 #x20 (if (< khz 1000000) #x20 0)))
             (list 5 (chip #x10F340 4 (if (zerop (f :c7-02)) 4 0)))
             (list 6 (let ((was (nv-r #x10F344)))
                       (chip #x10F344 #xFF1 (logior (ash (if (zerop (f :c6)) (ldb (byte 8 4) was) (f :c6)) 4) (if (logbitp 0 was) 1 (f :c1-80))))))
             (list 7 (chip #x10F348 #x388 (logior (ash (f :c2-04) 8) (ash (f :c2-10) 7) (ash (f :c1-40) 3))))
             (list 8 (chip #x10F354 3 (logior (ash (logand wr 16) -3) (ash (logand cl 16) -4)))))
       one))))

(defun %nvm-plls (from fast pll n2)
  (destructuring-bind (n fraction m p) pll
    (let ((words (logior (ash p 16) (ash n 8) m)))
      (cond ((= from 2) (%nvm-mask #x1373F4 0 #x1100) (%nvm-mask #x1373F4 0 #x10)) (t (%nvm-mask #x1373F4 0 #x10010)))
      (%nvm-mask #x1373F4 3 0) (%nvm-mask #x1373F4 #x10 0)
      (unless (and (= (%nvm-get #x132024) words) (= (logand (%nvm-get #x132034) #xFFFF) fraction))
        (%nvm-mask #x132000 1 0) (%nvm-mask #x132020 1 0) (%nvm-put #x137320 0)
        (%nvm-mask #x132030 #xFFFF0000 (ash fraction 16)) (%nvm-mask #x132034 #xFFFF fraction)
        (%nvm-put #x132024 words) (%nvm-mask #x132028 #x80000 #x80000) (%nvm-mask #x132020 1 1)
        (%nvm-until #x137390 #x20000 #x20000 64) (%nvm-mask #x132028 #x80000 0))
      (cond (fast (%nvm-mask #x1373F4 #x10000 0) (%nvm-mask #x132000 0 #x80000000) (%nvm-mask #x132000 1 0)
                  (%nvm-mask #x132004 #x103FFFFF (logior (ash n2 8) 1)) (%nvm-mask #x132000 1 1)
                  (%nvm-until #x137390 2 2 64) (%nvm-mask #x1373F4 0 #x1100))
            (t (%nvm-mask #x1373F4 0 #x10100)))
      (%nvm-mask #x1373F4 0 #x10))))

(defun %nvm-from-plls (fast rate)
  (let ((v0 (getf rate :c3-c0)) (v1 (getf rate :c3-30)))
    (%nvm-put #x1373EC (logior (logandc2 (%nvm-get #x1373EC) #x30000) (ash v1 16)))
    (%nvm-mask #x1373F0 (if fast 1 2) 0)
    (cond (fast (%nvm-mask #x1373F4 3 2) (%nvm-mask #x1373F4 #x1100 0)) (t (%nvm-mask #x1373F4 3 1) (%nvm-mask #x1373F4 #x10000 0)))
    (%nvm-mask #x10F800 #x30 (ash (logxor v0 v1) 4))))

(defun nvm-plan (rate khz)
  "The words, in order, that take the memory to KHZ with the settings RATE."
  (let* ((*nvm-plan* nil) (*nvm-shadow* nil) (fast (> khz (car (last (getf *nvm* :reference))))) (from (logand (nv-r #x1373F4) 15))
         (plls (if fast (%nvm-both-for khz) (list (or (%nvm-reference-for khz (getf *nvm* :reference)) (error "no PLL setting makes ~D kHz" khz)) 0)))
         (words (getf rate :timing)) (levels (getf *nvm* :level)) (volts (getf *nvm* :volts)) (data 0) (mask 0))
    (labels ((f (name) (getf rate name)) (on (name) (plusp (getf rate name))) (varies (name) (member name (getf *nvm* :varies)))
             (bits (&rest pairs) (loop for (yes set) on pairs by #'cddr sum (if yes set 0)))
             (line (l on us) (when l (let ((to (if on (third l) (second l)))) (unless (= (logand (%nvm-get (first l)) #x3000) to) (%nvm-mask (first l) #x3000 to) (%nvm-put #xD604 1) (%nvm-us us)))))
             (chip (at clear set) (%nvm-mask at clear (logand set #xFFFFFFFF)))
             (plls () (%nvm-plls from fast (first plls) (second plls))))
      (multiple-value-bind (chips one-odd) (%nvm-chips rate khz)
        (flet ((mr (n) (second (assoc n chips))))
          (%nvm-mask #x10F808 0 #x40000000)
          ;; nobody else at the memory
          (%nvm-op 3)
          (%nvm-put #x62C000 #x0F0F0000)
          (unless (= (logand (mr 1) #x3C) #x30)
            (chip #x10F330 #x3C (logand (mr 1) #x3C)) (%nvm-odd #x10F330 #x3C (logand one-odd #x3C) 0))
          (unless (on :c2-08) (line levels t 20))
          (%nvm-mask #x10F200 #x800 0)
          (%nvm-train #x01020000 #x000C0000)
          ;; the chips keep themselves alive from here on
          (%nvm-put #x10F210 0) (%nvm-us 1) (%nvm-put #x10F310 1) (%nvm-us 1)
          (%nvm-mask #x10F200 0 #x80000000) (%nvm-put #x10F314 1) (%nvm-mask #x10F200 #x80000000 0)
          (%nvm-put #x10F090 #x61) (%nvm-put #x10F090 #xC000007F) (%nvm-us 1)
          (%nvm-put #x10F698 0) (%nvm-put #x10F69C 0)
          (let ((high (logbitp 23 (%nvm-get #x10F978))))
            (setq data (logior #x30000 (bits high #x40000) #x800807E0) mask #x800F07E0)
            (setq data (logandc2 data (logior (aref #(#x400 #x80000000 #x100 #x40) (f :c3-c0)) (aref #(#x200 #x80000 #x80 #x20) (f :c3-30)))))
            (setq mask (logior mask (bits (on :c2-80) #x03000000 (on :c2-40) #x2000 (on :c7-10) #x4000)
                               (if (on :c7-08) 3 (logior #x34000000 (bits high #x40000000)))))
            (%nvm-mask #x10F824 mask data))
          (%nvm-mask #x132040 #x10000 0)
          ;; the clock, when it slows down, before the voltage; otherwise after
          (cond ((and (= from 2) (not fast))
                 (%nvm-mask #x10F808 #x80000 0) (%nvm-mask #x10F200 #x18008000 #x8000) (%nvm-mask #x10F800 0 4)
                 (%nvm-mask #x10F830 #x8000 #x01040010) (%nvm-mask #x10F830 #x01000000 0)
                 (plls) (%nvm-mask #x1373F0 2 1) (%nvm-from-plls nil rate) (%nvm-mask #x10F830 #xC00000 #x240001))
                ((not fast) (plls) (%nvm-from-plls nil rate)))
          (line volts (not (on :c2-04)) 64)
          (when (or (on :c2-40) (on :c7-10)) (%nvm-mask #x132040 #x10000 #x10000) (%nvm-us 20))
          (cond ((and fast (/= from 2))
                 (%nvm-mask #x10F800 4 0) (%nvm-mask #x1373F0 0 2) (%nvm-mask #x10F830 #x800001 #x408010)
                 (plls) (%nvm-from-plls t rate) (%nvm-mask #x10F808 0 #x80000) (%nvm-mask #x10F200 #x808000 #x800000))
                (fast (%nvm-mask #x10F800 4 0) (plls) (%nvm-from-plls t rate)))
          (when (and (not fast) (on :c7-40)) (%nvm-mask #x10F670 0 #x80000000))
          ;; the controller's settings
          (%nvm-put #x10F65C (* #x11 (f :r11)))
          (%nvm-put #x10F6B8 (* #x01010101 (f :c9))) (%nvm-put #x10F6BC (* #x01010101 (f :c9)))
          (unless (on :c7-08)
            (let ((v (if (on :c7-04) 0 (* #x01010101 (f :c4))))) (%nvm-put #x10F698 v) (%nvm-put #x10F69C v)))
          (unless fast (%nvm-mask #x10F694 #xFF00FF00 (* #x01000100 (f :c4)) t))
          (%nvm-mask #x10F60C #x80 (bits (and fast (on :c8-10)) #x80))
          (%nvm-mask #x10F824 #x70000 (logior (bits (not (on :c2-80)) #x03000000 (not (on :c2-40)) #x2000 (not (on :c7-10)) #x4000) (if (on :c7-08) #x74000000 3)))
          (%nvm-mask #x10F200 #x1000 (bits (not (on :c1-08)) #x1000))
          (when (logbitp 31 (%nvm-get #x10F670)) (%nvm-us 10) (%nvm-mask #x10F670 #x80000000 0))
          (%nvm-mask #x10F82C #x100000 (bits (on :c8-01) #x100000))
          (%nvm-mask #x10F830 #x7000 (bits (on :c8-08) #x2000 (on :c8-04) #x1000 (on :c8-02) #x4000))
          (loop for (at i) in '((#x10F248 10) (#x10F290 0) (#x10F294 1) (#x10F298 2) (#x10F29C 3) (#x10F2A0 4) (#x10F2A4 5) (#x10F2A8 6) (#x10F2AC 7) (#x10F2CC 8) (#x10F2E8 9))
                do (%nvm-mask at #xFFFFFFFF (aref words i)))
          (when (varies :c8-20) (%nvm-mask #x10F200 #x01000000 (bits (on :c8-20) #x01000000)))
          (%nvm-mask #x10F604 (bits (varies :c2-03) #x300 (varies :c1-10) #x70000000)
                     (logior (if (varies :c2-03) (ash (f :c2-03) 8) 0) (bits (and (varies :c1-10) (on :c1-10)) #x70000000)))
          (loop for (at name) in '((#x10F614 :c1-01) (#x10F610 :c1-02))
                do (%nvm-mask at (bits (varies :t30-07) #x70000000 (varies name) #x100)
                              (logior (if (varies :t30-07) (ash (f :t30-07) 28) 0) (bits (and (varies name) (on name)) #x100))))
          (setq mask #x33F00000 data (bits (not (on :c1-04)) #x20200000 (not (on :c7-80)) #x12800000))
          (cond ((not (on :c3-f0)) (setq mask (logior mask #x40000020) data (logior data 4)))
                ((on :r8-0c) (setq mask (logior mask 4)) (if (on :c7-80) (setq data (logior data #x20)) (setq mask (logior mask #x20)))))
          (%nvm-mask #x10F808 mask data)
          (%nvm-put #x10F870 (* #x11111111 (f :c3-0f)))
          (setq mask (bits (varies :c2-03) 3 (varies :c1-10) 4)
                data (logior (if (varies :c2-03) (f :c2-03) 0) (bits (and (varies :c1-10) (on :c1-10)) 4)))
          (unless (= (logand (%nvm-mask #x100770 mask data) mask 4) (logand data 4))
            (%nvm-mask #x100750 8 8) (%nvm-put #x100710 0) (%nvm-until #x100710 #x80000000 #x80000000 200))
          (%nvm-mask #x100778 #x700 (logior (ash (f :t30-07) 8) (bits (on :c1-01) #x80000000)))
          (%nvm-mask #x10F250 #x3F0 (ash (f :t2c-3f) 4))
          (%nvm-mask #x10F24C #x7F000000 (ash (max (ldb (byte 7 24) (aref words 10)) (f :t2c-1fc0)) 24))
          (%nvm-mask #x10F224 #x1F0000 (ash (f :t30-f8) 16))
          (%nvm-mask #x10FEC4 #x041E0F07 (logior (ash (f :t31-0800) 26) (ash (f :t31-0780) 17) (ash (f :t31-0078) 8) (f :t31-0007)))
          (%nvm-mask #x10FEC8 #x27 (logior (ash (f :t31-8000) 5) (f :t31-7000)))
          ;; the chips woken, refreshed by the controller again
          (%nvm-put #x10F090 #x4000007E) (%nvm-us 2) (%nvm-put #x10F314 1) (%nvm-put #x10F310 1) (%nvm-put #x10F210 #x80000000)
          (when (and fast (on :c8-10))
            (let ((was (%nvm-mask #x10F294 #xFF000000 #x24000000)))
              (%nvm-train #xBC0E0000 #xA4010000) (%nvm-us 1) (%nvm-put #x10F294 was)))
          (chip #x10F338 #xFFF (mr 3)) (%nvm-put #x10F300 (mr 0)) (chip #x10F354 #xFFF (mr 8)) (%nvm-us 1)
          (chip #x10F330 #xFFF (mr 1)) (chip #x10F340 #xFFF (logandc2 (mr 5) 4)) (chip #x10F344 #xFFF (mr 6)) (chip #x10F348 #xFFF (mr 7))
          (when (on :c2-08) (line levels nil 20))
          (%nvm-mask #x10F200 0 #x80000000) (%nvm-put #x10F318 1) (%nvm-mask #x10F200 #x80000000 0) (%nvm-us 1)
          (%nvm-odd #x10F200 0 0 #x18808800)
          (%nvm-put #x10F978 (logior (logandc2 (%nvm-get #x10F978) #x46144) #xB (cond ((on :c7-08) #x40044) ((on :c7-04) 0) (t #x200C))))
          (unless fast (%nvm-put #x10F830 (logior (%nvm-get #x10F830) 1)))
          (%nvm-train #xBC0F0000 (if (on :c7-08) #xA40E0000 (logior #x88020000 (bits (on :c7-04) #x10000000 (not (on :r8-10)) #x80000))))
          (%nvm-us 1)
          (when fast (%nvm-mask #x10F800 4 4))
          (unless (= (chip #x10F340 4 (mr 5)) (mr 5)) (%nvm-us 1))
          (unless fast (%nvm-mask #x10F830 0 #x01000000) (%nvm-mask #x10F830 #x01000000 0))
          (when (on :c7-02) (%nvm-train #x80020000 #x01000000))
          (%nvm-op 4)
          (%nvm-put #x62C000 #x0F0F0F00)
          (setq data (bits (on :r8-01) #x800))
          (%nvm-mask #x10F200 #x800 data)
          (%nvm-odd #x10F200 0 0 #x18808800))))
    (coerce (nreverse *nvm-plan*) 'simple-vector)))

;;; ---- a change ------------------------------------------------------------------------------------------------------

(defun nvm-ticks () (modus-int::rdtsc))
(defun nvm-ticks-a-microsecond () (ceiling (modus-int::%pc-tsc-hz) 1000000))

(defun %nvm-around (rate)
  "The registers set outside a change, for RATE."
  (loop for (at . parts) in '((#x10F468 (:ra 9 12) (:r9 9 0)) (#x10F420 (:ra-04 1 0)) (#x10F430 (:ra-08 1 0)) (#x10F400 (:rb 5 0)) (#x10F410 (:rb-02 1 9))
                              (#x10F440 (:rd 8 16) (:rf 8 8)) (#x10F444 (:re 8 8) (:rb-08 1 7) (:rb-04 1 5)))
        do (let ((clear 0) (set 0))
             (loop for (name bits low) in parts
                   when (member name (getf *nvm* :varies)) do (setf (ldb (byte bits low) clear) -1 (ldb (byte bits low) set) (getf rate name)))
             (nv-mask at clear set))))

(defun nvm-rate-of (khz)
  (or (find-if (lambda (r) (<= (getf r :min) (floor khz 1000) (getf r :max))) (getf *nvm* :rates)) (error "the BIOS says nothing of memory at ~D kHz" khz)))

(defun nvm-steps (from to)
  "The settings to go through from FROM to TO, kHz: (settings . kHz) each.  Where the voltage or the like differs there is a halt between."
  (let* ((a (nvm-rate-of from)) (b (nvm-rate-of to)) (down (< to from)) (slow (copy-list (if down b a))) (other (if down a b)))
    (dolist (name '(:c2-04 :c2-03 :t30-07)) (setf (getf slow name) (getf other name)))
    (if (and (not down) (equalp slow a)) (list (cons b to)) (list (cons slow (if down to from)) (cons b to)))))

;;; What runs on the power processor.  The host puts the plan in its data memory and starts it.
(defparameter *nvm-io*
  '((:time #x02C) (:state #x040) (:took #x044) (:sizes #x108)      ; nanoseconds; two words the host sees
    (:bus-at #x7A0) (:bus-data #x7A4) (:bus-order #x7AC)
    (:lines #x7C0) (:lines-up #x7E0) (:lines-down #x7E4)))          ; line 2 holds the memory

(defparameter *nvm-program*
  '((defconstant plan 256)
    (defconstant doing 1)
    (defconstant finished 2)

    (defun order (what)
      (setf (io :bus-order) (logior #x10000 what))
      (loop while (logtest (io :bus-order) #x7000)))
    (defun reg (at)
      (setf (io :bus-at) at)
      (order 1)
      (io :bus-data))
    (defun (setf reg) (value at)
      (setf (io :bus-at) at)
      (setf (io :bus-data) value)
      (order #xF2))

    (defun hold ()
      "Keep everybody from the memory: 1 once nobody is at it."
      (setf (reg #x1620) (logand (reg #x1620) #xFFFFF55D))
      (setf (reg #x1620) (logand (reg #x1620) #xFFFFFFFE))
      (setf (reg #x26F0) (logand (reg #x26F0) #xFFFFFFFE))
      (setf (io :lines-up) 4)
      (let ((from (io :time)))
        (loop until (or (logbitp 2 (io :lines)) (> (- (io :time) from) 1000000))))
      (logbitp 2 (io :lines)))
    (defun let-go ()
      (setf (io :lines-down) 4)
      (let ((from (io :time)))
        (loop until (or (not (logbitp 2 (io :lines))) (> (- (io :time) from) 1000000))))
      (setf (reg #x26F0) (logior (reg #x26F0) 1))
      (setf (reg #x1620) (logior (reg #x1620) 1))
      (setf (reg #x1620) (logior (reg #x1620) #xAA2)))

    (defun start ()
      (setf (special :stack) (ash (ldb (byte 9 9) (io :sizes)) 8))
      (setf (io :state) doing)
      (let ((at plan) (from 0) (late 0) (begun 0) (on 1))
        (loop until (or (zerop on) (= (mem at) 5))
              do (case (mem at)
                   (0 (setf (reg (mem (+ at 4))) (mem (+ at 8)))
                      (incf at 12))
                   (1 (setq from (io :time))
                      (loop until (or (= (logand (reg (mem (+ at 4))) (mem (+ at 8))) (mem (+ at 12)))
                                      (and (> (- (io :time) from) (mem (+ at 16)))
                                           (setq late at))))
                      (incf at 20))
                   (2 (setq from (io :time))
                      (loop while (<= (- (io :time) from) (mem (+ at 4))))
                      (incf at 8))
                   (3 (setq begun (io :time))
                      (cond ((hold) (incf at 4))
                            (t (let-go)               ; somebody is and stays at it: nothing is changed
                               (setq late at)
                               (setq on 0))))
                   (4 (let-go)
                      (setf (io :took) (- (io :time) begun))
                      (incf at 4))))
        ;; where a wait had no end
        (setf (io :state) (logior finished (ash late 8))))
      (sleep-between-interrupts))))

(defvar *nvm-code* nil)
(defun %nvm-code ()
  (or *nvm-code* (setq *nvm-code* (let ((*nvf-io* *nvm-io*) (*nvf-io-shift* 0)) (multiple-value-list (nvf-compile *nvm-program*))))))

(defun %nvm-words (plan)
  "PLAN as the program reads it, times in nanoseconds, with its end."
  (let ((out nil) (i 0) (n (length plan)))
    (flet ((next () (prog1 (svref plan i) (incf i))))
      (loop while (< i n)
            do (let ((op (next)))
                 (push op out)
                 (ecase op
                   (0 (push (next) out) (push (next) out))
                   (1 (push (next) out) (push (next) out) (push (next) out) (push (* 1000 (next)) out))
                   (2 (push (* 1000 (next)) out))
                   ((3 4))))))
    (push 5 out)
    (coerce (nreverse out) 'simple-vector)))

(defun %nvm-power-reset ()
  "The power processor stopped and as new."
  (nv-w #x10A014 #xFFFF)
  (nv-mask #x200 #x2000 0) (nv-r #x200) (nv-mask #x200 #x2000 #x2000) (nv-r #x200)
  (unless (%nv-wait (lambda () (zerop (logand (nv-r #x10A10C) 6))) 100) (error "the power processor does not come back")))

(defun %nvm-power-kept ()
  "The BIOS's program, code and data, as it is now."
  (nv-w #x10A014 #xFFFF)
  (flet ((words (order data n)
           (let ((v (make-array n)))
             (nv-w order #x02000000)
             (dotimes (i n v) (setf (svref v i) (nv-r data))))))
    (let ((sizes (nv-r #x10A108)))
      (list (words #x10A180 #x10A184 (* 64 (logand sizes #x1FF))) (words #x10A1C0 #x10A1C4 (* 64 (ldb (byte 9 9) sizes)))))))

(defun %nvm-power-start () (nv-w #x10A10C 0) (nv-w #x10A104 0) (nv-w #x10A100 2))
(defun %nvm-power-back (kept)
  (%nvm-power-reset)
  (%nvg-falcon #x10A000 (first kept) (second kept))
  (%nvm-power-start))

(defun %nvm-blank ()
  "Waits for the screen's next pause between two pictures, so that the change shows as little as can be."
  (let ((head (loop for h below 4 when (plusp (logand (nv-r (+ #x616340 (* h #x800))) #xFFFF)) do (return h))))
    (when head
      (flet ((line () (logand (nv-r (+ #x616340 (* head #x800))) #xFFFF)))
        ;; the count goes back to nothing where a picture's lines begin or end; either is close enough
        (let ((last (line))) (%nv-wait (lambda () (let ((l (line))) (prog1 (< l last) (setq last l)))) 40))))))

(defun %nvm-alone (ticks)
  "Start the program and look away for TICKS.  Nothing else runs meanwhile: the main thread gives way only when it waits."
  (declare (type fixnum ticks))
  (%nvm-blank)                          ; and by its reads what was written before is there
  (nv-r 0)
  (%nvm-power-start)
  (let ((end (+ (the fixnum (nvm-ticks)) ticks))) (declare (type fixnum end)) (loop until (> (the fixnum (nvm-ticks)) end))))

(defun %nvm-run (plan)
  "PLAN carried out: the microseconds the memory was kept from everybody, or, had a wait no end, minus the place of what
came after its number among the words.  The card must not be touched before it is over, and cannot say so: the host waits several times as long as a change
takes."
  (declare (type simple-vector plan))
  (let ((words (%nvm-words plan)) (code (%nvm-code)))
    (when (> (length words) 2048) (error "too long a plan"))
    (%nvm-power-reset)
    (%nvg-falcon #x10A000 (first code) (second code))
    (nv-w #x10A1C0 (+ #x01000000 256))
    (dotimes (i (length words)) (nv-w #x10A1C4 (svref words i)))
    (%nvm-alone (* 5000 (nvm-ticks-a-microsecond)))
    (let ((state (nv-r #x10A040)))
      (cond ((/= (logand state #xFF) 2) (error "the power processor did not finish: ~X" state))
            ((plusp (ash state -8))
             (let ((at (- (ash state -10) 64)))
               (when (= (svref plan at) 3) (error "somebody stays at the memory: its clock is as it was"))
               (- (+ at 1))))
            (t (floor (nv-r #x10A044) 1000))))))

(defun nvm-clock ()
  "The memory's rate as its registers have it, kHz."
  (flet ((pll (at reference fraction)
           (let ((c (nv-r (+ at 4)))) (%nvm-pll-makes fraction (max 1 (ldb (byte 8 0) c)) (ldb (byte 8 8) c) 1 reference))))
    (let ((first (floor (pll #x132020 27000 (logand (nv-r #x132034) #xFFFF)) (max 1 (ldb (byte 6 16) (nv-r #x132024))))))
      (ecase (logand (nv-r #x1373F4) 15) (1 first) (2 (pll #x132000 first #xF000))))))

(defun nvm-speed (khz)
  "The memory at KHZ, one of the BIOS's rates: (:khz K :us U...), U how long nobody could use the memory in each change."
  (nvm-ready)
  (let ((out nil) (kept (or (getf *nvm* :power) (setf (getf *nvm* :power) (%nvm-power-kept)))))
    (unwind-protect
         (loop for (rate . to) in (nvm-steps (nvm-clock) khz)
               do (let ((plan (nvm-plan rate to)))
                    (%nvm-around (nvm-rate-of 1000))
                    (let ((us (%nvm-run plan)))
                      (push us out)
                      (%nvm-around (nvm-rate-of to))
                      (when (minusp us) (%nv-say "memory at ~D kHz: register ~X did not say so in time" to (svref plan (- us)))))))
      (%nvm-power-back kept))
    (let ((is (nvm-clock)))
      (unless (<= (abs (- is khz)) (floor khz 500)) (error "the memory runs at ~D kHz, not ~D" is khz))
      (setf (getf *nvm* :at) khz)
      (list :khz is :us (reverse out)))))

(defvar *nvm-auto* t "Whether NVM-FOLLOW changes anything: NIL to leave the memory alone, or why it no longer can.")
(defun nvm-follow (fast)
  "The memory at the rate of the BIOS's fastest state or of its slowest."
  (when (eq *nvm-auto* t)
    (handler-case
        (let* ((rates (loop for s in (getf (nvp-ready) :states) collect (sixth s))) (to (reduce (if fast #'max #'min) rates)))
          (nvm-ready)
          (unless (<= (abs (- (nvm-clock) to)) (floor to 500)) (nvm-speed to)))
      (error (c)
        (setf *nvm-auto* (format nil "~A" c))
        (%nv-say "the memory's speed is left alone: ~A" c)))))
