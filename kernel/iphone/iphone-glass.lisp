;;;; iphone-glass.lisp -- glass.wm on the iPhone's screen (boards iphone3g and iphone4).
;;;;
;;;; The boot payload's last entry (kernel/iphone/iphone-payload.lisp): glass, scribe and
;;;; glass/wm-core are loaded already, natively with the arm32 tier.  (DESK) runs the window
;;;; manager on the screen (the 3G's 320 x 480, the 4's 640 x 960) until Ctrl-] arrives on the
;;;; console; the REPL follows.
;;;;
;;;; THE SCREEN: the frame buffer at VA #x0E000000 (the board's screen file), a word a pixel, #x00RRGGBB
;;;; -- glass's own -- so a damaged row is one BULK-MOVE of kind 2 (translate-arm32).
;;;; INPUT: the touch screen (kernel/iphone/iphone-touch.lisp), a finger as the first button;
;;;; and UART0 (the dock connector's serial pins; a harness under qemu-ios):
;;;;   a byte #x20..#x7E      that key, down and up (its keysym is its code)
;;;;   CR / LF, BS / DEL, TAB, ESC   Return, BackSpace, Tab, Escape
;;;;   #x10 X0 X1 Y0 Y1 M     the pointer at (X, Y) (16-bit little-endian) with buttons M
;;;;                          (bit 0 the first) -- a touch, as the screen will report one
;;;;   #x1D (Ctrl-])          back to the REPL
;;;; The pointer is drawn over the frame (a screen needs one; an RFB client draws its own).

(in-package :cl-user)

;; the board's (kernel/iphone/iphone-screen.lisp, kernel/iphone4/iphone4-screen.lisp)
(defconstant +screen+ (first (modus-int::iphone-screen-geometry)))
(defconstant +screen-w+ (second (modus-int::iphone-screen-geometry)))
(defconstant +screen-h+ (third (modus-int::iphone-screen-geometry)))
(defconstant +uart+ (fourth (modus-int::iphone-screen-geometry)))
(defconstant +scratch+ (fifth (modus-int::iphone-screen-geometry))
  "Past the pixels: +0 the board desk's flag, +#x10 the host's universal time.")
;; a board whose screen or console is not the iPhones' says so (the Palm Tungsten|E2's
;; kernel/palm/palm-screen.lisp: (:PIXEL :RGB565 :UART :PXA)); the iPhones' is a word a pixel,
;; #x00RRGGBB, and a Samsung UART
(defparameter *rgb565* (eq (getf (seventh (modus-int::iphone-screen-geometry)) :pixel) :rgb565))
(defparameter *pxa-uart* (eq (getf (seventh (modus-int::iphone-screen-geometry)) :uart) :pxa))
;; a lean payload (vessel tools/iphone/iphone-payload.py --lean, the Tungsten|E2's) has no terminal
;; and no REPL window, and the station clock: the names are looked up, not read
(defun %glass-sym (name package)
  "PACKAGE's NAME when it names a function (glass's packages.lisp makes every package, so a
   symbol can be there with its file left out of the payload), else NIL."
  (let* ((p (find-package package)) (s (and p (find-symbol name p))))
    (and s (fboundp s) s)))
(defparameter *lean* (null (%glass-sym "REPL-APP" "GLASS-REPL"))
  "No REPL window in this payload: a small heap.  Nothing is translated ahead (the first call
   translates), and the warm-up opens the clocks alone.")

(defun desk-fonts ()
  "glass's faces from the payload's bytes (glass/text would read them from scribe's
   directory; the phone has no files)."
  (let ((r (modus-int::iphone-file "LiberationSans-Regular.ttf"))
        (b (modus-int::iphone-file "LiberationSans-Bold.ttf"))
        (m (modus-int::iphone-file "IosevkaTerm-Regular.ttf")))
    (when r (setf glass::*font-regular* (scribe:open-font r)))
    (when b (setf glass::*font-bold* (scribe:open-font b)))
    (let ((fonts (and (find-package "GLASS-TERM") (find-symbol "*TERM-FONTS*" "GLASS-TERM"))))
      (when (and m fonts (boundp fonts)) (setf (symbol-value fonts) (list (scribe:open-font m)))))
    (and r b t)))

(defun desk-blit (fb x0 y0 x1 y1)
  "FB's pixels [X0, X1) x [Y0, Y1) to the screen, a row a BULK-MOVE."
  (let* ((px (glass::fb-pixels fb)) (w (glass::fb-width fb))
         (x0 (max 0 x0)) (x1 (min x1 +screen-w+)) (n (- x1 x0))
         (y0 (max 0 y0)) (y1 (min y1 +screen-h+)))
    (when (and (> n 0) (> y1 y0))
      (if *rgb565*
          ;; 16 bits a pixel: each converted (kernel/palm/palm-lcd.lisp)
          (modus-int::palm-blit-pixels px w 0 0 x0 y0 (1- x1) (1- y1))
          (loop for y from y0 below y1
                do (modus-int::%bulk-move (+ +screen+ (* 4 (+ (* y +screen-w+) x0))) 0
                                          px (+ (* y w) x0) n 2))))))

;;; --- the pointer -------------------------------------------------------------------
(defparameter *arrow*
  '("2          " "22         " "212        " "2112       " "21112      "
    "211112     " "2111112    " "21111112   " "211111112  " "2111111112 "
    "21111122222" "2112112    " "212 2112   " "22  2112   " "2    2112  " "     222   "))
(defvar *under* (make-array 176 :initial-element 0))
(defvar *under-at* nil)
(defvar *px* 160)
(defvar *py* 240)

(defun %spx (x y) (+ +screen+ (* (if *rgb565* 2 4) (+ (* y +screen-w+) x))))
(defun %sget (a)
  (if *rgb565*
      (modus-int::mem-ref a :u16)
      (+ (* 65536 (modus-int::mem-ref (+ a 2) :u16)) (modus-int::mem-ref a :u16))))
(defun %sput (a v)
  (if *rgb565*
      (setf (modus-int::mem-ref a :u16) v)
      (setf (modus-int::mem-ref a :u16) (logand v #xFFFF)
            (modus-int::mem-ref (+ a 2) :u16) (ash v -16))))

(defun pointer-hide ()
  (when *under-at*
    (destructuring-bind (x . y) *under-at*
      (dotimes (r 16)
        (dotimes (c 11)
          (let ((sx (+ x c)) (sy (+ y r)))
            (when (and (< sx +screen-w+) (< sy +screen-h+))
              (%sput (%spx sx sy) (svref *under* (+ (* r 11) c))))))))
    (setq *under-at* nil)))

(defun pointer-show (x y)
  (dotimes (r 16)
    (let ((line (nth r *arrow*)))
      (dotimes (c 11)
        (let ((sx (+ x c)) (sy (+ y r)))
          (when (and (< sx +screen-w+) (< sy +screen-h+))
            (let ((a (%spx sx sy)))
              (setf (svref *under* (+ (* r 11) c)) (%sget a))
              (case (char line c)
                (#\2 (%sput a #x000000))
                (#\1 (%sput a (if *rgb565* #xFFFF #xFFFFFF))))))))))
  (setq *under-at* (cons x y)))

;;; --- input ---------------------------------------------------------------------------
(defvar *in-p* nil "A pointer report is coming.")
(defvar *in* nil "Its bytes so far.")
(defvar *events* nil)
(defvar *leave* nil)

(defun %uart-byte ()
  "A byte from UART0 (a PXA's FFUART: LSR +#x14 bit 0, RBR +0), or NIL."
  (if *pxa-uart*
      (unless (zerop (logand (modus-int::mem-ref (+ +uart+ #x14) :u8) 1))
        (modus-int::mem-ref +uart+ :u8))
      (unless (zerop (logand (modus-int::mem-ref (+ +uart+ #x10) :u8) 1))
        (modus-int::mem-ref (+ +uart+ #x24) :u8))))

(defun %key (keysym)
  (setq *events* (append *events* (list (list :key t keysym) (list :key nil keysym)))))

(defun touch-poll ()
  "The touch screen's frames (kernel/iphone/iphone-touch.lisp) as pointer events: a finger is
   the first button."
  (loop
    (multiple-value-bind (ev x y) (if (fboundp 'modus-int::iphone-touch-poll)
                                      (modus-int::iphone-touch-poll)
                                      nil)
      (unless ev (return))
      (setq *px* x *py* y)
      (setq *events* (append *events* (list (list :pointer (if (eq ev :up) 0 1) x y)))))))

(defun input-poll ()
  (touch-poll)
  (loop for b = (%uart-byte) while b
        do (cond
             (*in-p*
              (setq *in* (append *in* (list b)))
              (when (= (length *in*) 5)
                (destructuring-bind (x0 x1 y0 y1 m) *in*
                  (setq *px* (min (1- +screen-w+) (+ x0 (* 256 x1)))
                        *py* (min (1- +screen-h+) (+ y0 (* 256 y1))))
                  (setq *events* (append *events* (list (list :pointer m *px* *py*)))))
                (setq *in-p* nil *in* nil)))
             ((= b #x10) (setq *in-p* t *in* nil))
             ((= b #x1D) (setq *leave* t))
             ((or (= b 13) (= b 10)) (%key #xFF0D))
             ((or (= b 8) (= b 127)) (%key #xFF08))
             ((= b 9) (%key #xFF09))
             ((= b 27) (%key #xFF1B))
             ((<= 32 b 126) (%key b)))))

;;; --- the desk ------------------------------------------------------------------------
(defvar *fb* nil)
(defvar *wm* nil)

(defun desk-make ()
  (desk-fonts)
  (setq *fb* (glass:make-framebuffer +screen-w+ +screen-h+ 0)
        *wm* (glass.wm:make-wm *fb*))
  (dolist (a glass.desk:*standard-apps*)
    (unless (string= (first a) "Media")
      (glass.wm:wm-register-app *wm* (first a) (second a)
                                :width (min 300 (getf (cddr a) :width 400))
                                :height (min 300 (getf (cddr a) :height 300)))))
  (let ((repl (%glass-sym "REPL-APP" "GLASS-REPL")))
    (when repl (glass.wm:wm-register-app *wm* "Lisp" repl :width 304 :height 300)))
  ;; glass's railway station clock, where the payload has it (the kiln desk's registration)
  (let ((clock (%glass-sym "STATION-CLOCK-APP" "GLASS.DESK")))
    (when clock
      (let ((side (min 300 (- +screen-w+ 20) (- +screen-h+ 40))))
        (glass.wm:wm-register-app *wm* "Station Clock" (lambda (fb) (funcall clock fb :zone 0))
                                  :width side :height side :density-aware t))))
  (glass.wm:wm-redraw *wm*)
  *wm*)

(defun desk-present ()
  (let ((d (nth-value 1 (glass:fb-take-frame *fb*))))
    (when d
      (pointer-hide)
      (if (eq d :full)
          (desk-blit *fb* 0 0 +screen-w+ +screen-h+)
          (desk-blit *fb* (first d) (second d) (third d) (fourth d)))
      t)))

(defun desk-turn ()
  "One turn: input, the window manager, the screen.  T when nothing happened."
  (input-poll)
  (let ((moved nil) (events nil))
    (loop while *events*
          do (let ((e (pop *events*)))
               (setq events t)
               (case (first e)
                 (:pointer (glass.wm:wm-pointer *wm* (second e) (third e) (fourth e)) (setq moved t))
                 (:key (glass.wm:wm-key *wm* (second e) (third e))))))
    (glass.wm:wm-tick *wm*)
    (let ((painted (desk-present)))
      (when (or painted moved (null *under-at*))
        (pointer-hide)
        (pointer-show *px* *py*))
      (not (or events painted)))))

;;; translation while idle: a module at a time, through COMPILE's own step (ppcmac-desk's)
(defvar *jit-todo* :unset)
(defun %jit-pending-names ()
  (let ((todo nil))
    (maphash (lambda (k v) (unless (modus-int::%narm-done-p (first v)) (push k todo)))
             modus-int::*jit-module-registry*)
    todo))
(defun desk-idle-jit ()
  (when (eq *jit-todo* :unset) (setq *jit-todo* (or (ignore-errors (%jit-pending-names)) nil)))
  (let ((end (+ (get-internal-real-time) (floor internal-time-units-per-second 50))))
    (loop while (and *jit-todo* (< (get-internal-real-time) end))
          do (ignore-errors (modus-int::%jit-eager-all (pop *jit-todo*))))))

(defvar *rewarmed* nil "This boot's warm-up done (NIL again in every restored core).")

(defun desk-host-time ()
  "The clock from the host's universal time when the harness started the machine, which its
   loader left past the pixels, plus the seconds the machine has run since (the internal real
   time counts from boot here): the desk can come up long after boot -- a Palm's payload is a
   quarter of an hour under QEMU -- and the word alone set the clock back by that."
  (let* ((a (+ +scratch+ #x10))
         (board (%glass-sym "BOARD-UNIVERSAL-TIME" "MODUS-INT"))
         (now (and board (funcall board)))
         (ut (+ (* 65536 (modus-int::mem-ref (+ a 2) :u16)) (modus-int::mem-ref a :u16))))
    ;; a board with its own clock (the Palm's RTC, kernel/palm/palm-screen.lisp) says: the word
    ;; past the pixels is the harness's only under QEMU, and on the device is anything
    (cond (now (modus-int::set-universal-time now))
          ((> ut 0)
           (modus-int::set-universal-time
            (+ ut (floor (get-internal-real-time) internal-time-units-per-second)))))))

(defun desk (&optional open)
  "glass.wm on the screen until Ctrl-] on the console, with the application labelled OPEN
   (\"Station Clock\") opened on it if given.  The first time after a core's
   restore it goes once more through what the desk does (DESK-WARM-UP), off screen: the
   first window after a restore cost ~3 s under qemu-ios (caches remade) and 20 ms after."
  (desk-host-time)
  (unless *rewarmed*
    (modus-int::write-string-serial "glass.wm: warming up") (modus-int::write-char-serial 10)
    (desk-warm-up)
    (setq *rewarmed* t))
  (unless *wm* (desk-make))
  (when open (glass.wm:wm-open *wm* open))
  ;; the screen on (the 4's display pipe is off out of reset; the 3G's window is re-aimed)
  (modus-int::iphone-lcd-init 0)
  ;; the board's own desk stops drawing the REPL's output over the screen
  (setf (modus-int::mem-ref +scratch+ :u16) 0)
  (glass.wm:wm-redraw *wm*)
  (setq *leave* nil)
  (modus-int::write-string-serial "glass.wm: up") (modus-int::write-char-serial 10)
  ;; no translation while idle here: the payload translated everything at load
  (loop (desk-turn)
        (when *leave* (return))))

;;; THE NETWORK (a build with MODUS_NET_BUILD + MODUS_SSH_BUILD, MODUS_NET_NOAUTO): (DESK-NET)
;;; brings up the USB Ethernet (kernel/iphone/iphone-usb.lisp) and DHCP, makes the synchronous
;;; SSH server's idle step (the kernel's YIELD seam) a desk turn, and gives the thread to the
;;; server: the screen, touch and SSH sessions share it.  Done after a core's restore, never
;;; before its save: the USB state lives in the controller, not in the core.
(defun %kernel-fn (name) (let ((s (find-symbol name "MODUS-INT"))) (and s (fboundp s) s)))

(defun desk-net-idle ()
  (handler-case (desk-turn) (error () nil)))

(defun desk-net-up ()
  "The NIC probed and an address from DHCP: T, else NIL."
  (let ((state (funcall (%kernel-fn "E1000-STATE-BASE"))) (dhcp (%kernel-fn "DHCP-CLIENT")))
    (dotimes (i 1024) (setf (modus-int::mem-ref (+ state (* i 8)) :u64) 0))
    (when (and dhcp (eql 1 (ignore-errors (modus.net:nic-probe))))
      (dotimes (attempt 4)
        (when (zerop (modus-int::mem-ref (+ state #x18) :u8))
          (desk-turn)
          (ignore-errors (funcall dhcp))))
      (let ((a (modus-int::mem-ref (+ state #x18) :u8)))
        (modus-int::write-string-serial "glass.wm: net ")
        (dotimes (k 4)
          (modus-int::print-dec (modus-int::mem-ref (+ state #x18 k) :u8))
          (modus-int::write-char-serial (if (= k 3) 10 46)))
        (not (zerop a))))))

(defun desk-net ()
  "The desk, with SSH: never returns while the server runs."
  (let ((boot (%kernel-fn "SSH-BOOT"))
        (yield (find-symbol "YIELD" "MODUS-INT"))
        (cell (find-symbol "*YIELD-FN*" "MODUS-INT")))
    (unless (and boot yield cell) (error "no SSH in this image"))
    (desk-host-time)
    (unless *rewarmed*
      (modus-int::write-string-serial "glass.wm: warming up") (modus-int::write-char-serial 10)
      (desk-warm-up)
      (setq *rewarmed* t))
    (unless *wm* (desk-make))
    (modus-int::iphone-lcd-init 0)
    (setf (modus-int::mem-ref +scratch+ :u16) 0)
    (glass.wm:wm-redraw *wm*)
    (desk-turn)
    (unless (desk-net-up) (error "no network"))
    (modus-int::%define-seam yield cell)
    (setf (fdefinition yield) (lambda () (desk-net-idle)))
    (modus-int::write-string-serial "glass.wm: up, ssh") (modus-int::write-char-serial 10)
    (funcall boot)))

;; At load: everything glass will run, translated now (the payload runs before a core is
;; saved, so the core carries it native) -- and then once through what the desk does: the
;; first root menu took 20 s under qemu-ios (glyphs rasterized, caches filled, dispatch set
;; up) and 3 ms after.  Done here, all of that is in the core.
(unless *lean*
  (let ((n (modus-int::%jit-eager-all)))
    (modus-int::write-string-serial "glass: translated ") (modus-int::print-dec n)
    (modus-int::write-string-serial " modules") (modus-int::write-char-serial 10)))
;; A lean payload (the Palm's) is not translated whole: its heap cannot hold every module's
;; bytecode and translation at once.  The warm-up below translates what the desk runs, on first
;; call; a saved core keeps that native and drops its bytecode (the freeze's NARM-PRUNE).

(defun desk-warm-up ()
  "The desk made (once: its fonts are parsed then), its root menu opened, every application
   opened, typed at and closed, so the first ones a person sees cost nothing."
  (unless *wm* (desk-make))
  (flet ((ptr (m x y) (glass.wm:wm-pointer *wm* m x y) (glass.wm:wm-tick *wm*))
         (ticks (n) (dotimes (i n) (glass.wm:wm-tick *wm*))))
    (ptr 1 160 (- +screen-h+ 80)) (ptr 0 160 (- +screen-h+ 80)) (ptr 1 5 5) (ptr 0 5 5)
    (dolist (app (if *lean* '("Clock" "Station Clock") '("Clock" "Notes" "Paint" "Lisp")))
      (glass.wm:wm-open *wm* app)
      (ticks 3)
      (dolist (k '(40 43 32 49 32 50 41 #xFF0D))
        (glass.wm:wm-key *wm* t k) (glass.wm:wm-key *wm* nil k))
      (ticks 3))
    (dolist (w (copy-list (glass.wm::wm-surfaces *wm*)))
      (glass.wm:wm-close *wm* w))
    ;; and no menu left open by the presses (a short screen's root menu opens at the second)
    (setf (glass.wm::wm-menu *wm*) nil)
    (ticks 2)
    (glass:fb-take-frame *fb*)
    t))

(handler-case (progn (desk-warm-up)
                     (modus-int::write-string-serial "glass: warmed up") (modus-int::write-char-serial 10))
  (error (c) (modus-int::write-string-serial "glass: warm-up: ") (princ c) (modus-int::write-char-serial 10)))

;; A LEAN payload's saved core (the Palm's: no serial line on the device to type (DESK) at)
;; comes up as the desk with the Station Clock open; Ctrl-] on a console leaves it for the REPL.
(when *lean*
  (setq modus-int::*core-restart-hook* (lambda () (desk "Station Clock"))))
