;;;; kindle-desk.lisp — a Lisp desk on a jailbroken Kindle's e-ink screen.
;;;;
;;;;   MODUS_EXTRA_SOURCE=host/kindle/kindle-desk.lisp \
;;;;     sbcl --dynamic-space-size 12288 --script mvm/build-arm32-cli.lisp
;;;;   then on the Kindle:  modus --dynamic-space-size 96 --eval '(kindle-desk)'
;;;;   (host/kindle/build-kindle.sh does both halves: image + KUAL extension.)
;;;;
;;;; Baked into the hosted arm32 image rather than run as a --script: scripts are
;;;; interpreted on arm32 (~30 us a loop turn under qemu), and a screen is a
;;;; million pixels.  Forms typed at the desk go through EVAL like the REPL's.
;;;;
;;;; THE SCREEN.  /dev/fb0, 8-bit grey (the Paperwhites from the PW2 on, the
;;;; Voyage, the Oasis): FBIOGET_VSCREENINFO / FSCREENINFO for the geometry, the
;;;; whole buffer mmap'd, then an mxcfb SEND_UPDATE for every rectangle drawn --
;;;; e-ink shows nothing until told.  Lab126 changed that ioctl's struct twice,
;;;; and the size is part of the ioctl number, so the desk tries each until one
;;;; is accepted (FBInk's eink/mxcfb-kindle.h is the reference for all three):
;;;;   :rex    80 bytes, #x4050462E  PW4, Basic 3 (KT4) -- the default guess
;;;;   :plain  72 bytes, #x4048462E  PW2, PW3, Voyage, KT2/KT3
;;;;   :zelda  88 bytes, #x4058462E  Oasis 2/3
;;;; Waveforms used: DU (1, black/white, fast) while typing, AUTO (257) for text,
;;;; GC16 (2) with a FULL update to clear ghosting -- the three numbers all three
;;;; structs agree on.  MODUS_KINDLE_EPDC=rex|plain|zelda skips the guessing.
;;;;
;;;; THE FIXNUM WALL.  An arm32 fixnum is 31 bits and MEM-REF addresses travel as
;;;; fixnums, so (1) the framebuffer is mapped at a fixed low address,
;;;; +KD-FB-ADDR+, in the hole between the image and the heap (a Kindle's mmap
;;;; would otherwise return #xB6...); (2) the update ioctls' numbers do not fit
;;;; SYSCALL3's tagged arguments, so they go through SYSCALL3-RAW with the
;;;; fixnum CMD/2, whose tagged bits ARE CMD (all three are even), and the
;;;; buffer the same way (page-aligned).  The raw result is only compared with 0.
;;;;
;;;; TOUCH.  Every /dev/input/eventN that opens is read non-blocking; ABS_MT_
;;;; POSITION_X/Y (or ABS_X/Y) and BTN_TOUCH / ABS_MT_TRACKING_ID make taps.  The
;;;; desk assumes the panel reports screen pixels (the PW2-PW4 do);
;;;; MODUS_KINDLE_TOUCH=swap,mx,my and MODUS_KINDLE_TOUCH_MAX=X,Y adapt it.  Each
;;;; device is EVIOCGRAB'd so the stopped framework does not queue the taps.
;;;;
;;;; THE HARNESS.  MODUS_KINDLE_FB=FILE draws into FILE (a shared mapping of a
;;;; regular file) instead of /dev/fb0, MODUS_KINDLE_FB_GEOM=WxH[xSTRIDE] gives its
;;;; shape (default the PW4's 1072x1448, stride 1088), updates are printed to
;;;; stderr as KINDLE-UPDATE lines instead of sent, the keys' rectangles are
;;;; printed as KINDLE-KEY lines, and MODUS_KINDLE_INPUT=PATH (a FIFO of raw
;;;; input_event records) is the only input device.  host/kindle/harness.py
;;;; drives it under qemu-arm.
;;;;
;;;; The font is a KFNT atlas (host/kindle/make-font.lisp: IosevkaTerm through
;;;; scribe), read from MODUS_KINDLE_FONT, default kindle-font.kfnt in the
;;;; current directory.

;;; ---- syscalls (ARM EABI) ----------------------------------------------------
(defconstant +kd-sys-read+ 3)
(defconstant +kd-sys-open+ 5)
(defconstant +kd-sys-close+ 6)
(defconstant +kd-sys-ioctl+ 54)
(defconstant +kd-sys-ftruncate+ 93)
(defconstant +kd-sys-mmap2+ 192)
(defconstant +kd-sys-munmap+ 91)

(defconstant +kd-fb-addr+ #x08000000 "Where the framebuffer is mapped: below the heap, above the image.")
(defconstant +kd-page-addr+ #x0C000000 "One scratch page: C strings, ioctl structs, input records.")
(defconstant +kd-cstr+ (+ #x0C000000 0))
(defconstant +kd-vinfo+ (+ #x0C000000 #x400))
(defconstant +kd-finfo+ (+ #x0C000000 #x500))
(defconstant +kd-upd+ (+ #x0C000000 #x600))
(defconstant +kd-ev+ (+ #x0C000000 #x800))     ; 64 input_event records of 16 bytes = #x400
(defconstant +kd-pollfds+ (+ #x0C000000 #xC00)) ; struct pollfd (fd, events, revents), 8 bytes each
(defconstant +kd-sys-poll+ 168)

(defvar *kd-page* nil)
(defvar *kd-fb-fd* -1)
(defvar *kd-fake* nil "T when drawing into a file for the harness.")
(defvar *kd-fb-len* 0)
(defvar *kd-epdc* nil "The update struct the kernel took: :rex :plain :zelda, or :none.")
(defvar *kd-input-fds* '())
(defvar *kd-quit* nil)

(defun kd-getenv (name)
  ;; Found at run time: SB-EXT:POSIX-GETENV written in baked source answers NIL (the build reads
  ;; it as its own SBCL's symbol), while the image's shim of that name reads the environment.
  (let ((v (funcall (find-symbol "POSIX-GETENV" "SB-EXT") name)))
    (and v (plusp (length v)) v)))

(defun kd-log (control &rest args)
  (apply #'format *error-output* control args)
  (terpri *error-output*)
  (finish-output *error-output*))

(defun kd-cstr (string)
  "STRING as a NUL-terminated C string in the scratch page; its address."
  (dotimes (i (length string))
    (setf (mem-ref (+ +kd-cstr+ i) :u8) (logand (char-code (char string i)) 255)))
  (setf (mem-ref (+ +kd-cstr+ (length string)) :u8) 0)
  +kd-cstr+)

(defun kd-open (path flags)
  (syscall3 +kd-sys-open+ (kd-cstr path) flags #o644))

(defun kd-mmap-at (addr len prot flags fd)
  "mmap2 at ADDR (a hint the kernel takes when the range is free).  ADDR or NIL."
  (let ((r (syscall6 +kd-sys-mmap2+ addr len prot flags fd 0)))
    (if (eql r addr) addr
        (progn (when (and (integerp r) (> r 0) (< r #x20000000))
                 (syscall3 +kd-sys-munmap+ r len 0))
               nil))))

(defun kd-raw-ioctl-ok-p (fd cmd addr)
  "ioctl(FD, CMD, ADDR) for a CMD that does not fit a tagged syscall argument
   (even CMD, page-aligned ADDR: see THE FIXNUM WALL).  T when it returned 0."
  (eql (syscall3-raw +kd-sys-ioctl+ (untag fd) (ash cmd -1) (ash addr -1)) 0))

(defun kd-u32 (addr) (+ (mem-ref addr :u16) (* 65536 (mem-ref (+ addr 2) :u16))))
(defun kd-put32 (addr v)
  (setf (mem-ref addr :u16) (logand v #xFFFF)
        (mem-ref (+ addr 2) :u16) (logand (ash v -16) #xFFFF)))

;;; ---- the framebuffer --------------------------------------------------------
(defun kd-parse-geom (s)
  "WxH or WxHxSTRIDE -> (values w h stride)."
  (let* ((x1 (position #\x s))
         (x2 (and x1 (position #\x s :start (1+ x1))))
         (w (parse-integer s :end x1))
         (h (parse-integer s :start (1+ x1) :end x2))
         (st (if x2 (parse-integer s :start (1+ x2)) (* 32 (ceiling w 32)))))
    (values w h st)))

(defun kd-open-fake (path)
  (multiple-value-bind (w h st) (kd-parse-geom (or (kd-getenv "MODUS_KINDLE_FB_GEOM") "1072x1448x1088"))
    (let ((fd (kd-open path (logior 2 #o100) )))   ; O_RDWR|O_CREAT
      (when (< fd 0) (error "kindle-desk: cannot open ~A" path))
      (syscall3 +kd-sys-ftruncate+ fd (* st h) 0)
      (setq *kd-fb-fd* fd *kd-fake* t *kd-w* w *kd-h* h *kd-stride* st
            *kd-fb-len* (* st h) *kd-epdc* :none)
      (unless (kd-mmap-at +kd-fb-addr+ (* st h) 3 1 fd)
        (error "kindle-desk: cannot map ~A at #x~X" path +kd-fb-addr+))
      (setq *kd-fb* +kd-fb-addr+))))

(defun kd-open-fb ()
  (let ((fd (kd-open "/dev/fb0" 2)))
    (when (< fd 0) (error "kindle-desk: cannot open /dev/fb0 (~D)" fd))
    (unless (and (eql (syscall3 +kd-sys-ioctl+ fd #x4600 +kd-vinfo+) 0)    ; FBIOGET_VSCREENINFO
                 (eql (syscall3 +kd-sys-ioctl+ fd #x4602 +kd-finfo+) 0))   ; FBIOGET_FSCREENINFO
      (error "kindle-desk: /dev/fb0 answers no screen info"))
    (let* ((xres (kd-u32 +kd-vinfo+)) (yres (kd-u32 (+ +kd-vinfo+ 4)))
           (yoff (kd-u32 (+ +kd-vinfo+ 20)))
           (bpp (kd-u32 (+ +kd-vinfo+ 24))) (grey (kd-u32 (+ +kd-vinfo+ 28)))
           (smem (kd-u32 (+ +kd-finfo+ 20))) (line (kd-u32 (+ +kd-finfo+ 44))))
      (kd-log "kindle-desk: fb0 ~Dx~D ~D bpp, grayscale ~D, line ~D, smem ~D, yoffset ~D"
              xres yres bpp grey line smem yoff)
      (unless (= bpp 8)
        (error "kindle-desk: fb0 is ~D bpp; this desk draws 8-bit grey (PW2 and later)" bpp))
      (setq *kd-fb-fd* fd *kd-w* xres *kd-h* yres *kd-stride* line *kd-fb-len* smem
            ;; GRAYSCALE_8BIT_INVERTED is 2 in Lab126's header; MODUS_KINDLE_INVERT=1 forces it.
            *kd-invert* (or (= grey 2) (and (kd-getenv "MODUS_KINDLE_INVERT") t)))
      (unless (kd-mmap-at +kd-fb-addr+ smem 3 1 fd)
        (error "kindle-desk: cannot map the framebuffer at #x~X" +kd-fb-addr+))
      (setq *kd-fb* (+ +kd-fb-addr+ (* yoff line))))))

;;; ---- e-ink updates ----------------------------------------------------------

(defun kd-fill-update (layout x y w h wf full)
  (dotimes (i 22) (kd-put32 (+ +kd-upd+ (* 4 i)) 0))
  (kd-put32 +kd-upd+ y) (kd-put32 (+ +kd-upd+ 4) x)
  (kd-put32 (+ +kd-upd+ 8) w) (kd-put32 (+ +kd-upd+ 12) h)
  (kd-put32 (+ +kd-upd+ 16) wf)
  (kd-put32 (+ +kd-upd+ 20) (if full 1 0))
  (kd-put32 (+ +kd-upd+ 24) *kd-marker*)
  (if (eq layout :plain)
      (progn (kd-put32 (+ +kd-upd+ 28) +kd-wf-du+)      ; hist_bw_waveform_mode
             (kd-put32 (+ +kd-upd+ 32) +kd-wf-gc16+)    ; hist_gray_waveform_mode
             (kd-put32 (+ +kd-upd+ 36) #x1000))         ; temp: TEMP_USE_AMBIENT
      (progn (kd-put32 (+ +kd-upd+ 28) #x1000)          ; temp, then flags dither quant = 0
             (kd-put32 (+ +kd-upd+ 72) +kd-wf-du+)      ; hist_bw (after the alt buffer)
             (kd-put32 (+ +kd-upd+ 76) +kd-wf-gc16+))))

(defun kd-layout-cmd (layout)
  (case layout (:rex #x4050462E) (:plain #x4048462E) (:zelda #x4058462E)))

(defun kd-update (x y w h &key (wf +kd-wf-auto+) full)
  "Show the rectangle (X Y W H) on the panel."
  (let ((x (max 0 x)) (y (max 0 y)))
    (setq w (min w (- *kd-w* x)) h (min h (- *kd-h* y)))
    (when (and (> w 0) (> h 0))
      (setq *kd-marker* (if (> *kd-marker* 100000) 1 (1+ *kd-marker*)))
      (cond (full (setq *kd-updates* 0)) ((/= wf +kd-wf-du+) (incf *kd-updates*)))
      (cond (*kd-fake* (kd-log "KINDLE-UPDATE ~D ~D ~D ~D ~D ~D ~A" x y w h wf (if full 1 0) *kd-update-source*))
            ((eq *kd-epdc* :none) nil)
            (*kd-epdc*
             (kd-fill-update *kd-epdc* x y w h wf full)
             (kd-raw-ioctl-ok-p *kd-fb-fd* (kd-layout-cmd *kd-epdc*) +kd-upd+))
            (t
             (dolist (layout (let ((forced (kd-getenv "MODUS_KINDLE_EPDC")))
                               (cond ((null forced) '(:rex :plain :zelda))
                                     ((string-equal forced "plain") '(:plain))
                                     ((string-equal forced "zelda") '(:zelda))
                                     (t '(:rex))))
                             (progn (kd-log "kindle-desk: no update ioctl accepted; the screen will not change")
                                    (setq *kd-epdc* :none)))
               (kd-fill-update layout x y w h wf full)
               (when (kd-raw-ioctl-ok-p *kd-fb-fd* (kd-layout-cmd layout) +kd-upd+)
                 (kd-log "kindle-desk: e-ink updates take the ~(~A~) struct" layout)
                 (setq *kd-epdc* layout)
                 (return))))))))

(defun kd-update-all () (kd-update 0 0 *kd-w* *kd-h* :wf +kd-wf-gc16+ :full t))


(defun kd-load-font (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8))))
      (read-sequence v s)
      (kd-make-font v))))

;;; ---- layout -----------------------------------------------------------------

(defun kd-layout ()
  (let ((ch (kfont-ch *kd-font*)))
    (setq *kd-header-h* (+ ch 24)
          *kd-clock-size* (* 2 (floor (min (floor *kd-w* 5/2) (floor *kd-h* 7/2)) 2))
          *kd-clock-x* *kd-margin*
          *kd-clock-y* (+ *kd-header-h* 12)
          *kd-panel-h* (+ *kd-clock-size* 24)
          *kd-key-h* (max 64 (floor (* *kd-h* 13) 200))
          *kd-kb-top* (- *kd-h* (* 5 *kd-key-h*) *kd-margin*)
          *kd-input-y* (- *kd-kb-top* ch 20)
          *kd-trans-y* (+ *kd-header-h* *kd-panel-h* 12)
          *kd-trans-rows* (floor (- *kd-input-y* 12 *kd-trans-y*) ch)
          *kd-cols* (floor (- *kd-w* (* 2 *kd-margin*)) (kfont-cw *kd-font*)))
    (let ((ew (+ (kd-text-width "exit") 32)))
      (setq *kd-exit-box* (list (- *kd-w* ew *kd-margin*) 6 ew (- *kd-header-h* 12))))))

;;; ---- the keyboard -----------------------------------------------------------
;;; A key is a string (typed as it is) or a keyword.  Units: 1 for a character.
(defvar *kd-layer* :abc)
(defvar *kd-shift* nil)
(defvar *kd-keys* '() "The drawn keys: (x y w h key).")

(defparameter +kd-rows-abc+
  '(("1" "2" "3" "4" "5" "6" "7" "8" "9" "0")
    ("q" "w" "e" "r" "t" "y" "u" "i" "o" "p")
    ("a" "s" "d" "f" "g" "h" "j" "k" "l" "-")
    (:shift "z" "x" "c" "v" "b" "n" "m" "'" :del)
    (:sym "(" :space ")" :enter)))
(defparameter +kd-rows-shift+
  '(("!" "@" "#" "$" "%" "^" "&" "*" "_" "=")
    ("Q" "W" "E" "R" "T" "Y" "U" "I" "O" "P")
    ("A" "S" "D" "F" "G" "H" "J" "K" "L" "+")
    (:shift "Z" "X" "C" "V" "B" "N" "M" "\"" :del)
    (:sym "(" :space ")" :enter)))
(defparameter +kd-rows-sym+
  '(("+" "-" "*" "/" "=" "<" ">" "%" "&" "|")
    ("#" ":" ";" "," "." "?" "!" "`" "\\" "~")
    ("[" "]" "{" "}" "@" "$" "^" "_" "\"" "'")
    (:shift "#'" "#\\" "0" "1" "2" "3" "." "/" :del)
    (:abc "(" :space ")" :enter)))

(defun kd-key-units (k)
  (case k ((:shift :del :sym :abc) 3/2) (:space 4) (:enter 2) (t 1)))

(defun kd-key-label (k)
  (case k (:shift (if *kd-shift* "SHIFT" "shift")) (:del "del") (:sym "?#+") (:abc "abc")
        (:enter "enter") (:space "space") (t k)))

(defun kd-rows ()
  (cond ((eq *kd-layer* :sym) +kd-rows-sym+) (*kd-shift* +kd-rows-shift+) (t +kd-rows-abc+)))

(defun kd-draw-key (x y w h k pressed)
  (let ((g 4))
    (kd-fill (+ x g) (+ y g) (- w g g) (- h g g) (if pressed 0 255))
    (kd-frame (+ x g) (+ y g) (- w g g) (- h g g) 3 (if pressed 0 96))
    (let* ((label (kd-key-label k))
           (tw (kd-text-width label))
           (ch (kfont-ch *kd-font*)))
      (kd-text (+ x (floor (- w tw) 2)) (+ y (floor (- h ch) 2)) label pressed))))

(defun kd-draw-keyboard ()
  (kd-fill 0 (- *kd-kb-top* 8) *kd-w* (- *kd-h* (- *kd-kb-top* 8)) 255)
  (kd-fill 0 (- *kd-kb-top* 8) *kd-w* 2 128)
  (setq *kd-keys* '())
  (let ((y *kd-kb-top*) (avail (- *kd-w* (* 2 *kd-margin*))))
    (dolist (row (kd-rows))
      (let* ((units (reduce #'+ (mapcar #'kd-key-units row)))
             (x *kd-margin*) (acc 0))
        (dolist (k row)
          (incf acc (kd-key-units k))
          (let* ((x1 (+ *kd-margin* (round (* avail acc) units)))
                 (w (- x1 x)))
            (kd-draw-key x y w *kd-key-h* k nil)
            (push (list x y w *kd-key-h* k) *kd-keys*)
            (setq x x1))))
      (incf y *kd-key-h*)))
  (when *kd-fake*
    (dolist (e (reverse *kd-keys*))
      (destructuring-bind (x y w h k) e
        (kd-log "KINDLE-KEY ~A ~D ~D ~D ~D" (if (stringp k) k (string-downcase (symbol-name k))) x y w h)))
    (destructuring-bind (x y w h) *kd-exit-box*
      (kd-log "KINDLE-KEY exit ~D ~D ~D ~D" x y w h))))

(defun kd-key-at (px py)
  (dolist (e *kd-keys* nil)
    (destructuring-bind (x y w h k) e
      (when (and (<= x px) (< px (+ x w)) (<= y py) (< py (+ y h)))
        (return e)))))

;;; ---- header, transcript, input line -----------------------------------------

(defun kd-draw-header ()
  (kd-fill 0 0 *kd-w* *kd-header-h* 255)
  (kd-text *kd-margin* 12 "Modus")
  (destructuring-bind (x y w h) *kd-exit-box*
    (kd-frame x y w h 3 64)
    (kd-text (+ x 16) (+ y (floor (- h (kfont-ch *kd-font*)) 2)) "exit"))
  (kd-fill 0 (- *kd-header-h* 3) *kd-w* 3 0))

;;; ---- evaluation -------------------------------------------------------------
(defun kd-trim (s) (string-trim '(#\Space #\Tab) s))

(defun kd-eval-text (text)
  "Read and evaluate every form in TEXT; the output and the values as one string."
  (with-output-to-string (out)
    (handler-case
        (let ((pos 0) (eof '#:eof))
          (loop
            (multiple-value-bind (form next) (read-from-string text nil eof :start pos)
              (when (eq form eof) (return))
              (setq pos next)
              (let* ((printed "")
                     (values (let ((*standard-output* (make-string-output-stream)))
                               (prog1 (multiple-value-list (eval form))
                                 (setq printed (get-output-stream-string *standard-output*))))))
                (write-string printed out)
                (when (and (plusp (length printed))
                           (char/= (char printed (1- (length printed))) #\Newline))
                  (terpri out))
                (dolist (v values) (prin1 v out) (terpri out))))))
      (error (c) (format out "error: ~A~%" c)))))

(defun kd-complete-p (text)
  "NIL while TEXT ends inside a form (the reader runs out of characters)."
  (handler-case
      (let ((pos 0) (eof '#:eof))
        (loop
          (multiple-value-bind (form next) (read-from-string text nil eof :start pos)
            (when (eq form eof) (return t))
            (setq pos next))))
    (end-of-file () nil)
    (error () t)))

(defun kd-enter ()
  (let* ((line *kd-line*)
         (text (if (plusp (length *kd-pending*))
                   (concatenate 'string *kd-pending* (string #\Newline) line)
                   line)))
    (push (concatenate 'string (if (plusp (length *kd-pending*)) "  " "* ") line) *kd-lines*)
    (setq *kd-line* "")
    (cond ((member (kd-trim text) '("(quit)" "(exit)" ":quit" "(sb-ext:exit)") :test #'string-equal)
           (setq *kd-quit* t))
          ((zerop (length (kd-trim text))) (setq *kd-pending* ""))
          ((not (kd-complete-p text)) (setq *kd-pending* text))
          (t
           (setq *kd-pending* "")
           (let ((out (kd-eval-text text)))
             (when (plusp (length out))
               (kd-add-output (string-right-trim '(#\Newline) out))))
           (incf *kd-evals*)))
    (unless *kd-quit*
      (kd-draw-transcript) (kd-draw-input)
      (if (>= *kd-updates* 24)
          (kd-update-all)
          (kd-update 0 *kd-trans-y* *kd-w* (- (+ *kd-input-y* (kfont-ch *kd-font*) 8) *kd-trans-y*))))))

;;; ---- keys -------------------------------------------------------------------
(defvar *kd-pressed* nil "The key held down: (x y w h key).")

(defun kd-press-key (e)
  (destructuring-bind (x y w h k) e
    (setq *kd-pressed* e)
    (kd-draw-key x y w h k t)
    (kd-update x y w h :wf +kd-wf-du+)))

(defun kd-release-key ()
  (let ((e *kd-pressed*))
    (setq *kd-pressed* nil)
    (when e
      (destructuring-bind (x y w h k) e
        (let ((relayout nil))
          (cond ((stringp k)
                 (setq *kd-line* (concatenate 'string *kd-line* k))
                 (when *kd-shift* (setq *kd-shift* nil relayout t)))
                ((eq k :space) (setq *kd-line* (concatenate 'string *kd-line* " ")))
                ((eq k :del)
                 (when (plusp (length *kd-line*))
                   (setq *kd-line* (subseq *kd-line* 0 (1- (length *kd-line*))))))
                ((eq k :shift) (setq *kd-shift* (not *kd-shift*) relayout t))
                ((eq k :sym) (setq *kd-layer* :sym *kd-shift* nil relayout t))
                ((eq k :abc) (setq *kd-layer* :abc *kd-shift* nil relayout t)))
          (if relayout
              (progn (kd-draw-keyboard)
                     (kd-update 0 (- *kd-kb-top* 8) *kd-w* (- *kd-h* (- *kd-kb-top* 8)) :wf +kd-wf-du+))
              (progn (kd-draw-key x y w h k nil)
                     (kd-update x y w h :wf +kd-wf-du+)))
          (if (eq k :enter)
              (kd-enter)
              (progn (kd-draw-input) (kd-update-input))))))))

(defun kd-tap-down (px py)
  (let ((e (kd-key-at px py)))
    (cond (e (kd-press-key e))
          (t (destructuring-bind (x y w h) *kd-exit-box*
               (when (and (<= x px) (< px (+ x w)) (<= y py) (< py (+ y h)))
                 (setq *kd-quit* t)))))))

(defun kd-tap-up () (kd-release-key))

;;; ---- touch input ------------------------------------------------------------
(defvar *kd-tx* 0) (defvar *kd-ty* 0)
(defvar *kd-down* nil) (defvar *kd-was-down* nil)
(defvar *kd-touch-swap* nil) (defvar *kd-touch-mx* nil) (defvar *kd-touch-my* nil)
(defvar *kd-touch-max-x* nil) (defvar *kd-touch-max-y* nil)

(defun kd-open-input ()
  (let ((one (kd-getenv "MODUS_KINDLE_INPUT"))
        (flags (logior 0 #o4000)))       ; O_RDONLY|O_NONBLOCK
    (setq *kd-input-fds* '())
    (if one
        (let ((fd (kd-open one flags)))
          (when (>= fd 0) (push fd *kd-input-fds*)))
        (dotimes (i 8)
          (let ((fd (kd-open (format nil "/dev/input/event~D" i) flags)))
            (when (>= fd 0)
              ;; EVIOCGRAB #x40044590, 1: the taps are ours while the desk runs.
              (syscall3 +kd-sys-ioctl+ fd #x40044590 1)
              (push fd *kd-input-fds*)))))
    (let ((tf (or (kd-getenv "MODUS_KINDLE_TOUCH") "")))
      (setq *kd-touch-swap* (search "swap" tf) *kd-touch-mx* (search "mx" tf)
            *kd-touch-my* (search "my" tf)))
    (let ((m (kd-getenv "MODUS_KINDLE_TOUCH_MAX")))
      (when m
        (let ((c (position #\, m)))
          (setq *kd-touch-max-x* (parse-integer m :end c)
                *kd-touch-max-y* (parse-integer m :start (1+ c))))))
    (kd-log "kindle-desk: ~D input device~:P" (length *kd-input-fds*))))

(defun kd-touch-point ()
  "The last touch position in screen pixels."
  (let ((x *kd-tx*) (y *kd-ty*))
    (when *kd-touch-swap* (rotatef x y))
    (when *kd-touch-max-x* (setq x (floor (* x *kd-w*) (1+ *kd-touch-max-x*))))
    (when *kd-touch-max-y* (setq y (floor (* y *kd-h*) (1+ *kd-touch-max-y*))))
    (when *kd-touch-mx* (setq x (- *kd-w* 1 x)))
    (when *kd-touch-my* (setq y (- *kd-h* 1 y)))
    (values x y)))

(defun kd-event (type code lo hi)
  (let ((neg (>= hi #x8000)) (v (+ lo (* 65536 (logand hi #x7FFF)))))
    (cond ((= type 3)                                       ; EV_ABS
           (cond ((or (= code #x35) (= code 0)) (setq *kd-tx* v))
                 ((or (= code #x36) (= code 1)) (setq *kd-ty* v))
                 ((= code #x39) (setq *kd-down* (not neg)))))  ; ABS_MT_TRACKING_ID, -1 = lifted
          ((and (= type 1) (= code #x14A))                  ; EV_KEY BTN_TOUCH
           (setq *kd-down* (/= v 0)))
          ((and (= type 0) (= code 0))                      ; SYN_REPORT
           (cond ((and *kd-down* (not *kd-was-down*))
                  (setq *kd-was-down* t)
                  (multiple-value-bind (x y) (kd-touch-point) (kd-tap-down x y)))
                 ((and (not *kd-down*) *kd-was-down*)
                  (setq *kd-was-down* nil)
                  (kd-tap-up)))))))

(defun kd-wait-input (ms)
  "Block in poll(2) until a touch device has input or MS milliseconds pass: the desk sleeps
   between taps instead of waking every 20 ms (the clock needs it once a minute)."
  (let ((n 0))
    (dolist (fd *kd-input-fds*)
      (when (< n 64)
        (let ((e (+ +kd-pollfds+ (* 8 n))))
          (kd-put32 e fd)
          (setf (mem-ref (+ e 4) :u16) 1 (mem-ref (+ e 6) :u16) 0))   ; POLLIN
        (incf n)))
    (syscall3 +kd-sys-poll+ +kd-pollfds+ n (max 1 (min ms 60000)))))

(defun kd-ms-to-next-minute ()
  (* 1000 (- 60 (mod (get-universal-time) 60))))

(defun kd-poll-input ()
  "Read what the devices have.  T if anything came."
  (let ((any nil))
    (dolist (fd *kd-input-fds* any)
      (let ((n (syscall3 +kd-sys-read+ fd +kd-ev+ (* 16 64))))
        (when (and (integerp n) (> n 0))
          (setq any t)
          (dotimes (i (floor n 16))
            (let ((e (+ +kd-ev+ (* 16 i))))
              (kd-event (mem-ref (+ e 8) :u16) (mem-ref (+ e 10) :u16)
                        (mem-ref (+ e 12) :u16) (mem-ref (+ e 14) :u16)))))))))

;;; ---- the desk ---------------------------------------------------------------
(defun kd-init ()
  (unless *kd-page*
    (unless (kd-mmap-at +kd-page-addr+ 4096 3 #x22 -1)      ; MAP_PRIVATE|MAP_ANONYMOUS
      (error "kindle-desk: cannot map the scratch page at #x~X" +kd-page-addr+))
    (setq *kd-page* +kd-page-addr+))
  (setq *kd-font* (kd-load-font (or (kd-getenv "MODUS_KINDLE_FONT") "kindle-font.kfnt"))
        *kd-big* (kd-load-font (or (kd-getenv "MODUS_KINDLE_BIG_FONT") "kindle-font-big.kfnt"))
        *kd-zone* (kd-parse-zone (kd-getenv "MODUS_KINDLE_ZONE")))
  (let ((fake (kd-getenv "MODUS_KINDLE_FB")))
    (if fake (kd-open-fake fake) (kd-open-fb)))
  (kd-layout)
  (kd-open-input)
  (setq *kd-quit* nil *kd-line* "" *kd-pending* "" *kd-layer* :abc *kd-shift* nil
        *kd-pressed* nil *kd-down* nil *kd-was-down* nil))

(defun kd-draw-all ()
  (kd-fill 0 0 *kd-w* *kd-h* 255)
  (kd-draw-header) (kd-draw-transcript) (kd-draw-input) (kd-draw-keyboard)
  (kd-clock-start)
  (kd-clock-tick t))

(defun kd-shutdown ()
  (kd-fill 0 0 *kd-w* *kd-h* 255)
  (kd-update-all)
  (dolist (fd *kd-input-fds*) (syscall3 +kd-sys-close+ fd 0 0))
  (setq *kd-input-fds* '())
  (when (>= *kd-fb-fd* 0)
    (syscall3 +kd-sys-munmap+ +kd-fb-addr+ *kd-fb-len* 0)
    (syscall3 +kd-sys-close+ *kd-fb-fd* 0 0)
    (setq *kd-fb-fd* -1)))

(defun kindle-desk ()
  "Run the desk until exit is tapped or (quit) is entered."
  (kd-init)
  (when (null *kd-lines*)
    (kd-add-output (format nil "~A ~A on a Kindle.  Type a form, tap enter."
                           (lisp-implementation-type) (lisp-implementation-version))))
  (kd-draw-all)
  (kd-update-all)
  (unwind-protect
       (loop
         (when *kd-quit* (return))
         (unless (kd-poll-input)
           (kd-wait-input (kd-ms-to-next-minute)))
         (unless *kd-pressed* (kd-clock-tick)))
    (kd-shutdown))
  (values))

;;; ---- the probe: what Lab126's kernel programmed, read back -------------------
;;; (modus-int::kindle-probe) on the Kindle, as root, the framework paused (kual/probe.sh runs
;;; it): the EPDC's registers, the clocks feeding it and the GPIO banks, read through a READ-ONLY
;;; /dev/mem mapping -- the panel's timings, the waveform and working buffers' addresses, the power
;;; pins as the vendor driver left them, for the bare-metal driver (kindle-bare.lisp) to copy.
;;; A full refresh through the vendor's ioctl first: on an i.MX, reading a block whose clock is
;;; gated can stall the bus, and the EPDC driver gates its clocks when idle, so it is woken just
;;; before.  Nothing is written to any register.
(defparameter +kd-probe-blocks+
  '(("EPDC"        #x020F4000 #x1000)
    ("CCM"         #x020C4000 #x0100)
    ("CCM_ANALOG"  #x020C8000 #x0200)
    ("GPIO1"       #x0209C000 #x0020) ("GPIO2" #x020A0000 #x0020) ("GPIO3" #x020A4000 #x0020)
    ("GPIO4"       #x020A8000 #x0020) ("GPIO5" #x020AC000 #x0020) ("GPIO6" #x020B0000 #x0020)))

(defun kindle-probe ()
  "Print the EPDC, clock and GPIO registers as Lab126's kernel left them (see above)."
  (unless *kd-page*
    (unless (kd-mmap-at +kd-page-addr+ 4096 3 #x22 -1)
      (error "kindle-probe: cannot map the scratch page"))
    (setq *kd-page* +kd-page-addr+))
  ;; wake the EPDC: a full GC16 update of what is on the panel now
  (unless (kd-getenv "MODUS_KINDLE_PROBE_NO_WAKE")
    (kd-open-fb)
    (kd-update-all))
  (let ((mem (kd-open "/dev/mem" #o4010000)))         ; O_RDONLY | O_SYNC
    (when (< mem 0) (error "kindle-probe: cannot open /dev/mem (~D)" mem))
    (dolist (b +kd-probe-blocks+)
      (destructuring-bind (name pa len) b
        (let ((va #x09000000))
          ;; mmap2's last argument is the offset in pages
          (let ((r (syscall6 +kd-sys-mmap2+ va (max len 4096) 1 1 mem (ash pa -12))))
            (if (not (eql r va))
                (format t "~&~A #x~8,'0X: not mapped (~A)~%" name pa r)
                (progn
                  (format t "~&~A #x~8,'0X~%" name pa)
                  (do ((off 0 (+ off 16))) ((>= off len))
                    (format t "  +~3,'0X" off)
                    (dotimes (i 4)
                      (format t " ~8,'0X" (kd-u32 (+ va off (* 4 i)))))
                    (terpri))
                  (syscall3 +kd-sys-munmap+ va (max len 4096) 0)))))))
    (syscall3 +kd-sys-close+ mem 0 0))
  (finish-output)
  (values))
