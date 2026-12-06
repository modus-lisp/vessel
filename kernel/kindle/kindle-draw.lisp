;;;; kindle-draw.lisp -- the Kindle desks' common half: pixels, the KFNT fonts, the transcript
;;;; and glass's station clock with the time beside it, on an 8-bit grey frame at *KD-FB*.  Each
;;;; desk defines KD-UPDATE (X Y W H &KEY WF FULL), which shows a rectangle on the panel:
;;;;   host/kindle/kindle-desk.lisp  hosted on the Kindle's Linux: /dev/fb0 and the mxcfb ioctl
;;;;   kernel/kindle/kindle-bare.lisp  bare metal (board kindle): the frame in RAM, the EPDC seam
;;;; Both are built after kindle-fb.lisp and glass's station-clock.lisp (KDFB- for GLASS:).

(defvar *kd-fb* 0 "Address of the visible frame's first pixel.")
(defvar *kd-w* 0) (defvar *kd-h* 0) (defvar *kd-stride* 0)
(defvar *kd-invert* nil "T when the panel's 0 is white.")
(defvar *kd-marker* 0)
(defvar *kd-updates* 0 "Partial updates since the last flashing one.")
(defvar *kd-update-source* "desk" "Named in the harness's KINDLE-UPDATE lines: desk or clock.")
(defconstant +kd-wf-du+ 1)
(defconstant +kd-wf-gc16+ 2)
(defconstant +kd-wf-auto+ 257)
;;; ---- drawing (grey 0 = black .. 255 = white, whatever the panel's sense) ----
(defun kd-px (g) (if *kd-invert* (- 255 g) g))

(defun kd-fill (x y w h g)
  (let ((x0 (max 0 x)) (y0 (max 0 y))
        (x1 (min *kd-w* (+ x w))) (y1 (min *kd-h* (+ y h)))
        (v (kd-px g)))
    (when (and (< x0 x1) (< y0 y1))
      (let ((v2 (+ v (* 256 v))))
        (do ((yy y0 (1+ yy))) ((>= yy y1))
          (let* ((row (+ *kd-fb* (* yy *kd-stride*)))
                 (a (+ row x0)) (end (+ row x1)))
            (when (oddp a) (setf (mem-ref a :u8) v) (incf a))
            (do () ((>= (+ a 1) end))
              (setf (mem-ref a :u16) v2)
              (incf a 2))
            (when (< a end) (setf (mem-ref a :u8) v))))))))

(defun kd-frame (x y w h th g)
  (kd-fill x y w th g) (kd-fill x (- (+ y h) th) w th g)
  (kd-fill x y th h g) (kd-fill (- (+ x w) th) y th h g))

;;; ---- the font ---------------------------------------------------------------
(defstruct (kfont (:constructor %make-kfont)) cw ch base first count data)

(defvar *kd-font* nil)

(defun kd-make-font (v)
  "A KFNT atlas (host/kindle/make-font.lisp) from its bytes V."
  (unless (and (= (aref v 0) 75) (= (aref v 1) 70) (= (aref v 2) 78) (= (aref v 3) 84))
    (error "kindle desk: not a KFNT font"))
  (flet ((u16 (i) (+ (aref v i) (* 256 (aref v (1+ i))))))
    (%make-kfont :cw (u16 4) :ch (u16 6) :base (u16 8) :first (u16 10) :count (u16 12) :data v)))
(defun kd-glyph (x y code inverse)
  "One cell at (X, Y): ink on paper, or paper on ink when INVERSE."
  (let* ((f *kd-font*) (cw (kfont-cw f)) (ch (kfont-ch f)) (data (kfont-data f))
         (idx (- code (kfont-first f)))
         (idx (if (and (>= idx 0) (< idx (kfont-count f))) idx 0))
         (off (+ 14 (* idx cw ch)))
         (flip (if *kd-invert* (not inverse) inverse)))
    (when (and (>= x 0) (>= y 0) (<= (+ x cw) *kd-w*) (<= (+ y ch) *kd-h*))
      (dotimes (r ch)
        (let ((row (+ *kd-fb* (* (+ y r) *kd-stride*) x))
              (src (+ off (* r cw))))
          (if flip
              (dotimes (c cw) (setf (mem-ref (+ row c) :u8) (aref data (+ src c))))
              (dotimes (c cw) (setf (mem-ref (+ row c) :u8) (- 255 (aref data (+ src c)))))))))))

(defun kd-text (x y string &optional inverse)
  (let ((cw (kfont-cw *kd-font*)))
    (dotimes (i (length string))
      (kd-glyph (+ x (* i cw)) y (char-code (char string i)) inverse))))

(defun kd-text-width (string) (* (length string) (kfont-cw *kd-font*)))

(defvar *kd-margin* 16)
(defvar *kd-header-h* 0)
(defvar *kd-clock-x* 0) (defvar *kd-clock-y* 0) (defvar *kd-clock-size* 0)
(defvar *kd-panel-h* 0 "The clock panel's height: the dial, the time and the date beside it.")
(defvar *kd-kb-top* 0) (defvar *kd-key-h* 0)
(defvar *kd-input-y* 0)
(defvar *kd-trans-y* 0) (defvar *kd-trans-rows* 0)
(defvar *kd-cols* 0)
(defvar *kd-exit-box* nil)
(defvar *kd-lines* '() "The transcript, newest first.")
(defvar *kd-line* "" "The line being typed.")
(defvar *kd-pending* "" "Earlier lines of a form not yet complete.")
(defvar *kd-clock* "")
(defvar *kd-evals* 0)
(defun kd-draw-transcript ()
  (let ((ch (kfont-ch *kd-font*)))
    (kd-fill 0 *kd-trans-y* *kd-w* (* *kd-trans-rows* ch) 255)
    (let ((rows (subseq *kd-lines* 0 (min (length *kd-lines*) *kd-trans-rows*))))
      (loop for line in (reverse rows)
            for i from 0
            do (kd-text *kd-margin* (+ *kd-trans-y* (* i ch)) line)))))

(defun kd-draw-input ()
  (let* ((ch (kfont-ch *kd-font*))
         (prompt (if (plusp (length *kd-pending*)) "  " "* "))
         (text (concatenate 'string prompt *kd-line* "_"))
         (shown (if (> (length text) *kd-cols*)
                    (subseq text (- (length text) *kd-cols*))
                    text)))
    (kd-fill 0 (- *kd-input-y* 6) *kd-w* (+ ch 12) 255)
    (kd-fill *kd-margin* (- *kd-input-y* 8) (- *kd-w* (* 2 *kd-margin*)) 2 160)
    (kd-text *kd-margin* *kd-input-y* shown)))

(defun kd-update-input ()
  (kd-update 0 (- *kd-input-y* 8) *kd-w* (+ (kfont-ch *kd-font*) 14) :wf +kd-wf-du+))

(defun kd-add-output (string)
  "STRING's lines, wrapped at the desk's width, onto the transcript."
  (let ((start 0) (n (length string)))
    (loop
      (let* ((nl (or (position #\Newline string :start start) n))
             (line (subseq string start nl)))
        (loop
          (push (if (> (length line) *kd-cols*) (subseq line 0 *kd-cols*) line) *kd-lines*)
          (if (> (length line) *kd-cols*)
              (setq line (subseq line *kd-cols*))
              (return)))
        (setq start (1+ nl))
        (when (>= start n) (return)))))
  (when (> (length *kd-lines*) 400) (setq *kd-lines* (subseq *kd-lines* 0 300))))

;;; ---- the station clock ------------------------------------------------------
;;; glass's railway station clock (glass/src/station-clock.lisp, pasted in by the build) draws into
;;; a 32-bit KDFB framebuffer and names the boxes it changed; those boxes, made grey, go to the
;;; panel.  WITHOUT ITS SECOND HAND (:SECOND-HAND NIL): e-ink spends power on every refresh, and a
;;; second hand is sixty a minute where a Kindle makes about one.  So the clock changes once a
;;; minute: the hands that moved, as one grey update, and the time beside the dial with them.
(defvar *kd-clock-fb* nil)
(defvar *kd-clock-frame* nil "The clock's DIRTY-P: draws a frame when the hands moved.")
(defvar *kd-clock-boxes* '())
(defvar *kd-clock-ut* 0 "The second last drawn.")
(defvar *kd-clock-minute* -1)
(defvar *kd-zone* nil "Hours west of Greenwich, or NIL for the Lisp's own idea.")
(defvar *kd-big* nil "The large font, for the time beside the dial.")

(defun kd-parse-zone (s)
  "+HHMM / -HHMM (date +%z) as CL's zone: hours WEST, so -0500 is 5."
  (when (and s (>= (length s) 5))
    (let ((sign (if (char= (char s 0) #\-) 1 -1))
          (hh (parse-integer s :start 1 :end 3))
          (mm (parse-integer s :start 3 :end 5)))
      (* sign (+ hh (/ mm 60))))))

(defun kd-grey (rgb)
  "#xRRGGBB as one of the panel's 16 greys (0, 17 .. 255): e-ink shows no more, and a near-white
   like the dial's #xFAFAFA made white here is white under DU and GC16 alike -- left at 250, every
   DU box around the second hand showed as a whiter patch until the minute's grey refresh."
  (let ((g (ash (+ (* 77 (logand (ash rgb -16) 255)) (* 150 (logand (ash rgb -8) 255))
                   (* 29 (logand rgb 255)))
                -8)))
    (* 17 (floor (+ g 8) 17))))

(defun kd-clock-blit (x0 y0 x1 y1)
  "The clock's pixels in (X0 Y0)-(X1 Y1), inclusive, onto the screen as grey."
  (let* ((cw (kdfb-fb-width *kd-clock-fb*)) (px (kdfb-fb-pixels *kd-clock-fb*))
         (bx *kd-clock-x*) (by *kd-clock-y*))
    (do ((y y0 (1+ y))) ((> y y1))
      (let ((row (+ *kd-fb* (* (+ by y) *kd-stride*) bx)) (src (* y cw)))
        (do ((x x0 (1+ x))) ((> x x1))
          (setf (mem-ref (+ row x) :u8) (kd-px (kd-grey (aref px (+ src x))))))))))

(defun kd-clock-start ()
  (let ((s *kd-clock-size*))
    (setq *kd-clock-fb* (kdfb-make s s 0) *kd-clock-boxes* '() *kd-clock-ut* 0 *kd-clock-minute* -1)
    ;; the dial's surround is the desk's paper, not glass's dark desk
    (setq *station-clock-bg* #xFFFFFF)
    (setq *kd-clock-frame*
          (third (multiple-value-list
                  (station-clock-app *kd-clock-fb* :zone *kd-zone* :second-hand nil
                                     :damage (lambda (x0 y0 x1 y1)
                                               (push (list x0 y0 x1 y1) *kd-clock-boxes*))))))))

(defun kd-time-strings ()
  (multiple-value-bind (s m h d mo y dow)
      (if *kd-zone* (decode-universal-time (get-universal-time) *kd-zone*) (get-decoded-time))
    (declare (ignore s))
    (values (format nil "~2,'0D:~2,'0D" h m)
            (format nil "~A ~D ~A"
                    (nth dow '("Monday" "Tuesday" "Wednesday" "Thursday" "Friday" "Saturday" "Sunday"))
                    d (nth (1- mo) '("January" "February" "March" "April" "May" "June" "July"
                                     "August" "September" "October" "November" "December")))
            y m)))

(defun kd-draw-time-panel ()
  "The digital time, the date and the year to the right of the dial."
  (let* ((x (+ *kd-clock-x* *kd-clock-size* 40))
         (y (+ *kd-clock-y* (floor *kd-clock-size* 4))))
    (kd-fill x *kd-clock-y* (- *kd-w* x) *kd-clock-size* 255)
    (multiple-value-bind (hm date year) (kd-time-strings)
      (let ((*kd-font* *kd-big*)) (kd-text x y hm))
      (kd-text x (+ y (kfont-ch *kd-big*) 16) date)
      (kd-text x (+ y (kfont-ch *kd-big*) 16 (kfont-ch *kd-font*)) (format nil "~D" year)))
    (values x (- *kd-w* x))))

(defun kd-clock-tick (&optional force)
  "When the minute has turned (or FORCE): the clock's frame, its boxes onto the panel as one grey
   update, and the time and date beside it.  T when it drew."
  (let* ((ut (get-universal-time))
         (minute (floor ut 60)))
    (when (or force (/= minute *kd-clock-ut*))
      (setq *kd-clock-ut* minute *kd-clock-boxes* '())
      (let ((*kd-update-source* "clock"))
        (funcall *kd-clock-frame*)
        (let ((bx0 nil) (by0 0) (bx1 0) (by1 0))
          (dolist (b *kd-clock-boxes*)
            (destructuring-bind (x0 y0 x1 y1) b
              (kd-clock-blit x0 y0 x1 y1)
              (if bx0
                  (setq bx0 (min bx0 x0) by0 (min by0 y0) bx1 (max bx1 x1) by1 (max by1 y1))
                  (setq bx0 x0 by0 y0 bx1 x1 by1 y1))))
          (multiple-value-bind (tx tw) (kd-draw-time-panel)
            (unless force
              (when bx0
                (kd-update (+ *kd-clock-x* bx0) (+ *kd-clock-y* by0) (1+ (- bx1 bx0)) (1+ (- by1 by0))))
              (kd-update tx *kd-clock-y* tw *kd-clock-size*)))))
      t)))

