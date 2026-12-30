;;;; pc-linux-ask.lisp -- what Linux and Windows programs tell and ask whoever sits at the desk, over D-Bus (modus
;;;; net/x64-linux-bus.lisp): notes, links to open, files to choose.
;;;;
;;;; A NOTE is a plate at the upper right, over everything.  A LINK or a FILE is asked for in a window of the
;;;; desk's.  All say which environment they are from, in the desk's words; what the program says comes after.
;;;; A link is never opened by itself: it is shown, whole, with a QR code for a phone, and can be copied.  The
;;;; files to choose from are the environment's own, not the desk's.
;;;;
;;;; THE CLIPBOARD is the desk's (glass/clipboard): what a program copies is there for every window, and what is
;;;; there can be pasted into a program's window, with Command-C and -V as in the desk's own.
;;;;
;;;; THE POINTER can be held by a program's window (a game, mostly): it is hidden and does not move, the program is told
;;;; how far the mouse went, and every key pressed and let go; or it is kept inside the window.  Command, or the Windows
;;;; key, takes it back, and a plate says so.
;;;;
;;;; The programs' thread only says that there is news (%PCQ-HOST), and the desk looks at what there is when it
;;;; ticks (%PCQ-SHOW), a few times a second at most: a program that tells much slows nobody down.  A directory
;;;; is read on the programs' thread, whose files they are.

(in-package :cl-user)

(defvar *pcq-notes* nil "(NOTE UNTIL . PICTURE) of those shown, the latest first; UNTIL in internal time, or NIL.")
(defvar *pcq-overlay* nil)
(defvar *pcq-wm* nil)
(defvar *pcq-boxes* nil "What can be pressed on the notes: ((NOTE KEY) x y w h) each.")
(defvar *pcq-stale* nil "A note changed.")
(defvar *pcq-at* 0)
(defvar *pcq-asks* nil "(QUESTION . window) of those open.")

(defun %pcq-host (what thing)
  "*DB-HOST*, on the programs' thread."
  (declare (ignore thing))
  (case what ((:note :note-gone) (setq *pcq-stale* t)))
  (setq *pcq-news* t))
(defun %pcq-whose (top) (let ((s (find top *pcl-spaces* :key #'pcs-linux))) (if s (pcs-name s) "a space")))
(defun %pcq-fit (s width &rest font)
  "As much of S as WIDTH pixels hold."
  (if (<= (apply #'glass.wm::%cap-text-width s font) width) s
      (let ((lo 0) (hi (length s)))
        (loop while (< (+ lo 1) hi) do (let ((m (floor (+ lo hi) 2))) (if (<= (apply #'glass.wm::%cap-text-width (concatenate 'string (subseq s 0 m) "...") font) width) (setq lo m) (setq hi m))))
        (concatenate 'string (subseq s 0 lo) "..."))))
(defun %pcq-wrap (s width most &rest font)
  "S in up to MOST lines of WIDTH pixels, broken at spaces where there are some."
  (let ((l nil) (at 0) (n (length s)))
    (loop
      (loop while (and (< at n) (char= #\Space (char s at))) do (setq at (+ at 1)))
      (when (>= at n) (return (nreverse l)))
      (when (= (length l) (- most 1)) (return (nreverse (cons (apply #'%pcq-fit (subseq s at) width font) l))))
      (let ((lo (+ at 1)) (hi (+ n 1)))
        (loop while (< (+ lo 1) hi) do (let ((m (floor (+ lo hi) 2))) (if (<= (apply #'glass.wm::%cap-text-width (subseq s at m) font) width) (setq lo m) (setq hi m))))
        (let ((end (if (>= lo n) n (or (let ((p (position #\Space s :end lo :from-end t))) (and p (> p at) p)) lo))))
          (push (subseq s at end) l) (setq at end))))))

;;; ---- the clipboard ----

(defvar *pcq-copied* nil "(top . bytes) of a text a program copied, which is not on the desk's clipboard yet.")
(defvar *pcq-serial* 0 "The desk's clipboard as the programs know it.")
(defun %pcq-copied (top bytes) "*WL-CLIP-HOST*, on the programs' thread." (setq *pcq-copied* (cons top bytes)))
(defun %pcq-clipboard ()
  "On the desk's thread, at every tick: what is new on one side goes to the other."
  (let ((new (shiftf *pcq-copied* nil)))
    (when new
      (let ((text (modus-int::db-text-of (substitute 32 0 (cdr new)))) (cb (glass:session-clipboard)))
        (when text (setq *pcq-serial* (glass:clipboard-set cb text :owner (car new) :name (%pcq-whose (car new))))))))
  (let ((cb glass:*session-clipboard*))
    (when (and cb (/= *pcq-serial* (glass:clipboard-serial cb)))
      (setq *pcq-serial* (glass:clipboard-serial cb))
      (let ((text (glass:clipboard-text cb))) (modus-int::wl-clip (and text (modus-int::db-utf8 text)))))))

;;; ---- the pointer held ----

(defstruct pcqhold win surf lock (x 0) (y 0) (px 0) (py 0) home (keys nil))
(defvar *pcq-last* '(nil 0 0) "(WINDOW x y) of the pointer as a program heard of it last.")
(defvar *pcq-plate* nil "(PLATE UNTIL . WINDOW): the words about the pointer, WM-NOTICE's function or NIL when they were taken away.")

(defun %pcq-pointer (win mask x y) (setq *pcq-last* (list win x y)) (modus-int::wl-tell win :pointer mask x y))
(defun %pcq-plate (win)
  "Say whose the pointer is, and how to get it back; for the same window not every time."
  (let ((now (get-internal-real-time)) (second internal-time-units-per-second))
    (unless (and *pcq-plate* (eq win (cddr *pcq-plate*)) (< now (+ (second *pcq-plate*) (* 60 second))))
      (%pcq-unplate)
      (setq *pcq-plate* (list* (glass.wm:wm-notice *kiln-desk* (concatenate 'string (%pcl-whose win) " has the pointer.  Command, or the Windows key, takes it back."))
                               (+ now (* 5 second)) win)))))
(defun %pcq-unplate () (when (car *pcq-plate*) (funcall (shiftf (car *pcq-plate*) nil) nil)))
(defun %pcq-hold (win)
  "WLWIN-HELD of WIN changed: do as it says, if WIN has the keys."
  (%pcq-dropped win)
  (let ((how (modus-int::wlwin-held win)) (s (modus-int::wlwin-host win)))
    (when how
      (if (or *pcq-hold* *t4-pointer-filter* (null s) (not (eq s (glass.wm::wm-focus *kiln-desk*)))) (modus-int::wl-tell win :let-go)
          (let ((lock (eq how :lock)) (last (if (eq win (car *pcq-last*)) *pcq-last* (list win 0 0))))
            (setq *pcq-hold* (make-pcqhold :win win :surf s :lock lock :x (second last) :y (third last) :px *t4-px* :py *t4-py* :home (cons *t4-px* *t4-py*)))
            (when lock (%t4-pointer-hide) (setq *t4-pointer-off* t *t4-raw-keys* t *t4u-repeat* nil) (%t4-pointer-show))
            (setq *t4-pointer-filter* '%pcq-held-event)
            (%pcq-plate win))))))
(defun %pcq-dropped (win)
  "The pointer is the desk's again, if WIN held it."
  (let ((h *pcq-hold*))
    (when (and h (eq win (pcqhold-win h)))
      (setq *pcq-hold* nil *t4-pointer-filter* nil)
      (%pcq-unplate)
      (when (pcqhold-lock h)
        (dolist (ks (pcqhold-keys h)) (modus-int::wl-tell win :key nil ks))    ; the keys are said as they are typed from here on
        (%t4-pointer-hide)
        (let ((x (car (pcqhold-home h))) (y (cdr (pcqhold-home h))))
          (setq *t4-px* x *t4-py* y *t4-pointer-off* nil *t4-raw-keys* nil *t4u-repeat* nil
                *t4-events* (mapcar (lambda (e) (if (= 12 (ldb (byte 8 40) e)) (%pcq-event (ash e -48) x y) e)) *t4-events*)))
        (%t4-pointer-show)))))
(defun %pcq-event (mask x y) (+ (ash mask 48) (%t4-event 12 x y)))
(defun %pcq-let-go (win)
  "Take the pointer back from WIN."
  (when (and *pcq-hold* (eq win (pcqhold-win *pcq-hold*))) (%pcq-dropped win) (modus-int::wl-tell win :let-go)))
(defun %pcq-hold-tick ()
  (let ((h *pcq-hold*))
    (when (and (car *pcq-plate*) (> (get-internal-real-time) (second *pcq-plate*))) (%pcq-unplate))
    (unless (eq (pcqhold-surf h) (glass.wm::wm-focus *kiln-desk*)) (%pcq-let-go (pcqhold-win h)))))
(defun %pcq-held-event (e)
  "*T4-POINTER-FILTER* while a window holds the pointer."
  (let ((h *pcq-hold*) (x (ldb (byte 20 0) e)) (y (ldb (byte 20 20) e)) (mask (ash e -48)))
    (if (pcqhold-lock h)
        (progn
          (incf (pcqhold-x h) (round (- x (pcqhold-px h)) *t4-scale*)) (incf (pcqhold-y h) (round (- y (pcqhold-py h)) *t4-scale*))
          ;; nothing waits: back to the middle of the screen, so the next motion has room
          (if *t4-events* (setf (pcqhold-px h) x (pcqhold-py h) y)
              (setf *t4-px* (floor *t4-w* 2) *t4-py* (floor *t4-h* 2) (pcqhold-px h) *t4-px* (pcqhold-py h) *t4-py*))
          (modus-int::wl-tell (pcqhold-win h) :pointer mask (pcqhold-x h) (pcqhold-y h) t)
          nil)
        (let* ((s (pcqhold-surf h)) (sx (glass.wm::sx s)) (sy (glass.wm::sy s))
               (nx (max sx 0 (min x (+ sx (glass.wm::surf-cw s) -1) (- *t4-w* 1)))) (ny (max sy 0 (min y (+ sy (glass.wm::surf-ch s) -1) (- *t4-h* 1)))))
          (unless (and (= x nx) (= y ny) ) (%t4-pointer-hide) (setf *t4-px* nx *t4-py* ny) (%t4-pointer-show))
          (%pcq-event mask nx ny)))))
(defun %pcq-held-key (win down ks)
  "A key while WIN holds the pointer: told as it is, once.  Whether it does."
  (let ((h *pcq-hold*))
    (when (and h (pcqhold-lock h) (eq win (pcqhold-win h)))
      (when (if down (not (member ks (pcqhold-keys h))) t)
        (setf (pcqhold-keys h) (if down (cons ks (pcqhold-keys h)) (remove ks (pcqhold-keys h))))
        (modus-int::wl-tell win :key down ks))
      t)))

;;; ---- notes ----

(defun %pcq-picture (note)
  "NOTE as a framebuffer, and what can be pressed on it: (KEY x y w h) each."
  (flet ((px (n) (glass.wm::%cap-px n)))
    (let* ((w (px 340)) (pad (px 14)) (in (- w (* 2 pad)))
           (title (%pcq-wrap (modus-int::dbnote-title note) in 2 :size 13 :bold t)) (body (%pcq-wrap (modus-int::dbnote-body note) in 4 :size 12))
           (buttons (remove "default" (modus-int::dbnote-actions note) :key #'car :test #'string=))
           (h (+ (px 32) (* (px 19) (length title)) (* (px 17) (length body)) (if buttons (px 36) 0) (px 10)))
           (fb (glass:make-framebuffer w h glass.wm::+cap-bg+ :xrgb)) (y (px 18)) (hits nil))
      (glass.wm::%cap-text fb pad y (%pcq-fit (let ((app (modus-int::dbnote-app note)) (whose (%pcq-whose (modus-int::dbnote-top note)))) (if (string= app "") whose (concatenate 'string whose ": " app))) (- in (px 24)) :size 11)
                           :size 11 :color (if (modus-int::dbnote-urgent note) #xf2c14e glass.wm::+cap-dim+))
      (glass.wm::%cap-text fb (- w pad (px 8)) y "x" :size 13 :color glass.wm::+cap-dim+)
      (push (list nil (- w (px 34)) 0 (px 34) (px 32)) hits)
      (setq y (+ y (px 21)))
      (dolist (s title) (glass.wm::%cap-text fb pad y s :bold t) (setq y (+ y (px 19))))
      (dolist (s body) (glass.wm::%cap-text fb pad y s :size 12) (setq y (+ y (px 17))))
      (let ((x pad) (y (+ y (px 2))))
        (dolist (b buttons)
          (let ((bw (+ (px 20) (glass.wm::%cap-text-width (cdr b) :size 12))))
            (when (<= (+ x bw) (- w pad))
              (glass:fb-rect fb x (- y (px 6)) bw (px 26) #x5a5a62)
              (glass.wm::%cap-text fb (+ x (px 10)) (+ y (px 7)) (cdr b) :size 12)
              (push (list (car b) x (- y (px 6)) bw (px 26)) hits) (setq x (+ x bw (px 8)))))))
      (cons fb (reverse hits)))))
(defun %pcq-in (box x y) (destructuring-bind (bx by w h) box (and (<= bx x) (< x (+ bx w)) (<= by y) (< y (+ by h)))))
(defun %pcq-place ()
  "Where each picture is on the screen, from the top down: (NOTE FB x y) of those there is room for."
  (let ((y (glass.wm::%cap-px 44)) (gap (glass.wm::%cap-px 10)))
    (loop for (note nil fb) in *pcq-notes* repeat 5
          when (< (+ y (glass:fb-height fb)) (glass.wm::screen-h *pcq-wm*))
            collect (prog1 (list note fb (- (glass.wm::screen-w *pcq-wm*) (glass:fb-width fb) gap) y) (setq y (+ y (glass:fb-height fb) gap))))))
(defun %pcq-press (x y)
  "A press at X,Y: whether it was on a note."
  (dolist (p (%pcq-place) nil)
    (destructuring-bind (note fb nx ny) p
      (when (%pcq-in (list nx ny (glass:fb-width fb) (glass:fb-height fb)) x y)
        (let ((hit (find-if (lambda (b) (%pcq-in (cdr b) (- x nx) (- y ny))) (cdddr (assoc note *pcq-notes*)))))
          (cond ((and hit (first hit)) (modus-int::db-tell note :pressed (first hit)))
                ((and (null hit) (assoc "default" (modus-int::dbnote-actions note) :test #'string=)) (modus-int::db-tell note :pressed "default"))
                (t (modus-int::db-tell note :dismissed)))
          (%pcq-away note))
        (return t)))))
(defun %pcq-away (note) (setq *pcq-notes* (remove note *pcq-notes* :key #'car)) (%pcq-plates))
(defun %pcq-plates ()
  "Put up what *PCQ-NOTES* says."
  (when *pcq-overlay* (glass.wm::wm-remove-overlay *pcq-wm* (shiftf *pcq-overlay* nil)))
  (when *pcq-notes*
    (let ((o (glass.wm::make-overlay)) (down nil))
      (setf (glass.wm::overlay-draw o) (lambda (screen) (dolist (p (%pcq-place)) (glass.wm::%cap-blit-round (second p) (third p) (fourth p) screen)))
            (glass.wm::overlay-boxes o) (lambda () (mapcar (lambda (p) (list (third p) (fourth p) (glass:fb-width (second p)) (glass:fb-height (second p)))) (%pcq-place)))
            (glass.wm::overlay-pointer o) (lambda (mask x y)
                                            (cond (down (unless (logtest mask 1) (setq down nil) (%pcq-press x y)) t)
                                                  ((and (logtest mask 1) (some (lambda (p) (%pcq-in (list (third p) (fourth p) (glass:fb-width (second p)) (glass:fb-height (second p))) x y)) (%pcq-place))) (setq down t) t)))
            *pcq-overlay* o)
      (glass.wm::wm-add-overlay *pcq-wm* o))))
(defun %pcq-show ()
  "On the desk's thread, at every tick while *PCQ-NEWS*: the notes and the questions as they are now."
  (let ((now (get-internal-real-time)) (second internal-time-units-per-second))
    (when (and (> (- now *pcq-at*) (floor second 5)) (typep *kiln-desk* 'glass.wm::wm))
      (setq *pcq-at* now *pcq-wm* *kiln-desk* *pcq-news* nil)
      (when (shiftf *pcq-stale* nil)
        (let ((notes modus-int::*db-notes*) (was *pcq-notes*))
          (setq *pcq-notes* (loop for n in notes for old = (assoc n was)
                                  when (or old (not (modus-int::dbnote-host n)))       ; HOST: it was shown once
                                    collect (progn (setf (modus-int::dbnote-host n) t)
                                                   (list* n (if (modus-int::dbnote-urgent n) nil (+ now (* second (min 60 (or (modus-int::dbnote-seconds n) 8))))) (%pcq-picture n)))))
          (%pcq-plates)))
      (dolist (n (copy-list *pcq-notes*)) (when (and (second n) (> now (second n))) (modus-int::db-tell (first n) :expired) (%pcq-away (first n))))
      (let ((asks modus-int::*db-asks*))
        (dolist (a (copy-list *pcq-asks*)) (unless (member (car a) asks) (%pcq-shut (car a))))
        (dolist (a asks) (unless (modus-int::dbask-host a) (setf (modus-int::dbask-host a) t) (%pcq-open a))))
      (when (or *pcq-notes* *pcq-asks* *pcq-stale*) (setq *pcq-news* t)))))

;;; ---- questions ----

(defun %pcq-shut (ask)
  "ASK is answered, or nobody waits for its answer."
  (let ((s (cdr (assoc ask *pcq-asks*))))
    (setq *pcq-asks* (remove ask *pcq-asks* :key #'car))
    (when (and s (member s (glass.wm::wm-surfaces *pcq-wm*)))
      (let ((keys (eq s (glass.wm::wm-focus *pcq-wm*)))) (glass.wm::wm-close *pcq-wm* s) (when keys (%pcl-keys-back *pcq-wm* (%pcq-from ask)))))))
(defun %pcq-from (ask) (%pcq-whose (modus-int::dbb-top (modus-int::dbc-bus (modus-int::dbask-client ask)))))
(defun %pcq-answer (ask &rest answer) (when (assoc ask *pcq-asks*) (apply #'modus-int::db-tell ask answer) (%pcq-shut ask)))
(defun %pcq-open (ask)
  (let* ((link (eq :link (modus-int::dbask-kind ask))) (whose (%pcq-from ask)) (label (concatenate 'string whose ": question")))
    (glass.wm:wm-register-app *pcq-wm* label (lambda (fb) (if link (%pcq-link ask whose fb) (%pcq-files ask whose fb))) :width (if link 560 600) :height (if link 290 440) :format :xrgb)
    (unwind-protect (push (cons ask (glass.wm:wm-open *pcq-wm* label)) *pcq-asks*)
      (setf (glass.wm::wm-apps *pcq-wm*) (remove label (glass.wm::wm-apps *pcq-wm*) :key #'first :test #'equal)))))
(defun %pcq-window (ask title draw key press)
  "The desk's app contract for a question: DRAW of the framebuffer, at first and when KEY or PRESS, functions of (down keysym) and (x y wheel), say so."
  (lambda (fb)
    (let ((dirty t) (held t) (since (get-internal-real-time)))             ; what was typed or pressed just before was not meant for it
      (flet ((early () (< (- (get-internal-real-time) since) (floor internal-time-units-per-second 3))))
        (values (lambda (down ks) (when (and down (not (early))) (funcall key ks) (setq dirty t)))
                (lambda (mask x y)
                  (cond ((logtest mask 24) (funcall press x y (if (logtest mask 8) -3 3)) (setq dirty t))
                        ((not (logtest mask 1)) (setq held nil))
                        ((or held (early))) (t (setq held t dirty t) (funcall press x y nil))))
                (lambda () (when (or dirty (eq dirty :again)) (setq dirty (eq :again (funcall draw fb))) (glass:fb-touch fb) t))
                nil
                (lambda () (when (assoc ask *pcq-asks*) (setq *pcq-asks* (remove ask *pcq-asks* :key #'car)) (modus-int::db-tell ask :no)))
                (lambda (w h) (glass:fb-resize fb w h) (setq dirty t))
                t nil nil nil nil (lambda () title) nil)))))
(defun %pcq-button (fb x y label &key on)
  "A button; its box."
  (let ((w (+ 24 (glass:text-width label :size 13 :font (glass:default-font nil)))))
    (glass:fb-rect fb x y w 28 (if on +t4s-accent+ +t4s-button+))
    (glass:fb-text fb (+ x 12) (+ y 6) label :size 13 :color (if on +t4s-bg+ +t4s-ink+) :font (glass:default-font nil))
    (list x y w 28)))
(defun %pcq-link (ask whose fb)
  (let* ((uri (modus-int::dbask-uri ask)) (hits nil) (copied nil)
         (m (and (< (length uri) 700) (ignore-errors (vessel-qr:qr-matrix uri :ecc :l)))) (n (if m (array-dimension m 0) 0)))
    (funcall
     (%pcq-window ask (concatenate 'string whose ": a link")
       (lambda (fb)
         (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (k (if m (max 1 (floor 200 (+ n 8))) 0)) (side (* k (+ n 8))) (y 46))
           (glass:fb-fill fb +t4s-bg+)
           (glass:fb-text fb 16 16 (concatenate 'string whose " wants to open a link:") :size 14 :color +t4s-ink+ :font (glass:default-font t))
           (dolist (s (%pcq-chars uri (- w side 48) 9)) (glass:fb-text fb 16 y s :size 13 :color +t4s-ink+ :font (glass:default-font nil)) (setq y (+ y 18)))
           (when m
             (glass:fb-rect fb (- w side 16) 46 side side #xFFFFFF)
             (dotimes (r n) (dotimes (c n) (when (= 1 (aref m r c)) (glass:fb-rect fb (+ (- w side 16) (* k (+ c 4))) (+ 46 (* k (+ r 4))) k k 0)))))
           (setq hits (list (cons :copy (%pcq-button fb 16 (- h 42) (if copied "Copied" "Copy") :on (not copied))) (cons :done (%pcq-button fb 100 (- h 42) "Done" :on copied))))
           nil))
       (lambda (ks) (when (= ks #xff1b) (%pcq-answer ask (if copied :yes :no))))
       (lambda (x y wheel)
         (let ((hit (and (not wheel) (car (find-if (lambda (b) (%pcq-in (cdr b) x y)) hits)))))
           (case hit (:copy (glass:clipboard-set (glass:session-clipboard) uri) (setq copied t)) (:done (%pcq-answer ask :yes))))))
     fb)))
(defun %pcq-chars (s width most)
  "S in up to MOST lines of WIDTH pixels, broken anywhere."
  (let ((l nil) (at 0) (font (glass:default-font nil)))
    (loop until (or (>= at (length s)) (>= (length l) most))
          do (let ((end (+ at 1))) (loop while (and (< end (length s)) (<= (glass:text-width (subseq s at (+ end 1)) :size 13 :font font) width)) do (setq end (+ end 1)))
               (push (subseq s at end) l) (setq at end)))
    (nreverse l)))

;;; Files.

(defun %pcq-directory (tree dir)
  "On the programs' thread: what is in DIR, (NAME DIRECTORY-P SIZE) each, directories first."
  (let ((node (modus-int::lx-walk tree (modus-int::lx-parts dir) t)) (l nil))
    (when (and node (eq :dir (modus-int::lxn-kind node)))
      (loop for k being the hash-keys of (modus-int::lxn-kids node)
            unless (or (string= k "") (char= #\. (char k 0)))
              do (let ((n (modus-int::lx-walk tree (append (modus-int::lx-parts dir) (list k)) t)))
                   (when (and n (member (modus-int::lxn-kind n) '(:dir :file))) (push (list k (eq :dir (modus-int::lxn-kind n)) (modus-int::lxn-size n)) l))))
      (sort l (lambda (a b) (if (eq (second a) (second b)) (string-lessp (first a) (first b)) (second a)))))))
(defun %pcq-see (name) "NAME, a character for each byte, as it is read."
  (if (every (lambda (c) (< (char-code c) 128)) name) name
      (or (modus-int::db-text-of (map 'vector #'char-code name)) name)))
(defun %pcq-globs (ask)
  "The endings the first filter lets through, or NIL for all files."
  (let* ((now (modus-int::db-option ask "current_filter")) (f (or now (first (modus-int::db-option ask "filters")))) (l nil))
    (dolist (g (second f) l)
      (let ((s (second g))) (if (and (eql 0 (first g)) (> (length s) 2) (char= #\* (char s 0)) (not (find-if (lambda (c) (find c "*?[")) s :start 1))) (push (string-downcase (subseq s 1)) l) (return nil))))))
(defun %pcq-path (v) "The path in V, bytes with a zero after them, if it is one."
  (let ((s (and v (ignore-errors (map 'string #'code-char (remove 0 v)))))) (and s (plusp (length s)) (char= #\/ (char s 0)) s)))
(defun %pcq-files (ask whose fb)
  (let* ((space (find whose *pcl-spaces* :key #'pcs-name :test #'string=)) (tree (pcs-tree space)) (save (eq :save (modus-int::dbask-kind ask)))
         (many (modus-int::db-option ask "multiple")) (folders (modus-int::db-option ask "directory")) (globs (%pcq-globs ask)) (every nil)
         (dir (string-right-trim "/" (or (%pcq-path (modus-int::db-option ask "current_folder")) (pcs-cwd space)))) (list :none) (chosen nil) (top 0) (hits nil) (rows 1)
         (name (let ((n (modus-int::db-option ask "current_name"))) (if (stringp n) (map 'string #'code-char (modus-int::db-utf8 (remove #\/ (modus-int::db-short n 200)))) ""))) (sure nil)
         (title (modus-int::dbask-title ask)))
    (labels ((go-to (d) (setq dir d list :none chosen nil top 0 sure nil)
               (modus-int::db-tell ask :call (lambda () (setq list (%pcq-directory tree d)))))
             (path (n) (concatenate 'string dir "/" n))
             (shown () (if (listp list)
                           (remove-if-not (lambda (x) (or (second x) (and (not folders) (or every (null globs) (some (lambda (g) (let ((s (string-downcase (first x)))) (and (>= (length s) (length g)) (string= g (subseq s (- (length s) (length g))))))) globs))))) list)
                           nil))
             (up () (when (string/= dir "") (go-to (subseq dir 0 (position #\/ dir :from-end t)))))
             (done ()
               (cond (folders (%pcq-answer ask :yes (if (string= dir "") "/" dir)))
                     (save (let ((n (string-trim " " name)))
                             (cond ((or (string= n "") (member n '("." "..") :test #'string=)))
                                   ((and (listp list) (find n list :key #'first :test #'string=) (not (equal sure n))) (setq sure n))
                                   (t (%pcq-answer ask :yes (path n))))))
                     (chosen (apply #'%pcq-answer ask :yes (mapcar #'path (reverse chosen))))))
             (draw (fb)
               (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (plain (glass:default-font nil)) (y 72) (l (shown)) (bottom (- h (if save 96 56))))
                 (setq hits nil rows (max 1 (floor (- bottom y) 24)) top (max 0 (min top (- (length l) rows))))
                 (glass:fb-fill fb +t4s-bg+)
                 (glass:fb-text fb 16 12 (%pcq-fit (concatenate 'string whose (cond (save " asks where to save a file") (folders " asks for a folder") (many " asks for files") (t " asks for a file")) (if (string= title "") "" (concatenate 'string ": " title))) (- w 32) :size 14 :bold t)
                                :size 14 :color +t4s-ink+ :font (glass:default-font t))
                 (push (cons :up (%pcq-button fb 16 36 "Up")) hits)
                 (let ((x (- w 16)))                                       ; what is kept is a press away
                   (dolist (p (reverse (mapcar #'car (pcs-shares space))))
                     (setq x (- x 24 (glass:text-width p :size 13 :font plain)))
                     (push (cons (list :go p) (%pcq-button fb x 36 p :on (string= p dir))) hits) (setq x (- x 8))))
                 (glass:fb-text fb 74 43 (if (string= dir "") "/" (%pcq-see dir)) :size 13 :color +t4s-ink+ :font plain)
                 (glass:fb-rect fb 16 (- y 4) (- w 32) (- bottom y) #x1a1e24)
                 (cond ((not (listp list)) (glass:fb-text fb 24 y "..." :size 13 :color +t4s-dim+ :font plain))
                       ((null l) (glass:fb-text fb 24 y (if folders "no folders here" "nothing to choose here") :size 13 :color +t4s-dim+ :font plain)))
                 (loop for x in (nthcdr top l) repeat rows
                       do (let ((on (member (first x) chosen :test #'string=)))
                            (when on (glass:fb-rect fb 16 (- y 4) (- w 32) 24 +t4s-accent+))
                            (glass:fb-text fb 24 y (if (second x) (concatenate 'string (%pcq-see (first x)) "/") (%pcq-see (first x))) :size 13 :color (if on +t4s-bg+ +t4s-ink+) :font (glass:default-font (second x)))
                            (unless (second x) (glass:fb-text fb (- w 110) y (let ((n (third x))) (cond ((< n 10000) (format nil "~D bytes" n)) ((< n 10000000) (format nil "~D KB" (ash n -10))) (t (format nil "~D MB" (ash n -20))))) :size 12 :color (if on +t4s-bg+ +t4s-dim+) :font plain))
                            (push (list x 16 (- y 4) (- w 32) 24) hits) (setq y (+ y 24))))
                 (when save
                   (glass:fb-text fb 16 (- h 84) "Name" :size 13 :color +t4s-ink+ :font (glass:default-font t))
                   (glass:fb-rect fb 74 (- h 90) (- w 90) 26 #x1a1e24)
                   (glass:fb-text fb 82 (- h 84) (concatenate 'string (%pcq-see name) "_") :size 13 :color +t4s-ink+ :font plain))
                 (let ((no (%pcq-button fb 16 (- h 42) "Cancel")))
                   (push (cons :no no) hits)
                   (push (cons :yes (%pcq-button fb (+ 16 (third no) 8) (- h 42) (cond (sure "Replace it?") (save "Save here") (folders "This folder") (t "Open")) :on (or save folders chosen))) hits)
                   (when globs (push (cons :every (%pcq-button fb (- w 110) (- h 42) (if every "Fewer files" "All files"))) hits))
                   (when (and save (notany (lambda (s) (modus-int::db-under-p (path "") (car s) #\/)) (pcs-shares space)))
                     (glass:fb-text fb 230 (- h 36) "Not kept when the desk restarts." :size 12 :color #xf2c14e :font plain)))
                 (if (listp list) nil :again)))
             (key (ks)
               (cond ((= ks #xff1b) (%pcq-answer ask :no)) ((= ks #xff0d) (done))
                     ((= ks #xff52) (setq top (- top 1))) ((= ks #xff54) (setq top (+ top 1))) ((= ks #xff55) (setq top (- top rows))) ((= ks #xff56) (setq top (+ top rows)))
                     ((not save) (when (= ks #xff08) (up)))
                     ((= ks #xff08) (setq sure nil) (when (plusp (length name)) (setq name (subseq name 0 (- (length name) 1)))))
                     ((and (<= 32 ks 126) (/= ks 47) (< (length name) 200)) (setq sure nil name (concatenate 'string name (string (code-char ks)))))))
             (press (x y wheel)
               (if wheel (setq top (+ top wheel))
                   (let ((hit (car (find-if (lambda (b) (%pcq-in (cdr b) x y)) hits))))
                     (case hit ((nil)) (:up (up)) (:no (%pcq-answer ask :no)) (:yes (done)) (:every (setq every (not every) top 0))
                       (t (let ((n (if (eq :go (first hit)) (progn (go-to (second hit)) (return-from press nil)) (first hit))))
                            (cond ((second hit) (go-to (path n))) (save (setq name n sure nil))
                                  ((member n chosen :test #'string=) (if many (setq chosen (remove n chosen :test #'string=)) (done)))     ; pressed twice: that one
                                  (t (setq chosen (if many (cons n chosen) (list n))))))))))))
      (go-to dir)
      (funcall (%pcq-window ask (concatenate 'string whose ": files") #'draw #'key #'press) fb))))
