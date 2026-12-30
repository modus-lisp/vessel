;;;; pc-screenshot.lisp -- a picture of the screen in a file (x64 desk).
;;;;
;;;;   Print Screen, or Command-Shift-3   the whole screen (Command: the Windows key)
;;;;   Alt + Print Screen                the window in front, with its frame
;;;;   Command-Shift-4                   a part of the screen: drag; or Space and a click, a window
;;;;   Command-Shift-5                   the panel: the screen, a window, a part, films of them (pc-film.lisp), options
;;;;   menu, Screenshot                  the same, and the screen five seconds from now (an open menu, say)
;;;;   (screenshot)                      from a listener or over SSH; (screenshot-state) says how it went
;;;;
;;;; The last two ways are a Mac's, and glass.wm's WM-CAPTURE asks: it draws the crosshair and the panel and says what was
;;;; chosen; the pixels, the keys and the files are here.
;;;;
;;;; A PNG in the folder Screenshots of the desk's files, or where CONFIG.TXT says: "screenshots = /Volumes/data/images".
;;;; A small window then shows the picture and its name; a click opens it in Media, and by itself it goes away.
;;;;
;;;; WHAT IS ON THE SCREEN IS IN SEVERAL PLACES.  The desk's own picture is a framebuffer in memory.  Over it can lie
;;;; pictures that are never in that framebuffer: a window an NVIDIA card draws (*NV-OVERLAYS*), a view that has the
;;;; whole screen (*NV-WHOLE*), a film on Intel's sprite plane (t420-x64.lisp).  %SHOT-SCREEN puts them together.  Not
;;;; the pointer: it is in the way in a picture.
;;;;
;;;; The desk's thread copies the pixels, some milliseconds; a thread of its own makes the PNG, which takes seconds.

(in-package :cl-user)

(defvar *shot-wanted* nil
  "The picture to take, or NIL: (:what W :due TIME :menu T :frames N ...).  W: :SCREEN, :WINDOW (the one in front, or
:SURFACE) or :AREA (:BOX of the desk).  :MENU: an open menu is in it.  :FOLDER, :POINTER, :NO-NOTE: what the panel's
options say.")
(defvar *shot-state* nil "The last picture: a plist, :path :w :h :bytes, and :done or :error once that is known.")
(defvar *shot-busy* nil "True while a picture's file is being written.")
(defvar *shot-thumb* nil "(W H PIXELS): the last picture, small.")
(defvar *shot-note* nil "The window that shows it, or NIL.")
(defvar *shot-back* nil "A surface in memory the size of the screen, where a card's pictures are copied to be read.")

;;; ---- the pixels ---------------------------------------------------------------------------------------------

(defun %shot-desk-pixels (fb w h)
  "The desk's framebuffer FB as it is on the W x H screen: a new vector of X8R8G8B8."
  (let* ((fb (if (eq (glass:fb-format fb) :xrgb) fb (glass:fb-xrgb-view fb)))
         (px (glass:fb-pixels fb)) (fw (glass:fb-width fb)) (fh (glass:fb-height fb)))
    (destructuring-bind (mag x0 y0) *kiln-desk-place*
      (if (and (= mag 1) (= x0 y0 0) (= fw w) (= fh h))
          (copy-seq px)
          (let ((out (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element 0)))
            (dotimes (y (min (* fh mag) (- h y0)) out)
              (dotimes (x (min (* fw mag) (- w x0)))
                (setf (aref out (+ (* (+ y y0) w) x x0)) (aref px (+ (* (floor y mag) fw) (floor x mag)))))))))))

(defun %shot-words (px w h at pitch x0 y0 x1 y1)
  "The box X0,Y0..X1,Y1 of the picture at address AT (PITCH bytes a row) into the W x H pixels PX, at the same place."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type fixnum w h at pitch x0 y0 x1 y1))
  (let ((x0 (max x0 0)) (x1 (min x1 w)))
    (declare (type fixnum x0 x1))
    (loop for y fixnum from (max y0 0) below (min y1 h)
          do (let ((a (+ at (* y pitch))) (o (* y w)))
               (declare (type fixnum a o))
               (loop for x fixnum from x0 below x1
                     do (setf (aref px (+ o x)) (logand #xFFFFFF (mem-ref (+ a (* 4 x)) :u32))))))))

(defun %shot-card-pictures ()
  "What an NVIDIA card shows that is not in the desk's framebuffer: a list of (surface x y w h to-x to-y)."
  (cond (*nv-whole* (list (list *nv-whole* 0 0 *t4-w* *t4-h* 0 0)))
        (*nv-overlays* (loop for f in *nv-overlays* append (ignore-errors (funcall f))))))

(defun %shot-card (px w h)
  "The card's pictures over PX: its copy engine brings them to memory (a read through the bus is a hundred times slower)."
  (let ((over (%shot-card-pictures)))
    (when over
      (unless *shot-back* (setq *shot-back* (nv-surface *t4-w* *t4-h* :sysmem t)))
      (loop for (s x y ow oh to-x to-y) in over do (nv-copy-rect s x y *shot-back* to-x to-y ow oh))
      (nv-ce-sync)
      (loop for (nil nil nil ow oh to-x to-y) in over
            do (%shot-words px w h (getf *shot-back* :pa) (getf *shot-back* :pitch) to-x to-y (+ to-x ow) (+ to-y oh))))))

(defun %shot-film (px w h base placed)
  "The film on the sprite plane, PLACED as *T4P-PLACED* says and its picture at address BASE, over PX where the key is."
  (declare (type (simple-array (unsigned-byte 32) (*)) px))
  (destructuring-bind (sx sy dw dh srcw srch off stride key) placed
    (loop for j from 0 below (min dh (- h sy))
          for row = (+ base off (* stride (floor (* j srch) dh)))
          do (loop for i from 0 below (min dw (- w sx))
                   for o = (+ (* (+ sy j) w) sx i)
                   when (= key (logand #xFFFFFF (aref px o)))
                     do (let* ((fx (floor (* i srcw) dw)) (pair (mem-ref (+ row (* 4 (ash fx -1))) :u32)))   ; Y0 U Y1 V
                          (setf (aref px o) (glass::%ycc-rgb (ldb (byte 8 (if (oddp fx) 16 0)) pair)
                                                             (ldb (byte 8 8) pair) (ldb (byte 8 24) pair))))))))

(defun %shot-screen ()
  "The screen now, without the pointer: its pixels (X8R8G8B8, a new vector), width and height.  On the desk's thread."
  (let* ((w *t4-w*) (h *t4-h*) (px (%shot-desk-pixels (%t4-desk-fb) w h)))
    (%shot-card px w h)
    (when (and *t4p-placed* *t4p-buf*) (%shot-film px w h (+ *t4-base* *t4p-buf*) *t4p-placed*))
    (values px w h)))

(defun %shot-crop (px w h box)
  "The part BOX (x y w h) of a W x H picture PX: its pixels, width and height."
  (destructuring-bind (bx by bw bh) box
    (let* ((x0 (max 0 bx)) (y0 (max 0 by)) (cw (- (min w (+ bx bw)) x0)) (ch (- (min h (+ by bh)) y0)))
      (if (or (< cw 1) (< ch 1))
          (values px w h)
          (let ((out (make-array (* cw ch) :element-type '(unsigned-byte 32))))
            (dotimes (y ch) (replace out px :start1 (* y cw) :start2 (+ (* (+ y0 y) w) x0) :end2 (+ (* (+ y0 y) w) x0 cw)))
            (values out cw ch))))))

(defun %shot-on-screen (box)
  "BOX (x y w h) of the desk on the screen, where a desk pixel may be several."
  (destructuring-bind (mag x0 y0) *kiln-desk-place*
    (destructuring-bind (x y w h) box (list (+ x0 (* mag x)) (+ y0 (* mag y)) (* mag w) (* mag h)))))

(defun %shot-front ()
  "The window in front, the one about the last picture aside, or NIL."
  (and (%wm-desk-p *kiln-desk*) (find *shot-note* (%wm-call "WM-SURFACES" *kiln-desk*) :test-not #'eq)))
(defun %shot-front-box ()
  "The window in front, its frame included, as (x y w h) on the screen, or NIL."
  (let ((s (%shot-front))) (and s (%shot-on-screen (%wm-call "WINDOW-BOX" s)))))

(defun %shot-hidden-p (s)
  "Whether something lies over window S, or part of it is off the desk."
  (let ((box (%wm-call "WINDOW-BOX" s)))
    (or (not (equal box (%wm-call "BOX-INTERSECT" box (%wm-call "SCREEN-BOX" *kiln-desk*))))
        (some (lambda (b) (%wm-call "BOX-INTERSECT" b box)) (%wm-call "BOXES-ABOVE" *kiln-desk* s)))))

(defun %shot-elsewhere-p (s)
  "Whether some of window S is not in its framebuffer but a card's picture or a film on a plane: only the screen has it."
  (or (glass:fb-video (%wm-call "SURF-FB" s))
      (destructuring-bind (x y w h) (%shot-on-screen (%wm-call "WINDOW-BOX" s))
        (loop for (nil nil nil ow oh to-x to-y) in (%shot-card-pictures)
              thereis (and (< x (+ to-x ow)) (< to-x (+ x w)) (< y (+ to-y oh)) (< to-y (+ y h)))))))

(defun %shot-arrow (px w h)
  "The pointer, drawn in the W x H screen PX where it is."
  (loop for line in *t4-arrow* for r from 0
        do (dotimes (i (* (length line) *t4-scale* *t4-scale*))
             (multiple-value-bind (dy x) (floor i (* (length line) *t4-scale*))
               (let ((c (char line (floor x *t4-scale*))) (x (+ *t4-px* x)) (y (+ *t4-py* (* r *t4-scale*) dy)))
                 (when (and (find c "12") (< -1 x w) (< -1 y h))
                   (setf (aref px (+ (* y w) x)) (if (char= c #\1) #xFFFFFF 0))))))))

(defun %shot-pixels (want)
  "The picture WANT (*SHOT-WANTED*) asks for, now: its pixels, width and height."
  (let* ((what (getf want :what))
         (s (and (eq what :window) (%wm-desk-p *kiln-desk*)
                 (let ((s (getf want :surface))) (if (member s (%wm-call "WM-SURFACES" *kiln-desk*)) s (%shot-front))))))
    (if (and s (not (getf want :pointer)) (%shot-hidden-p s) (not (%shot-elsewhere-p s)))
        (let ((fb (%wm-call "WINDOW-PICTURE" s)))           ; whole, whatever lies over it
          (values (glass:fb-pixels fb) (glass:fb-width fb) (glass:fb-height fb)))
        (multiple-value-bind (px w h) (%shot-screen)
          (when (getf want :pointer) (%shot-arrow px w h))
          (cond (s (%shot-crop px w h (%shot-on-screen (%wm-call "WINDOW-BOX" s))))
                ((and (eq what :area) (getf want :box)) (%shot-crop px w h (%shot-on-screen (getf want :box))))
                (t (values px w h)))))))

;;; ---- the file -----------------------------------------------------------------------------------------------

(defun %shot-rows (px w h)
  "The picture as PNG's rows, RGB, each with its filter: 1 (less the pixel at the left) or 2 (less the one above),
whichever leaves more pixels nothing.  A desk is flat: that is what makes it small, and quick to pack."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type fixnum w h))
  (let* ((stride (+ 1 (* 3 w))) (raw (make-array (* h stride) :element-type '(unsigned-byte 8))) (o 0))
    (declare (type (simple-array (unsigned-byte 8) (*)) raw) (type fixnum stride o))
    (dotimes (y h raw)
      (let ((at (* y w)) (left 0) (up 0))
        (declare (type fixnum at left up))
        (when (plusp y)
          (loop for i fixnum from (+ at 1) below (+ at w)
                do (let ((p (aref px i)))
                     (when (= p (aref px (- i 1))) (incf left))
                     (when (= p (aref px (- i w))) (incf up)))))
        (let ((back (if (> up left) w 1)))
          (declare (type fixnum back))
          (setf (aref raw o) (if (= back 1) 1 2))
          (incf o)
          (loop for i fixnum from at below (+ at w)
                do (let ((p (aref px i)) (q (if (and (= back 1) (= i at)) 0 (aref px (- i back)))))
                     (declare (type (unsigned-byte 32) p q))
                     (setf (aref raw o) (logand #xFF (- (logand #xFF (ash p -16)) (logand #xFF (ash q -16))))
                           (aref raw (+ o 1)) (logand #xFF (- (logand #xFF (ash p -8)) (logand #xFF (ash q -8))))
                           (aref raw (+ o 2)) (logand #xFF (- (logand #xFF p) (logand #xFF q))))
                     (incf o 3))))))))

(defun %shot-chunk (stream type data)
  "A PNG chunk."
  (let ((name (map '(simple-array (unsigned-byte 8) (*)) #'char-code type)))
    (flet ((u32 (v) (dolist (s '(-24 -16 -8 0)) (write-byte (logand #xFF (ash v s)) stream))))
      (u32 (length data))
      (write-sequence name stream)
      (write-sequence data stream)
      (u32 (logxor #xFFFFFFFF (cram::crc32-update (cram::crc32-update #xFFFFFFFF name) data))))))

(defun %shot-write (px w h path)
  "The W x H picture PX to PATH as a PNG: the file's length."
  (let ((z (cram:zlib-compress (%shot-rows px w h) :max-chain 16))
        (head (make-array 13 :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for v in (list w h) for at in '(0 4)
          do (dotimes (i 4) (setf (aref head (+ at i)) (logand #xFF (ash v (* -8 (- 3 i)))))))
    (setf (aref head 8) 8 (aref head 9) 2)                    ; eight bits, RGB
    (with-open-file (s path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
      (dolist (b '(137 80 78 71 13 10 26 10)) (write-byte b s))
      (%shot-chunk s "IHDR" head)
      (%shot-chunk s "IDAT" z)
      (%shot-chunk s "IEND" (make-array 0 :element-type '(unsigned-byte 8))))
    (+ 8 25 12 (length z) 12)))

(defun %shot-folder ()
  "Where the pictures go, made if it is not there."
  (let* ((said (pc-config "screenshots"))
         (dir (if (and said (plusp (length said)) (char= #\/ (char said 0)))
                  (concatenate 'string (string-right-trim "/" said) "/")
                  "/Screenshots/")))
    (ensure-directories-exist dir)
    dir))

(defun %shot-name (&optional (kind "screenshot") (type "png"))
  (multiple-value-bind (s m h d mo y) (decode-universal-time (get-universal-time) *kiln-time-zone*)
    (format nil "~A-~4,'0D-~2,'0D-~2,'0D-~2,'0D~2,'0D~2,'0D.~A" kind y mo d h m s type)))

(defun %shot-folders ()
  "Where the panel offers to save: ((NAME . FOLDER) ...), the first the usual one."
  (let ((usual (%shot-folder)))
    (cons (cons (let ((d (string-right-trim "/" usual))) (subseq d (+ 1 (position #\/ d :from-end t)))) usual)
          (loop for (name nil write) in *pc-volumes*
                for dir = (format nil "/Volumes/~A/Screenshots/" name)
                when (and write (string/= dir usual)) collect (cons (format nil "Screenshots on ~A" name) dir)))))

;;; ---- taking one ---------------------------------------------------------------------------------------------

(defun %shot-small (px w h most)
  "PX no larger than MOST a side: (W H PIXELS), each the mean of nine points of what it stands for."
  (let* ((k (max 1 (/ (max w h) most))) (tw (max 1 (floor w k))) (th (max 1 (floor h k)))
         (out (make-array (* tw th) :element-type '(unsigned-byte 32))))
    (dotimes (y th (list tw th out))
      (dotimes (x tw)
        (let ((r 0) (g 0) (b 0))
          (dotimes (j 3)
            (let ((sy (floor (* h (+ 1 (* 2 (+ (* 3 y) j)))) (* 6 th))))
              (dotimes (i 3)
                (let ((p (aref px (+ (* sy w) (floor (* w (+ 1 (* 2 (+ (* 3 x) i)))) (* 6 tw))))))
                  (incf r (ldb (byte 8 16) p)) (incf g (ldb (byte 8 8) p)) (incf b (ldb (byte 8 0) p))))))
          (setf (aref out (+ (* y tw) x)) (logior (ash (floor r 9) 16) (ash (floor g 9) 8) (floor b 9))))))))

(defun %shot-take (want)
  "Take the picture WANT (*SHOT-WANTED*) now, and have its file written.  On the desk's thread."
  (setq *shot-state* (list :error nil))
  (handler-case
      (multiple-value-bind (px w h) (%shot-pixels want)
        (let ((path (concatenate 'string (let ((f (getf want :folder))) (if f (ensure-directories-exist f) (%shot-folder))) (%shot-name)))
              (px px) (w w) (h h))
          (setq *shot-thumb* (%shot-small px w h (* 300 (%shot-density)))
                *shot-state* (list :path path :w w :h h)
                *shot-busy* t)
          (bt:make-thread (lambda ()
                            (setq *shot-state*
                                  (handler-case (list* :done t :bytes (%shot-write px w h path) *shot-state*)
                                    (error (c) (list* :error (princ-to-string c) *shot-state*))))
                            (t4-log "screenshot: ~A: ~A" path (or (getf *shot-state* :error) (getf *shot-state* :bytes)))
                            (setq *shot-busy* nil))
                          :name "screenshot")
          (unless (or *nv-whole* (getf want :no-note)) (%shot-note-open))))
    (error (c)
      (setq *shot-state* (list :error (princ-to-string c)) *shot-busy* nil)
      (t4-log "screenshot: ~A" c))))

(defun %shot-frame ()
  "A frame hook while a picture is wanted: takes it once it is due, the menu it was asked for from is gone, and so is
the window about the picture before."
  (let ((want *shot-wanted*))
    (cond ((null want) (setq *kiln-frame-hooks* (remove '%shot-frame *kiln-frame-hooks*)))
          (*shot-busy* nil)
          ((%shot-count (getf want :due)) nil)
          ((and (not (getf want :menu)) (%wm-desk-p *kiln-desk*) (%wm-call "WM-MENU" *kiln-desk*)) nil)
          (*shot-note* (%shot-note-close))
          ((plusp (getf want :frames)) (setf (getf *shot-wanted* :frames) (- (getf want :frames) 1)))
          (t (setq *shot-wanted* nil) (%shot-take want)))))

(defvar *shot-count* nil "The countdown on the screen: (SECONDS . NOTICE), or NIL.")
(defun %shot-count (due)
  "Whether it is still before DUE; the seconds left are shown meanwhile, and gone when they are."
  (let ((left (ceiling (- due (get-internal-real-time)) internal-time-units-per-second)))
    (cond ((and (plusp left) (%wm-desk-p *kiln-desk*) (%wm-sym "WM-NOTICE"))
           (let ((text (princ-to-string left)))
             (cond ((null *shot-count*)
                    (setq *shot-count* (cons left (%wm-call "WM-NOTICE" *kiln-desk* text :button "Cancel" :on-button '%shot-cancel))))
                   ((/= left (car *shot-count*)) (setf (car *shot-count*) left) (funcall (cdr *shot-count*) text)))))
          (*shot-count* (funcall (cdr (shiftf *shot-count* nil)) nil)))
    (plusp left)))
(defun %shot-cancel ()
  (when *shot-count* (funcall (cdr (shiftf *shot-count* nil)) nil))
  (setq *shot-wanted* nil))

(defun screenshot (&key (what :screen) (seconds 0) surface box folder pointer no-note)
  "A picture of the screen, or with WHAT :WINDOW of the window in front (or SURFACE, a window of glass.wm's), or with
:AREA of BOX (x y w h) of the desk, SECONDS from now.  In FOLDER, or the usual one; with the POINTER in it; with NO-NOTE
no window about it.  (SCREENSHOT-STATE) says how it went.  NIL when one is being taken already."
  (unless (or *shot-wanted* (%shot-choosing-p))
    (setq *shot-state* nil
          *shot-wanted* (list :what what :menu (plusp seconds) :frames 2 :surface surface :box box :folder folder
                              :pointer pointer :no-note no-note
                              :due (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (pushnew '%shot-frame *kiln-frame-hooks*)
    t))

(defun screenshot-state ()
  "The last picture asked for: :WORKING, or a plist with :PATH, :W, :H and :BYTES, or :ERROR."
  (if (or *shot-wanted* *shot-busy*) :working *shot-state*))

;;; ---- choosing: Command-Shift-4 and -5 -------------------------------------------------------------------------

(defun %shot-choosing-p ()
  (and (%wm-desk-p *kiln-desk*) (%wm-sym "WM-CAPTURING") (%wm-call "WM-CAPTURING" *kiln-desk*)))

(defun %shot-hands (ours)
  "While something is chosen (OURS) the pointer drawn is the choice's, and every key is told pressed and let go."
  (%t4-pointer-hide)
  (setq *t4-pointer-off* ours *t4-raw-keys* ours *t4u-repeat* nil)
  (%t4-pointer-show))

(defun screenshot-choose (&optional (kind :quick))
  "Ask on the screen what to take: KIND :QUICK, a part or a window (Command-Shift-4), or :PANEL (Command-Shift-5)."
  (when (and (%wm-desk-p *kiln-desk*) (%wm-sym "WM-CAPTURE") (not *shot-wanted*) (not *nv-whole*) (not (%shot-choosing-p)))
    (let ((folders (%shot-folders)))
      ;; the keys held now will be let go while no window hears of it
      (dolist (ks '(#xffeb #xffec #xffe9 #xffea)) (%kiln-desk-key *kiln-desk* nil ks))
      (destructuring-bind (mag x0 y0) *kiln-desk-place*
        (when (%wm-call "WM-CAPTURE" *kiln-desk* (lambda (got) (%shot-hands nil) (when got (%shot-chosen got folders)))
                        :kind kind :targets (mapcar #'car folders)
                        :movies (and (fboundp 'film-start) (funcall 'film-ready-p))
                        :x (floor (- *t4-px* x0) mag) :y (floor (- *t4-py* y0) mag))
          (%shot-hands t)
          t)))))

(defun %shot-chosen (got folders)
  "GOT is what WM-CAPTURE says was chosen."
  (let ((folder (cdr (nth (or (getf got :target) 0) folders))))
    (if (getf got :movie)
        (funcall 'film-start :box (getf got :box) :folder folder :seconds (getf got :timer) :pointer (getf got :pointer)
                             :no-note (not (getf got :thumbnail)))
        (screenshot :what (getf got :what) :surface (getf got :window) :box (getf got :box) :seconds (getf got :timer)
                    :folder folder :pointer (getf got :pointer) :no-note (not (getf got :thumbnail))))))

(defvar *shot-held* '() "The Alt and Command keys that are held.")
(defun %shot-key (ks type)
  "*T4-KEY-FILTER*: the keys above.  Print Screen with Alt has a code of its own on a PS/2 keyboard (SysRq).  While
something is chosen every key is the choice's."
  (when (<= #xFFE9 ks #xFFEC)
    (setq *shot-held* (if (= type 8) (adjoin ks *shot-held*) (remove ks *shot-held*))))
  (let ((down (/= type 9)))
    (flet ((held (a b) (or (member a *shot-held*) (member b *shot-held*)))
           (take (what) (cond ((or (not down) *shot-wanted* *shot-busy*))
                              (*nv-whole* (%shot-take '(:what :screen)))    ; a view with the whole screen may have the desk's thread too
                              (t (screenshot :what what)))
             t))
      (cond ((%shot-choosing-p)
             (%kiln-desk-key *kiln-desk* down ks)
             (when (= type 4) (%kiln-desk-key *kiln-desk* nil ks))
             t)
            ((or (= ks #xFF61) (= ks #xFF15)) (take (if (or (held #xFFE9 #xFFEA) (= ks #xFF15)) :window :screen)))
            ;; Command-Escape ends a film (Control with it, as on a Mac, or not)
            ((and (= ks #xFF1B) (held #xFFEB #xFFEC) (fboundp 'film-stop) (or (not down) (funcall 'film-stop))) t)
            ;; 3, 4 and 5 with Shift, or with a keyboard's own idea of it
            ((and (held #xFFEB #xFFEC) (find ks '(35 36 37)))
             (cond ((or (= ks 35) *nv-whole*) (take :screen))
                   (down (screenshot-choose (if (= ks 36) :quick :panel))))
             t)))))
(setq *t4-key-filter* '%shot-key)

;;; ---- the window that shows it -------------------------------------------------------------------------------

(defun %shot-density ()
  (if (and (%wm-desk-p *kiln-desk*) (%wm-sym "WM-DENSITY")) (%wm-call "WM-DENSITY" *kiln-desk*) 1))

(defun %shot-size-text (n)
  (if (< n 1000000) (format nil "~D KB" (ceiling n 1000)) (format nil "~D.~D MB" (floor n 1000000) (floor (mod n 1000000) 100000))))

(defun %shot-note-lines ()
  (let ((s *shot-state*))
    (cond ((getf s :error) (list "Nothing was saved" (getf s :error)))
          ((getf s :done) (list (file-namestring (getf s :path))
                                (format nil "~D x ~D, ~A, in ~A.  Click: open" (getf s :w) (getf s :h) (%shot-size-text (getf s :bytes))
                                        (string-right-trim "/" (directory-namestring (getf s :path))))))
          (t (list (file-namestring (getf s :path)) "Saving")))))

(defun %shot-note-app (fb)
  (let ((shown nil) (down nil) (k (%shot-density)) (gone nil))
    (values (lambda (code down) (declare (ignore code down)) nil)
            (lambda (mask x y)
              (declare (ignore x y))
              (cond ((logtest mask 1) (setq down t))
                    ((and down (getf *shot-state* :done))
                     (setq down nil)
                     (let ((path (getf *shot-state* :path)))
                       (push (lambda () (%shot-note-close) (%kiln-open-with path *kiln-desk*)) *kiln-frame-queue*)))
                    (t (setq down nil)))
              nil)
            (lambda ()
              (let ((lines (%shot-note-lines)))
                ;; eight seconds after the file is there it goes; after an error it stays
                (cond ((null (getf *shot-state* :done)) (setq gone nil))
                      ((null gone) (setq gone (+ (get-internal-real-time) (* 8 internal-time-units-per-second))))
                      ((> (get-internal-real-time) gone)
                       (setq gone (+ gone (* 3600 internal-time-units-per-second)))
                       (push '%shot-note-close *kiln-frame-queue*)))
                (unless (and (equal lines (rest shown)) (eq (first shown) glass:*look*))
                  (setq shown (cons glass:*look* lines))
                  (glass:fb-fill fb (glass:look :paper))
                  (when *shot-thumb*
                    (destructuring-bind (w h px) *shot-thumb*
                      (let ((x0 (floor (- (glass:fb-width fb) w) 2)) (y0 (* 10 k)))
                        (dotimes (y h) (dotimes (x w) (glass:fb-put fb (+ x0 x) (+ y0 y) (aref px (+ (* y w) x))))))))
                  (let ((y (- (glass:fb-height fb) (* 40 k))))
                    (glass:fb-text fb (* 10 k) y (first lines) :size (* 13 k) :color (glass:look :ink))
                    (glass:fb-text fb (* 10 k) (+ y (* 18 k)) (second lines) :size (* 11 k) :color (glass:look :dim)))
                  t))))))

(defun %shot-note-close ()
  (let ((s *shot-note*))
    (setq *shot-note* nil)
    (when (and s (%wm-desk-p *kiln-desk*) (member s (%wm-call "WM-SURFACES" *kiln-desk*)))
      (%wm-call "WM-CLOSE" *kiln-desk* s))))

(defun %shot-note-open ()
  "The window about the picture, at the bottom right; the keys stay with the window that has them."
  (let ((desk *kiln-desk*))
    (when (%wm-desk-p desk)
      (let ((focus (%wm-call "WM-FOCUS" desk)) (apps (%wm-call "WM-APPS" desk)) (d (%shot-density))
            (th (second *shot-thumb*))
            (title (cond ((getf *shot-state* :error) "Not saved") ((getf *shot-state* :frames) "Film saved") (t "Screenshot saved"))))
        (%kiln-desk-register-app desk title #'%shot-note-app :width 340 :height (+ 60 (ceiling th d)) :density-aware t)
        (let ((s (unwind-protect (%kiln-desk-open desk title)
                   (eval `(setf (,(%wm-sym "WM-APPS") ',desk) ',apps)))))        ; not an application to choose
          (setq *shot-note* s)
          (when s
            (eval (list 'setf (list (%wm-sym "SURF-X") (list 'quote s)) (- *t4-w* (%wm-call "SURF-CW" s) (* 16 d))
                        (list (%wm-sym "SURF-Y") (list 'quote s)) (- *t4-h* (%wm-call "SURF-CH" s) (* 16 d))))
            (%wm-call "WM-REDRAW" desk)
            (%wm-call "%FOCUS" desk focus)))))))

;;; ---- the menu -----------------------------------------------------------------------------------------------

(defun %shot-on-desk (desk dw dh)
  (declare (ignore dw dh))
  (%kiln-desk-register-action desk "Screenshot"
                              (list :submenu (cons "Whole Screen" (lambda () (screenshot)))
                                             (cons "Part or Window..." (lambda () (screenshot-choose :quick)))
                                             (cons "Panel, Films..." (lambda () (screenshot-choose :panel)))
                                             (cons "Front Window" (lambda () (screenshot :what :window)))
                                             (cons "In 5 Seconds" (lambda () (screenshot :seconds 5))))))
(pushnew '%shot-on-desk *kiln-desk-setup-hooks*)
