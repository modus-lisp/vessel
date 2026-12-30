;;;; pc-film.lisp -- a film of the screen, or of a part of it, in a file (x64 desk).
;;;;
;;;;   Command-Shift-5, Record      what the panel says (pc-screenshot.lisp)
;;;;   Command-Escape, or Stop      the end of it, on the plate at the bottom that counts the time
;;;;   (film-start) (film-stop) (film-state)   from a listener or over SSH
;;;;
;;;; A WebM file with VP8 video and no sound beside the screenshots; Media plays it, as does a web browser.
;;;;
;;;; THE DESK DOES NOT WAIT FOR IT.  Its thread only copies what was drawn since the last picture (rows of pixels,
;;;; and a frame of the card's own by the copy engine), and only when the coder has done with that one; a thread of its
;;;; own turns it into Y'CbCr and codes it.  So the pictures come as fast as they are coded: a desk where somebody types
;;;; at thirty a second, a film in a big window at a few.  Each carries its time, so the speed is right in any case.
;;;;
;;;; The plate with the time is not in the film: what it lies on is drawn again without it (glass.wm WM-PICTURE-UNDER).

(in-package :cl-user)

(defstruct (film (:conc-name film-))
  box                                   ; (x y w h) of the screen, W and H even once shrunk
  (unmoved 0)                           ; so many pictures in a row changed much and moved nowhere
  (shrink 1)                            ; that many pixels of the screen, across and down, make one of the film
  px                                    ; that part as it was at the last picture, X8R8G8B8
  dirty                                 ; its macroblocks changed since the coder last looked, a bit each
  boxes                                 ; what was drawn since the last picture: ((x0 y0 x1 y1) ...), of the screen
  (full nil) (ready nil)                ; one waits for the coder; the coder is up
  (at 0) (t0 0) (last 0) (coded 0) (frames 0) (bytes 0)
  y u v enc mux track
  notice (said "") under
  pointer arrow                         ; whether it is in the film, and its box when it was last drawn
  path no-note (end nil) (done nil) (failed nil))

(defvar *film* nil "The film being taken, or NIL.")
(defvar *film-last* nil "How the last one went: a plist.")
(defvar *film-wanted* nil "One asked for and not begun: (:due TIME :frames N . FILM-START's arguments).")
(defvar *film-rate* 30 "Pictures a second, at most.")
(defvar *film-most* 100000000 "The bytes at which a film ends by itself: it is in memory until then.")
(defvar *film-qi* 14 "VP8's quantizer index: 0 the finest, 127 the coarsest.  Text is sharp at this.")

(defun %film-fn (package name)
  (let* ((p (find-package package)) (s (and p (find-symbol name p)))) (and s (fboundp s) s)))
(defun film-ready-p () "Whether this image has the coder and the container."
  (and (%film-fn "VP8" "MAKE-ENCODER") (%film-fn "VP8" "ENCODE-INTER-FRAME") (%film-fn "CASSETTE" "WRITE-WEBM-FILE") t))

;;; ---- the desk's side ----------------------------------------------------------------------------------------

(defun %film-drawn (x0 y0 x1 y1)
  "*KZ-WATCH*: this part of the screen was drawn."
  (let ((f *film*))
    (when f
      (destructuring-bind (x y w h) (film-box f)
        (let ((x0 (max x0 x)) (y0 (max y0 y)) (x1 (min x1 (+ x w))) (y1 (min y1 (+ y h))))
          (when (and (< x0 x1) (< y0 y1))
            (if (< (length (film-boxes f)) 24)
                (push (list x0 y0 x1 y1) (film-boxes f))
                (setf (film-boxes f) (list (reduce '%nv-box-union (film-boxes f) :initial-value (list x0 y0 x1 y1)))))))))))

(defun %film-mark (f x0 y0 x1 y1)
  "The macroblocks of the box, of the film's own pixels, are to be coded."
  (let* ((d (film-dirty f)) (mb (* 16 (film-shrink f))) (cols (ceiling (third (film-box f)) mb)))
    (loop for r from (floor y0 mb) to (floor (- y1 1) mb)
          do (fill d 1 :start (+ (* r cols) (floor x0 mb)) :end (+ (* r cols) (floor (- x1 1) mb) 1)))))

(defun %film-take (f src stride box)
  "BOX (x0 y0 x1 y1) of the screen, from the pixels SRC with STRIDE to a row, into the film's."
  (destructuring-bind (fx fy w h) (film-box f)
    (declare (ignore h))
    (destructuring-bind (x0 y0 x1 y1) box
      (loop for y from y0 below y1
            do (replace (film-px f) src :start1 (+ (* (- y fy) w) (- x0 fx)) :start2 (+ (* y stride) x0) :end2 (+ (* y stride) x1)))
      (%film-mark f (- x0 fx) (- y0 fy) (- x1 fx) (- y1 fy)))))

(defun %film-words (f at pitch box)
  "The same from a picture at address AT, PITCH bytes a row."
  (destructuring-bind (fx fy w h) (film-box f)
    (declare (ignore h) (type fixnum fx fy w))
    (destructuring-bind (x0 y0 x1 y1) box
      (declare (type fixnum x0 y0 x1 y1))
      (let ((px (film-px f)))
        (declare (type (simple-array (unsigned-byte 32) (*)) px))
        (loop for y fixnum from y0 below y1
              do (let ((a (+ at (* y pitch) (* 4 x0))) (o (+ (* (- y fy) w) (- x0 fx))))
                   (declare (type fixnum a o))
                   (dotimes (i (- x1 x0)) (setf (aref px (+ o i)) (logand #xFFFFFF (mem-ref (+ a (* 4 i)) :u32)))))))
      (%film-mark f (- x0 fx) (- y0 fy) (- x1 fx) (- y1 fy)))))

(defun %film-clip (f x0 y0 x1 y1)
  "That box inside the film's, or NIL."
  (destructuring-bind (x y w h) (film-box f)
    (let ((x0 (max x0 x)) (y0 (max y0 y)) (x1 (min x1 (+ x w))) (y1 (min y1 (+ y h))))
      (and (< x0 x1) (< y0 y1) (list x0 y0 x1 y1)))))

(defun %film-plain-p ()
  "Whether the desk's framebuffer is the screen, pixel for pixel, but for a card's pictures."
  (let ((fb (%t4-desk-fb)))
    (and fb (eq (glass:fb-format fb) :xrgb) (equal *kiln-desk-place* '(1 0 0)) (not *nv-whole*) (not *t4p-placed*))))

(defun %film-arrow-box () (list *t4-px* *t4-py* (+ *t4-px* (* 11 *t4-scale*)) (+ *t4-py* (* 16 *t4-scale*))))

(defun %film-draw-arrow (f)
  "The pointer into the film's pixels, where it is."
  (destructuring-bind (fx fy w h) (film-box f)
    (let ((px (film-px f)) (k *t4-scale*))
      (loop for line in *t4-arrow* for r from 0
            do (dotimes (j k)
                 (let ((y (- (+ *t4-py* (* r k) j) fy)))
                   (when (< -1 y h)
                     (dotimes (i (* k (length line)))
                       (let ((c (char line (floor i k))) (x (- (+ *t4-px* i) fx)))
                         (when (and (char/= c #\Space) (< -1 x w)) (setf (aref px (+ (* y w) x)) (if (char= c #\1) #xFFFFFF 0))))))))))
    (let ((b (apply '%film-clip f (%film-arrow-box)))) (when b (%film-mark f (- (first b) fx) (- (second b) fy) (- (third b) fx) (- (fourth b) fy))))))

(defun %film-picture (f)
  "The next picture's pixels, where anything changed: true if it did."
  (let* ((boxes (shiftf (film-boxes f) nil)) (arrow (and (film-pointer f) (%film-arrow-box))) (plain (%film-plain-p))
         (cards (and plain (loop for (s x y w h to-x to-y) in (%shot-card-pictures)
                                 for b = (%film-clip f to-x to-y (+ to-x w) (+ to-y h))
                                 when b collect (list s x y w h to-x to-y b)))))
    (when (and arrow (not (equal arrow (film-arrow f))))             ; it moved: what was under it, and where it is
      (dolist (b (list (film-arrow f) arrow))
        (let ((b (and b (apply '%film-clip f b)))) (when b (push b boxes))))
      (setf (film-arrow f) arrow))
    (cond ((not plain)                                               ; a screen put together of several
           (multiple-value-bind (px w h) (%shot-screen)
             (declare (ignore h))
             (destructuring-bind (x y fw fh) (film-box f) (%film-take f px w (list x y (+ x fw) (+ y fh))))
             (setq boxes t)))
          ((or boxes cards)
           (let* ((fb (%t4-desk-fb)) (w (glass:fb-width fb)) (plate (and (film-notice f) (funcall (film-notice f) :box))))
             (dolist (b boxes) (%film-take f (glass:fb-pixels fb) w b))
             ;; what the plate lies on, without it
             (when plate
               (destructuring-bind (x y pw ph) plate
                 (let ((b (%film-clip f x y (+ x pw) (+ y ph))))
                   (when (and b (some (lambda (a) (and (< (first a) (third b)) (< (first b) (third a)) (< (second a) (fourth b)) (< (second b) (fourth a)))) boxes))
                     (let ((under (or (film-under f) (setf (film-under f) (glass:make-framebuffer w (glass:fb-height fb))))))
                       (%wm-call "WM-PICTURE-UNDER" *kiln-desk* under plate)
                       (%film-take f (glass:fb-pixels under) w b))))))
             (when cards
               (unless *shot-back* (setq *shot-back* (nv-surface *t4-w* *t4-h* :sysmem t)))
               (loop for (s x y w h to-x to-y) in cards do (nv-copy-rect s x y *shot-back* to-x to-y w h))
               (nv-ce-sync)
               (dolist (c cards) (%film-words f (getf *shot-back* :pa) (getf *shot-back* :pitch) (eighth c)))))))
    (when (or boxes cards)
      (when arrow (%film-draw-arrow f))
      t)))

(defun %film-time-text (f)
  (multiple-value-bind (m s) (floor (floor (- (get-internal-real-time) (film-t0 f)) internal-time-units-per-second) 60)
    (format nil "~D:~2,'0D" m s)))

(defun %film-frame ()
  "A frame hook while a film is taken or wanted."
  (let ((f *film*) (want *film-wanted*) (now (get-internal-real-time)))
    (cond ((and f (film-done f)) (%film-over f))
          (f (let ((text (if (film-end f) "Saving" (%film-time-text f))))
               (unless (string= text (film-said f))
                 (setf (film-said f) text)
                 (when (film-notice f) (funcall (film-notice f) text))))
             (when (and (not (film-end f)) (not (film-full f)) (>= (- now (film-last f)) (floor internal-time-units-per-second *film-rate*)))
               (when (%film-picture f)
                 (setf (film-last f) now (film-at f) (- now (film-t0 f)) (film-full f) t))))
          ((null want) (setq *kiln-frame-hooks* (remove '%film-frame *kiln-frame-hooks*)))
          ((%shot-count (getf want :due)))
          (*shot-note* (%shot-note-close))
          ((plusp (getf want :frames)) (decf (getf *film-wanted* :frames)))
          (t (setq *film-wanted* nil) (%film-begin want)))))

(defun %film-begin (want)
  (handler-case
      (destructuring-bind (x y w h) (let ((b (getf want :box))) (if b (%shot-on-screen b) (list 0 0 *t4-w* *t4-h*)))
        (let* ((x (max 0 x)) (y (max 0 y)) (k (or (getf want :shrink) 1)) (e (* 2 k)) (mb (* 16 k))
               (w (* e (floor (- (min (+ x w) *t4-w*) x) e))) (h (* e (floor (- (min (+ y h) *t4-h*) y) e)))
               (now (get-internal-real-time)))
          (when (or (< w mb) (< h mb)) (error "that part of the screen is too small for a film"))
          (let ((f (make-film :box (list x y w h) :shrink k :px (make-array (* w h) :element-type '(unsigned-byte 32) :initial-element 0)
                              :dirty (make-array (* (ceiling w mb) (ceiling h mb)) :element-type 'bit :initial-element 1)
                              :boxes (list (list x y (+ x w) (+ y h))) :t0 now :pointer (getf want :pointer) :no-note (getf want :no-note)
                              :path (concatenate 'string (let ((d (getf want :folder))) (if d (ensure-directories-exist d) (%shot-folder)))
                                                 (%shot-name "film" "webm")))))
            (setq *film* f *kz-watch* '%film-drawn)
            (setf (film-notice f) (%wm-call "WM-NOTICE" *kiln-desk* "0:00" :dot t :button "Stop" :on-button 'film-stop))
            (bt:make-thread (lambda () (%film-thread f)) :name "film")
            (t4-log "film: ~Dx~D to ~A" (floor w k) (floor h k) (film-path f)))))
    (error (c) (setq *film* nil *kz-watch* nil *film-last* (list :error (princ-to-string c))) (t4-log "film: ~A" c))))

(defun %film-over (f)
  "The coder is done: the plate away, and the window about the film."
  (when (film-notice f) (funcall (film-notice f) nil))
  (setq *film* nil *kz-watch* nil
        *film-last* (append (if (film-failed f) (list :error (film-failed f)) (list :done t))
                            (list :path (film-path f) :w (floor (third (film-box f)) (film-shrink f)) :h (floor (fourth (film-box f)) (film-shrink f)) :bytes (film-bytes f)
                                  :frames (film-frames f) :seconds (floor (film-at f) internal-time-units-per-second))))
  (t4-log "film: ~S" *film-last*)
  (unless (or *shot-wanted* *shot-busy*)
    (setq *shot-state* (copy-list *film-last*)
          *shot-thumb* (%shot-small (film-px f) (third (film-box f)) (fourth (film-box f)) (* 300 (%shot-density))))
    (unless (or *nv-whole* (film-no-note f)) (when *shot-note* (%shot-note-close)) (%shot-note-open))))

(defun film-start (&key box folder (seconds 0) pointer no-note (shrink 1))
  "A film of the screen, or of BOX (x y w h) of the desk, from SECONDS from now until (FILM-STOP).  SHRINK 2 is
half as wide and half as high, a quarter of the work (3 and 4 go further).  True unless one is being taken."
  (when (and (film-ready-p) (%wm-desk-p *kiln-desk*) (not *film*) (not *film-wanted*))
    (setq *film-wanted* (list :due (+ (get-internal-real-time) (* seconds internal-time-units-per-second)) :frames 2
                              :box box :folder folder :pointer pointer :no-note no-note :shrink (max 1 (min 4 shrink))))
    (pushnew '%film-frame *kiln-frame-hooks*)
    t))
(defun film-stop ()
  "The film being taken ends here, or the one asked for does not begin.  True if there was one."
  (cond (*film* (setf (film-end *film*) (or (film-end *film*) (get-internal-real-time))) t)
        (*film-wanted* (%shot-cancel) (setq *film-wanted* nil) t)))
(defun film-state ()
  "Of the film being taken: (:FILMING :FRAMES :BYTES :SECONDS), or how the last one went."
  (let ((f *film*))
    (cond (*film-wanted* :waiting)
          (f (list :filming :frames (film-frames f) :bytes (film-bytes f)
                            :seconds (floor (- (get-internal-real-time) (film-t0 f)) internal-time-units-per-second)))
          (t *film-last*))))

;;; ---- the coder's side ---------------------------------------------------------------------------------------

(defun %film-planes (px w h dirty y u v)
  "The macroblocks DIRTY says of the W x H picture PX as Y'CbCr into the planes: BT.601, 16 to 235, as VP8 has it."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type (simple-array (unsigned-byte 8) (*)) y u v)
           (type simple-bit-vector dirty) (type fixnum w h) (optimize (speed 3) (safety 0)))
  (let ((cols (ceiling w 16)) (cw (ash w -1)))
    (declare (type fixnum cols cw))
    (dotimes (m (length dirty))
      (when (= 1 (sbit dirty m))
        (multiple-value-bind (my mx) (floor m cols)
          (declare (type fixnum my mx))
          (let* ((x0 (* 16 mx)) (y0 (* 16 my)) (x1 (min w (+ x0 16))) (y1 (min h (+ y0 16))))
            (declare (type fixnum x0 y0 x1 y1))
            (loop for yy fixnum from y0 below y1 by 2
                  do (let ((a (* yy w)) (c (+ (* (ash yy -1) cw) (ash x0 -1))))
                       (declare (type fixnum a c))
                       (loop for xx fixnum from x0 below x1 by 2
                             do (let ((r 0) (g 0) (b 0))
                                  (declare (type fixnum r g b))
                                  (macrolet ((dot (i)
                                               `(let* ((i ,i) (p (aref px i)) (pr (logand 255 (ash p -16))) (pg (logand 255 (ash p -8))) (pb (logand 255 p)))
                                                  (declare (type fixnum i p pr pg pb))
                                                  (setf (aref y i) (ash (+ (* 16829 pr) (* 33039 pg) (* 6416 pb) 1081344) -16))
                                                  (incf r pr) (incf g pg) (incf b pb))))
                                    (dot (+ a xx)) (dot (+ a xx 1)) (dot (+ a w xx)) (dot (+ a w xx 1)))
                                  (setf (aref u c) (ash (+ (* 28784 b) (* -9714 r) (* -19070 g) 33685504) -18)
                                        (aref v c) (ash (+ (* 28784 r) (* -24103 g) (* -4681 b) 33685504) -18))
                                  (incf c)))))))))))

(defvar *film-clean-qi* 4 "What the coder had to code more coarsely than this is sharpened when nothing moves.")

(defun %film-planes-shrunk (px sw k w h dirty y u v)
  "%FILM-PLANES for a film of W x H whose every pixel is the mean of K x K of the picture PX, SW wide."
  (declare (type (simple-array (unsigned-byte 32) (*)) px) (type (simple-array (unsigned-byte 8) (*)) y u v)
           (type simple-bit-vector dirty) (type fixnum sw k w h) (optimize (speed 3) (safety 0)))
  (let ((cols (ceiling w 16)) (cw (ash w -1)) (kk (* k k)) (half (ash (* k k) -1)))
    (declare (type fixnum cols cw kk half))
    (dotimes (m (length dirty))
      (when (= 1 (sbit dirty m))
        (multiple-value-bind (my mx) (floor m cols)
          (declare (type fixnum my mx))
          (loop for yy fixnum from (* 16 my) below (min h (+ 16 (* 16 my))) by 2
                do (loop for xx fixnum from (* 16 mx) below (min w (+ 16 (* 16 mx))) by 2
                         do (let ((cr 0) (cg 0) (cb 0) (c (+ (* (ash yy -1) cw) (ash xx -1))))
                              (declare (type fixnum cr cg cb c))
                              (dotimes (q 4)
                                (let* ((ox (+ xx (logand q 1))) (oy (+ yy (ash q -1))) (rb 0) (g 0) (r 0) (b 0) (a (+ (* oy k sw) (* ox k))))
                                  (declare (type fixnum ox oy rb r g b a))
                                  ;; red and blue are summed in one word: at most 16 bytes each, so
                                  ;; blue's sum stays below red's
                                  (if (= k 2)
                                      (let* ((c0 (aref px a)) (c1 (aref px (+ a 1))) (c2 (aref px (+ a sw))) (c3 (aref px (+ a sw 1))))
                                        (declare (type fixnum c0 c1 c2 c3))
                                        (setq rb (+ (logand #xFF00FF c0) (logand #xFF00FF c1) (logand #xFF00FF c2) (logand #xFF00FF c3))
                                              g (+ (logand #xFF00 c0) (logand #xFF00 c1) (logand #xFF00 c2) (logand #xFF00 c3))
                                              r (ash (+ (ash rb -16) 2) -2) b (ash (+ (logand #xFFFF rb) 2) -2) g (ash (+ (ash g -8) 2) -2)))
                                      (progn
                                        (dotimes (j k)
                                          (dotimes (i k)
                                            (let ((p (aref px (+ a i))))
                                              (declare (type fixnum p))
                                              (incf rb (logand #xFF00FF p)) (incf g (logand #xFF00 p))))
                                          (incf a sw))
                                        (setq r (floor (+ (ash rb -16) half) kk) g (floor (+ (ash g -8) half) kk) b (floor (+ (logand #xFFFF rb) half) kk))))
                                  (setf (aref y (+ (* oy w) ox)) (ash (+ (* 16829 r) (* 33039 g) (* 6416 b) 1081344) -16))
                                  (incf cr r) (incf cg g) (incf cb b)))
                              (setf (aref u c) (ash (+ (* 28784 cb) (* -9714 cr) (* -19070 cg) 33685504) -18)
                                    (aref v c) (ash (+ (* 28784 cr) (* -24103 cg) (* -4681 cb) 33685504) -18))))))))))

(defun %film-add (f data key at)
  "DATA is the picture of the time AT, or of a millisecond after the one before."
  (setq at (setf (film-coded f) (max at (+ (film-coded f) (ceiling internal-time-units-per-second 1000)))))
  (funcall (%film-fn "CASSETTE" "ADD-FRAME") (film-mux f) (film-track f) (* 1000000 (floor (* 1000 at) internal-time-units-per-second)) data :keyframe key)
  (incf (film-frames f))
  (incf (film-bytes f) (length data)))

(defun %film-code (f dirty)
  "Code the planes as they are: a key frame the first time, then what DIRTY says."
  (let ((y (film-y f)) (u (film-u f)) (v (film-v f)) (w (floor (third (film-box f)) (film-shrink f))) (h (floor (fourth (film-box f)) (film-shrink f))))
    (if (film-enc f)
        ;; the search for a scroll or a drag of the whole picture costs near as much as the coding, so while a large
        ;; part of the picture changes and does not move (a film in a film) only one picture in four is searched
        (let ((large (> (* 8 (count 1 dirty)) (length dirty))) (n (film-unmoved f)))
          (multiple-value-bind (data coded deferred moved)
              (funcall (%film-fn "VP8" "ENCODE-INTER-FRAME") (film-enc f) y u v :qi *film-qi* :clean-qi *film-clean-qi* :dirty dirty
                       :motion (if (and large (> n 3) (/= 0 (mod n 4))) :none nil))
            (declare (ignore coded deferred))
            (setf (film-unmoved f) (if (or moved (not large)) 0 (1+ n)))
            (values data nil)))
        (let ((enc (funcall (%film-fn "VP8" "MAKE-ENCODER") w h)))
          (multiple-value-bind (data ry ru rv) (funcall (%film-fn "VP8" "ENCODE-GRAY-FRAME") y w h :qi *film-qi* :u u :v v)
            ;; through EVAL: a structure's slot writers are SETF expansions here, not functions (app.lisp %KILN-DESK-OPEN-AT)
            (eval `(setf ,@(loop for (slot val) in (list (list "VE-REF-Y" ry) (list "VE-REF-U" ru) (list "VE-REF-V" rv) (list "VE-HAVE-REF" t))
                                 append (list (list (find-symbol slot "VP8") `',enc) `',val))))
            (loop for (slot from) in (list (list "VE-PREV-Y" y) (list "VE-PREV-U" u) (list "VE-PREV-V" v))
                  do (replace (funcall (find-symbol slot "VP8") enc) from))
            (setf (film-enc f) enc)
            (values data t))))))

(defun %film-sharpen (f)
  "Code again, finely, a few of the macroblocks that were coded coarsely.  True if there were any."
  (let ((stale (and (film-enc f) (funcall (find-symbol "VE-STALE-MBS" "VP8") (film-enc f)))))
    (when (and stale (find 1 stale))
      (let ((at (- (get-internal-real-time) (film-t0 f))) (some (make-array (length stale) :element-type 'bit :initial-element 0)) (n 0))
        (loop for i = (position 1 stale) then (position 1 stale :start (1+ i))
              while (and i (< n 160)) do (setf (sbit some i) 1) (incf n) while (< (1+ i) (length stale)))
        (%film-add f (values (funcall (%film-fn "VP8" "ENCODE-INTER-FRAME") (film-enc f) (film-y f) (film-u f) (film-v f)
                                      :qi *film-clean-qi* :clean-qi *film-clean-qi* :dirty some :force t :motion :none))
                   nil at)
        t))))

(defun %film-thread (f)
  (handler-case
      (let* ((k (film-shrink f)) (sw (third (film-box f))) (w (floor sw k)) (h (floor (fourth (film-box f)) k)))
        (let ((mb (length (film-dirty f))) (zeros nil))
          (flet ((plane (n) (make-array n :element-type '(unsigned-byte 8) :initial-element 128)))
            (setf (film-y f) (plane (* w h)) (film-u f) (plane (ash (* w h) -2)) (film-v f) (plane (ash (* w h) -2))
                  zeros (make-array mb :element-type 'bit :initial-element 0)
                  (film-mux f) (funcall (%film-fn "CASSETTE" "MAKE-MUXER"))
                  (film-track f) (funcall (%film-fn "CASSETTE" "ADD-VIDEO-TRACK") (film-mux f) :width w :height h)))
          (loop
            (cond ((film-full f)
                   (let ((dirty (film-dirty f)) (at (film-at f)))
                     (if (= k 1)
                         (%film-planes (film-px f) w h dirty (film-y f) (film-u f) (film-v f))
                         (%film-planes-shrunk (film-px f) sw k w h dirty (film-y f) (film-u f) (film-v f)))
                     (setf (film-dirty f) (copy-seq zeros)
                           (film-full f) nil)                       ; the desk may copy the next one now
                     (multiple-value-bind (data key) (%film-code f dirty) (%film-add f data key at))
                     (when (> (film-bytes f) *film-most*) (film-stop))))
                  ((film-end f) (return))
                  ;; nothing new for a third of a second
                  ((and (> (- (get-internal-real-time) (film-t0 f) (film-at f)) (floor internal-time-units-per-second 3)) (%film-sharpen f)))
                  (t (sleep 0.004))))
          ;; the last picture stays until the end
          (when (film-enc f)
            (let ((end (max (- (film-end f) (film-t0 f)) (+ (film-coded f) (floor internal-time-units-per-second 25)))))
              (%film-add f (%film-code f zeros) nil end)
              (setf (film-at f) end)))
          (setf (film-bytes f) (funcall (%film-fn "CASSETTE" "WRITE-WEBM-FILE") (film-mux f) (film-path f)))))
    (serious-condition (c) (setf (film-failed f) (princ-to-string c))))
  (setf (film-done f) t))
