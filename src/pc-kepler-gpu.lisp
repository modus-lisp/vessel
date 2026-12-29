;;;; pc-kepler-gpu.lisp -- KILN-GPU (gpu.lisp's calls) on the bare desk's Kepler card, so that what draws through it
;;;; on a phone, a Mac or Windows draws here: stage's scenes.  After pc-kepler-3d.lisp and pc-kepler-demo.lisp.
;;;;
;;;; (gpu-language) is :LISP: a shader module is a list of (NAME . FUNCTION), the functions as shader.lisp has them
;;;; -- a vertex shader takes the vertex's number and answers the position and what goes on, one number after
;;;; another; a fragment shader takes those and answers a colour of four.  A buffer bound at INDEX is (FETCH INDEX
;;;; word), constants at INDEX (1 to 14) are (UNIFORM INDEX word), a texture at INDEX (SAMPLE INDEX uv).
;;;;
;;;; A frame is written as the card's own words straight into memory it reads, one stretch of memory a frame, two in
;;;; turn; it is submitted when a pass ends with :PRESENT.  A view of the whole screen is shown in three pictures
;;;; in turn; one of a part of it is copied onto the desk's picture.
;;;;
;;;; COMPUTE: a kernel in the module is (NAME THREADS . FUNCTION), THREADS (x y z) a group's.  Its buffers are at
;;;; their indices (0 to 15) for FETCH and STORE, its constants at 1 to 7.  A GPU-STORAGE lies in the card's own memory.

(defpackage #:kiln-gpu
  (:use #:cl)
  (:export #:gpu-view #:gpu-shader #:gpu-pipeline #:gpu-buffer #:gpu-write
           #:gpu-pass-begin #:gpu-pass-end #:with-gpu-pass #:gpu-use #:gpu-bind #:gpu-draw #:floats
           #:gpu-view-size #:gpu-depth #:gpu-cull #:gpu-constants #:gpu-texture #:gpu-bind-texture
           #:gpu-indices #:gpu-draw-indexed #:gpu-free #:gpu-view-hdr #:gpu-headroom
           #:gpu-language #:gpu-can #:gpu-viewport #:gpu-scissor #:gpu-index-bits #:gpu-view-remove #:gpu-window-view #:gpu-view-resize #:gpu-view-ready #:gpu-view-wait
           #:gpu-compute #:gpu-storage #:gpu-compute-begin #:gpu-compute-end #:with-gpu-compute #:gpu-dispatch #:gpu-read #:gpu-read-later))

(in-package :cl-user)

;;; ---- the frame's words ---------------------------------------------------------------------------------------

(defvar *nvw* nil "KILN-GPU's things on this card: a plist.")
(defvar *nvw-at* 0 "Where the next word goes.")
(defvar *nvw-end* 0 "Where they must stop: what is kept beside them is put at the end, and moves this.")
(defvar kiln-gpu::*open* nil "Whether a frame is being written.")
(defconstant +nvw-bytes+ #x100000 "A frame's words.")

(defmacro %nvw (&rest words) `(progn ,@(loop for w in words collect `(%nvw-word ,w))))
(defun %nvw-word (w)
  (when (>= *nvw-at* *nvw-end*) (error "kiln-gpu: more is drawn than a frame holds"))
  (modus-int::%mmio-write32 *nvw-at* w)
  (setq *nvw-at* (+ *nvw-at* 4)))
(defmacro %nvw-m (method &rest data)
  "METHOD of the 3D engine and its DATA into the frame."
  `(%nvw ,(logior (ash 1 29) (ash (length data) 16) (ash method -2)) ,@data))
(defun %nvw-list (words) (dolist (w words) (%nvw-word w)))

(defun %nvw-copy (to data &optional (start 0) (count (if (eq (array-element-type data) 'single-float) (* 4 (length data)) (length data))))
  "COUNT bytes, or all, of the single floats or octets DATA from byte START on into memory at TO, by 32-bit words."
  ;; the vector's address is taken again for each word: a collection may move it
  (dotimes (k (ceiling count 4))
    (modus-int::%mmio-write32 (+ to (* 4 k)) (mem-ref (+ (modus-int::%val->word data) 7 start (* 4 k)) :u32))))

(defun %nvw-seen (at like)
  "What the card wrote to staging memory from AT + 16 on, as a vector of the element type and length of LIKE, its header
   before it: to copy from in one move."
  (let ((float (eq (array-element-type like) 'single-float)))
    ;; by halves: a :U64 is a Lisp word, which has no lowest bit
    (loop for w in (list (logior (ash (length like) 8) (if float #x12 #x11)) 0 0 0) for i from 0 by 4 do (setf (mem-ref (+ at i) :u32) w))
    (modus-int::%word->val (+ at 9))))

(defun %nvw-copy-out (from data)
  "DATA, single floats or octets, filled from the memory at FROM, by words."
  (multiple-value-bind (words rest) (floor (if (eq (array-element-type data) 'single-float) (* 4 (length data)) (length data)) 4)
    (dotimes (k words) (setf (mem-ref (+ (modus-int::%val->word data) 7 (* 4 k)) :u32) (%nvg-r32 (+ from (* 4 k)))))
    (dotimes (i rest) (setf (aref data (+ (* 4 words) i)) (ldb (byte 8 (* 8 i)) (%nvg-r32 (+ from (* 4 words))))))
    data))

(defun %nvw-take (bytes)
  "BYTES at the end of the frame's memory: their address and the card's.  A frame they do not fit into is submitted first."
  (let ((n (* 256 (ceiling bytes 256))))
    (unless kiln-gpu::*open* (kiln-gpu::%frame))
    (when (< (- *nvw-end* *nvw-at*) (+ n 256)) (kiln-gpu::%submit) (kiln-gpu::%frame))
    (setq *nvw-end* (* 256 (floor (- *nvw-end* n) 256)))
    (destructuring-bind (pa va) (first (getf *nvw* :frames)) (values *nvw-end* (+ va (- *nvw-end* pa))))))

;;; ---- memory --------------------------------------------------------------------------------------------------
;;; Buffers lie in the machine's memory, those kernels write in the card's.  Below a megabyte their sizes are powers of
;;; two, cut from chunks of one.  Larger ones in the card's memory are pieces of its address space: one given back joins
;;; its neighbours there and may be cut anew (what lies behind the addresses need not be in one piece, so such a buffer
;;; has no :PA).  One given back is kept until the frame that may read it is done.

(defstruct (nvw-buffer (:constructor %nvw-buffer (pa va size bytes card))) pa va size bytes card (bits 16))

(defun %nvw-piece (size)
  "The card's address of SIZE bytes given back before, cut from the smallest piece that has them, or NIL."
  (let ((best nil))
    (dolist (p (getf *nvw* :pieces)) (when (and (>= (cdr p) size) (or (null best) (< (cdr p) (cdr best)))) (setq best p)))
    (when best
      (prog1 (car best)
        (incf (car best) size) (decf (cdr best) size)
        (when (zerop (cdr best)) (setf (getf *nvw* :pieces) (remove best (getf *nvw* :pieces))))))))

(defun %nvw-piece-back (va size)
  "Never joined at a multiple of 4 GB: no buffer may lie across one (%NVQ-PLACE)."
  (flet ((joins (at) (plusp (logand at #xFFFFFFFF))))
    (let* ((pieces (getf *nvw* :pieces)) (before (and (joins va) (find-if (lambda (p) (= va (+ (car p) (cdr p)))) pieces)))
           (after (and (joins (+ va size)) (find (+ va size) pieces :key #'car))))
      (cond (before (incf (cdr before) size)
                    (when after (incf (cdr before) (cdr after)) (setf (getf *nvw* :pieces) (remove after pieces))))
            (after (setf (car after) va) (incf (cdr after) size))
            (t (push (cons va size) (getf *nvw* :pieces)))))))

(defun %nvw-large (size card)
  "SIZE bytes, a megabyte or more: (address the-card's-address)."
  (if (not card)
      (nv3-memory size :sysmem t)
      (flet ((piece () (let ((va (%nvw-piece size))) (when va (list nil va)))))
        (or (piece)
            (handler-case (list nil (second (nv3-memory size)))
              (error (c)                                    ; full: what is given back and waits for a frame to end is waited for
                (%nvw-rest)
                (or (piece) (error c))))))))

(defun %nvw-buffer-of (bytes &optional card)
  (let* ((unit (if (and card *nvq* (>= bytes #x200000)) #x200000 #x20000)) ; the pages' size
         (size (if (> bytes #x100000) (* unit (ceiling bytes unit)) (max 256 (ash 1 (integer-length (- (max 1 bytes) 1)))))) (which (if card :card-chunk :chunk))
         (free (assoc (if card (- size) size) (getf *nvw* :free))))
    (cond ((cdr free) (let ((b (pop (cdr free)))) (setf (nvw-buffer-bytes b) bytes (nvw-buffer-bits b) 16) b))
          ((>= size #x100000) (destructuring-bind (pa va &rest more) (%nvw-large size card) (declare (ignore more)) (%nvw-buffer pa va size bytes card)))
          (t (let ((left (getf *nvw* which)))               ; (address, the card's address, bytes left)
               (when (or (null left) (< (third left) size))
                 (setq left (append (%nvw-large #x100000 card) (list #x100000))))
               (setf (getf *nvw* which) (list (and (first left) (+ (first left) size)) (+ (second left) size) (- (third left) size)))
               (%nvw-buffer (first left) (second left) size bytes card))))))

(defun %nvw-back (b)
  "Buffer B, which no frame reads any more, may be handed out again."
  (let ((size (nvw-buffer-size b)))
    (if (and (nvw-buffer-card b) (>= size #x100000))
        (%nvw-piece-back (nvw-buffer-va b) size)
        (let* ((key (if (nvw-buffer-card b) (- size) size)) (free (assoc key (getf *nvw* :free))))
          (if free (push b (cdr free)) (push (list key b) (getf *nvw* :free)))))))

(defun %nvw-reuse ()
  "Buffers given back before a frame that is done now may be handed out again."
  (setf (getf *nvw* :old) (loop for (seq . b) in (getf *nvw* :old) if (nvg-done-p seq) do (%nvw-back b) else collect (cons seq b))))

(defun %nvw-rest ()
  "All that is submitted done, and every buffer given back so far to be handed out again."
  (let ((open kiln-gpu::*open*))
    (when open (kiln-gpu::%submit))
    (nvg-sync)
    (%nvw-reuse)
    (let ((freed (getf *nvw* :freed))) (setf (getf *nvw* :freed) nil) (mapc #'%nvw-back freed))
    (when open (kiln-gpu::%frame))))

(defun nvw-screen ()
  "The surface the desk draws on, where it is on a card KILN-GPU works on, or NIL."
  (if *nvq* (nvr-desk-surface) *nvk-screen*))

(defun nvw-up ()
  "The 3D engine with what KILN-GPU needs beside it: the constants' buffers, the samplers, the frames' words."
  (unless (or *nvq* *nvg*) (nvg-up))
  (setq *nvw* (list :frames (list (nv3-memory +nvw-bytes+ :sysmem t) (nv3-memory +nvw-bytes+ :sysmem t)) :seqs (list 0 0)))
  (unless *nvq* (nvw-draw-up)))                             ; a card its own firmware runs computes without a thing drawn

(defun nvw-draw-up ()
  "What drawing needs besides, once."
  (unless *nvw* (nvw-up))
  (when (getf *nvw* :constants) (return-from nvw-draw-up nil))
  (unless *nv3* (nv3-up))
  (let ((cb (second (nv3-memory #x10000 :sysmem t))))
    (setf (getf *nvw* :texture) 16)
    ;; the samplers 16 on: linear (between levels too) or nearest, repeating or held at the edge
    (dotimes (k 4) (nv3-sampler (+ 16 k) :nearest (logbitp 0 k) :clamp (logbitp 1 k) :levels t))
    (nvg-submit
     (append (loop for i from 1 to 14 append (nv3-m #x2380 #x1000 (%nv3-hi cb) (%nv3-lo (+ cb (* i #x1000))))
                                      append (loop for stage in '(0 4) append (nv3-m (+ #x2410 (* #x20 stage)) (logior 1 (ash i 4)))))
             (nv3-m #x133C 1) (nv3-m #x1340 #x8006) (nv3-m #x134C #x8006) (nv3-m #x191C #x901) (nv3-tables-changed)))
    (nvg-sync)
    (setf (getf *nvw* :constants) cb)))

;;; ---- textures ------------------------------------------------------------------------------------------------

(defun %nvw-2d (base s)
  "The 2D engine's surface at BASE (#x200 to, #x230 from) is S: a level of a texture, or rows in memory."
  (append (nv-mthd 3 base #xD5 (if (getf s :rows) 1 0) (or (getf s :tile) 0) 1 0)
          (nv-mthd 3 (+ base #x14) (getf s :pitch) (getf s :w) (getf s :h) (%nv3-hi (getf s :va)) (%nv3-lo (getf s :va)))))

(defun %nvw-scale (from to)
  "FROM over all of TO: a copy, or each pixel the mean of the four it stands for when TO is half as big."
  (flet ((stride (a b) (let ((q (floor (ash a 32) b))) (list (logand q #xFFFFFFFF) (ash q -32)))))
    (append (%nvw-2d #x230 from) (%nvw-2d #x200 to)
            (nv-mthd 3 #x290 0) (nv-mthd 3 #x2AC 3) (nv-mthd 3 #x884 #x3F) (nv-mthd 3 #x888 1) (nv-mthd 3 #x88C (if (= (getf from :w) (getf to :w)) 0 #x11))
            (apply #'nv-mthd 3 #x8B0 0 0 (getf to :w) (getf to :h)
                   (append (stride (getf from :w) (getf to :w)) (stride (getf from :h) (getf to :h)) (list 0 0 0 0)))
            (nv3-m #x0110 0))))

(defun %nvw-levels (w h)
  "The levels of a W x H texture: their surfaces, :VA counted from the first, and the bytes in all."
  (let ((at 0) (out nil))
    (loop
      (let* ((tile (cond ((> h 64) #x40) ((> h 32) #x30) ((> h 16) #x20) ((> h 8) #x10) (t 0)))
             (rows (ash 8 (ash tile -4))) (pitch (* 64 (ceiling (* 4 w) 64))))
        (push (list :va at :pitch pitch :w w :h h :tile tile) out)
        (incf at (* pitch rows (ceiling h rows)))
        (when (= 1 w h) (return (values (nreverse out) at)))
        (setq w (max 1 (ash w -1)) h (max 1 (ash h -1)))))))

(defun %nvw-staging (bytes &optional (for :staging))
  "Memory for a picture on its way to the card, or, FOR another use, numbers on theirs from it, kept for the next."
  (let ((s (getf *nvw* for)))
    (if (and s (>= (third s) bytes)) s
        (setf (getf *nvw* for) (append (nv3-memory (+ 32 bytes) :sysmem t) (list bytes))))))

(defun %nvw-texture (rgba w h)
  "The number of a new texture: RGBA's bytes and its smaller levels."
  (multiple-value-bind (levels bytes) (%nvw-levels w h)
    (let* ((n (getf *nvw* :texture)) (m (nv3-memory bytes :kind #xFE)) (pitch (* 256 (ceiling (* 4 w) 256))) (raw (%nvw-staging (* pitch h)))
           (levels (loop for l in levels collect (list* :va (+ (second m) (getf l :va)) (cddr l)))) (k 0))
      (when (>= n 2047) (error "kiln-gpu: no room for one more texture"))
      (dotimes (y h)
        (dotimes (x w)
          (modus-int::%mmio-write32 (+ (first raw) (* y pitch) (* 4 x)) (mem-ref (+ (modus-int::%val->word rgba) 7 k) :u32)) (incf k 4)))
      (nvg-submit (append (%nvw-scale (list :rows t :va (second raw) :pitch pitch :w w :h h) (first levels))
                          (loop for (a b) on levels while b append (%nvw-scale a b))))
      (let ((at (+ (first (getf *nv3* :tex)) (* 32 n))) (l (first levels)) (last (- (length levels) 1)))
        (loop for x in (if *nvq* (nvr-texture-words l :order '(2 3 4 5) :levels (length levels)) (list (logior 8 (* #b1001001001 (ash 2 6)) (ash 2 18) (ash 3 21) (ash 4 24) (ash 5 27)) (%nv3-lo (getf l :va))
                             (logior #xC0001000 #x4000 (ash (getf l :tile) 18) (%nv3-hi (getf l :va)))
                             #x00300000 (logior (ash 1 31) w) (logior (ash last 28) (ash 1 16) h) #x03000000 (ash last 4)))
              for a from at by 4 do (%nvg-w32 a x)))
      (nvg-submit (append (nv3-tables-changed) (nv3-pictures-changed)))
      (nvg-sync)
      (setf (getf *nvw* :texture) (+ n 1))
      n)))

;;; ---- the calls -----------------------------------------------------------------------------------------------

(in-package #:kiln-gpu)

(defstruct (gview (:constructor %gview (x y w h color depth screens))) x y w h color depth screens (shown 0) (due 0) (open t) window (drawing nil))
(defstruct (gpipeline (:constructor %gpipeline (program blend))) program blend)
(defstruct (gpass (:constructor %gpass (view))) view)
(defstruct (cpass (:constructor %cpass ())) kernel (buffers (make-array 16 :initial-element nil)) (constants (make-array 8 :initial-element nil)))

(defun gpu-language () :lisp)
(defun gpu-can (what)
  "Has the card WHAT not every card with this language has?  :BYTE-PRODUCTS, kiln-shader's; :REGISTERS, more than 63 a thread."
  (and (member what '(:byte-products :registers)) cl-user::*nvq* t))
(defun gpu-view-hdr (view &optional on) (declare (ignore view on)) nil)
(defun gpu-headroom () 1.0)

(defun floats (&rest xs)
  (let ((v (make-array (length xs) :element-type 'single-float)))
    (loop for x in xs for i from 0 do (setf (aref v i) (float x 1.0)))
    v))

(defun %target (w h depth)
  "A picture to draw on, W x H: one a view gave back, or a new one."
  (let ((free (find-if (lambda (f) (equal (first f) (list w h depth))) (getf cl-user::*nvw* :targets))))
    (setf (getf cl-user::*nvw* :targets) (remove free (getf cl-user::*nvw* :targets)))
    (if free (second free) (cl-user::nv3-target w h :depth depth))))

(defun gpu-view (x y w h)
  "A view W x H at X, Y of the screen, or the whole of it (0 0 0 0), which is the view's until GPU-VIEW-REMOVE."
  (cl-user::nvw-draw-up)
  (let* ((full (and (zerop w) (zerop h))) (w (if full cl-user::*t4-w* w)) (h (if full cl-user::*t4-h* h)))
    (when (and full cl-user::*nvq*) (cl-user::nvr-window-take))
    (when (and full cl-user::*t4-hw-pointer*)
      (funcall cl-user::*t4-hw-pointer* w h)
      (setf cl-user::*t4-hw-pointer* (lambda (x y) (declare (ignore x y)) nil)))
    (%gview x y w h (%target w h nil) (%target w h t)
            (when full
              (or (getf cl-user::*nvw* :screens)
                  (setf (getf cl-user::*nvw* :screens) (loop repeat 3 collect (cl-user::nv-surface w h))))))))

(defun gpu-window-view (w h)
  "A view for a window of the desk, W x H at most (GPU-VIEW-RESIZE): its pictures stay on the card, which lays them over
   the desk's (NVW-WINDOW-SHOW), and drawing one waits for nothing.  Only where the card's own firmware runs it."
  (cl-user::nvw-draw-up)
  (let* ((sw (cl:max w cl-user::*t4-w*)) (sh (cl:max h cl-user::*t4-h*)) (view (%gview 0 0 w h (%target sw sh nil) (%target sw sh t) nil)))
    (setf (gview-window view) (or (pop (getf cl-user::*nvw* :windows)) (loop repeat 2 collect (cl-user::nv-surface sw sh))))
    view))
(defun gpu-view-resize (view w h) (setf (gview-w view) w (gview-h view) h))
(defun gpu-view-ready (view)
  "Is the picture of a GPU-WINDOW-VIEW last drawn done?  Then it is the one that shows, and the next may be drawn."
  (let ((seq (gview-drawing view)))
    (cond ((null seq) t)
          ((cl-user::nvg-done-p seq) (setf (gview-drawing view) nil (gview-shown view) 1 (gview-window view) (reverse (gview-window view))) t))))

(defun gpu-view-size (view) (if (gview-open view) (values (gview-w view) (gview-h view)) (values 0 0)))

(defun gpu-view-remove (view)
  "The screen is the desk's again."
  (when (gview-open view)
    (setf (gview-open view) nil)
    (cl-user::nvg-sync)
    (dolist (f (list (list nil (gview-color view)) (list t (gview-depth view))))
      (push (list (list (getf (gview-color view) :w) (getf (gview-color view) :h) (first f)) (second f)) (getf cl-user::*nvw* :targets)))
    (when (gview-window view) (push (gview-window view) (getf cl-user::*nvw* :windows)))
    (when (gview-screens view)
      (when cl-user::*t4-hw-pointer*
        (setf cl-user::*t4-hw-pointer* (if cl-user::*nvq* 'cl-user::nv-pointer-move 'cl-user::nvk-pointer-move))
        (funcall cl-user::*t4-hw-pointer* cl-user::*t4-px* cl-user::*t4-py*))
      (cl-user::%nv3-show nil))))

(defun gpu-view-wait (view)
  "Until the picture last shown is on the screen."
  (loop while (plusp (- (gview-due view) (get-internal-real-time))) do (cl-user::%t4-idle-pause)))

(defun gpu-shader (source) source)

(defun gpu-pipeline (shader vertex-fn fragment-fn &key (blend :alpha))
  (cl-user::nvw-draw-up)
  (let* ((key (list shader vertex-fn fragment-fn)) (known (assoc key (getf cl-user::*nvw* :programs) :test (lambda (a b) (every #'equal a b)))))
    (flet ((f (name) (or (cdr (assoc name shader :test #'equal)) (error "kiln-gpu: the shader has no ~A" name))))
      (unless known
        (setq known (cons key (cl-user::nv3-program (f vertex-fn) (f fragment-fn))))
        (push known (getf cl-user::*nvw* :programs))))
    (%gpipeline (apply #'cl-user::nv3-use-shaders (cdr known))
                (ecase blend (:none nil) (:alpha '(#x4302 #x4303 #x4001 #x4303)) ((:add :additive) '(#x4302 #x4001 #x4001 #x4001))
                  (:premultiplied '(#x4001 #x4303 #x4001 #x4303))))))

;;; Buffers
(defun %bytes (data) (if (integerp data) data (if (eq (array-element-type data) 'single-float) (* 4 (length data)) (length data))))

(defun gpu-buffer (data)
  (let ((b (cl-user::%nvw-buffer-of (%bytes data))))
    (if (integerp data)
        (loop for o from 0 below data by 4 do (cl-user::%nvg-w32 (+ (cl-user::nvw-buffer-pa b) o) 0))
        (cl-user::%nvw-copy (cl-user::nvw-buffer-pa b) data))
    b))
(defun gpu-write (buffer data &optional (offset 0))
  (when (<= (+ offset (%bytes data)) (cl-user::nvw-buffer-bytes buffer))
    (if (cl-user::nvw-buffer-card buffer) (%upload buffer offset data) (cl-user::%nvw-copy (+ (cl-user::nvw-buffer-pa buffer) offset) data)) 1))
(defun gpu-free (buffer)
  (when (cl-user::nvw-buffer-p buffer) (push buffer (getf cl-user::*nvw* :freed)))        ; read by the next frame submitted, at the latest
  nil)

(defun gpu-index-bits (indices) (cl-user::nvw-buffer-bits indices))
(defun gpu-indices (indices &key bits)
  (let* ((n (length indices)) (bits (or bits (if (and (plusp n) (>= (reduce #'cl:max indices) 65536)) 32 16)))
         (b (cl-user::%nvw-buffer-of (* n (floor bits 8)))) (at (cl-user::nvw-buffer-pa b)) (half nil))
    (setf (cl-user::nvw-buffer-bits b) bits)
    (map nil (lambda (i)
               (cond ((= bits 32) (cl-user::%nvg-w32 at i) (incf at 4))
                     (half (cl-user::%nvg-w32 at (logior half (ash i 16))) (incf at 4) (setq half nil))
                     (t (setq half i))))
         indices)
    (when half (cl-user::%nvg-w32 at half))
    b))

(defun gpu-texture (rgba width height)
  (assert (>= (length rgba) (* 4 width height)))
  (cl-user::nvw-draw-up)
  (cl-user::%nvw-texture (coerce rgba '(simple-array (unsigned-byte 8) (*))) width height))

;;; A pass
(defvar *waited* 0 "Clock units spent waiting for the card to draw.")

(defun %frame ()
  "The words of a new frame go into the memory of the one before the last, once that is drawn."
  (let ((w cl-user::*nvw*))
    (cl-user::nvg-sync (first (getf w :seqs)))
    (cl-user::%nvw-reuse)
    (setf cl-user::*nvw-at* (first (first (getf w :frames))) cl-user::*nvw-end* (+ cl-user::*nvw-at* cl-user::+nvw-bytes+ -256) *open* t)))

(defvar *running* nil "The addresses read and those written by the jobs that may still run: two lists.")
(defun %settle ()
  "The card waits here until the jobs before are done."
  (when *running* (setq *running* nil) (cl-user::%nvw-list (cl-user::nvx-wait))))

(defun %submit ()
  "The frame written goes to the card: its fence."
  (%settle)
  (destructuring-bind ((now next) (last)) (list (getf cl-user::*nvw* :frames) (cdr (getf cl-user::*nvw* :seqs)))
    (let ((seq (cl-user::nvg-submit-at (second now) (floor (- cl-user::*nvw-at* (first now)) 4))))
      (dolist (b (getf cl-user::*nvw* :freed)) (push (cons seq b) (getf cl-user::*nvw* :old)))
      (setf (getf cl-user::*nvw* :freed) nil (getf cl-user::*nvw* :frames) (list next now) (getf cl-user::*nvw* :seqs) (list last seq) *open* nil)
      seq)))

(defun gpu-pass-begin (view &key (clear 0))
  (when (gview-open view)
    (unless *open* (%frame))
    (%settle)
    (let ((c (gview-color view)))
      (cl-user::%nvw-list (cl-user::nv3-draw-on c (gview-depth view)))
      (cl-user::%nvw-m #x021C #x1011) (unless cl-user::*nvq* (cl-user::%nvw-m #x142C 0)) (cl-user::%nvw-m #x1338 0)          ; buffers and textures may be new
      (gpu-viewport nil 0 0 (gview-w view) (gview-h view))
      (cl-user::%nvw-m #x12E8 1)
      (flet ((byte8 (n) (cl-user::t4g-f32 (/ (ldb (byte 8 n) clear) 255.0))))
        (when clear (cl-user::%nvw-m #x0D80 (byte8 16) (byte8 8) (byte8 0) #x3F800000)))
      (cl-user::%nvw-m #x0D90 #x3F800000)
      (if clear (cl-user::%nvw-m #x19D0 #x3D) (cl-user::%nvw-m #x19D0 1)))
    (%gpass view)))

(defun gpu-pass-end (pass &key (present t))
  (let ((view (gpass-view pass)))
    (when (and present (gview-window view))
      (cl-user::%nvw-list (cl-user::nv3-resolve (gview-color view) (second (gview-window view)) 0 0 (gview-w view) (gview-h view)))
      (setf (gview-drawing view) (%submit))
      (return-from gpu-pass-end nil)))
  (when present
    (let* ((view (gpass-view pass)) (screens (gview-screens view)) (to (if screens (nth (gview-shown view) screens) (cl-user::nvw-screen))))
      (cl-user::%nvw-list (if screens (cl-user::nv3-resolve (gview-color view) to) (cl-user::nv3-resolve (gview-color view) to (gview-x view) (gview-y view))))
      (let ((seq (%submit)) (t0 (get-internal-real-time)))
        (cl-user::nvg-sync seq)
        (incf *waited* (- (get-internal-real-time) t0)))
      (unless cl-user::*nvq* (cl-user::nvp-tick))           ; the card rests; with the whole screen drawn on, the desk is never idle to do it
      (cond (screens
             (gpu-view-wait view)                         ; the one before is on the screen, so the one before that is free
             (cl-user::%nv3-show to)
             (setf (gview-due view) (+ (get-internal-real-time) (cl-user::%nv3-until-shown)) (gview-shown view) (mod (+ 1 (gview-shown view)) 3)))
            (t (cl-user::%t4-drawn (gview-x view) (gview-y view) (gview-w view) (gview-h view)))))))

(defmacro with-gpu-pass ((pass view &key (clear 0) (present t)) &body body)
  `(let ((,pass (gpu-pass-begin ,view :clear ,clear)))
     (when ,pass
       (unwind-protect (progn ,@body) (gpu-pass-end ,pass :present ,present))
       t)))

(defun gpu-viewport (pass x y width height)
  (let ((fx (cl-user::t4g-f32 (/ width 2.0))) (fy (/ height 2.0)))
    (cl-user::%nvw-m #x0C00 (logior (ash width 16) x) (logior (ash height 16) y))
    (cl-user::%nvw-m #x0A00 fx (cl-user::t4g-f32 (- fy)) #x3F800000 (cl-user::t4g-f32 (+ x (/ width 2.0))) (cl-user::t4g-f32 (+ y fy)) 0))
  (gpu-scissor pass x y width height))
(defun gpu-scissor (pass x y width height)
  (declare (ignore pass))
  (cl-user::%nvw-m #x0E00 1 (logior (ash (+ x width) 16) x) (logior (ash (+ y height) 16) y)))

(defun gpu-use (pass pipeline)
  (when (cpass-p pass) (setf (cpass-kernel pass) pipeline) (return-from gpu-use nil))
  (cl-user::%nvw-list (gpipeline-program pipeline))
  (let ((b (gpipeline-blend pipeline)))
    (cl-user::%nvw-m #x1360 (if b 1 0))
    (when b
      (cl-user::%nvw-m #x1344 (first b)) (cl-user::%nvw-m #x1348 (second b)) (cl-user::%nvw-m #x1350 (third b)) (cl-user::%nvw-m #x1358 (fourth b)))))

(defun gpu-depth (pass mode)
  (declare (ignore pass))
  (cl-user::%nvw-m #x12CC (if (eq mode :none) 0 1)) (cl-user::%nvw-m #x12E8 (if (eq mode :test-and-write) 1 0)) (cl-user::%nvw-m #x130C #x203))
(defun gpu-cull (pass mode)
  (declare (ignore pass))
  (cl-user::%nvw-m #x1918 (if (eq mode :none) 0 1) #x901 (if (eq mode :front) #x404 #x405)))

(defun gpu-bind (pass buffer index &key (stage :vertex))
  (when (cpass-p pass) (setf (svref (cpass-buffers pass) index) (cl-user::nvw-buffer-va buffer)) (return-from gpu-bind nil))
  (let ((cb (second (getf cl-user::*nv3* :cb))) (va (cl-user::nvw-buffer-va buffer)))
    (dolist (s (ecase stage (:vertex '(0)) (:fragment '(4)) (:both '(0 4))))
      (let ((at (+ cb (* s #x1000))))
        (cl-user::%nvw-m #x2380 #x1000 (cl-user::%nv3-hi at) (cl-user::%nv3-lo at))
        (cl-user::%nvw #xA00308E3 (+ cl-user::+nvs-bases+ (* 8 index)) (cl-user::%nv3-lo va) (cl-user::%nv3-hi va))))))

(defun gpu-constants (pass data index &key (stage :both))
  (declare (ignore stage))
  (when (cpass-p pass) (assert (<= 1 index 7)) (setf (svref (cpass-constants pass) index) (copy-seq data)) (return-from gpu-constants nil))
  (let* ((n (length data)) (at (+ (getf cl-user::*nvw* :constants) (* index #x1000))))
    (assert (<= 1 index 14))
    (cl-user::%nvw-m #x2380 #x1000 (cl-user::%nv3-hi at) (cl-user::%nv3-lo at))
    (cl-user::%nvw (logior #xA00008E3 (ash (+ n 1) 16)) 0)
    (when (>= (+ cl-user::*nvw-at* (* 4 n)) cl-user::*nvw-end*) (error "kiln-gpu: more is drawn than a frame holds"))
    (cl-user::%nvw-copy cl-user::*nvw-at* data)
    (incf cl-user::*nvw-at* (* 4 n))))

(defun gpu-bind-texture (pass texture index &key (stage :fragment) (filter :linear) (wrap :repeat))
  (declare (ignore pass stage))
  (let ((cb (+ (second (getf cl-user::*nv3* :cb)) #x8000))
        (sampler (+ 16 (ecase filter (:linear 0) (:nearest 1)) (ecase wrap (:repeat 0) ((:clamp :clamp-to-edge) 2)))))
    (cl-user::%nvw-m #x2380 #x100 (cl-user::%nv3-hi cb) (cl-user::%nv3-lo cb))
    (cl-user::%nvw #xA00208E3 (* 4 index) (logior texture (ash sampler 20)))))

(defun %primitive (p) (ecase p (:triangles 4) (:triangle-strip 5) (:lines 1) (:points 0)))
(defun gpu-draw (pass count &key (start 0) (primitive :triangles))
  (declare (ignore pass))
  (cl-user::%nvw-m #x1618 (%primitive primitive)) (cl-user::%nvw-m #x0D74 start count) (cl-user::%nvw-m #x1614 0))
(defun gpu-draw-indexed (pass indices count &key (first 0) (primitive :triangles))
  (declare (ignore pass))
  (let* ((va (cl-user::nvw-buffer-va indices)) (end (+ va (cl-user::nvw-buffer-size indices) -1)))
    (if cl-user::*nvq*                                      ; its size, not its end
        (let ((n (cl-user::nvw-buffer-size indices)))
          (cl-user::%nvw-m #x17C8 (cl-user::%nv3-hi va) (cl-user::%nv3-lo va)) (cl-user::%nvw-m #x0238 (cl-user::%nv3-hi n) (cl-user::%nv3-lo n))
          (cl-user::%nvw-m #x17D8 (if (= 32 (cl-user::nvw-buffer-bits indices)) 2 1)))
        (cl-user::%nvw-m #x17C8 (cl-user::%nv3-hi va) (cl-user::%nv3-lo va) (cl-user::%nv3-hi end) (cl-user::%nv3-lo end)
                         (if (= 32 (cl-user::nvw-buffer-bits indices)) 2 1)))
    (cl-user::%nvw-m #x1618 (%primitive primitive)) (cl-user::%nvw-m #x17DC first count) (cl-user::%nvw-m #x1614 0)))

;;; ---- compute -------------------------------------------------------------------------------------------------

(defstruct (gkernel (:constructor %gkernel (program threads shared read written))) program threads shared read written)

(defun %kernel-of (function threads)
  (unless cl-user::*nvw* (cl-user::nvw-up))
  (unless cl-user::*nvx* (cl-user::nvx-up))
  (multiple-value-bind (code registers shared read written) (cl-user::nvs-kernel function threads)
    (%gkernel (cl-user::nvx-kernel code :registers registers) threads shared read written)))

(defun gpu-compute (shader kernel)
  "SHADER's KERNEL, ready to run."
  (let* ((key (list shader kernel)) (known (assoc key (getf cl-user::*nvw* :kernels) :test (lambda (a b) (every #'equal a b)))))
    (or (cdr known)
        (destructuring-bind (threads . function) (or (cdr (assoc kernel shader :test #'equal)) (error "kiln-gpu: the shader has no ~A" kernel))
          (let ((k (%kernel-of function threads))) (push (cons key k) (getf cl-user::*nvw* :kernels)) k)))))

(defun gpu-compute-begin () (%cpass))
(defun gpu-compute-end (pass) (declare (ignore pass)) (when *open* (%submit)) nil)
(defmacro with-gpu-compute ((pass) &body body)
  `(let ((,pass (gpu-compute-begin))) (unwind-protect (progn ,@body) (gpu-compute-end ,pass))))

(defun %in-turn (kernel buffers)
  "Jobs run beside each other, but one that reads what another writes, or writes what it reads or writes, waits for all."
  (let ((running (or *running* (list nil))) (read (gkernel-read kernel)) (written (gkernel-written kernel)))
    (when (or (dolist (n read) (when (member (svref buffers n) (cdr running)) (return t)))
              (dolist (n written) (let ((b (svref buffers n))) (when (or (member b (cdr running)) (member b (car running))) (return t)))))
      (%settle) (setq running (list nil)))
    (dolist (n read) (push (svref buffers n) (car running)))
    (dolist (n written) (push (svref buffers n) (cdr running)))
    (setq *running* running)))

(defun %dispatch (kernel groups buffers constants)
  "KERNEL over GROUPS (x y z), BUFFERS a vector of the card's addresses, CONSTANTS one of vectors: into the frame."
  (let* ((sizes (loop for c across constants collect (if c (* 256 (ceiling (%bytes c) 256)) 0))))
    ;; the job's words, then the buffers' addresses as the end of constant buffer 0, then the constants: sizes in whole 256s
    (multiple-value-bind (pa va) (cl-user::%nvw-take (+ 256 #x500 (reduce #'+ sizes)))
      (let ((at #x600) (bound (list (list 0 (+ va 256) #x500))))
        (loop for b across buffers for i from 0
              when b do (cl-user::%nvg-w32 (+ pa 256 cl-user::+nvs-bases+ (* 8 i)) (cl-user::%nv3-lo b)) (cl-user::%nvg-w32 (+ pa 260 cl-user::+nvs-bases+ (* 8 i)) (cl-user::%nv3-hi b)))
        (loop for c across constants for size in sizes for i from 0
              when c do (cl-user::%nvw-copy (+ pa at) c) (push (list i (+ va at) size) bound) (incf at size))
        (cl-user::nvx-job pa (gkernel-program kernel) groups (gkernel-threads kernel) bound (gkernel-shared kernel))
        (%in-turn kernel buffers)
        (cl-user::%nvw-list (cl-user::nvx-start va nil))))))

(defun gpu-dispatch (pass x &optional (y 1) (z 1))
  (%dispatch (cpass-kernel pass) (list x y z) (cpass-buffers pass) (cpass-constants pass)))

;;; The card's own memory is written and read by the card: a kernel copies
(defun %copy-words ()
  (let ((i (kiln-shader:place 64)))
    (kiln-shader:only-when (kiln-shader:< i (kiln-shader:uniform-whole 1 0)))
    (kiln-shader:store 1 i (kiln-shader:fetch-whole 0 i))))
(defun %clear-words ()
  (let ((i (kiln-shader:place 64)))
    (kiln-shader:only-when (kiln-shader:< i (kiln-shader:uniform-whole 1 0)))
    (kiln-shader:store 1 i 0)))
(defparameter *copying* '(("copy" (64 1 1) . %copy-words) ("clear" (64 1 1) . %clear-words)))

(defun %move (kernel from to bytes)
  (%settle)                                                 ; FROM and TO may lie inside of buffers
  (loop for o from 0 below bytes by #x800000                ; 32768 groups at most
        do (let ((n (ceiling (min #x800000 (- bytes o)) 4)) (words (make-array 4 :element-type '(unsigned-byte 8))))
             (dotimes (i 4) (setf (aref words i) (ldb (byte 8 (* 8 i)) n)))
             (%dispatch (gpu-compute *copying* kernel) (list (ceiling n 64) 1 1) (vector (and from (+ from o)) (+ to o)) (vector nil words))))
  (%settle))

(defun %upload (buffer offset data)
  (loop with n = (%bytes data) for o from 0 below n by #x40000 for bytes = (min #x40000 (- n o))
        do (multiple-value-bind (pa va) (cl-user::%nvw-take bytes)
             (cl-user::%nvw-copy pa data o bytes)
             (%move "copy" va (+ (cl-user::nvw-buffer-va buffer) offset o) bytes))))

(defun gpu-storage (data)
  "A buffer of the card's own memory with DATA, a vector, in it, or DATA zero bytes."
  (unless cl-user::*nvw* (cl-user::nvw-up))
  (let ((b (cl-user::%nvw-buffer-of (%bytes data) t)))
    (if (integerp data) (%move "clear" nil (cl-user::nvw-buffer-va b) data) (%upload b 0 data))
    b))

(defun gpu-read-later (buffer into)
  "BUFFER, of the card's memory, copied out after all submitted before, without waiting: a function that answers NIL
   until that is done, then INTO, filled.  One at a time."
  (let ((n (%bytes into)))
    (destructuring-bind (pa va size) (cl-user::%nvw-staging n :later)
      (declare (ignore size))
      (%move "copy" (cl-user::nvw-buffer-va buffer) (+ va 16) n)
      (let ((seq (%submit)))
        (lambda () (when (cl-user::nvg-done-p seq) (replace into (cl-user::%nvw-seen pa into))))))))

(defun %nvw-results-later (buffer into)
  "BUFFER, as long as INTO, copied out as part of the frame being written: %NVW-RESULTS answers it when that is done."
  (%move "copy" (cl-user::nvw-buffer-va buffer) (+ 16 (second (cl-user::%nvw-staging (%bytes into) :results))) (%bytes into)))
(defun %nvw-results (like) (cl-user::%nvw-seen (first (getf cl-user::*nvw* :results)) like))

(defun gpu-read (buffer into &optional (offset 0))
  "INTO, single floats or octets, filled from BUFFER at byte OFFSET, everything submitted before done; INTO."
  (let ((n (%bytes into)) (seen nil))
    (when (cl-user::nvw-buffer-card buffer)
      (destructuring-bind (pa va size) (cl-user::%nvw-staging n)
        (declare (ignore size))
        (%move "copy" (+ (cl-user::nvw-buffer-va buffer) offset) (+ va 16) n) (setq seen pa)))
    (when *open* (%submit))
    (cl-user::nvg-sync)
    (if seen
        (replace into (cl-user::%nvw-seen seen into))
        (cl-user::%nvw-copy-out (+ (cl-user::nvw-buffer-pa buffer) offset) into))))

(in-package :cl-user)

;;; ---- a view in a window ---------------------------------------------------------------------------------------

(defun %nvw-window-boxes (desk fb)
  "What of FB's window on DESK (glass.wm) nothing covers: boxes (x y w h to-x to-y), X and Y from the contents' corner."
  (let ((s (find fb (%wm-call "WM-SURFACES" desk) :key (lambda (s) (%wm-call "SURF-FB" s)))))
    (when s
      (destructuring-bind (k x0 y0) *kiln-desk-place*
        (let* ((cx (%wm-call "SX" s)) (cy (%wm-call "SY" s))
               (parts (list (%wm-call "BOX-INTERSECT" (list cx cy (%wm-call "SURF-CW" s) (%wm-call "SURF-CH" s)) (%wm-call "SCREEN-BOX" desk)))))
          (dolist (b (%wm-call "BOXES-ABOVE" desk s)) (setq parts (loop for p in parts when p append (%wm-call "BOX-DIFFERENCE" p b))))
          (loop for p in parts when p collect (destructuring-bind (x y w h) p (list (* k (- x cx)) (* k (- y cy)) (* k w) (* k h) (+ x0 (* k x)) (+ y0 (* k y))))))))))

(defun nvw-window-show (desk fb view)
  "VIEW, a KILN-GPU:GPU-WINDOW-VIEW, is what the window of FB shows from now on: a function that ends it."
  (let ((over (lambda () (when (plusp (kiln-gpu::gview-shown view))
                           (let ((s (first (kiln-gpu::gview-window view)))) (loop for b in (%nvw-window-boxes desk fb) collect (cons s b)))))))
    (push over *nv-overlays*)
    (lambda () (setq *nv-overlays* (remove over *nv-overlays*)))))
