;;;; pc-nv-2d.lisp -- a card's memory and rectangles, whatever drives its channel: VRAM reached through
;;;; the PRAMIN window and handed out from the top, and fills and copies of pitch-linear surfaces as
;;;; copy engine methods.  NV-CE-SUBMIT, NV-CE-SYNC and NV-VAS-ALLOC are the driver's (pc-kepler.lisp).

(in-package :cl-user)

(defvar *nvc* nil "The post-boot state: handles, the VRAM heap, the channel, its buffers.")

(defun %nv-pramin (pa)
  "The BAR0 offset reaching VRAM address PA, moving the 1 MB PRAMIN window when it must."
  (let ((base (logand pa (lognot #xFFFFF))))
    (unless (eql base (getf *nvc* :window))
      (nv-w #x1700 (ash base -16))
      (setf (getf *nvc* :window) base))
    (+ #x700000 (logand pa #xFFFFF))))

(defun nv-vram-w32 (pa v) (nv-w (%nv-pramin pa) (logand v #xFFFFFFFF)))

(defun nv-vram-r32 (pa) (nv-r (%nv-pramin pa)))

(defun nv-vram-w64 (pa v) (nv-vram-w32 pa v) (nv-vram-w32 (+ pa 4) (ash v -32)))

(defun nv-vram-alloc (bytes &optional (align #x1000) (zero t))
  "BYTES of VRAM, ALIGN-aligned, from the top of the usable heap: its address.  Zeroed through
PRAMIN unless ZERO is NIL (a word a write: for anything big, have the copy engine clear it)."
  (let ((at (logand (- (getf *nvc* :vram-top) bytes) (lognot (- align 1)))))
    (when (< at (getf *nvc* :vram-floor)) (error "The graphics card's memory is full (~D MB more were wanted).  Close something else that uses it and try again." (ceiling bytes 1000000)))
    (setf (getf *nvc* :vram-top) at)
    (setf (getf *nvc* :window) nil)         ; GSP may have moved the window since
    (when zero (loop for o from 0 below bytes by 4 do (nv-vram-w32 (+ at o) 0)))
    at))

(defconstant +nv-va+ #x1000000000 "The channel's 512 MB of GPU VA (2^36: under 2^40 for GPFIFO).")

(defun nv-mthd (subch method &rest data)
  "An incrementing method header and its DATA: a list of dwords."
  (cons (logior (ash 1 29) (ash (length data) 16) (ash subch 13) (ash method -2)) data))

(defun %nvc-lo (x) (logand x #xFFFFFFFF))

(defun %nvc-hi (x) (logand (ash x -32) #x1FFFF))

(defun %nv-fence-pa () (+ (first (getf *nvc* :sem)) #x10))

(defun nv-ce-done-p (seq)
  "Has the fence reached SEQ (modulo 2^32)?"
  (< (logand (- (%nvg-r32 (%nv-fence-pa)) seq) #xFFFFFFFF) #x80000000))

(defconstant +nv-launch-fill+ #x786 "LAUNCH_DMA: non-pipelined, flush, pitch in and out, multi-line, remap.")

(defconstant +nv-launch-copy+ #x386 "LAUNCH_DMA: non-pipelined, flush, pitch in and out, multi-line.")

(defun nv-surface (w h &key sysmem)
  "A W x H surface of 4-byte pixels, rows 256-byte aligned, in VRAM (or system memory when
SYSMEM), mapped in the channel's VA space; not cleared."
  (let* ((pitch (* 256 (ceiling (* 4 w) 256))))
    (destructuring-bind (pa va) (nv-vas-alloc (* pitch h) :sysmem sysmem :align #x10000)
      (list :pa pa :va va :pitch pitch :w w :h h :sysmem sysmem))))

(defun nv-fill-words (surf x y w h color)
  (let ((at (+ (getf surf :va) (* y (getf surf :pitch)) (* 4 x))))
    (append (nv-mthd 4 #x700 color 0 #x00030004)
            (nv-mthd 4 #x408 (%nvc-hi at) (%nvc-lo at))
            (nv-mthd 4 #x410 (getf surf :pitch) (getf surf :pitch) w h)   ; a source pitch too: Kepler checks it
            (nv-mthd 4 #x300 +nv-launch-fill+))))

(defun %nv-copy-words (src-va src-pitch dst-va dst-pitch bytes lines)
  (nconc (nv-mthd 4 #x400 (%nvc-hi src-va) (%nvc-lo src-va) (%nvc-hi dst-va) (%nvc-lo dst-va)
                  src-pitch dst-pitch bytes lines)
         (nv-mthd 4 #x300 +nv-launch-copy+)))

(defun nv-copy-words (src sx sy dst dx dy w h)
  "The methods for a copy of the W x H rectangle at SX,SY of SRC to DX,DY of DST.  Where the two
overlap in memory (a scroll), the copy goes through the scratch surface: the copy engine does not
promise an order within one launch."
  (let* ((sp (getf src :pitch)) (dp (getf dst :pitch))
         (s0 (+ (getf src :va) (* sy sp) (* 4 sx))) (d0 (+ (getf dst :va) (* dy dp) (* 4 dx)))
         (s1 (+ s0 (* (- h 1) sp) (* 4 w))) (d1 (+ d0 (* (- h 1) dp) (* 4 w))))
    (if (or (<= s1 d0) (<= d1 s0))
        (%nv-copy-words s0 sp d0 dp (* 4 w) h)
        (let ((tmp (getf *nvc* :scratch)))
          (unless (and tmp (<= (* 4 w h) (* (getf tmp :pitch) (getf tmp :h))))
            (error "nv: an overlapping ~Dx~D copy needs a scratch surface that big (NV-2D-INIT)" w h))
          (append (%nv-copy-words s0 sp (getf tmp :va) (* 4 w) (* 4 w) h)
                  (%nv-copy-words (getf tmp :va) (* 4 w) d0 dp (* 4 w) h))))))

(defun nv-fill-rect (surf x y w h color)
  "Queue a fill; its fence value."
  (nv-ce-submit (nv-fill-words surf x y w h color)))

(defun nv-copy-rect (src sx sy dst dx dy w h)
  "Queue a copy (overlap allowed); its fence value."
  (nv-ce-submit (nv-copy-words src sx sy dst dx dy w h)))

;;; ---- what lies over the desk ----------------------------------------------------------------------------------

(defvar *nv-overlays* nil
  "Functions of nothing that answer what lies over the desk's picture, pictures of the card's own: a list of
(surface x y w h to-x to-y) each.")

(defvar *nv-whole* nil "The surface a view that has the whole screen shows now, or NIL: the desk is on it.")

(defun %nv-box-union (a b)
  "The box around boxes A and B, each (X0 Y0 X1 Y1) or NIL."
  (if (and a b)
      (list (min (first a) (first b)) (min (second a) (second b)) (max (third a) (third b)) (max (fourth a) (fourth b)))
      (or a b)))
