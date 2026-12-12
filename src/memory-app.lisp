;;;; memory-app.lisp -- Memory: the young space, what fills it and what is in it.
;;;;
;;;; Region 0 is a bump allocator: everything since the last collection lies between its FROM
;;;; and the frontier IN THE ORDER IT WAS MADE.  A snapshot walks that span as modus's ROOM does
;;;; (mvm/gc.lisp %HEAP-CENSUS: the cons-kind bitmap says cons, otherwise the header gives
;;;; subtag and size), allocating nothing, and keeps
;;;;   - a STRIP: the span cut into columns, each the bytes of each kind of object made there --
;;;;     allocation order left to right, the empty rest of the semispace grey;
;;;;   - a HISTOGRAM by subtag, for the whole span or the columns dragged out on the strip.
;;;; A row opens a stride sample of those objects grouped by what they are (a struct's type, a
;;;; string's start, a list's head); a group lists its objects; an object opens an inspector of
;;;; its slots, each one clickable, and "who points here" finds the objects in the young and old
;;;; spaces holding a pointer to it.  The snapshot keeps its per-column census and its sample (up
;;;; to +MEM-SAMPLE+ objects of each subtag, evenly strided), so all of that stays browsable after
;;;; the collections that follow -- the young space fills in under a minute on the T420.
;;;;
;;;; Every walk is redone when a collection overlapped it (the %GC-EPOCH moved).  The sampled
;;;; objects are held until the next snapshot or the window closes, so they live (and are promoted)
;;;; that long: tens of thousands of objects, a few MB of old space.
;;;; Registered on the desk through app.lisp's *KILN-DESK-SETUP-HOOKS*.

(defparameter +mem-cols+ 480 "Columns the strip cuts the young semispace into.")
(defparameter +mem-bg+ #x10141a)
(defparameter +mem-ink+ #xe6ebf2)
(defparameter +mem-dim+ #x8a94a3)
(defparameter +mem-button+ #x2f3b4d)
(defparameter +mem-accent+ #x5abe82)
(defparameter +mem-empty+ #x1c222b)
(defparameter +mem-colors+
  (vector #x6ab0ff #xffb454 #x5fd38a #xc78bff #xff7a90 #x4fd1c5 #xe6d35a #x8a94a3))
(defparameter +mem-kinds+
  (vector "conses" "strings" "vectors" "structs" "functions" "numbers" "symbols" "other"))

(defun %mem-kind (st)
  "The strip's kind (0..7) of subtag ST (256: conses)."
  (cond ((= st 256) 0)
        ((or (= st #x10) (= st #x13) (= st #x15) (= st #x31)) 1)
        ((or (= st #x01) (= st #x11) (= st #x12) (= st #x14) (= st #x16) (= st #x17) (= st #x18)) 2)
        ((or (= st #x32) (= st #x40) (= st #x41)) 3)
        ((or (= st #x51) (= st #x52) (= st #x61)) 4)
        ((or (= st #x30) (= st #x33) (= st #x60) (= st #x64)) 5)
        ((or (= st #x50) (= st #x53)) 6)
        (t 7)))

(defun %mem-subtag-name (st)
  (or (modus-int::%subtag-name st) (format nil "subtag #x~2,'0X" st)))

;;; THE LAYOUT.  A 64-bit target: a 16-byte header, 8-byte slots, and the cons bitmap modus's
;;; census reads.  A 32-bit one (the PowerPC Mac): a 4-byte header and 4-byte slots, and no
;;; bitmap -- its collector keeps a KIND BYTE per 16-byte granule instead (1 an object starts
;;; there, 2 a cons, 0 neither; translate-ppc.lisp), which its desk names in *MEM-KIND-MAP*.
;;; Either way a cons takes a 16-byte granule and pointers are tagged +1 (cons) or +9.
(defvar *mem-kind-map* nil
  "K, when the collector keeps a kind map: the kind byte of address A is at K + A/16.  NIL: the
   census's cons bitmap.  The PowerPC Mac's desk sets it.")

(defun %mem-wide-p () (> most-positive-fixnum #x3FFFFFFF))
(defun %mem-slot0 () (if (%mem-wide-p) 16 4))
(defun %mem-word () (if (%mem-wide-p) 8 4))

(defun %mem-split (w)
  "(values P0 P1): word W as the two pieces a slot holding it reads as -- two :U32 at a 64-bit
   slot, two :U16 at a 32-bit one (no :U32 there: a word past 2^29 would read as a bignum)."
  (cond ((%mem-wide-p) (values (logand w #xFFFFFFFF) (ash w -32)))
        ((modus-int::%target-big-endian-p) (values (logand (ash w -16) #xFFFF) (logand w #xFFFF)))
        (t (values (logand w #xFFFF) (logand (ash w -16) #xFFFF)))))

(defun %mem-young ()
  "(values FROM FRONTIER SIZE) of region 0, raw addresses, or NIL when this code cannot read it.
   With a kind map the frontier is the allocation pointer: the conses the last collection kept
   are at the top of the semispace (%MEM-TAIL), not in the span."
  (if *mem-kind-map*
      (let* ((rcb (modus-int::%gc-region-0)) (k (modus-int::%gc-meta-scale))
             (from (modus-int::%gc-meta-read rcb k)) (size (modus-int::%gc-meta-read (+ rcb #x10) k))
             (va (get-alloc-ptr)))
        (when (and (> va from) (<= va (+ from size)))
          (values from va size)))
      (let* ((rcb (modus-int::%gc-region-0)) (span (modus-int::%census-span rcb)))
        (when span
          (values (car span) (cdr span)
                  (modus-int::%gc-meta-read (+ rcb #x10) (modus-int::%gc-meta-scale)))))))

(defun %mem-tail ()
  "(values LO HI): with a kind map, the stretch from the allocation limit to the semispace's end,
   where the last collection put the conses it kept (below them its margin, kind bytes 0).  NIL
   without one."
  (when *mem-kind-map*
    (let* ((rcb (modus-int::%gc-region-0)) (k (modus-int::%gc-meta-scale))
           (from (modus-int::%gc-meta-read rcb k)) (size (modus-int::%gc-meta-read (+ rcb #x10) k))
           (vl (get-alloc-limit)))
      (when (and (> vl from) (< vl (+ from size)))
        (values vl (+ from size))))))

(defun %mem-page () (modus-int::%gc-meta-read (modus-int::%conv-addr #x10000E00) (modus-int::%gc-meta-scale)))

(defun %mem-granule-kind (a km page cbm)
  "What starts at the granule at A: 2 a cons, 1 another object, 0 nothing (a kind map's
   continuation or free granule)."
  (if km
      (mem-ref (+ km (ash a -4)) :u8)
      (if (modus-int::%census-cons-p a page cbm) 2 1)))

;;; A SNAPSHOT is two walks inside one collection epoch: the census by column and subtag, then a
;;; stride sample of every subtag at once.  Both write only vectors made before them, so the
;;; snapshot -- histograms for any stretch of columns, and objects to look at -- stays usable
;;; after the collections that follow it (the sampled objects are held, so they live on).
;;; Column arithmetic divides first ((A - FROM) / column bytes): (A - FROM) * columns passes a
;;; 32-bit target's fixnums, and a bignum is an allocation -- in a walk that must make none.

(defun %mem-walk-1 (from end size colc colb)
  "Walk [FROM, END) into COLC and COLB (+MEM-COLS+ x 257: objects and bytes by column, subtag;
   256 = conses).  ALLOCATES NOTHING.  The address a header ran past END at, or 0."
  (let* ((cbm (if *mem-kind-map* 0 (modus-int::%census-cons-bitmap))) (page (%mem-page))
         (km *mem-kind-map*) (a from) (bad 0) (cols +mem-cols+)
         (cb (max 16 (ceiling size cols))))
    (fill colc 0) (fill colb 0)
    (loop
      (when (>= a end) (return nil))
      (let ((kind (%mem-granule-kind a km page cbm)))
        (if (= kind 0)
            (setq a (+ a 16))
            (let ((st 256) (sz 16))
              (unless (= kind 2)
                (multiple-value-bind (s n) (modus-int::%census-header a)
                  (setq st s sz (modus-int::%census-size s n))))
              (when (> (+ a sz) end) (setq bad a) (return nil))
              (let ((i (+ (* 257 (min (1- cols) (floor (- a from) cb))) st)))
                (setf (svref colc i) (+ (svref colc i) 1)
                      (svref colb i) (+ (svref colb i) sz)))
              (setq a (+ a sz))))))
    bad))

(defun %mem-fill-1 (from end objs subs)
  "Every object in [FROM, END), in order, into OBJS (a simple-vector) and its subtag into SUBS (a
   u8 vector; 0 for a cons); how many.  The walk allocates nothing, and nothing allocates between it
   and making OBJS' words objects -- from then on the collector keeps and updates them."
  (let ((cbm (if *mem-kind-map* 0 (modus-int::%census-cons-bitmap))) (page (%mem-page))
        (km *mem-kind-map*) (a from) (i 0) (n (length objs)))
    (loop
      (when (or (>= a end) (>= i n)) (return nil))
      (let ((kind (%mem-granule-kind a km page cbm)))
        (if (= kind 0)
            (setq a (+ a 16))
            (let ((st 256) (sz 16))
              (unless (= kind 2)
                (multiple-value-bind (s c) (modus-int::%census-header a)
                  (setq st s sz (modus-int::%census-size s c))))
              (when (> (+ a sz) end) (return nil))
              (setf (svref objs i) (+ a (if (= st 256) 1 9))
                    (aref subs i) (if (= st 256) 0 st))
              (setq i (+ i 1) a (+ a sz))))))
    (dotimes (j i) (setf (svref objs j) (modus-int::%word->val (svref objs j))))
    i))

(defun %mem-obj-size (x sub)
  "Bytes object X of subtag SUB (0: cons) takes, read from its header where it is now."
  (if (= sub 0) 16
      (multiple-value-bind (st n) (modus-int::%census-header (logandc2 (modus-int::%val->word x) 15))
        (modus-int::%census-size st n))))

(defun %mem-hit (p p0 p1 wide)
  "Whether the slot at P holds the word whose %MEM-SPLIT pieces are P0 P1."
  (if wide
      (and (= (mem-ref p :u32) p0) (= (mem-ref (+ p 4) :u32) p1))
      (and (= (mem-ref p :u16) p0) (= (mem-ref (+ p 2) :u16) p1))))

(defun %mem-refs-span (a end p0 p1 found k)
  "Scan the objects in [A, END) for a slot holding the word P0:P1 (%MEM-SPLIT); each holder's
   tagged address into FOUND from K on.  The new K.  Allocates nothing."
  (let ((cbm (if *mem-kind-map* 0 (modus-int::%census-cons-bitmap))) (page (%mem-page))
        (km *mem-kind-map*) (max (length found))
        (wide (%mem-wide-p)) (s0 (%mem-slot0)) (ws (%mem-word)))
    (loop
      (when (or (>= a end) (>= k max)) (return nil))
      (let ((kind (%mem-granule-kind a km page cbm)))
        (cond ((= kind 0) (setq a (+ a 16)))
              ((= kind 2)
               (when (or (%mem-hit a p0 p1 wide) (%mem-hit (+ a ws) p0 p1 wide))
                 (setf (svref found k) (+ a 1)) (setq k (+ k 1)))
               (setq a (+ a 16)))
              (t
               (multiple-value-bind (st n) (modus-int::%census-header a)
                 (let ((sz (modus-int::%census-size st n)))
                   (when (or (> (+ a sz) end) (< sz 16)) (return nil))
                   (unless (modus-int::%gc-old-leaf-p st)
                     (dotimes (i n)
                       (when (%mem-hit (+ a s0 (* ws i)) p0 p1 wide)
                         (setf (svref found k) (+ a 9)) (setq k (+ k 1))
                         (return nil))))
                   (setq a (+ a sz))))))))
    k))

(defun %mem-refs-in-1 (objs subs p0 p1 found)
  "The snapshot's objects (OBJS, SUBS as %MEM-FILL-1 made them) with a slot holding the word
   P0:P1, as indexes into OBJS, into FOUND; how many.  Reads each object where it is NOW, so
   the caller keeps it inside one epoch.  Allocates nothing."
  (let ((k 0) (max (length found)) (wide (%mem-wide-p)) (s0 (%mem-slot0)) (ws (%mem-word)))
    (dotimes (i (length objs))
      (when (>= k max) (return nil))
      (let* ((sub (aref subs i)) (a (logandc2 (modus-int::%val->word (svref objs i)) 15)))
        (if (= sub 0)
            (when (or (%mem-hit a p0 p1 wide) (%mem-hit (+ a ws) p0 p1 wide))
              (setf (svref found k) i) (setq k (+ k 1)))
            (unless (modus-int::%gc-old-leaf-p sub)
              (multiple-value-bind (st n) (modus-int::%census-header a)
                (declare (ignore st))
                (dotimes (j n)
                  (when (%mem-hit (+ a s0 (* ws j)) p0 p1 wide)
                    (setf (svref found k) i) (setq k (+ k 1))
                    (return nil))))))))
    k))

(defun %mem-refs-in (x objs subs &optional (max 500))
  "The snapshot's objects holding a pointer to X (up to MAX), in the order they were made."
  (let ((found (make-array max :initial-element 0)))
    (dotimes (try 6 nil)
      (declare (ignorable try))
      (let ((e (modus-int::%gc-epoch)))
        (multiple-value-bind (p0 p1) (%mem-split (modus-int::%val->word x))
          (let ((k (%mem-refs-in-1 objs subs p0 p1 found)))
            (when (= e (modus-int::%gc-epoch))
              (return (loop for i below k collect (svref objs (svref found i)))))))))))

(defun %mem-referrers (x &optional ignore (max 200))
  "The objects in the young space (and the conses a kind-map collection kept, and the old space)
   holding a pointer to X (up to MAX), IGNORE (the snapshot's own vector) left out."
  (let ((found (make-array max :initial-element 0)))
    (dotimes (try 6 nil)
                 (declare (ignorable try))
      (let ((e (modus-int::%gc-epoch)))
        (multiple-value-bind (from end) (%mem-young)
          (when from
            (multiple-value-bind (p0 p1) (%mem-split (modus-int::%val->word x))
              (let ((k (%mem-refs-span from end p0 p1 found 0)))
                (multiple-value-bind (lo hi) (%mem-tail)
                  (when lo (setq k (%mem-refs-span lo hi p0 p1 found k))))
                (when (modus-int::%gc-old-space-p)
                  (setq k (%mem-refs-span (modus-int::%gc-old-lo) (modus-int::%gc-old-hi) p0 p1 found k)))
                (dotimes (i k) (setf (svref found i) (modus-int::%word->val (svref found i))))
                (when (= e (modus-int::%gc-epoch))
                  (return (let ((r nil))
                            (dotimes (i k) (unless (eq (svref found i) ignore) (push (svref found i) r)))
                            (nreverse r))))))))))))

;;; ---------------------------------------------------------------- describing objects

(defun %mem-clip (s n)
  (let ((s (substitute #\Space #\Newline (substitute #\Space #\Tab s))))
    (if (> (length s) n) (concatenate 'string (subseq s 0 n) "...") s)))

(defun %mem-print (x &optional (n 90))
  "X printed short: strings cut before printing, lists and vectors elided."
  (%mem-clip
   (or (ignore-errors
        (let ((*print-length* 6) (*print-level* 3) (*print-circle* nil) (*print-readably* nil)
              (*print-pretty* nil))
          (if (stringp x)
              (prin1-to-string (subseq x 0 (min (length x) (+ n 2))))
              (prin1-to-string x))))
       "#<unprintable>")
   n))

(defun %mem-type-name (x)
  (let ((ty (ignore-errors (type-of x))))
    (princ-to-string (if (consp ty) (car ty) ty))))

(defun %mem-struct-p (x) (ignore-errors (modus-int::%struct-instance-p x)))

(defun %mem-key (x st)
  "What X is, for grouping a sample: a struct's type, a string's first characters, a list's head."
  (or (ignore-errors
       (cond ((= st 256)
              (let ((a (car x)))
                (cond ((symbolp a) (format nil "(~A ...)" (%mem-clip (prin1-to-string a) 40)))
                      ((consp a) "((...) ...)")
                      ((stringp a) (format nil "(~A ...)" (%mem-print a 24)))
                      (t (format nil "(<~A> ...)" (%mem-type-name a))))))
             ((stringp x) (%mem-print x 18))
             ((%mem-struct-p x) (format nil "#S(~A)" (prin1-to-string (modus-int::%struct-type-name x))))
             ((or (= st #x51) (= st #x52)) (%mem-print x 50))
             ((vectorp x) (format nil "~A, length ~D" (%mem-type-name x) (length x)))
             (t (%mem-type-name x))))
      "?"))

(defun %mem-immediate-p (x)
  (or (null x) (eq x t) (typep x 'fixnum) (characterp x)))

(defun %mem-fields (x)
  "((label . value) ...): X's slots, for the inspector."
  (or (ignore-errors
       (cond ((consp x)
              (if (and (ignore-errors (list-length x)) (< (length x) 200))
                  (loop for e in x for i from 0 collect (cons (format nil "[~D]" i) e))
                  (list (cons "car" (car x)) (cons "cdr" (cdr x)))))
             ((%mem-struct-p x)
              (let* ((name (modus-int::%struct-type-name x))
                     (desc (ignore-errors (modus-int::%find-struct-type name)))
                     (slots (and desc (ignore-errors (modus-int::%struct-type-desc-slots desc))))
                     (n (or (ignore-errors (modus-int::array-length x)) (ignore-errors (length x)) 0)))
                (loop for i from 2 below (min n 400)
                      collect (cons (let ((s (nth (- i 2) slots)))
                                      (if s (string-downcase (princ-to-string (if (consp s) (car s) s)))
                                          (format nil "[~D]" i)))
                                    (aref x i)))))
             ((hash-table-p x)
              (let ((out nil) (k 0))
                (maphash (lambda (key v) (when (< (incf k) 300) (push (cons (%mem-print key 30) v) out))) x)
                (nreverse out)))
             ((symbolp x)
              (append (list (cons "name" (symbol-name x)) (cons "package" (symbol-package x)))
                      (when (boundp x) (list (cons "value" (symbol-value x))))
                      (when (fboundp x) (list (cons "function" (symbol-function x))))
                      (when (symbol-plist x) (list (cons "plist" (symbol-plist x))))))
             ((stringp x) nil)
             ((vectorp x)
              (loop for i from 0 below (min (length x) 400) collect (cons (format nil "[~D]" i) (aref x i))))
             ((arrayp x)
              (loop for i from 0 below (min (array-total-size x) 400)
                    collect (cons (format nil "[~D]" i) (row-major-aref x i))))))
      nil))

(defun %mem-where (x)
  "Which space X is in: \"young +12.3 MB\", \"old\", or \"static\"."
  (if (%mem-immediate-p x) "immediate"
      (let ((a (logandc2 (modus-int::%val->word x) 15)))
        (multiple-value-bind (from end) (%mem-young)
          (cond ((and from (>= a from) (< a end)) (format nil "young, +~,1F MB" (/ (- a from) 1048576.0)))
                ((and (modus-int::%gc-old-space-p) (>= a (modus-int::%gc-old-lo)) (< a (modus-int::%gc-old-hi))) "old")
                (t "static"))))))

;;; ---------------------------------------------------------------- the window

(defun %kiln-memory-app (fb)
  "Memory: the young space -- a desk make-fn."
  (let* ((kinds (let ((v (make-array 257))) (dotimes (i 257 v) (setf (svref v i) (%mem-kind i)))))
         (counts (make-array 257 :initial-element 0)) (bytes (make-array 257 :initial-element 0))
         (colc (make-array (* 257 +mem-cols+) :initial-element 0))
         (colb (make-array (* 257 +mem-cols+) :initial-element 0))
         (colv (make-array (* 8 +mem-cols+) :initial-element 0))
         ;; THE SNAPSHOT: every object of the span, held, in the order made; their subtags; where
         ;; each column starts in them
         (objs nil) (subs nil) (colidx (make-array (1+ +mem-cols+) :initial-element 0))
         (snap nil) (from 0) (end 0) (size 1) (bad 0) (took 0) (at 0)
         ;; ARMED: collect, then take the snapshot when the young space holds TARGET bytes
         (target (multiple-value-bind (f e s) (%mem-young)
                   (declare (ignore f e))
                   (if s (min (* 100 1048576) (* 25 1048576 (max 1 (floor s (* 50 1048576))))) (* 100 1048576))))
         (armed nil) (armed-epoch 0)
         (sel0 0) (sel1 +mem-cols+) (dragging nil) (drag0 0)
         ;; the views: a stack of (title columns rows scroll sort-col); rows are vectors
         ;; #(action sort-keys cells)
         (views nil) (hits nil) (dirty t) (was nil) (drawn-at 0) (status nil)
         ;; the live line: the frontier each second, for the fill rate
         (last-used nil) (last-epoch nil) (last-t 0) (rate nil))
    (labels ((text (x y s &key (size 13) (color +mem-ink+) bold)
               (glass:fb-text fb x y s :size size :color color :font (glass:default-font bold)))
             (fit (s w size)
               ;; S cut to W pixels
               (if (<= (glass:text-width s :size size) w) s
                   (let ((lo 0) (hi (length s)))
                     (loop while (< lo hi)
                           do (let ((mid (ceiling (+ lo hi) 2)))
                                (if (<= (glass:text-width (concatenate 'string (subseq s 0 mid) "...") :size size) w)
                                    (setq lo mid) (setq hi (1- mid)))))
                     (concatenate 'string (subseq s 0 lo) "..."))))
             (button (x y w h label kind &key on (size 12))
               (glass:fb-rect fb x y w h (if on +mem-accent+ +mem-button+))
               (text (+ x 8) (+ y (floor (- h size) 2) -1) label :size size :color (if on +mem-bg+ +mem-ink+))
               (push (list kind x y w h) hits))
             (mb (b) (format nil "~,1F MB" (/ b 1048576.0)))
             (kb (b) (if (< b 1048576) (format nil "~,1F KB" (/ b 1024.0)) (mb b)))
             (col-off (c) (* c (max 16 (ceiling size +mem-cols+))))   ; %MEM-WALK-1's columns
             (whole-p () (and (= sel0 0) (= sel1 +mem-cols+)))
             (in-sel-p (off) (let ((c (floor off (max 16 (ceiling size +mem-cols+))))) (and (>= c sel0) (< c sel1))))
             (capture ()
               ;; the census by column, then every object held: both inside one epoch
               (dotimes (try 6 nil)
                 (declare (ignorable try))
                 (multiple-value-bind (f e) (%mem-young)
                   (unless f (return nil))
                   (setf objs nil subs nil)          ; the last snapshot's objects go
                   (let ((ep (modus-int::%gc-epoch)))
                     (setf from f end e size (max 1 (- e f)))
                     (setq bad (%mem-walk-1 from end size colc colb))
                     (let ((n 0))
                       (dotimes (c +mem-cols+)
                         (setf (svref colidx c) n)
                         (dotimes (st 257) (incf n (svref colc (+ (* 257 c) st)))))
                       (setf (svref colidx +mem-cols+) n)
                       ;; made after the walk, so above the frontier it read: not in the span
                       (let ((o (make-array n :initial-element 0))
                             (u (make-array n :element-type '(unsigned-byte 8) :initial-element 0)))
                         (when (= ep (modus-int::%gc-epoch))
                           (let ((k (%mem-fill-1 from end o u)))
                             (when (and (= ep (modus-int::%gc-epoch)) (= k n))
                               (setf objs o subs u)
                               (return t))))))))))
             (snapshot ()
               (let ((t0 (get-internal-real-time)))
                 (setf armed nil sel0 0 sel1 +mem-cols+ status nil)
                 (if (capture)
                     (progn
                       (setf snap t at (get-universal-time))
                       (fill colv 0)
                       (dotimes (i (* 257 +mem-cols+))
                         (let ((j (+ (* 8 (floor i 257)) (svref kinds (mod i 257)))))
                           (incf (svref colv j) (svref colb i)))))
                     (setf snap nil status "No snapshot: a collection overlapped every walk."))
                 (setf took (round (- (get-internal-real-time) t0) 1000))
                 (setf views (and snap (list (types-view))))))
             (arm ()
               ;; collect now, then wait for the young space to hold TARGET
               (ignore-errors (modus-int::%gc-collect-here))
               (setf armed t armed-epoch (modus-int::%gc-epoch) status nil))
             (armed-tick ()
               (multiple-value-bind (f e) (%mem-young)
                 (when f
                   (cond ((/= armed-epoch (modus-int::%gc-epoch))
                          ;; collected before the target: start the wait again from here
                          (setf armed-epoch (modus-int::%gc-epoch)))
                         ((>= (- e f) target) (snapshot) (setf dirty t))))))
             (stale-p () nil)
             (selection-sums ()
               ;; COUNTS and BYTES over the selected columns
               (fill counts 0) (fill bytes 0)
               (loop for c from sel0 below sel1
                     do (dotimes (st 257)
                          (let ((i (+ (* 257 c) st)))
                            (incf (svref counts st) (svref colc i))
                            (incf (svref bytes st) (svref colb i))))))
             (row (action keys cells) (vector action keys cells))
             (types-view ()
               (selection-sums)
               (let ((rows nil) (total 0))
                 (dotimes (i 257) (incf total (svref bytes i)))
                 (dotimes (i 257)
                   (when (> (svref counts i) 0)
                     (push (row (list :type i)
                                (list (%mem-subtag-name i) (svref counts i) (svref bytes i) (svref bytes i))
                                (list (%mem-subtag-name i) (format nil "~:D" (svref counts i))
                                      (kb (svref bytes i))
                                      (format nil "~,1F%" (/ (* 100.0 (svref bytes i)) (max 1 total)))))
                           rows)))
                 (list (if (whole-p)
                           (format nil "Young space, ~A in ~:D objects" (mb total)
                                   (reduce #'+ counts))
                           (format nil "Selection +~A..+~A: ~A" (mb (col-off sel0))
                                   (mb (min (- end from) (col-off sel1))) (mb total)))
                       (list (list "Type" 0.0 nil) (list "Objects" 0.55 t) (list "Bytes" 0.75 t) (list "%" 0.92 t))
                       (sort-rows rows 2) 0 2)))
             (sort-rows (rows col)
               (sort (coerce rows 'vector)
                     (lambda (a b)
                       (let ((x (nth col (svref a 1))) (y (nth col (svref b 1))))
                         (if (numberp x) (> x y) (string< x y))))))
             (group-view (st)
               ;; the snapshot's objects of ST in the selection, grouped by what each is (keys
               ;; from at most 20,000 of them, evenly spread, scaled up)
               (let* ((sub (if (= st 256) 0 st)) (n (svref counts st))
                      (stride (max 1 (ceiling n 20000))) (seen 0) (k 0) (groups nil))
                 (loop for i from (svref colidx sel0) below (svref colidx sel1)
                       when (= (aref subs i) sub)
                         do (when (= 0 (mod seen stride))
                              (let* ((x (svref objs i)) (key (%mem-key x st))
                                     (g (assoc key groups :test #'string=)))
                                (unless g (setq g (list key 0 0 nil)) (push g groups))
                                (incf (second g) stride) (incf (third g) (* stride (%mem-obj-size x sub)))
                                (push x (fourth g))
                                (incf k)))
                            (incf seen))
                 (list (format nil "~A: ~:D object~:P~A" (%mem-subtag-name st) n
                               (if (> stride 1) (format nil ", grouped by every ~:R" stride) ""))
                       (list (list "Group" 0.0 nil) (list (if (> stride 1) "~Objects" "Objects") 0.62 t)
                             (list (if (> stride 1) "~Bytes" "Bytes") 0.8 t))
                       (sort-rows (mapcar (lambda (g)
                                            (row (list :group (first g) (nreverse (fourth g)))
                                                 (list (first g) (second g) (third g))
                                                 (list (first g) (format nil "~:D" (second g)) (kb (third g)))))
                                          groups)
                                  2)
                       0 2)))
             (objects-view (title xs)
               (list title (list (list "Object" 0.0 nil) (list "Type" 0.72 nil))
                     (coerce (loop for x in xs for i below 2000
                                   collect (row (list :inspect x) (list i "")
                                                (list (%mem-print x 120) (%mem-type-name x))))
                             'vector)
                     0 nil))
             (inspect-view (x)
               (let ((rows (list (row (list :refs x) nil
                                      (list "-> who points here" "")))))
                 (dolist (f (%mem-fields x))
                   (push (row (if (%mem-immediate-p (cdr f)) nil (list :inspect (cdr f))) nil
                              (list (car f) (%mem-print (cdr f) 100)))
                         rows))
                 (list (format nil "~A ~A, ~A" (%mem-type-name x) (%mem-where x)
                               (%mem-print x 60))
                       (list (list "Slot" 0.0 nil) (list "Value" 0.22 nil))
                       (coerce (nreverse rows) 'vector) 0 nil)))
             (own-set ()
               ;; every cons and vector of the window's own making that can hold a snapshot object:
               ;; the views, their rows and actions, the groups' lists, the hit boxes, OBJS itself
               (let ((own (list objs)))
                 (labels ((spine (l) (loop for c on l while (consp c) do (push c own)))
                          (action (a) (when (consp a)
                                        (spine a)
                                        (dolist (e a) (when (and (consp e) (not (keywordp (car e)))) (spine e))))))
                   (spine views) (spine hits)
                   (dolist (h hits) (when (consp h) (action (first h))))
                   (dolist (v views)
                     (spine v)
                     (let ((rows (third v)))
                       (when (vectorp rows)
                         (push rows own)
                         (loop for r across rows
                               do (push r own) (action (svref r 0))
                                  (spine (svref r 1)) (spine (svref r 2)))))))
                 own))
             (refs-view (x)
               ;; inside the snapshot (what was made with it), then live holders outside it:
               ;; collected first so dead ones are gone, the snapshot's and this window's left out
               (let* ((in (and objs (%mem-refs-in x objs subs))))
                 (ignore-errors (modus-int::%gc-collect-here))
                 (let* ((own (own-set))
                        (all (%mem-referrers x objs 400))
                        (out (remove-if (lambda (r) (or (member r own :test #'eq) (member r in :test #'eq)))
                                        all))
                        (rows nil))
                   (push (row nil nil (list (format nil "Held outside the snapshot: ~:D" (length out)) "")) rows)
                   (dolist (r out)
                     (push (row (list :inspect r) nil (list (%mem-print r 120) (%mem-type-name r))) rows))
                   (push (row nil nil (list (format nil "Made in the snapshot: ~:D" (length in)) "")) rows)
                   (dolist (r in)
                     (push (row (list :inspect r) nil (list (%mem-print r 120) (%mem-type-name r))) rows))
                   (list (format nil "Who points at ~A" (%mem-print x 50))
                         (list (list "Object" 0.0 nil) (list "Type" 0.72 nil))
                         (coerce (nreverse rows) 'vector) 0 nil))))
             (open-action (action)
               (let ((v (case (first action)
                          (:type (group-view (second action)))
                          (:group (objects-view (format nil "~A (~:D shown)" (second action)
                                                        (min 2000 (length (third action))))
                                                (third action)))
                          (:inspect (inspect-view (second action)))
                          (:refs (refs-view (second action))))))
                 (when v (push v views))))
             ;; ---- drawing
             (strip (x y w h)
               (glass:fb-rect fb x y w h +mem-empty+)
               (let ((cw (/ w +mem-cols+)) (cap (max 1 (floor size +mem-cols+))))
                 (dotimes (c +mem-cols+)
                   ;; stacked by kind, each segment's edges at the running total's height, so
                   ;; the column never stands taller than the strip
                   (let ((x0 (+ x (floor (* c cw)))) (x1 (+ x (floor (* (1+ c) cw)))) (cum 0) (yy (+ y h)))
                     (dotimes (k 8)
                       (let ((b (svref colv (+ (* 8 c) k))))
                         (when (> b 0)
                           (incf cum b)
                           (let ((top (max y (- (+ y h) (max 1 (round (* h cum) cap))))))
                             (when (< top yy)
                               (glass:fb-rect fb x0 top (max 1 (- x1 x0)) (- yy top) (svref +mem-colors+ k))
                               (setq yy top))))))))
                 ;; the selection
                 (unless (whole-p)
                   (let ((sx0 (+ x (floor (* sel0 cw)))) (sx1 (+ x (floor (* sel1 cw)))))
                     (glass:fb-rect fb sx0 (+ y h 2) (max 2 (- sx1 sx0)) 3 +mem-accent+)))))
             (legend (x y w)
               (let ((tot (make-array 8 :initial-element 0)))
                 (dotimes (i (* 8 +mem-cols+)) (incf (svref tot (mod i 8)) (svref colv i)))
                 (let ((cx x))
                   (dotimes (k 8)
                     (when (> (svref tot k) 0)
                       (let ((s (format nil "~A ~A" (svref +mem-kinds+ k) (mb (svref tot k)))))
                         (when (> (+ cx 14 (glass:text-width s :size 11)) (+ x w)) (setq cx x y (+ y 15)))
                         (glass:fb-rect fb cx (+ y 3) 9 9 (svref +mem-colors+ k))
                         (text (+ cx 13) y s :size 11 :color +mem-dim+)
                         (incf cx (+ 26 (glass:text-width s :size 11)))))))
                 (+ y 18)))
             (table (v x y w h)
               (destructuring-bind (title cols rows scroll sort-col) v
                 (declare (ignore sort-col))
                 (text x y (fit title w 13) :bold t)
                 (incf y 20)
                 (loop for (head fx numeric) in cols for i from 0
                       do (let ((cx (+ x (round (* fx w)))))
                            (text cx y head :size 11 :color +mem-dim+)
                            (when numeric (push (list (list :sort i) cx y 70 14) hits))))
                 (incf y 16)
                 (glass:fb-rect fb x (- y 2) w 1 +mem-button+)
                 (let ((rh 17) (n (length rows)))
                   (loop for r from scroll below n
                         for ry from y by rh
                         while (<= (+ ry rh) (+ y h))
                         do (let* ((rowv (svref rows r)) (cells (svref rowv 2)) (act (svref rowv 0)))
                              (when act (push (list act x ry w rh) hits))
                              (loop for (nil fx) in cols for c in cells for i from 0
                                    for nfx = (or (second (nth (1+ i) cols)) 1.0)
                                    do (text (+ x (round (* fx w))) ry
                                             (fit c (- (round (* (- nfx fx) w)) 8) 12)
                                             :size 12 :color (if (and act (= i 0)) +mem-ink+ +mem-dim+)))))
                   (when (> n 0)
                     (text (+ x w -90) (- y 36) (format nil "~D-~D of ~:D" (1+ scroll)
                                                        (min n (+ scroll (floor h rh))) n)
                           :size 11 :color +mem-dim+)))))
             (redraw ()
               (setf hits nil)
               (let ((w (glass:fb-width fb)) (h (glass:fb-height fb)))
                 (glass:fb-fill fb +mem-bg+)
                 (multiple-value-bind (f e s) (%mem-young)
                   (text 12 10 (if f (format nil "Young ~A of ~A" (mb (- e f)) (mb s)) "Young space") :size 15 :bold t)
                   (let ((g (ignore-errors (modus-int::gc-gen-report))))
                     (text 12 30 (format nil "~:D collections~@[, ~A~]~@[; old ~,1F MB, ~D major~:P~]"
                                         (modus-int::%gc-epoch)
                                         (and rate (format nil "~:[~;~~~]~A/s made" (cdr rate) (mb (car rate))))
                                         (and g (getf g :old)) (and g (getf g :majors)))
                           :size 12 :color +mem-dim+)))
                 (let ((bx (- w 12)))
                   (decf bx 52) (button bx 10 52 24 "Now" (list :now))
                   (decf bx 96) (button bx 10 90 24 (if armed "Waiting" "Snapshot") (list :snapshot) :on armed)
                   ;; the targets the young semispace can reach (a PowerBook's is ~64 MB)
                   (dolist (mbs (multiple-value-bind (f e s) (%mem-young)
                                  (declare (ignore f e))
                                  (remove-if (lambda (m) (and s (>= (* m 1048576) s))) (list 200 100 50 25))))
                     (decf bx 42) (button bx 10 38 24 (princ-to-string mbs) (list :target mbs)
                                          :on (= target (* mbs 1048576)) :size 11)))
                 (let ((y 52))
                   (cond (snap
                          (strip 12 y (- w 24) 64)
                          (push (list (list :strip) 12 y (- w 24) 64) hits)
                          (setq y (legend 12 (+ y 72) (- w 24)))
                          (text 12 y (format nil "Snapshot of ~A, ~:D objects held, taken in ~D ms, ~D s ago~[~:;; walk stopped at #x~:*~X~]"
                                             (mb (- end from)) (length objs) took
                                             (- (get-universal-time) at) bad)
                                :size 11 :color +mem-dim+)
                          (incf y 18)
                          (when (cdr views) (button 12 y 60 20 "Back" (list :back)) )
                          (when (cdr views) (button 78 y 60 20 "Top" (list :top)))
                          (unless (whole-p)
                            (button (- w 120) y 108 20 "Whole space" (list :all)))
                          (incf y 26)
                          (when status (text 12 y status :size 12 :color #xffb454) (incf y 18))
                          (when views (table (first views) 12 y (- w 24) (- h y 8))))
                         (t (text 12 y (or status "Snapshot collects, then holds every object made until the young space has the MB chosen.")
                                  :size 12 :color +mem-dim+)
                            (text 12 (+ y 18) "Now takes it at once.  Drag on the strip to pick a stretch; click a row to look inside."
                                  :size 12 :color +mem-dim+)))
                   (when armed
                     (multiple-value-bind (f e) (%mem-young)
                       (when f
                         (text 12 (- h 22) (format nil "Waiting: ~A of ~A made since the collection"
                                                   (mb (- e f)) (mb target))
                               :size 12 :color +mem-accent+)))))))
             (hit-at (x y)
               (find-if (lambda (h) (destructuring-bind (k hx hy hw hh) h
                                      (declare (ignore k))
                                      (and (<= hx x (+ hx hw -1)) (<= hy y (+ hy hh -1)))))
                        hits))
             (strip-col (x)
               (let ((h (find-if (lambda (h) (equal (first h) (list :strip))) hits)))
                 (when h (max 0 (min +mem-cols+ (floor (* (- x (second h)) +mem-cols+) (max 1 (fourth h))))))))
             (scroll-by (d)
               (when views
                 (let* ((v (first views)) (n (length (third v))))
                   (setf (fourth v) (max 0 (min (max 0 (- n 5)) (+ (fourth v) d))))
                   (setf dirty t))))
             (press (x y)
               (let ((h (hit-at x y)))
                 (when h
                   (let ((k (first h)))
                     (case (first k)
                       (:snapshot (if armed (setf armed nil) (arm)))
                       (:now (setf status "Walking...")
                        (push (lambda () (snapshot) (setf dirty t)) *kiln-frame-queue*))
                       (:target (setf target (* (second k) 1048576)))
                       (:back (pop views) (setf status nil))
                       (:top (setf views (last views) status nil))
                       (:all (setf sel0 0 sel1 +mem-cols+ views (list (types-view))))
                       (:strip (setf dragging t drag0 (strip-col x)))
                       (:sort (let ((v (first views)))
                                (setf (third v) (sort-rows (third v) (second k)) (fourth v) 0 (fifth v) (second k))))
                       (t (setf status nil) (open-action k))))
                   (setf dirty t))))
             (release (x)
               (when dragging
                 (setf dragging nil)
                 (let ((c (or (strip-col x) drag0)))
                   (setf sel0 (min c drag0 (1- +mem-cols+))
                         sel1 (min +mem-cols+ (max (1+ sel0) (max c drag0))))
                   (setf views (list (types-view)))
                   (setf dirty t))))
             (tick-rate ()
               ;; once a second: what was made, from the frontier and the collections between
               (multiple-value-bind (f e s) (%mem-young)
                 (when f
                   (let ((used (- e f)) (ep (modus-int::%gc-epoch)) (now (get-internal-real-time)))
                     (when (and last-used (> now last-t))
                       (let* ((n (- ep last-epoch))
                              (made (if (= n 0) (- used last-used)
                                        ;; a collection empties the young space: the rest of it, then
                                        ;; what is in it now (survivors moved out with the old space)
                                        (+ (max 0 (- s last-used)) (* (1- n) s) used))))
                         (setf rate (cons (round (* made 1000000) (- now last-t)) (> n 0)))))
                     (setf last-used used last-epoch ep last-t now))))))
      (values (lambda (down ks)
                (when down
                  (cond ((or (= ks #xff08) (= ks #xff1b)) (when (cdr views) (pop views) (setf dirty t)))
                        ((= ks #xff54) (scroll-by 1)) ((= ks #xff52) (scroll-by -1))
                        ((= ks #xff56) (scroll-by 20)) ((= ks #xff55) (scroll-by -20))
                        ((= ks #x73) (unless armed (arm)) (setf dirty t)))))
              (lambda (mask x y)
                (let ((now (logbitp 0 mask)))
                  (cond ((logbitp 3 mask) (scroll-by -3))
                        ((logbitp 4 mask) (scroll-by 3)))
                  (when (and now (not was)) (press x y))
                  (when (and was (not now)) (release x))
                  (setf was now)))
              (lambda ()
                (when armed (armed-tick))
                (when (> (- (get-internal-real-time) drawn-at) (if armed 250000 internal-time-units-per-second))
                  (tick-rate)
                  (setf dirty t))
                (when dirty
                  (setf dirty nil drawn-at (get-internal-real-time))
                  (redraw)
                  t))
              nil
              (lambda () (setf objs nil subs nil views nil armed nil))
              (lambda (w h) (glass:fb-resize fb w h +mem-bg+) (setf dirty t))
              nil))))

;; app.lisp's, for a desk that loads this file without it (the PowerPC Mac's)
(defvar *kiln-desk-setup-hooks* nil)
(defvar *kiln-frame-queue* nil)

(defun %kiln-memory-on-desk (desk dw dh)
  "app.lisp's desk-setup hook: Memory on the root menu."
  (%kiln-desk-register-app desk "Memory" #'%kiln-memory-app
                           :width (min dw 720) :height (min (- dh 60) 620)))

(pushnew '%kiln-memory-on-desk *kiln-desk-setup-hooks*)
