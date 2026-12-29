;;;; shader.lisp -- shaders written in Lisp.  A shader is a function run once, when it is compiled: its + and * do
;;;; not add or multiply but note that it is to be done, and what comes out is the graph of the whole computation,
;;;; for a backend to make instructions of (pc-kepler-shader.lisp) or for SHADER-VALUE to work out here.
;;;; A LOOP in it is therefore unrolled, a FLET inlined, and what numbers alone decide is decided.
;;;;
;;;; A value is a number, a NODE (one number the GPU will know), or a list of those: a vector.  Arithmetic goes part
;;;; by part, a single number with each part of a vector.  Both arms of (CHOOSE TEST A B) are worked out.
;;;;
;;;; A KERNEL is a function too, of no arguments, run by every thread of a grid of groups; it answers nothing but
;;;; stores.  What it stores and where it waits for its group happen in the order written; a FETCH sees the stores
;;;; written before it.  (REPEAT COUNT INITIAL-VALUES FUNCTION) is a loop left to the GPU.

(defpackage #:kiln-shader
  (:use #:cl)
  (:shadow #:+ #:- #:* #:/ #:min #:max #:abs #:floor #:sqrt #:sin #:cos #:< #:> #:<= #:>=)
  (:export #:+ #:- #:* #:/ #:min #:max #:abs #:floor #:sqrt #:sin #:cos #:< #:> #:<= #:>= #:power #:exponential #:dot #:cross #:normalize
           #:magnitude #:mix #:clamp #:smoothstep #:choose #:both #:either #:opposite #:vec #:part #:transform #:quotient #:remainder
           #:to-float #:to-integer #:is #:uniform #:fetch #:sample #:varying #:vertex-number #:front-facing #:with-shader #:shader-value #:node
           #:node-op #:node-args #:node-kind #:node-id
           #:fetch-whole #:fetch-four #:store #:thread #:group #:place #:barrier #:keep #:kept #:kept-whole #:only-when #:repeat #:kernel
           #:both-bits #:either-bits #:differing-bits #:shift-left #:shift-right #:bits-of #:nearest #:from-half #:to-half #:as-float #:as-whole #:uniform-whole #:byte-products #:as-written))

(in-package #:kiln-shader)

(defstruct (node (:constructor %node (op args kind id &optional regions after))) ; KIND :f, :i (32 bits) or :p (true or false)
  op args kind id
  regions                                                   ; the loops it must stay in, the innermost first
  after                                                     ; what must be done before it, though it does not use it
  last)                                                     ; a loop's: the last node made when it was written
(defvar *nodes* nil "The graph being made: what was asked for before is not made again.")
(defvar *count* 0)

(defvar *epoch* 0 "Counts the places from which memory may hold something else: a FETCH before one is not one after it.")
(defvar *regions* nil "The loops being written, the innermost first.")
(defvar *effects* nil "What is stored, waited for or left in the loop being written, or in the kernel: the newest first.")
(defvar *reads* nil "The fetches, and the loops with one in them, not yet known to be done.")
(defvar *read* nil "The numbers of the storage buffers read from.")
(defvar *written* nil "... and of those stored into.")
(defvar *shared* 0 "The words of the group's memory the kernel uses.")
(defvar *as-written* nil "Is the work to be done in the order it was written (AS-WRITTEN)?")

(defmacro with-shader (() &body body)
  `(let ((*nodes* (make-hash-table :test 'equal)) (*count* 0) (*epoch* 0) (*regions* nil) (*effects* nil) (*reads* nil) (*read* nil) (*written* nil) (*shared* 0) (*as-written* nil)) ,@body))

(defun %key (x) (if (node-p x) (node-id x) x))
(defun %make (kind op &rest args)
  (let* ((read (member op '(:fetch :fetch-four :kept)))
         (key (list* op kind (if read *epoch* 0) (mapcar (lambda (a) (if (node-p a) (list (node-id a)) a)) args))))
    (or (gethash key *nodes*)
        (let ((n (%node op args kind (incf *count*) (when read *regions*))))
          (when read (push n *reads*) (unless (eq op :kept) (pushnew (car args) *read*)))
          (setf (gethash key *nodes*) n)))))

(defun %integer-p (x) (or (integerp x) (and (node-p x) (eq (node-kind x) :i))))
(defun %f (x) (cond ((integerp x) (float x 1.0)) ((numberp x) (coerce x 'single-float)) ((eq (node-kind x) :i) (to-float x)) (t x)))

(defun %each (f &rest vs)
  "F over the parts of VS; a single number goes with every part."
  (let ((n (loop for v in vs when (consp v) minimize (length v))))
    (if (some #'consp vs)
        (loop for i below n collect (apply f (mapcar (lambda (v) (if (consp v) (nth i v) v)) vs)))
        (apply f vs))))

(defun %add (a b)
  (cond ((and (numberp a) (numberp b)) (cl:+ a b))
        ((and (numberp a) (zerop a)) b) ((and (numberp b) (zerop b)) a)
        ((and (%integer-p a) (%integer-p b)) (%make :i :iadd a b))
        (t (%make :f :fadd (%f a) (%f b)))))
(defun %neg (a)
  (cond ((numberp a) (cl:- a)) ((eq (node-op a) :neg) (first (node-args a)))
        ((eq (node-kind a) :i) (%make :i :imul a -1)) (t (%make :f :neg a))))
(defun %mul (a b)
  (cond ((and (numberp a) (numberp b)) (cl:* a b))
        ((and (numberp a) (zerop a)) a) ((and (numberp b) (zerop b)) b)
        ((and (numberp a) (= a 1)) b) ((and (numberp b) (= b 1)) a)
        ((and (%integer-p a) (%integer-p b)) (%make :i :imul a b))
        (t (%make :f :fmul (%f a) (%f b)))))
(defun %unary (op f) (lambda (a) (if (numberp a) (coerce (funcall f a) 'single-float) (%make :f op (%f a)))))
(defun %rcp (a) (if (numberp a) (cl:/ 1.0 a) (%make :f :rcp (%f a))))
(defun %rsq (a) (if (numberp a) (cl:/ 1.0 (cl:sqrt a)) (%make :f :rsq (%f a))))

(defun + (&rest vs) (reduce (lambda (a b) (%each #'%add a b)) vs))
(defun - (a &rest vs) (if vs (reduce (lambda (a b) (%each (lambda (a b) (%add a (%neg b))) a b)) vs :initial-value a) (%each #'%neg a)))
(defun * (&rest vs) (reduce (lambda (a b) (%each #'%mul a b)) vs))
(defun / (a b) (* a (%each #'%rcp b)))
(defun min (a b) (%each (lambda (a b) (if (and (numberp a) (numberp b)) (cl:min a b) (%make :f :fmin (%f a) (%f b)))) a b))
(defun max (a b) (%each (lambda (a b) (if (and (numberp a) (numberp b)) (cl:max a b) (%make :f :fmax (%f a) (%f b)))) a b))
(defun abs (a) (%each (%unary :abs #'cl:abs) a))
(defun floor (a) (%each (%unary :floor #'cl:ffloor) a))
(defun sin (a) (%each (%unary :sin #'cl:sin) a))
(defun cos (a) (%each (%unary :cos #'cl:cos) a))
(defun sqrt (a) (%each (lambda (a) (if (numberp a) (cl:sqrt a) (%rcp (%rsq a)))) a))
(defun power (a b) "A to the B; A not below zero." (%each (lambda (a b) (if (and (numberp a) (numberp b)) (expt a b) (%make :f :exp2 (%mul (%make :f :log2 (%f a)) (%f b))))) a b))

(defun exponential (a) "e to the A." (%each (%unary :exp2 (lambda (k) (expt 2.0 k))) (* a 1.442695)))

(defun dot (a b) (reduce #'%add (mapcar #'%mul a b)))
(defun cross (a b)
  (destructuring-bind (ax ay az) a (destructuring-bind (bx by bz) b
    (list (- (* ay bz) (* az by)) (- (* az bx) (* ax bz)) (- (* ax by) (* ay bx))))))
(defun magnitude (a) (sqrt (dot a a)))
(defun normalize (a) (* a (%rsq (dot a a))))
(defun mix (a b k) (+ a (* (- b a) k)))
(defun clamp (a low high) (min (max a low) high))
(defun smoothstep (low high x) (let ((k (clamp (/ (- x low) (- high low)) 0.0 1.0))) (* k k (- 3.0 (* 2.0 k)))))
(defun vec (&rest vs) (loop for v in vs append (if (consp v) v (list v))))
(defun part (v &rest places)
  "The parts of V at PLACES (0 on, or the letters of :XYZ, :RGB or :UV): a number, or a vector when more than one."
  (let ((l (loop for p in places append (if (integerp p) (list p) (loop for c across (string p) collect (position (char-downcase c) (if (find c "RGBA") "rgba" (if (find c "UV") "uv" "xyzw"))))))))
    (if (cdr l) (mapcar (lambda (i) (nth i v)) l) (nth (car l) v))))
(defun transform (m v) "The matrix M, a list of its columns, by the vector V." (reduce #'+ (mapcar (lambda (column x) (* column x)) m v)))

;;; Tests
(defun %compare (how a b)
  (if (and (numberp a) (numberp b)) (ecase how (:< (cl:< a b)) (:> (cl:> a b)) (:<= (cl:<= a b)) (:>= (cl:>= a b)) (:= (= a b)))
      (if (and (%integer-p a) (%integer-p b)) (%make :p :icmp a b how) (%make :p :fcmp (%f a) (%f b) how))))
(defun < (a b) (%compare :< a b))
(defun > (a b) (%compare :> a b))
(defun <= (a b) (%compare :<= a b))
(defun >= (a b) (%compare :>= a b))
(defun is (a b) (%compare := a b))
(defun both (&rest tests) (cons :both tests))
(defun either (&rest tests) (cons :either tests))
(defun opposite (test) (list :not test))
(defun choose (test a b)
  "A where TEST holds, B elsewhere."
  (cond ((eq test t) a) ((null test) b)
        ((node-p test) (%each (lambda (a b) (cond ((eql a b) a) ((and (%integer-p a) (%integer-p b)) (%make :i :sel a b test)) (t (%make :f :sel (%f a) (%f b) test)))) a b))
        (t (ecase (car test)
             (:not (choose (second test) b a))
             (:both (if (cdr test) (choose (second test) (choose (cons :both (cddr test)) a b) b) a))
             (:either (if (cdr test) (choose (second test) a (choose (cons :either (cddr test)) a b)) b))))))

;;; Whole numbers
(defun to-float (a) (%each (lambda (a) (cond ((numberp a) (float a 1.0)) ((eq (node-kind a) :f) a) (t (%make :f :i2f a)))) a))
(defun to-integer (a) (%each (lambda (a) (cond ((numberp a) (truncate a)) ((eq (node-kind a) :i) a) (t (%make :i :f2i a)))) a))
(defun quotient (a n) "The whole number A, from 0 to 2^22, over the number N." (to-integer (* (+ (to-float a) 0.5) (cl:/ 1.0 n))))
(defun remainder (a n) (- a (* n (quotient a n))))

;;; ... and their bits
(defun %bits (op f) (lambda (a b) (if (and (integerp a) (integerp b)) (funcall f a b) (%make :i op a b))))
(defun both-bits (a b) (%each (%bits :and #'logand) a b))
(defun either-bits (a b) (%each (%bits :or #'logior) a b))
(defun differing-bits (a b) (%each (%bits :xor #'logxor) a b))
(defun shift-left (a n) (%each (%bits :shl (lambda (a n) (logand (ash a n) #xFFFFFFFF))) a n))
(defun shift-right (a n) "A, taken for a number not below zero, N bits down." (%each (%bits :shr (lambda (a n) (ash (logand a #xFFFFFFFF) (cl:- n)))) a n))
(defun bits-of (a from count &optional signed)
  "COUNT bits of the whole number A from bit FROM (a number or a node) on; SIGNED, the highest of them a sign."
  (%make :i (if signed :bfs :bfe) a (if (integerp from) (logior from (ash count 8)) (%add from (ash count 8)))))
(defun byte-products (a b sum)
  "SUM and the products of the four signed bytes of A and those of B, whole numbers all: one instruction of the cards that
   have it (GPU-CAN :BYTE-PRODUCTS)."
  (%make :i :byte-products a b sum))
(defun nearest (a) "The whole number nearest to A, the even one of two." (%make :i :f2i (%make :f :round (%f a))))
(defun from-half (a) "The float whose 16 bits are the lower half of the whole number A." (%make :f :from-half a))
(defun to-half (a) (%make :i :to-half (%f a)))
(defun as-float (a) (%make :f :bits a))
(defun as-whole (a) (%make :i :bits a))

;;; What comes from outside
(defun uniform (buffer word &optional (count 1))
  "COUNT floats of constants BUFFER from its WORD on; COUNT :MATRIX, its four columns."
  (cond ((eq count :matrix) (loop for i below 4 collect (uniform buffer (cl:+ word (cl:* 4 i)) 4)))
        ((= count 1) (%make :f :uniform buffer word))
        (t (loop for i below count collect (%make :f :uniform buffer (cl:+ word i))))))
(defun fetch (buffer word &optional (count 1))
  "COUNT floats of the storage BUFFER from its WORD, a whole number, on."
  (let ((all (loop for i below count collect (%make :f :fetch buffer (%add word i))))) (if (cdr all) all (car all))))
(defun fetch-whole (buffer word &optional (count 1))
  "... COUNT whole numbers."
  (let ((all (loop for i below count collect (%make :i :fetch buffer (%add word i))))) (if (cdr all) all (car all))))
(defun fetch-four (buffer word &optional whole)
  "Four floats (WHOLE: whole numbers) read as one, which is quicker: the buffer's WORD must be a multiple of four."
  (let* ((kind (if whole :i :f)) (all (%make kind :fetch-four buffer word))) (loop for i below 4 collect (%make kind :part all i))))
(defun uniform-whole (buffer word) (%make :i :uniform buffer word))
(defun sample (unit uv)
  (let ((all (%make :f :sample unit (%f (first uv)) (%f (second uv))))) (loop for i below 4 collect (%make :f :part all i))))
(defun varying (first &optional (count 1))
  (let ((all (loop for i below count collect (%make :f :varying (cl:+ first i))))) (if (cdr all) all (car all))))
(defun vertex-number () (%make :i :vertex-number))
(defun front-facing () (%make :p :front-facing))

;;; Kernels
(defstruct (kernel (:constructor %kernel (threads effects shared read written))) threads effects shared read written)

(defun kernel (function &optional (threads '(64 1 1)))
  "The kernel FUNCTION writes, each group of it THREADS (x y z) strong: for a backend.  Inside WITH-SHADER."
  (funcall function)
  (%kernel threads (reverse *effects*) *shared* *read* *written*))

(defun as-written ()
  "Said in a kernel: its work is done in the order it is written, not each number shortly before it is wanted.  So what is
   fetched together is waited for together, and sums can take turns; the registers in use at once are the writer's affair."
  (setq *as-written* t))
(defun thread (&optional (axis 0)) "The thread's number in its group." (%make :i :special (cl:+ #x21 axis)))
(defun group (&optional (axis 0)) "The number of the thread's group." (%make :i :special (cl:+ #x25 axis)))
(defun place (threads &optional (axis 0)) "The thread's number in the whole grid, a group being THREADS wide." (+ (* (group axis) threads) (thread axis)))

(defun %effect (op args after)
  (let ((n (%node op args :effect (incf *count*) *regions* after))) (push n *effects*) n))
(defun %later () (setq *epoch* (incf *count*)))
(defun %done (op buffer)
  "The reads that a store into BUFFER must not get ahead of."
  (loop for n in *reads* when (or (eq (node-op n) :repeat) (and (member (node-op n) (if (eq op :fetch) '(:fetch :fetch-four) (list op))) (eql buffer (first (node-args n))))) collect n))
(defun %test (test)
  "TEST as one node."
  (if (or (node-p test) (null test) (eq test t)) test (%compare :> (choose test 1 0) 0)))

(defun store (buffer word value &optional (test t))
  "VALUE, or the parts of it, into the storage BUFFER from its WORD on, where TEST holds."
  (let ((test (%test test)))
    (when test
      (pushnew buffer *written*)
      (loop for v in (if (consp value) value (list value)) for i from 0
            do (%effect :store (list buffer (%add word i) v test) (%done :fetch buffer)))
      (%later))))
(defun keep (word value &optional (test t))
  "VALUE into the group's own memory at WORD, for all its threads after a BARRIER.  VALUE is worked out also where TEST
   does not hold: what it reads must be there."
  (let ((test (%test test))) (when test (%effect :keep (list 0 word value test) (%done :kept 0)) (%later))))
(defun kept (word) (%make :f :kept 0 word))
(defun kept-whole (word) (%make :i :kept 0 word))
(defun barrier (words)
  "Wait until every thread of the group is here.  WORDS: how much of the group's memory the kernel uses, in words."
  (setq *shared* (cl:max *shared* words))
  (%effect :barrier nil *reads*) (setq *reads* nil) (%later))
(defun only-when (test)
  "The thread goes on only where TEST holds."
  (let ((test (%test test))) (unless (eq test t) (%effect :leave (list test) *reads*))))

(defun %loop (count initial function kinds)
  "The loop's node; does it read memory, does it store?"
  (let* ((id (incf *count*)) (outer *regions*) (*regions* (cons id outer)) (before *reads*) (*reads* nil) (*effects* nil)
         (new (progn (%later)
                     (apply function (%make :i :index id) (loop for k in kinds for i from 0 collect (%make k :state id i))))))
    (values (let ((n (%node :repeat
                   (list count (loop for v in initial for k in kinds collect (if (eq k :f) (%f v) v))
                         (loop for v in new for k in kinds
                               collect (cond ((eq k :f) (%f v)) ((%integer-p v) v) (t (error "shader: a whole number became a float in a REPEAT"))))
                         (reverse *effects*) id)
                   :loop id (when (or *reads* *effects*) outer) (when *effects* before))))   ; it stores: what was read before is read first
              (setf (node-last n) *count*) n)
            *reads* *effects*)))

(defun repeat (count initial function)
  "FUNCTION called with 0, 1, ... below COUNT, a number or a node, and the values so far, the list INITIAL at first; it
   answers the next values, a list.  The last ones."
  (let ((kinds (mapcar (lambda (v) (if (%integer-p v) :i :f)) initial)))
    (multiple-value-bind (loop reads stores) (%loop count initial function kinds)
      (when reads (push loop *reads*))
      (when stores (push loop *effects*))
      (%later)
      (loop for k in kinds for i from 0 collect (%make k :final loop i)))))

;;; The graph worked out here
(defun shader-value (v outside)
  "V, a value of the graph, in numbers.  (OUTSIDE OP . ARGS) answers for :UNIFORM, :FETCH, :VARYING, ..."
  (let ((known (make-hash-table)))
    (labels ((wrap (n) (let ((n (logand n #xFFFFFFFF))) (if (logbitp 31 n) (cl:- n (ash 1 32)) n)))
             (value (x)
               (cond ((not (node-p x)) x)
                     (t (multiple-value-bind (v there) (gethash (node-id x) known)
                          (if there v (setf (gethash (node-id x) known) (work (node-op x) (mapcar #'value (node-args x)))))))))
             (work (op args)
               (destructuring-bind (&optional a b c) args
                 (ecase op
                   (:fadd (cl:+ a b)) (:fmul (cl:* a b)) (:neg (cl:- a)) (:iadd (wrap (cl:+ a b))) (:imul (wrap (cl:* a b)))
                   (:rcp (cl:/ 1.0 a)) (:rsq (cl:/ 1.0 (cl:sqrt a))) (:fmin (cl:min a b)) (:fmax (cl:max a b)) (:abs (cl:abs a))
                   (:floor (values (ffloor a))) (:sin (cl:sin a)) (:cos (cl:cos a)) (:log2 (if (cl:> a 0.0) (coerce (log a 2.0d0) 'single-float) -1.0e30))
                   (:exp2 (if (cl:< a -126.0) 0.0 (coerce (expt 2.0d0 a) 'single-float))) (:i2f (float a 1.0)) (:f2i (truncate a))
                   (:sel (if c a b)) ((:fcmp :icmp) (%compare c a b)) (:part (nth b a))
                   ((:uniform :fetch :sample :varying :vertex-number :front-facing) (apply outside op args))))))
      (if (consp v) (mapcar #'value v) (value v)))))
