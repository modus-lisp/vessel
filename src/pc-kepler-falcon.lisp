;;;; pc-kepler-falcon.lisp -- an assembler and a small Lisp compiler for the control processors ("falcons") inside a
;;;; GK104, GK106 or GK107.  The encodings are those of envytools' falcon.c (its "fuc3"), and the processor is
;;;; described in its docs/hw/falcon.  pc-kepler-switch.lisp is what runs on them.
;;;;
;;;; A falcon has sixteen 32-bit registers, a few KB of code, a few KB of data, and beside them a space of I/O
;;;; registers through which it works the hardware around it.  Instructions are two to four bytes long.
;;;;
;;;; The assembler takes a list of labels (symbols) and instructions (OP . OPERANDS), what is written first:
;;;; a register is (:R N), anything else an integer or a label.
;;;;
;;;; The compiler takes a list of top-level forms:
;;;;   (defconstant NAME VALUE)      a number
;;;;   (defvar NAME [VALUE])         a word of the data memory, read and SETQd by its name
;;;;   (defbuffer NAME BYTES)        room in the data memory, NAME its address; it lies at a multiple of its size
;;;;   (defun NAME ARGS . BODY)      a function; (setf NAME) is a name too, called by (setf (NAME ...) VALUE)
;;;;   (definterrupt NAME () . BODY) what an interrupt runs
;;;; and starts the function START.  The language is Lisp on 32-bit unsigned numbers, with NIL and 0 the same:
;;;;   let let* progn if when unless cond case and or not setq setf incf, dotimes and the LOOPs of %NVF-LOOP;
;;;;   + - * ash logand logior logxor lognot ldb logbitp logtest = /= < <= > >= zerop plusp; * is of 16-bit numbers;
;;;;   (io REGISTER [INDEX])   an I/O register, by its name in *NVF-IO* or its number
;;;;   (mem ADDRESS)           a word of the data memory
;;;;   (fetch HERE THERE BYTES), (put HERE THERE BYTES)  copy between the data memory and the card's memory, and wait
;;;;   (special NAME)          a special register, to SETF; (function NAME) a function's address
;;;;   (sleep-between-interrupts), (allow-interrupts)
;;;; Nothing calls itself, so a function is compiled after those it calls and its variables get registers those do
;;;; not touch: there is no stack of variables, and nothing to save.  Fifteen registers are enough, or it says so.

(in-package :cl-user)

;;; ---- the assembler ----
(defparameter *nvf-ops*
  ;; op, sized?, sub-opcode: the sized ones have a width in the opcode's top bits
  '((:add t 0) (:sub t 2) (:shl t 4) (:shr t 5) (:mul nil 0) (:and nil 4) (:or nil 5) (:xor nil 6) (:bit nil 8) (:set-bit nil 9) (:clear-bit nil 10)))
(defparameter *nvf-conditions* '((:< . 8) (:= . 11) (:> . 12) (:<= . 13) (:>= . 24) (:/= . 27)))
(defparameter *nvf-specials* '((:interrupt . 0) (:stack . 4) (:transfer-base . 7) (:flags . 8) (:transfer-ports . 11)))

(defun %nvf-reg-p (x) (and (consp x) (eq (car x) :r)))
(defun %nvf-reg (x) (if (and (%nvf-reg-p x) (<= 0 (second x) 15)) (second x) (error "falcon: ~S is no register" x)))

(defun %nvf-encode (form label long)
  "FORM's bytes as an integer, and how many: LABEL gives a label's address, LONG asks for the long form of what has two."
  (destructuring-bind (op . args) form
    (let ((a (first args)) (b (second args)) (c (third args)))
      (labels ((r (x) (%nvf-reg x))
               (at (x) (if (symbolp x) (funcall label x) x))
               (imm (base v fits)             ; an 8-bit immediate in the even opcode, a 16-bit one in the odd
                 (if (and (not long) (funcall fits v 8)) (values (logior base (ash (logand v #xFF) 16)) 3)
                     (if (funcall fits v 16) (values (logior base 1 (ash (logand v #xFFFF) 16)) 4) (error "falcon: ~S: the number is too big" form))))
               (unsigned (v bits) (< -1 v (ash 1 bits)))
               (signed (v bits) (<= (- (ash 1 (- bits 1))) v (- (ash 1 (- bits 1)) 1))))
        (let ((row (assoc op *nvf-ops*)))
          (when row
            (destructuring-bind (sized sub) (cdr row)
              (return-from %nvf-encode
                (cond ((and c (%nvf-reg-p c)) (values (logior (if sized #xBC #xFF) (ash (r c) 8) (ash (r b) 12) (ash sub 16) (ash (r a) 20)) 3))
                      (c (cond ((unsigned c 8) (values (logior (if sized #x90 #xC0) sub (ash (r a) 8) (ash (r b) 12) (ash c 16)) 3))
                               ((and (unsigned c 16) (if sized (< sub 4) (< sub 7)))
                                (values (logior (if sized #xA0 #xE0) sub (ash (r a) 8) (ash (r b) 12) (ash c 16)) 4))
                               (t (error "falcon: ~S: the number is too big" form))))
                      ((%nvf-reg-p b) (values (logior (if sized #xBB #xFD) (ash (r b) 8) (ash (r a) 12) (ash sub 16)) 3))
                      (t (imm (logior (if sized #xB6 #xF0) (ash sub 8) (ash (r a) 12)) b #'unsigned)))))))
        (ecase op
          (:mov (cond ((%nvf-reg-p b) (values (logior #xB9 (ash (r a) 8) (ash (r b) 12) (ash 2 16)) 3))
                      (t (imm (logior #x7F0 (ash (r a) 12)) (at b) #'signed))))
          (:mov-low (values (logior #x7F1 (ash (r a) 12) (ash (logand b #xFFFF) 16)) 4))        ; the low half, before :MOV-HIGH
          (:mov-high (imm (logior #x3F0 (ash (r a) 12)) b #'unsigned))
          (:clear (values (logior #x4BD (ash (r a) 12)) 2))
          (:not (if b (values (logior #xB9 (ash (r a) 8) (ash (r b) 12)) 3) (values (logior #xBD (ash (r a) 12)) 2)))
          (:field (destructuring-bind (position size) (cddr args)
                    (values (logior (if (<= size 8) #xC7 #xE7) (ash (r a) 8) (ash (r b) 12) (ash position 16) (ash (- size 1) 21)) (if (<= size 8) 3 4))))
          (:compare (if (%nvf-reg-p b) (values (logior #x400B8 (ash (r a) 12) (ash (r b) 8)) 3) (imm (logior #x4B0 (ash (r a) 12)) b #'unsigned)))
          (:compare-signed (imm (logior #x6B0 (ash (r a) 12)) b #'signed))
          (:load (values (logior #x98 (ash (r a) 8) (ash (r b) 12) (ash (ash c -2) 16)) 3))
          (:store (values (logior #x80 (ash (r a) 12) (ash (ash b -2) 16) (ash (r c) 8)) 3))
          (:in (values (logior #xCF (ash (r a) 8) (ash (r b) 12) (ash (ash c -2) 16)) 3))
          (:out (values (logior #xD0 (ash (r a) 12) (ash (ash b -2) 16) (ash (r c) 8)) 3))
          ;; short branches are relative, and short calls go to the first 256 bytes
          ((:go :go-if)
           (let ((to (at (if (eq op :go) a b))) (base (logior #xF4 (ash (if (eq op :go) 14 (if (consp a) (logior (second a) (if (eq (car a) :unless-flag) 16 0)) (cdr (assoc a *nvf-conditions*)))) 8))))
             (imm base (- to (funcall label nil)) #'signed)))
          (:call (imm #x21F4 (at a) #'unsigned))
          (:sleep (values (logior #x28F4 (ash a 16)) 3))
          (:set-flag (values (logior #x31F4 (ash a 16)) 3))
          (:clear-flag (values (logior #x32F4 (ash a 16)) 3))
          (:flag (values (logior #xCF0 (ash (r a) 12) (ash b 16)) 3))
          (:return (values #xF8 2)) (:interrupt-return (values #x1F8 2)) (:transfer-wait (values #x3F8 2))
          (:push (values (logior #xF9 (ash (r a) 12)) 2)) (:pop (values (logior #xFC (ash (r a) 12)) 2))
          (:fetch (values (logior #x500FA (ash (r a) 12) (ash (r b) 8)) 3))
          (:put (values (logior #x600FA (ash (r a) 12) (ash (r b) 8)) 3))
          (:to-special (values (logior #xFE (ash (cdr (assoc a *nvf-specials*)) 8) (ash (r b) 12)) 3))
          (:from-special (values (logior #x100FE (ash (r a) 8) (ash (cdr (assoc b *nvf-specials*)) 12)) 3)))))))

(defun nvf-assemble (forms)
  "The code of FORMS as a vector of 32-bit words, and its labels' addresses."
  (let* ((forms (coerce forms 'vector)) (n (length forms)) (long (make-array n :initial-element nil))
         (size (make-array n :initial-element 0)) (labels nil) (at 0))
    (flet ((label (x) (if x (or (cdr (assoc x labels)) (error "falcon: no label ~S" x)) at)))
      (setq labels (loop for f across forms when (symbolp f) collect (cons f 0)))
      ;; what names a label is short until it has to be long
      (loop for first = t then nil for moved = nil
            do (setq at 0)
               (dotimes (i n)
                 (let ((f (svref forms i)))
                   (if (symbolp f)
                       (let ((c (assoc f labels))) (unless (= (cdr c) at) (setf (cdr c) at moved t)))
                       (let* ((named (or (member (car f) '(:go :go-if :call)) (and (eq (car f) :mov) (symbolp (third f)))))
                              (s (if (and named first) 3 (nth-value 1 (%nvf-encode f #'label (svref long i))))))
                         (when (and named (= s 4)) (setf (svref long i) t))
                         (setf (svref size i) s) (incf at s)))))
            while moved)
      (let ((words (make-array (ceiling at 4) :initial-element 0)))
        (setq at 0)
        (dotimes (i n (values words labels))
          (unless (symbolp (svref forms i))
            (let ((v (%nvf-encode (svref forms i) #'label (svref long i))))
              (dotimes (k (svref size i))
                (let ((o (+ at k))) (setf (svref words (ash o -2)) (logior (svref words (ash o -2)) (ash (ldb (byte 8 (* 8 k)) v) (* 8 (logand o 3)))))))
              (incf at (svref size i)))))))))

;;; ---- the compiler: from Lisp to instructions on any number of registers, (:V N) ----
(defvar *nvf-io* nil "The I/O registers' names, each with its place in the falcon's window as the host sees it.")
(defvar *nvf-io-shift* 6 "Where a falcon has its I/O registers: each 64 times over, or, the power processor, once (0).")
(defvar *nvf-names* nil "The program's (NAME :CONSTANT VALUE) and (NAME :WORD ADDRESS).")
(defvar *nvf-functions* nil "(NAME KIND ARGS BODY . COMPILED), COMPILED being (CODE ARGUMENT-REGISTERS TOUCHED).")
(defvar *nvf-out* nil "The instructions of the function being compiled, last first.")
(defvar *nvf-count* 0)

(defun %nvf-new () (list :v (incf *nvf-count*)))
(defun %nvf-label () (make-symbol (format nil "L~D" (incf *nvf-count*))))
(defun %nvf-emit (&rest form) (push form *nvf-out*) nil)
(defun %nvf-in-register (x)
  (if (integerp x) (let ((v (%nvf-new))) (%nvf-emit :const v x) v) x))

(defun %nvf-assigned-p (name form)
  (and (consp form)
       (or (and (member (car form) '(setq setf incf decf)) (loop for x in (cdr form) by #'cddr thereis (eq x name)))
           (loop for x on form thereis (and (consp x) (%nvf-assigned-p name (car x)))))))

(defun %nvf-value (form env &optional to)
  "Emit what works FORM out: where it is, an integer if it is known now, or the register TO if that is given."
  (flet ((give (x) (cond ((null to) x) ((equal x to) to) (t (%nvf-emit (if (integerp x) :const :mov) to x) to)))
         (value (x) (%nvf-value x env)))
    (labels ((op (name a b)
               (let ((a (if (and (integerp a) (integerp b)) a (%nvf-in-register a))) (d (or to (%nvf-new)))
                     (b (if (and (integerp b) (< -1 b (if (member name '(:shl :shr)) 32 #x10000))) b (%nvf-in-register b))))
                 (%nvf-emit name d a b) d))
             (fold (name fn unit args)          ; an operation of any number of arguments, the known ones first worked out
               (let* ((xs (mapcar #'value args)) (known (reduce fn (remove-if-not #'integerp xs) :initial-value unit)) (rest (remove-if #'integerp xs)))
                 (setq known (logand known #xFFFFFFFF))
                 (cond ((null rest) (give known))
                       ((and (= known (logand unit #xFFFFFFFF)) (null (cdr rest))) (give (first rest)))
                       (t (loop with all = (if (= known (logand unit #xFFFFFFFF)) rest (append rest (list known)))
                                with a = (first all)
                                for (b . more) on (rest all)
                                do (let ((d (if more (%nvf-new) (or to (%nvf-new)))))
                                     (if (and (eq name :or) (integerp b) (= (logcount b) 1) (> b #xFF))
                                         (%nvf-emit :with-bit d a (- (integer-length b) 1))
                                         (%nvf-emit name d a (if (and (integerp b) (< b #x10000)) b (%nvf-in-register b))))
                                     (setq a d))
                                finally (return a)))))))
      (cond
        ((null form) (give 0))
        ((eq form t) (give 1))
        ((integerp form) (give (logand form #xFFFFFFFF)))
        ((symbolp form)
         (let ((c (assoc form env)) (n (assoc form *nvf-names*)))
           (cond (c (give (cdr c)))
                 ((eq (second n) :constant) (give (third n)))
                 (n (let ((d (or to (%nvf-new)))) (%nvf-emit :load d (%nvf-in-register (third n)) 0) d))
                 (t (error "falcon: no variable ~S" form)))))
        (t
         (destructuring-bind (f . args) form
           (case f
             ((progn) (%nvf-body args env to))
             ((let let*)
              (let ((new env))
                (dolist (b (first args))
                  (let* ((x (%nvf-value (second b) (if (eq f 'let) env new)))
                         (v (if (and (integerp x) (not (%nvf-assigned-p (first b) (rest args)))) x (let ((v (%nvf-new))) (%nvf-emit (if (integerp x) :const :mov) v x) v))))
                    (push (cons (first b) v) new)))
                (%nvf-body (rest args) new to)))
             ((if when unless cond case)
              (let ((to (or to (%nvf-new)))
                    (clauses (ecase f
                               (if (list (list (first args) (second args)) (list t (third args))))
                               (when (list (cons (first args) (rest args))))
                               (unless (list (cons (list 'not (first args)) (rest args))))
                               (cond args)
                               (case (let ((x (value (first args))))
                                       (setq env (acons '%key x env))
                                       (loop for (k . body) in (rest args)
                                             collect (cons (if (eq k t) t (cons 'or (loop for one in (if (listp k) k (list k)) collect (list '= '%key one)))) body))))))
                    (end (%nvf-label)))
                (loop for (test . body) in clauses for next = (%nvf-label)
                      do (unless (eq test t) (%nvf-branch test env next nil))
                         (%nvf-body body env to)
                         (unless (eq test t) (%nvf-emit :go end))
                         (push next *nvf-out*)
                         (when (eq test t) (return))
                      finally (%nvf-emit :const to 0))
                (push end *nvf-out*)
                to))
             ((setq setf)
              (loop with x = 0 for (place v) on args by #'cddr do (setq x (%nvf-set place v env)) finally (return (give x))))
             (incf (value `(setf ,(first args) (+ ,(first args) ,(or (second args) 1)))))
             (decf (value `(setf ,(first args) (- ,(first args) ,(or (second args) 1)))))
             (dotimes (destructuring-bind ((v n) . body) args (value `(loop for ,v from 0 below ,n by 1 do (progn ,@body)))))
             (loop (%nvf-loop args env) (give 0))
             (+ (fold :add #'+ 0 args))
             (- (destructuring-bind (a &optional (b nil two)) args
                  (let ((x (if two (value a) 0)) (y (value (if two b a))))
                    (if (and (integerp x) (integerp y)) (give (logand (- x y) #xFFFFFFFF)) (op :sub x y)))))
             (* (let ((x (value (first args))) (y (value (second args))))
                  (when (integerp x) (rotatef x y))
                  (cond ((integerp x) (give (logand (* x y) #xFFFFFFFF)))
                        ((and (integerp y) (= (logcount y) 1)) (op :shl x (- (integer-length y) 1)))
                        (t (op :mul x y)))))
             (ash (let ((x (value (first args))) (n (second args)))
                    (if (and (integerp n) (minusp n))
                        (if (integerp x) (give (ash x n)) (op :shr x (- n)))
                        (let ((n (value n))) (if (and (integerp x) (integerp n)) (give (logand (ash x n) #xFFFFFFFF)) (op :shl x n))))))
             (logand (fold :and #'logand #xFFFFFFFF args))
             (logior (fold :or #'logior 0 args))
             (logxor (fold :xor #'logxor 0 args))
             (lognot (let ((x (value (first args))))
                       (if (integerp x) (give (logxor x #xFFFFFFFF)) (let ((d (or to (%nvf-new)))) (%nvf-emit :not d x) d))))
             (ldb (destructuring-bind ((byte size position) from) args
                    (declare (ignore byte))
                    (let ((x (%nvf-in-register (value from))) (d (or to (%nvf-new)))) (%nvf-emit :field d x position size) d)))
             (io (let ((d (or to (%nvf-new)))) (multiple-value-bind (a o) (%nvf-io args env) (%nvf-emit :in d a o)) d))
             (mem (let ((d (or to (%nvf-new)))) (multiple-value-bind (a o) (%nvf-address (first args) env) (%nvf-emit :load d a o)) d))
             ((fetch put)
              (destructuring-bind (here there bytes) args
                (let* ((there (%nvf-in-register (value there)))
                       (here (value (logior (value here) (ash (- (integer-length bytes) 3) 16)))))
                  (%nvf-emit (if (eq f 'fetch) :fetch :put) there (%nvf-in-register here))
                  (%nvf-emit :transfer-wait) 0)))
             (function (%nvf-need (first args)) (let ((d (or to (%nvf-new)))) (%nvf-emit :address d (first args)) d))
             (allow-interrupts (%nvf-emit :set-flag 16) 0)
             (sleep-between-interrupts (let ((l (%nvf-label))) (%nvf-emit :set-flag 0) (push l *nvf-out*) (%nvf-emit :sleep 0) (%nvf-emit :go l) 0))
             ((not and or = /= < <= > >= zerop plusp logtest logbitp)
              (let ((d (or to (%nvf-new))))
                (if (and (eq f 'logbitp) (integerp (value (first args))))
                    (%nvf-emit :bit d (%nvf-in-register (value (second args))) (value (first args)))
                    (let ((x (%nvf-new)) (no (%nvf-label)))
                      (%nvf-emit :const x 0) (%nvf-branch form env no nil) (%nvf-emit :const x 1) (push no *nvf-out*) (%nvf-emit :mov d x)))
                d))
             (t (%nvf-call f (mapcar #'value args) to)))))))))

(defun %nvf-name (f)
  "The label of the function F."
  (if (consp f) (intern (format nil "SET-~A" (second f)) :cl-user) f))

(defun %nvf-call (f args to)
  (let ((d (or to (%nvf-new))) (f (%nvf-name f)))
    (unless (= (length args) (length (third (%nvf-need f)))) (error "falcon: ~S takes ~D arguments, not ~D" f (length (third (%nvf-need f))) (length args)))
    (apply #'%nvf-emit :call d f args) d))

(defun %nvf-body (forms env to)
  (loop for (f . more) on forms do (if more (%nvf-value f env) (return (%nvf-value f env to)))
        finally (return (if to (progn (%nvf-emit :const to 0) to) 0))))

(defun %nvf-address (form env)
  "A data address as a register and what is to be added to it."
  (let* ((parts (if (and (consp form) (eq (car form) '+)) (rest form) (list form))) (known 0) (rest nil))
    (dolist (p parts) (let ((v (%nvf-value p env))) (if (integerp v) (incf known v) (push v rest))))
    (let ((base (cond ((null rest) (%nvf-in-register (- known (logand known 1020))))
                      ((null (cdr rest)) (first rest))
                      (t (reduce (lambda (a b) (let ((d (%nvf-new))) (%nvf-emit :add d a b) d)) rest)))))
      (if (or (null rest) (< known 1024)) (values base (logand known 1020)) (let ((d (%nvf-new))) (%nvf-emit :add d base known) (values d 0))))))

(defun %nvf-io (args env)
  "An I/O register as a register and what is to be added to it.  Mostly each is there 64 times, 4 bytes apart, for the 64 things it
may be about; most ignore which.  Those marked :ROW in *NVF-IO* are the first of several of a kind, and the index says which."
  (let* ((name (first args)) (known (assoc name *nvf-io*)) (row (eq (third known) :row))
         (index (if (rest args) (%nvf-value (second args) env) 0))
         (place (+ (cond ((integerp name) name) (known (second known)) (t (error "falcon: no I/O register ~S" name))) (if row (* 4 index) 0)))
         (index (if row 0 index)))
    (if (integerp index)
        (values (%nvf-in-register (ash place *nvf-io-shift*)) (* 4 index))
        (let ((by (%nvf-new)) (d (%nvf-new))) (%nvf-emit :shl by index 2) (%nvf-emit :add d by (%nvf-in-register (ash place *nvf-io-shift*))) (values d 0)))))

(defun %nvf-set (place form env)
  "Emit what puts FORM's value in PLACE: where the value is."
  (cond ((symbolp place)
         (let ((v (cdr (assoc place env))) (w (assoc place *nvf-names*)))
           (cond (v (%nvf-value form env v))
                 ((eq (second w) :word) (let ((x (%nvf-in-register (%nvf-value form env)))) (%nvf-emit :store (%nvf-in-register (third w)) 0 x) x))
                 (t (error "falcon: ~S is no variable" place)))))
        (t (case (first place)
             (io (multiple-value-bind (a o) (%nvf-io (rest place) env) (let ((x (%nvf-in-register (%nvf-value form env)))) (%nvf-emit :out a o x) x)))
             (mem (multiple-value-bind (a o) (%nvf-address (second place) env) (let ((x (%nvf-in-register (%nvf-value form env)))) (%nvf-emit :store a o x) x)))
             (special (let ((x (%nvf-in-register (%nvf-value form env)))) (%nvf-emit :to-special (second place) x) x))
             (t (let* ((args (mapcar (lambda (a) (%nvf-value a env)) (rest place))) (x (%nvf-value form env)))
                  (%nvf-call (list 'setf (first place)) (cons x args) nil) x))))))

(defun %nvf-loop (args env)
  "(loop while X [do ...]), until too; (loop repeat N [do ...]), (loop for V from A below B by N do ...) and plain (loop ...)."
  (let ((top (%nvf-label)) (end (%nvf-label)))
    (flet ((body (forms) (dolist (f (if (eq (first forms) 'do) (rest forms) forms)) (%nvf-value f env))))
      (case (first args)
        ((while until)
         (push top *nvf-out*)
         (cond ((cddr args) (%nvf-branch (second args) env end (eq (first args) 'until)) (body (cddr args)) (%nvf-emit :go top))
               (t (%nvf-branch (second args) env top (eq (first args) 'while)))))
        (repeat (let ((n (%nvf-new))) (%nvf-value (second args) env n)
                  (push top *nvf-out*) (%nvf-emit :compare n 0) (%nvf-emit :go-if := end) (body (cddr args)) (%nvf-emit :sub n n 1) (%nvf-emit :go top)))
        (for (destructuring-bind (v from a below b by n . more) (rest args)
               (unless (and (eq from 'from) (eq below 'below) (eq by 'by)) (error "falcon: a LOOP I do not know: ~S" args))
               (let ((i (%nvf-new)) (limit (%nvf-value b env)))
                 (%nvf-value a env i)
                 (unless (integerp limit) (let ((l (%nvf-new))) (%nvf-emit :mov l limit) (setq limit l)))
                 (setq env (acons v i env))
                 (push top *nvf-out*)
                 (%nvf-emit :compare i (if (and (integerp limit) (> limit #xFFFF)) (%nvf-in-register limit) limit)) (%nvf-emit :go-if :>= end)
                 (body more) (%nvf-emit :add i i n) (%nvf-emit :go top))))
        (t (push top *nvf-out*) (body args) (%nvf-emit :go top))))
    (push end *nvf-out*)))

(defun %nvf-branch (form env label when)
  "Emit a jump to LABEL if FORM is true and WHEN is, or neither is; else what follows runs."
  (flet ((value (x) (%nvf-value x env))
         (go-if (c) (%nvf-emit :go-if c label))
         (all (forms when2)                    ; jump once one of FORMS is WHEN2, or if none is
           (if (eq when when2) (dolist (f forms) (%nvf-branch f env label when))
               (let ((over (%nvf-label)))
                 (dolist (f (butlast forms)) (%nvf-branch f env over when2))
                 (%nvf-branch (car (last forms)) env label when) (push over *nvf-out*)))))
    (case (and (consp form) (first form))
      (not (%nvf-branch (second form) env label (not when)))
      (and (all (rest form) nil))
      (or (all (rest form) t))
      ((= /= < <= > >=)
       (let ((x (%nvf-in-register (value (second form)))) (y (value (third form))) (yes (cdr (assoc (first form) '((= . :=) (/= . :/=) (< . :<) (<= . :<=) (> . :>) (>= . :>=))))))
         (%nvf-emit :compare x (if (and (integerp y) (< y #x10000)) y (%nvf-in-register y)))
         (go-if (if when yes (cdr (assoc yes '((:= . :/=) (:/= . :=) (:< . :>=) (:>= . :<) (:> . :<=) (:<= . :>))))))))
      (zerop (%nvf-branch (list '= (second form) 0) env label when))
      (logtest (value `(logand ,@(rest form))) (go-if (if when :/= :=)))       ; an AND says whether it gave 0
      (logbitp (let* ((n (value (second form))) (x (%nvf-in-register (value (third form))))) (%nvf-emit :bit (%nvf-new) x n) (go-if (if when :/= :=))))
      (t (%nvf-branch (list '/= (if (and (consp form) (eq (first form) 'plusp)) (second form) form) 0) env label when)))))

;;; ---- registers for the variables ----
(defun %nvf-reads-writes (form)
  "The register FORM writes, and those it reads."
  (flet ((v (x) (and (consp x) (eq (car x) :v))))
    (if (member (car form) '(:compare :store :out :to-special :fetch :put :give :go :go-if))
        (values nil (remove-if-not #'v (cdr form)))
        (values (and (v (second form)) (second form)) (remove-if-not #'v (cddr form))))))

(defun %nvf-lives (code)
  "For each instruction of the vector CODE, the variables wanted after it, as the bits of a number; and those wanted at the start."
  (let* ((n (length code)) (after (make-array n :initial-element 0)) (before (make-array (+ n 1) :initial-element 0)))
    (flet ((where (l) (position l code)))
      (loop for changed = nil
            do (loop for i from (- n 1) downto 0 for f = (svref code i)
                     do (let ((out (if (and (consp f) (member (car f) '(:go :go-if)))
                                       (logior (svref before (where (car (last f)))) (if (eq (car f) :go) 0 (svref before (+ i 1))))
                                       (svref before (+ i 1)))))
                          (unless (= out (svref after i)) (setf (svref after i) out changed t))
                          (when (consp f)
                            (multiple-value-bind (w rs) (%nvf-reads-writes f)
                              (when w (setq out (logandc2 out (ash 1 (second w)))))
                              (dolist (r rs) (setq out (logior out (ash 1 (second r)))))))
                          (setf (svref before i) out)))
            while changed)
      (values after (svref before 0)))))

(defun %nvf-registers (code args)
  "A register for each variable, as an alist by its number.  Register 0 is kept for %NVF-MOVES."
  (let ((conflicts nil) (order nil) (calls nil) (likes nil) (homes nil) (touched nil))
    (multiple-value-bind (after start) (%nvf-lives code)
      (labels ((touches (f) (seventh (%nvf-need f)))
               (conflict (a set) (push (cons a set) conflicts))
               (like (a b) (push (cons a b) likes) (when (consp b) (push (cons (second b) (list :v a)) likes))))
        (dolist (a args) (pushnew (second a) order) (conflict (second a) (logior start (loop for b in args sum (ash 1 (second b))))))
        (loop for f across code for i from 0
              when (consp f)
                do (let ((w (%nvf-reads-writes f)) (live (svref after i)))
                     (when w
                       (pushnew (second w) order)
                       (conflict (second w) (if (and (eq (car f) :mov) (consp (third f))) (logandc2 live (ash 1 (second (third f)))) live)))
                     (case (car f)
                       (:mov (like (second w) (third f)))
                       (:give (when (consp (second f)) (like (second (second f)) 15)))
                       (:call (like (second w) 15)
                        (loop for a in (cdddr f) for r in (sixth (%nvf-need (third f))) when (consp a) do (like (second a) r))
                        (setq touched (union touched (touches (third f))))
                        (push (cons (logandc2 live (ash 1 (second w))) (touches (third f))) calls)))))
        (dolist (v (reverse order) homes)
          (let* ((taken (loop for (w . r) in homes
                              when (loop for (a . set) in conflicts thereis (or (and (= a v) (logbitp w set)) (and (= a w) (logbitp v set)))) collect r))
                 (across (loop for (set . rs) in calls when (logbitp v set) append rs))
                 (free (loop for r from 15 downto 1 unless (or (member r taken) (member r across)) collect r)))
            (unless free (error "falcon: too many variables at a time"))
            (push (cons v (or (loop for (a . b) in likes for r = (if (consp b) (cdr (assoc (second b) homes)) b) when (and (= a v) (member r free)) return r)
                              (find-if (lambda (r) (or (member r touched) (rassoc r homes))) free)       ; one that is touched anyway
                              (first free)))
                  homes)))))))

(defun %nvf-moves (moves)
  "Instructions that do MOVES, each (TO . FROM), as if at once."
  (let ((out nil) (moves (remove-if (lambda (m) (equal (car m) (cdr m))) moves)))
    (loop while moves
          do (let ((m (find-if (lambda (m) (not (find (car m) moves :key #'cdr :test #'equal))) moves)))
               (cond (m (push (list (if (integerp (cdr m)) :const :mov) (car m) (cdr m)) out) (setq moves (remove m moves)))
                     (t (let ((x (cdr (first moves))))         ; a ring: one of it waits in register 0
                          (push (list :mov '(:r 0) x) out)
                          (setq moves (loop for (a . b) in moves collect (cons a (if (equal b x) '(:r 0) b)))))))))
    (nreverse out)))

(defun %nvf-finish (code homes)
  "CODE on the falcon's own registers, the made-up instructions as real ones."
  (labels ((home (x) (if (and (consp x) (eq (car x) :v)) (list :r (or (cdr (assoc (second x) homes)) (error "falcon: ~S has no register" x))) x))
           (real (f)
             (if (symbolp f) (list f)
                 (let ((g (mapcar #'home f)))
                   (case (car g)
                     (:mov (if (equal (second g) (third g)) nil (list g)))
                     (:const (let* ((n (third g)) (low (if (logbitp 15 n) (- (logand n #xFFFF) #x10000) (logand n #xFFFF))))
                               (cons (if (zerop low) (list :clear (second g)) (list :mov (second g) low))
                                     (if (= (logand low #xFFFFFFFF) n) nil (list (list :mov-high (second g) (ash n -16)))))))
                     (:address (list (cons :mov (cdr g))))
                     (:with-bit (append (real (list :mov (second g) (third g))) (list (list :set-bit (second g) (fourth g)))))
                     (:give (mapcan #'real (%nvf-moves (list (cons '(:r 15) (second g))))))
                     (:call (append (mapcan #'real (%nvf-moves (loop for a in (cdddr g) for r in (sixth (%nvf-need (third f))) collect (cons (list :r r) a))))
                                    (list (list :call (third f))) (real (list :mov (second g) '(:r 15)))))
                     (t (list g)))))))
    (loop for f in code append (real f))))

(defun %nvf-tidy (code)
  "CODE without jumps to what comes next."
  (loop for (f . more) on code
        unless (and (consp f) (eq (car f) :go) (loop for x in more while (symbolp x) thereis (eq x (second f)))) collect f))

(defun %nvf-need (name)
  "The function NAME, compiled."
  (let ((f (or (assoc name *nvf-functions*) (error "falcon: no function ~S" name))))
    (when (eq (fifth f) :now) (error "falcon: ~S calls itself" name))
    (unless (cddddr f)
      (setf (cddddr f) (list :now))
      (let* ((*nvf-out* nil) (*nvf-count* 0) (kind (second f)) (args (loop repeat (length (third f)) collect (%nvf-new))))
        (let ((x (%nvf-body (fourth f) (mapcar #'cons (third f) args) nil))) (when (eq kind 'defun) (%nvf-emit :give x)))
        (let* ((code (%nvf-dead (reverse *nvf-out*))) (homes (%nvf-registers (coerce code 'vector) args)) (real (%nvf-tidy (%nvf-finish code homes))) (touched (list 15)))
          (loop for i in real when (and (consp i) (eq (car i) :call)) do (setq touched (union touched (seventh (%nvf-need (second i))))))
          (loop for h in homes do (pushnew (cdr h) touched))
          (setf (cddddr f) (list (append (list name) real (list (if (eq kind 'defun) '(:return) '(:interrupt-return))))
                                 (loop for a in args collect (cdr (assoc (second a) homes))) touched)))))
    f))

(defun %nvf-dead (code)
  "CODE without what makes values nobody reads."
  (loop
    (let* ((v (coerce code 'vector)) (after (%nvf-lives v))
           (less (loop for f across v for i from 0
                       unless (and (consp f) (member (car f) '(:const :mov)) (not (logbitp (second (second f)) (svref after i)))) collect f)))
      (when (= (length less) (length code)) (return code))
      (setq code less))))

(defun nvf-compile (program &optional given)
  "PROGRAM's code and data, two vectors of words.  GIVEN adds (NAME . NUMBER), constants, and (NAME . WORDS), tables in the
data memory: NAME is where one starts, NAME-END where it ends."
  (let ((*nvf-names* nil) (*nvf-functions* nil) (data nil) (at 0))
    (flet ((lay (words) (prog1 at (setq data (append data words)) (incf at (* 4 (length words))))))
      (dolist (f program)
        (ecase (first f)
          (defconstant (push (list (second f) :constant (logand (third f) #xFFFFFFFF)) *nvf-names*))
          (defvar (push (list (second f) :word (lay (list (or (third f) 0)))) *nvf-names*))
          (defbuffer (lay (make-list (ash (mod (- at) (third f)) -2) :initial-element 0))
           (push (list (second f) :constant (lay (make-list (ash (third f) -2) :initial-element 0))) *nvf-names*))
          ((defun definterrupt)
           (push (list (%nvf-name (second f)) (first f) (third f) (if (stringp (fourth f)) (cddddr f) (cdddr f))) *nvf-functions*))))
      (loop for (name . what) in given
            do (push (list name :constant (if (integerp what) what (lay what))) *nvf-names*)
               (unless (integerp what) (push (list (intern (format nil "~A-END" name) :cl-user) :constant at) *nvf-names*))))
    (%nvf-need 'start)
    (let ((used (remove-if-not #'cddddr *nvf-functions*)))
      (multiple-value-bind (words labels)
          (nvf-assemble (append (fifth (%nvf-need 'start)) (loop for f in (reverse used) unless (eq (first f) 'start) append (fifth f))))
        (values words (coerce data 'vector) labels)))))
