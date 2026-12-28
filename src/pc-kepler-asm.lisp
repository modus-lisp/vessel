;;;; pc-kepler-asm.lisp -- an assembler for the shader processors of a GK104, GK106 or GK107.  The
;;;; encodings are those of Mesa's NAK (src/nouveau/compiler/nak/sm20.rs) and envytools' gf100.c.
;;;;
;;;; A program is a list of instructions (OP . OPERANDS) and labels (symbols).  An operand is a register
;;;; (an integer, or :Z for zero), a constant buffer's word (:C BUFFER OFFSET), a float or (:I INTEGER);
;;;; (:- X), (:ABS X) negate and make positive.  Predicates are (:P N), (:- (:P N)) or :T; an instruction under
;;;; one is (:IF PREDICATE OP . OPERANDS).
;;;;
;;;; The chip does not wait for a result: every group of seven instructions has a word saying how long to
;;;; hold each one back.  NVK-ASM works that out from what each reads and writes.

(in-package :cl-user)

(defun nvk-f32 (x)
  "The bits of X as a single float."
  (if (zerop x) 0
      (multiple-value-bind (m e s) (integer-decode-float (coerce x 'single-float))
        (let* ((n (integer-length m)) (ex (+ e n 126)))
          (cond ((<= ex 0) 0)
                (t (logior (if (minusp s) #x80000000 0) (ash ex 23) (logand (ash m (- 24 n)) #x7FFFFF))))))))

(defun %nvka-reg (x) (cond ((eq x :z) 63) ((and (integerp x) (<= 0 x 62)) x) (t (error "nvk-asm: ~S is no register" x))))

(defun %nvka-mods (x)
  "X without its signs: the operand, negated?, absolute?"
  (let ((neg nil) (abs nil))
    (loop (cond ((and (consp x) (eq (car x) :-)) (setq neg (if abs neg (not neg)) x (second x)))
                ((and (consp x) (eq (car x) :abs)) (setq abs t x (second x)))
                (t (return (values x neg abs)))))))

(defun %nvka-pred (x)
  "A predicate operand's four bits."
  (multiple-value-bind (p neg) (%nvka-mods x)
    (logior (if (eq p :t) 7 (second p)) (if neg 8 0))))

(defun %nvka-long-p (x unit)
  "Is X an immediate too long for the 20 bits of the short form?"
  (cond ((floatp x) (plusp (logand (nvk-f32 x) #xFFF)))
        ((and (consp x) (eq (car x) :i) (eq unit 3)) (not (<= (- (ash 1 19)) (second x) (- (ash 1 19) 1))))
        (t nil)))

(defun %nvka-form (unit op dst a b &optional (c nil cp))
  "The common form: three registers, or two and a constant or an immediate (NAK's encode_form_a, _b)."
  (let ((w (logior unit (ash op 58) (if dst (ash (%nvka-reg dst) 14) 0) (if a (ash (%nvka-reg a) 20) 0))))
    (flet ((buffer (x kind) (logior (ash (third x) 26) (ash (second x) 42) (ash kind 46))))
      (cond ((floatp b) (let ((f (nvk-f32 b)))
                          (setq w (logior w (ash (logand (ash f -12) #x7FFFF) 26) (ash (ash f -31) 45) (ash 3 46)))))
            ((and (consp b) (eq (car b) :i))
             (let ((i (logand (second b) #xFFFFF))) (setq w (logior w (ash (logand i #x7FFFF) 26) (ash (ash i -19) 45) (ash 3 46)))))
            ((and (consp b) (eq (car b) :c)) (setq w (logior w (buffer b 1))))
            ((and (consp c) (eq (car c) :c))
             (return-from %nvka-form (logior w (buffer c 2) (ash (%nvka-reg b) 49))))
            (t (setq w (logior w (ash (%nvka-reg b) 26)))))
      (if cp (logior w (ash (%nvka-reg c) 49)) w))))

(defun %nvka-bits (x) (if (floatp x) (nvk-f32 x) (logand (second x) #xFFFFFFFF)))

(defparameter *nvka-compare* '((:< . 1) (:= . 2) (:<= . 3) (:> . 4) (:/= . 13) (:>= . 6)))
(defparameter *nvka-icompare* '((:< . 1) (:= . 2) (:<= . 3) (:> . 4) (:/= . 5) (:>= . 6)))

(defun %nvka-one (op args at labels)
  "One instruction's 64 bits, its predicate's left out.  AT is its address, LABELS where the labels are."
  (destructuring-bind (&optional x y z u) args
    (flet ((jump (code) (logior 7 (ash code 58) (ash (logand (- (or (cdr (assoc x labels)) 0) at 8) #xFFFFFF) 26))))
      (multiple-value-bind (a na aa) (%nvka-mods y)
        (multiple-value-bind (b nb ab) (%nvka-mods z)
          (flet ((signs (w) (logior w (if ab #x40 0) (if aa #x80 0) (if nb #x100 0) (if na #x200 0)))
                 (one-of (n) (if n 1 0)))
            (ecase op
              (:fadd (if (%nvka-long-p b 0)
                         (signs (logior 2 (ash #xA 58) (ash (%nvka-reg x) 14) (ash (%nvka-reg a) 20) (ash (%nvka-bits b) 26)))
                         (signs (%nvka-form 0 #x14 x a b))))
              ((:fadd-sat :fmul-sat :fma-sat)                                              ; the result held between 0 and 1 (NAK, sm20.rs)
               (when (and (eq op :fadd-sat) (%nvka-long-p b 0)) (error "nvk-asm: ~S has no long form" op))
               (logior (%nvka-one (ecase op (:fadd-sat :fadd) (:fmul-sat :fmul) (:fma-sat :fma)) args at labels) (if (eq op :fadd-sat) (ash 1 49) #x20)))
              (:fsat (logior (signs (%nvka-form 0 #x14 x a :z)) (ash 1 49)))               ; dst src: held between 0 and 1
              (:fmul (if (%nvka-long-p b 0)
                         (logior 2 (ash #xC 58) (ash (%nvka-reg x) 14) (ash (%nvka-reg a) 20)
                                 (ash (logxor (%nvka-bits b) (if (eq na nb) 0 #x80000000)) 26))
                         (logior (%nvka-form 0 #x16 x a b) (if (eq na nb) 0 (ash 1 57)))))
              (:fma (multiple-value-bind (c nc) (%nvka-mods u)
                      (logior (%nvka-form 0 #xC x a b c) (if nc #x100 0) (if (eq na nb) 0 #x200))))
              (:fmin (logior (signs (%nvka-form 0 2 x a b)) (ash 7 49)))
              (:fmax (logior (signs (%nvka-form 0 2 x a b)) (ash 15 49)))
              ((:rcp :rsq :sin :cos :exp2 :log2)
               (logior (ash #x32 58) (ash (%nvka-reg x) 14) (ash (%nvka-reg a) 20) (if aa #x40 0) (if na #x100 0)
                       (ash (ecase op (:cos 0) (:sin 1) (:exp2 2) (:log2 3) (:rcp 4) (:rsq 5)) 26)))
              ((:range-sin :range-exp)                                                   ; an argument made ready for :SIN :COS, :EXP2
               (logior (%nvka-form 0 #x18 x nil a) (if (eq op :range-exp) #x20 0) (if aa #x40 0) (if na #x100 0)))
              (:fcmp (logior (signs (%nvka-form 0 8 nil a b)) (ash 7 14) (ash (second x) 17) (ash 7 49)       ; (:p n) a b how
                             (ash (cdr (assoc u *nvka-compare*)) 55)))
              (:icmp (logior (%nvka-form 3 6 nil a b) #x20 (ash 7 14) (ash (second x) 17) (ash 7 49)
                             (ash (cdr (assoc u *nvka-icompare*)) 55)))
              (:sel (logior (%nvka-form 4 8 x a b) (ash (%nvka-pred u) 49)))                ; dst a b predicate
              (:mov (if (%nvka-long-p a 3)
                        (logior 2 (ash 6 58) (ash (%nvka-reg x) 14) (ash (%nvka-bits a) 26) #x1E0)
                        (if (floatp a)
                            (logior 2 (ash 6 58) (ash (%nvka-reg x) 14) (ash (nvk-f32 a) 26) #x1E0)
                            (logior (%nvka-form 4 #xA x nil a) #x1E0))))
              (:iadd (if (%nvka-long-p b 3)
                         (logior 2 (ash 2 58) (ash (%nvka-reg x) 14) (ash (%nvka-reg a) 20) (ash (%nvka-bits b) 26))
                         (logior (%nvka-form 3 #x12 x a b) (if nb #x100 0) (if na #x200 0))))
              (:iaddc (logior (%nvka-form 3 #x12 x a b) (ash 1 48)))                        ; and the carry kept
              (:iaddx (logior (%nvka-form 3 #x12 x a b) #x40))                              ; and the carry added
              (:imul (logior (%nvka-form 3 #x14 x a b) #xA0))
              (:imad (logior (%nvka-form 3 8 x a b u) #xA0))
              ((:and :or :xor) (let ((k (ash (ecase op (:and 0) (:or 1) (:xor 2)) 6)))
                                 (if (%nvka-long-p b 3)
                                     (logior 2 (ash #xE 58) (ash (%nvka-reg x) 14) (ash (%nvka-reg a) 20) (ash (%nvka-bits b) 26) k)
                                     (logior (%nvka-form 3 #x1A x a b) k))))
              (:shl (%nvka-form 3 #x18 x a b))
              (:shr (%nvka-form 3 #x16 x a b))
              (:sar (logior (%nvka-form 3 #x16 x a b) #x20))
              (:f2i (logior (%nvka-form 4 5 x nil a) #x80 (ash 2 20) (ash 2 23) (ash 3 49) (if aa #x40 0) (if na #x100 0)))     ; toward zero
              (:i2f (logior (%nvka-form 4 6 x nil a) #x200 (ash 2 20) (ash 2 23)))
              (:floor (logior (%nvka-form 4 4 x nil a) #x80 (ash 2 20) (ash 2 23) (ash 1 49) (if aa #x40 0) (if na #x100 0)))
              (:round (logior (%nvka-form 4 4 x nil a) #x80 (ash 2 20) (ash 2 23) (if aa #x40 0) (if na #x100 0)))      ; half to even
              (:from-half (logior (%nvka-form 4 4 x nil a) (ash 2 20) (ash 1 23)))
              (:to-half (logior (%nvka-form 4 4 x nil a) (ash 1 20) (ash 2 23) (if aa #x40 0) (if na #x100 0)))
              (:bfe (%nvka-form 3 #x1C x a b)) (:bfs (logior (%nvka-form 3 #x1C x a b) #x20))       ; dst src (first bit, 256 * how many)
              (:keep (logior 5 (ash #x32 58) (ash 4 5) (ash (%nvka-reg x) 14) (ash (%nvka-reg y) 20) (ash (logand z #xFFFFFF) 26) (ash 1 56)))
              (:kept (logior 5 (ash #x30 58) (ash 4 5) (ash (%nvka-reg x) 14) (ash (%nvka-reg y) 20) (ash (logand z #xFFFFFF) 26) (ash 1 56)))
              (:barrier (logior 4 (ash #x14 58) (ash 63 14) (ash 3 46) (ash 7 49) (ash 7 53)))   ; number 0, all threads; its result is no register's, or it is $r0's
              (:membar (logior 5 (ash #x38 58) (ash (or x 0) 5)))                                    ; 0: for the group, 1: the card
              (:sreg (logior 4 (ash #xB 58) (ash (%nvka-reg x) 14) (ash y 26)))
              (:in (logior 6 (ash 1 58) (ash (- z 1) 5) (ash (%nvka-reg x) 14) (ash 63 20) (ash 63 26) (ash y 32)))          ; dst address count
              (:out (logior 6 (ash 2 58) (ash (- z 1) 5) (ash 63 20) (ash (%nvka-reg y) 26) (ash x 32) (ash 63 49)))         ; address src count
              (:interp (logior (ash #x30 58) (ash (if z 1 0) 6) (ash (%nvka-reg x) 14) (ash 63 20)                           ; dst address w
                               (ash (if z (%nvka-reg z) 63) 26) (ash 63 49) (ash y 32)))
              (:flat (logior (ash #x30 58) (ash 2 6) (ash (%nvka-reg x) 14) (ash 63 20) (ash 63 26) (ash 63 49) (ash y 32)))
              (:tex (logior 6 (ash #x20 58) (ash 2 7) (ash (%nvka-reg x) 14) (ash (%nvka-reg y) 20) (ash 63 26)              ; dst coordinates unit
                            (ash z 32) (ash 15 46) (ash 2 51)))
              (:texl (logior 6 (ash #x20 58) (ash 2 7) (ash (%nvka-reg x) 14) (ash (%nvka-reg y) 20) (ash (%nvka-reg u) 26)  ; ... and a level
                             (ash z 32) (ash 15 46) (ash 2 51) (ash 3 57)))
              (:texwait (logior 6 (ash #x3C 58) #x1E0))
              (:load (logior 5 (ash #x20 58) (ash (ecase u ((nil 1) 4) (2 5) (4 6)) 5) (ash (%nvka-reg x) 14) (ash (%nvka-reg y) 20)
                             (ash (logand z #xFFFFFFFF) 26) (ash 1 58)))                                                          ; dst address-pair offset words
              (:store (logior 5 (ash #x24 58) (ash (ecase u ((nil 1) 4) (2 5) (4 6)) 5) (ash (%nvka-reg x) 14) (ash (%nvka-reg y) 20)
                              (ash (logand z #xFFFFFFFF) 26) (ash 1 58)))
              (:bra (logior (jump #x10) #x1E0)) (:ssy (jump #x18)) (:pbk (jump #x1A))
              (:join (logior 4 (ash #x10 58) #x1E0 #x10)) (:brk (logior 7 (ash #x2A 58) #x1E0))
              (:kill (logior 7 (ash #x26 58) #x1E0))
              (:exit (logior 7 (ash #x20 58) #x1E0))
              (:nop (logior 4 (ash #x10 58) #x1E0)))))))))

;;; What an instruction reads and writes, for the holding back.  A register is its number, a predicate 64 + its own
(defvar *nvka-tests* 64 "The number of the first predicate, after the registers'.")
(defun %nvka-uses (op args)
  "The registers OP writes, and those it reads."
  (let ((w nil) (r nil))
    (labels ((reads (x &optional (n 1))
               (let ((x (%nvka-mods x)))
                 (cond ((integerp x) (dotimes (i n) (push (+ x i) r)))
                       ((and (consp x) (eq (car x) :p)) (push (+ *nvka-tests* (second x)) r)))))
             (writes (x &optional (n 1))
               (cond ((integerp x) (dotimes (i n) (push (+ x i) w)))
                     ((and (consp x) (eq (car x) :p)) (push (+ *nvka-tests* (second x)) w)))))
      (case op
        (:in (writes (first args) (third args)))
        (:out (reads (second args) (third args)))
        (:interp (writes (first args)) (when (third args) (reads (third args))))
        ((:flat :sreg) (writes (first args)))
        ((:tex :texl) (writes (first args) 4) (reads (second args) 2) (when (fourth args) (reads (fourth args))))
        (:load (writes (first args) (or (fourth args) 1)) (reads (second args) 2))
        (:store (reads (first args) (or (fourth args) 1)) (reads (second args) 2))
        (:keep (reads (first args)) (reads (second args)))
        ((:bra :ssy :pbk :join :brk :kill :nop :texwait :barrier :membar))
        (:exit (dotimes (i 64) (push i r)))                 ; the last values are the shader's result
        (t (when args (writes (first args)) (dolist (a (rest args)) (reads a)))))
      (values w r))))

(defun %nvka-latency (op)
  (case op ((:interp :flat :imul) 15) ((:in :load :kept :sreg) 24) ((:tex :texl) 17) ((:fcmp :icmp :iaddc) 13) ((:rcp :rsq :sin :cos :exp2 :log2) 17) (t 9)))

;;; Units that take a new instruction only so often, whichever thread's: two integer products four cycles apart, two
;;; loads or two stores of one memory, two of the special functions; a store waits for the loads of its memory, a load
;;; for the stores (nouveau's SchedDataCalculator).  Without it a product came out wrong when many threads were about.
(defun %nvka-unit (op)
  "The unit OP keeps: its name, and of a memory's that of the other kind, which waits for all of OP."
  (case op ((:imul :imad) '(:product)) ((:rcp :rsq :sin :cos :exp2 :log2) '(:special))
    (:load '(:load :store)) (:store '(:store :load)) (:kept '(:kept :keep)) (:keep '(:keep :kept)) ((:tex :texl) '(:texture))))

(defvar *nvka-pairs* t "Start two instructions at once where the chip can?")

(defun %nvka-class (op)
  "The kind of OP, for what may start with what."
  (case op
    ((:mov :fadd :fmul :fma :fsat :fadd-sat :fmul-sat :fma-sat) :quick) ((:iadd :iaddx :and :or :xor :fmin :fmax :sel) :plain) ((:fcmp :icmp) :compare)
    ((:shl :shr :sar :bfe :bfs :imul :imad :f2i :i2f :floor :round :from-half :to-half :range-sin :range-exp
      :rcp :rsq :sin :cos :exp2 :log2 :interp :flat) :slow)))

;;; Measured on a GTX 660, sixteen kinds after one another, instructions a clock of a processor with and without the
;;; pairing (3.6 without): a float sum or a move second gives 4.5 to 5.6 after anything; a comparison second 4 after
;;; those; a whole-number sum, logic, a minimum or a choice second LOSES, 2.3; two of the slow units' likewise, 0.6 for 1.
;;; The order matters, which nouveau's canDualIssue does not say.
(defun %nvka-pair-p (op args w r op2 args2 w2 r2)
  "May OP2 start with OP, the one before it?  W and R are what each writes and reads."
  (let ((one (%nvka-class op)) (two (%nvka-class op2)))
    (and one two
         (not (intersection w w2)) (not (intersection w r2)) (not (intersection r w2))
         (ecase two (:quick t) (:compare (or (eq one :quick) (member op '(:imul :imad :f2i :i2f :rcp :rsq))))
           (:plain (eq one :slow)) (:slow (not (eq one :slow))))
         ;; one sixteen bytes of constants for both (envytools)
         (flet ((constant (args) (loop for a in args for x = (%nvka-mods a) when (and (consp x) (eq (car x) :c)) return (list (second x) (floor (third x) 16)))))
           (let ((c (constant args)) (d (constant args2))) (or (null c) (null d) (equal c d)))))))

(defun %nvka-holds (code)
  "How long each instruction of CODE is held back before the next: the byte the group's word has for it."
  (let ((ready (make-array 80 :initial-element 0)) (free nil) (now 0) (last nil) (worst 0) (issue nil) (out nil) (before nil))      ; BEFORE: the instruction one may start with
    ;; when each may start, a label meaning everything before it is done
    (dolist (i code)
      (if (symbolp i) (setq now (max now worst) before nil)
          (let* ((pred (when (eq (car i) :if) (second i))) (op (if pred (third i) (first i))) (args (if pred (cdddr i) (rest i))) (paired nil))
            (multiple-value-bind (w r) (%nvka-uses op args)
              (when pred (setq r (append (nth-value 1 (%nvka-uses :mov (list :z pred))) r)))
              (when (member op '(:bra :join :brk :ssy :pbk :barrier :membar)) (setq now (max now worst)))
              (destructuring-bind (&optional unit other) (%nvka-unit op)
                (flet ((able (at)
                         (dolist (x r) (setq at (max at (aref ready x))))
                         (dolist (x w) (setq at (max at (aref ready x))))
                         (max at (if unit (getf free unit 0) 0) (if (eq unit :texture) 0 (getf free :texture 0)))))
                  (if (and *nvka-pairs* before (= now (+ last 1)) (= last (able last)) (apply #'%nvka-pair-p (append before (list op args w r))))
                      (setq now last paired t)
                      (setq now (able now))))
                (when unit (setf (getf free unit) (max (getf free unit 0) (+ now (if (eq unit :texture) 18 4)))))
                (when other (setf (getf free other) (max (getf free other 0) (+ now (%nvka-latency op))))))
              (push (list op now) issue)
              (let ((done (+ now (%nvka-latency op))))
                (dolist (x w) (setf (aref ready x) done))
                (setq worst (max worst done)))
              (setq before (if (or paired pred) nil (list op args w r))))
            (setq last now now (+ now 1)))))
    (setq last nil)
    (loop for (this next) on (reverse issue)
          for hold = (max 0 (min 32 (if next (- (second next) (second this)) 16)))
          do (push (case (first this) (:texwait #xC2) (:join 0)
                     (t (if (zerop hold) #x04 (logior (if (eq last :out) #x40 #x20) (- hold 1)))))
                   out)
             (setq last (first this)))
    (nreverse out)))

(defun nvk-asm (code)
  "The program CODE: a vector of 32-bit words, a timing word before each seven instructions."
  (let ((labels nil) (n 0) (words nil) (holds (%nvka-holds code)) (ops nil))
    (dolist (i code) (if (symbolp i) (push (cons i (* 8 (+ n 1 (floor n 7)))) labels) (progn (push i ops) (incf n))))
    (setq ops (nreverse ops))
    (loop repeat (mod (- n) 7) do (setq ops (append ops '((:nop))) holds (append holds '(#x20))))
    (loop for i in ops for k from 0
          do (when (zerop (mod k 7))
               (push (logior 7 (ash 2 60) (loop for h in (nthcdr k holds) repeat 7 for s from 4 by 8 sum (ash h s))) words))
             (let* ((pred (when (eq (car i) :if) (second i))) (op (if pred (third i) (first i))) (args (if pred (cdddr i) (rest i))))
               (push (logior (%nvka-one op args (* 8 (+ k 1 (floor k 7))) labels) (ash (if pred (%nvka-pred pred) 7) 10)) words)))
    (let ((v (make-array (* 2 (length words)))))
      (loop for w in (nreverse words) for i from 0 by 2
            do (setf (svref v i) (logand w #xFFFFFFFF) (svref v (+ i 1)) (logand (ash w -32) #xFFFFFFFF)))
      v)))
