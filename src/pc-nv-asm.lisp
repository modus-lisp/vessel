;;;; pc-nv-asm.lisp -- an assembler for the shader processors of NVIDIA cards from Turing on (RTX 20, 30 and 40).
;;;; It takes the programs pc-kepler-asm.lisp takes, so that the shader compiler (pc-kepler-shader.lisp) serves both.
;;;; The encodings are those of Mesa's NAK (src/nouveau/compiler/nak/sm70_encode.rs), the times NVIDIA's own, which
;;;; NAK has for Ampere and Ada (sm80_instr_latencies.rs).
;;;;
;;;; An instruction is 128 bits.  Some take a time known beforehand, and the instruction says how long to hold the
;;;; next one back; the others raise one of six flags when they have written, or read, their registers, and an
;;;; instruction names the flags it waits for.  NVT-ASM works both out from what each reads and writes.
;;;; There is no unit for cutting bits out of a word, nor one that multiplies by W while interpolating: those become
;;;; two instructions.  A loop is a flag its threads meet at again (BSSY, BSYNC), not a stack.

(in-package :cl-user)

(defvar *nvt-handles* '(1 . 0) "The constant buffer, and where in it, of the textures' handles, a word each.")

(defun %nvt-reg (x) (cond ((eq x :z) 255) ((and (integerp x) (<= 0 x 253)) x) (t (error "nvt-asm: ~S is no register" x))))

(defun %nvt-expand (code)
  "CODE in this chip's own instructions, each (PREDICATE OP . OPERANDS), and labels."
  (let ((out nil) (loops nil) (depth 0))
    (flet ((immediate (x) (if (and (consp x) (eq (car x) :i)) (second x) (error "nvt-asm: how many bits must be a constant, not ~S" x))))
      (dolist (i code)
        (if (symbolp i)
            (progn (push i out)
                   (let ((l (assoc i loops)))
                     (when l (setq loops (remove l loops)) (decf depth) (push (list nil :meet (cdr l)) out))))
            (let* ((pred (when (eq (car i) :if) (second i))) (op (if pred (third i) (first i))) (args (if pred (cdddr i) (rest i))))
              (labels ((is (op &rest args) (push (list* pred op args) out)))
                (destructuring-bind (&optional x y z u) args
                  (declare (ignorable u))
                  (case op
                    ((:bfe :bfs)
                     (let* ((there (and (consp z) (eq (car z) :i))) (from (if there (logand (second z) 255) 0)) (n (if there (ash (second z) -8) (immediate u))) (signed (eq op :bfs)))
                       (cond ((not there) (is :shr-5 x y z) (is (if signed :widen-signed :widen) x x (list :i n)))
                             ((>= (+ from n) 32) (is (if signed :sar :shr) x y (list :i from)))
                             (t (unless (zerop from) (is :shr x y (list :i from)))
                                (is (if signed :widen-signed :widen) x (if (zerop from) y x) (list :i n))))))
                    (:range-sin (is :fmul x y 0.15915494))        ; the sine is of whole turns
                    (:range-exp (if (consp y) (is :fadd x y :z) (unless (eql x y) (is :mov x y))))
                    (:interp (when (eql x z) (error "nvt-asm: W is overwritten before it is used")) (is :interp x y) (when z (is :fmul x x z)))
                    (:pbk (push (cons x depth) loops) (is :part depth x) (incf depth))
                    (:brk (is :bra (car (first loops))))
                    (:texwait)
                    ((:barrier :membar) (apply #'is op args) (is :nop))
                    ((:ssy :join) (error "nvt-asm: no ~S here" op))
                    (t (apply #'is op args)))))))))
    (nreverse out)))

(defun %nvt-form (unit x a b &optional (c nil cp))
  "The common form: a result, a register, then a register, a constant or a number, then a register; or the last two
   the other way round.  A sign and an absolute value beside each."
  (let ((w (logior unit (ash (if x (%nvt-reg x) 0) 16))))
    (labels ((put (at v) (setq w (logior w (ash v at))))
             (plain (x) (nth-value 0 (%nvka-mods x)))
             (reg-p (x) (let ((x (plain x))) (or (integerp x) (eq x :z))))
             (reg (x at abs-at neg-at)
               (multiple-value-bind (r neg abs) (%nvka-mods x)
                 (put at (%nvt-reg r)) (when abs (put abs-at 1)) (when neg (put neg-at 1))))
             (wide (x)                                      ; what stands in bits 32 to 63: the form if it is the second
               (multiple-value-bind (v neg abs) (%nvka-mods x)
                 (cond ((or (integerp v) (eq v :z)) (reg x 32 62 63) 1)
                       ((floatp v) (let ((v (if abs (abs v) v))) (put 32 (nvk-f32 (if neg (- v) v)))) 4)
                       ((eq (car v) :i) (let ((v (if abs (abs (second v)) (second v)))) (put 32 (logand (if neg (- v) v) #xFFFFFFFF))) 4)
                       ((eq (car v) :c) (put 38 (third v)) (put 54 (second v)) (when abs (put 62 1)) (when neg (put 63 1)) 5)
                       (t (error "nvt-asm: ~S is no operand" x))))))
      (when a (reg a 24 73 72))
      (cond ((or (not cp) (reg-p c)) (when cp (reg c 64 74 75)) (put 9 (wide b)))
            (t (reg b 64 74 75) (put 9 (ecase (wide c) (4 2) (5 3)))))
      w)))

(defun %nvt-one (op args at labels)
  "One instruction's bits, without its predicate and what it waits for."
  (destructuring-bind (&optional x y z u) args
    (let ((free (logior (ash 7 87) (ash 1 90))))             ; a predicate asked for: never
      (flet ((form (unit &rest operands) (apply #'%nvt-form unit operands))
             (jump (from size) (ash (ldb (byte size 0) (ash (- (or (cdr (assoc x labels)) (error "nvt-asm: no label ~S" x)) at 16) -2)) from))
             (test (p) (ash (%nvka-pred p) 87))
             (size (n) (ash (ecase n ((nil 1) 4) (2 5) (4 6)) 73))
             (rounded (how from to) (logior (ash how 78) (ash to 75) (ash from 84)))
             (offset (n) (ash (logand n #xFFFFFF) 40)))
        (ecase op
          (:fadd (if (or (integerp (%nvka-mods z)) (eq (%nvka-mods z) :z)) (form #x21 x y z) (form #x21 x y :z z)))
          (:fsat (logior (form #x21 x y :z) (ash 1 77)))
          ((:fadd-sat :fmul-sat :fma-sat) (logior (%nvt-one (ecase op (:fadd-sat :fadd) (:fmul-sat :fmul) (:fma-sat :fma)) args at labels) (ash 1 77)))
          (:fmul (logior (form #x20 x y z :z) (ash 4 84)))
          (:fma (form #x23 x y z u))
          (:fmin (logior (form 9 x y z) (test :t)))
          (:fmax (logior (form 9 x y z) free))
          ((:cos :sin :exp2 :log2 :rcp :rsq) (logior (form #x108 x nil y) (ash (position op '(:cos :sin :exp2 :log2 :rcp :rsq)) 74)))
          (:fcmp (logior (form #xB nil y z) (ash (second x) 81) (ash 7 84) (test :t) (ash (cdr (assoc u *nvka-compare*)) 76)))
          (:icmp (logior (form #xC nil y z) (ash 7 68) (ash 1 73) (ash (second x) 81) (ash 7 84) (test :t) (ash (cdr (assoc u *nvka-icompare*)) 76)))
          (:sel (logior (form 7 x y z) (test u)))
          (:mov (logior (form 2 x nil y) (ash 15 72)))
          (:iadd (logior (form #x10 x y z :z) free (ash #x3F 81) (ash 15 77)))
          (:iaddc (logior (form #x10 x y z :z) free (ash #x3E 81) (ash 15 77)))                    ; the carry in the seventh predicate
          (:iaddx (logior (form #x10 x y z :z) (ash 6 87) (ash 1 74) (ash #x3F 81) (ash 15 77)))   ; and added
          (:imul (logior (form #x24 x y z :z) (ash 1 73) (ash 7 81)))
          (:imad (logior (form #x24 x y z u) (ash 1 73) (ash 7 81)))
          (:byte-products (logior (form #x26 x y z u) (ash 3 73)))
          ((:and :or :xor) (logior (form #x12 x y z :z) free (ash (ecase op (:and #xC0) (:or #xFC) (:xor #x3C)) 72) (ash 7 81)))
          (:shl (logior (form #x19 x y z :z) (ash 3 73)))
          (:shr-5 (logior (%nvt-one :shr args at labels) (ash 1 75)))                               ; by the low five bits of a number
          ((:shr :sar) (logior (form #x19 x :z z y) (ash (if (eq op :shr) 3 2) 73) (ash 1 76) (ash 1 80)))
          (:widen (form #x1A x y z)) (:widen-signed (logior (form #x1A x y z) (ash 1 73)))
          (:f2i (logior (form #x105 x nil y) (ash 1 72) (rounded 3 2 2)))
          (:i2f (logior (form #x106 x nil y) (ash 1 74) (rounded 0 2 2)))
          (:floor (logior (form #x107 x nil y) (rounded 1 2 2)))
          (:round (logior (form #x107 x nil y) (rounded 0 2 2)))
          (:from-half (logior (form #x104 x nil y) (rounded 0 1 2)))
          (:to-half (logior (form #x104 x nil y) (rounded 0 2 1)))
          (:sreg (logior #x919 (ash (%nvt-reg x) 16) (ash y 72)))
          (:load (logior #x981 (ash (%nvt-reg x) 16) (ash (%nvt-reg y) 24) (ash 63 32) (offset z) (ash 1 72) (size u) (ash 7 81) (ash 1 84)
                         (ash (if (eq y :z) 0 1) 90) (ash 1 91)))                                   ; through the processor's own cache: 7 at bit 77 would go past it, to see what other groups write meanwhile
          (:store (logior #x986 (ash (%nvt-reg y) 24) (ash (%nvt-reg x) 32) (offset z) (ash 63 64) (ash 1 72) (size u) (ash 1 84)
                          (ash (if (eq y :z) 0 1) 90) (ash 1 91)))
          (:kept (logior #x984 (ash (%nvt-reg x) 16) (ash (%nvt-reg y) 24) (ash 63 32) (offset z) (size 1) (ash 1 91)))
          (:keep (logior #x988 (ash (%nvt-reg y) 24) (ash (%nvt-reg x) 32) (offset z) (ash 63 64) (size 1) (ash 1 91)))
          (:barrier #xB1D)
          (:membar (logior #x992 (ash (ecase x ((nil 0) 0) (1 2)) 76)))
          (:in (logior #x321 (ash (%nvt-reg x) 16) (ash 255 24) (ash 255 32) (ash y 40) (ash (- z 1) 74)))                    ; dst address count
          (:out (logior #x322 (ash 255 24) (ash (%nvt-reg y) 32) (ash x 40) (ash 255 64) (ash (- z 1) 74)))                   ; address src count
          (:interp (logior #x326 (ash (%nvt-reg x) 16) (ash 255 32) (ash (ash y -2) 64) (ash 7 81)))
          (:flat (logior #x326 (ash (%nvt-reg x) 16) (ash 255 32) (ash (ash y -2) 64) (ash 1 78) (ash 7 81)))
          ((:tex :texl)                                                                                                       ; dst coordinates unit [level]
           (logior #xB60 (ash (%nvt-reg x) 16) (ash (%nvt-reg y) 24) (ash (if u (%nvt-reg u) 255) 32) (ash (+ z (ash (cdr *nvt-handles*) -2)) 40)
                   (ash (car *nvt-handles*) 54) (ash 1 61) (ash (+ x 2) 64) (ash 15 72) (ash 7 81) (ash 1 84) (ash (if u 3 0) 87)))
          (:part (logior #x945 (ash x 16) (let ((x y)) (ash (ldb (byte 30 0) (ash (- (cdr (assoc x labels)) at 16) -2)) 34)) (test :t)))
          (:meet (logior #x941 (ash x 16) (test :t)))
          (:bra (logior #x947 (jump 34 48) (test :t)))
          (:kill (logior #x95B (test :t)))
          (:exit (logior #x94D (test :t)))
          (:nop #x918))))))

;;; ------------------------------------------------------------------
;;; When each may start

(defun %nvt-class (op)
  "How OP's time is known: :WHOLE and :FLOAT take a fixed one, the units' names are those that raise flags, NIL has no result."
  (case op
    ((:fadd :fmul :fma :fsat :fadd-sat :fmul-sat :fma-sat :imul :imad :byte-products) :float)
    ((:mov :iadd :iaddc :iaddx :and :or :xor :shl :shr :shr-5 :sar :widen :widen-signed :fmin :fmax :sel :fcmp :icmp) :whole)
    ((:part :meet :bra :exit :nop :kill :barrier :membar) nil)
    (t :flag)))

(defun %nvt-uses (op args)
  "The registers OP writes, and those it reads; predicates from 256 on."
  (case op
    (:interp (values (list (first args)) nil))
    ((:part :meet) (values nil nil))
    (t (multiple-value-bind (w r) (%nvka-uses op args)
         (values (if (eq op :iaddc) (cons 262 w) w) (if (eq op :iaddx) (cons 262 r) r))))))      ; the carry: the seventh predicate

(defun %nvt-times (code)
  "For each instruction of CODE (%NVT-EXPAND's) the bits saying what it waits for, what it raises and how long the next
   one is held back."
  (let* ((*nvka-tests* 256) (n (length code)) (items (make-array n)) (sets (make-array 264 :initial-element nil)) (looped (find-if (lambda (i) (and (consp i) (eq (second i) :part))) code))
         (made (make-array 264 :initial-element nil))        ; by register: (when . class) of the last instruction of a known time that wrote it
         (writing (make-array 264 :initial-element nil))     ; the flag that says it is written
         (reading (make-array 264 :initial-element nil))     ; those that say it has been read
         (flags (make-array 6 :initial-element nil)) (now 0) (last nil) (worst 0) (out nil))      ; FLAGS: when each was asked for
    (loop for i in code for k from 0
          do (setf (svref items k)
                   (when (consp i)
                     (destructuring-bind (pred op . args) i
                       (multiple-value-bind (w r) (%nvt-uses op args)
                         (dolist (x w) (setf (svref sets x) k))
                         (list op w r (when pred (nth-value 1 (%nvka-uses :mov (list :z pred))))))))))
    (flet ((finish (hold) (when last (setf (car out) (logior (car out) (ash (max 1 (min 15 hold)) 105))))))
      (loop
        for k from 0 below n for item = (svref items k)
        do (if (null item) (setq now (max now worst))
               (destructuring-bind (op w r guard) item
                 (let* ((class (%nvt-class op)) (waits nil) (bits 0) (all (member op '(:part :meet :bra :barrier :membar))))
                   (flet ((wait (f) (when f (pushnew f waits)))
                          (from (x lat) (let ((m (svref made x))) (when m (setq now (max now (+ (car m) (funcall lat (cdr m)))))))))
                     (dolist (x guard) (wait (svref writing x)) (from x (lambda (c) (declare (ignore c)) 13)))
                     (dolist (x r)
                       (wait (svref writing x))
                       (from x (if (eq class :flag) (lambda (c) (declare (ignore c)) 5) (lambda (c) (if (eq c class) 4 5)))))
                     (dolist (x w)
                       (wait (svref writing x)) (dolist (f (svref reading x)) (wait f))
                       (when (eq class :flag) (from x (lambda (c) (declare (ignore c)) 5))))
                     (when all
                       (setq now (max now worst)) (dotimes (f 6) (when (svref flags f) (wait f))))
                     (labels ((free (f)                     ; F has been waited for
                                (setf (svref flags f) nil)
                                (dotimes (x 264) (when (eql (svref writing x) f) (setf (svref writing x) nil))
                                  (when (svref reading x) (setf (svref reading x) (remove f (svref reading x))))))
                              (flag ()
                                (or (position nil flags)
                                    (let ((f (position (reduce #'min flags) flags))) (setq now (max now (+ 2 (svref flags f)))) (pushnew f waits) (free f) f))))
                       (dolist (f waits) (setq now (max now (+ 2 (svref flags f)))))
                       (mapc #'free waits)
                       (let ((put (if (and (eq class :flag) w) (flag) nil)) (taken nil))
                         (when put (setf (svref flags put) now))
                         (when (and (eq class :flag) (some (lambda (x) (and (svref sets x) (or looped (> (svref sets x) k)))) r))
                           (setq taken (flag)) (setf (svref flags taken) now))
                         (dolist (x w)
                           (setf (svref made x) (unless (eq class :flag) (cons now class)))
                           (when put (setf (svref writing x) put)))
                         (when taken (dolist (x r) (push taken (svref reading x))))
                         (dolist (f (list put taken)) (when f (setf (svref flags f) now)))
                         (setq bits (logior (if (member op '(:barrier :meet)) (ash 1 109) 0) (ash (or put 7) 110) (ash (or taken 7) 113) (loop for f in waits sum (ash 1 (+ 116 f))))))))
                   (when (and w (not (eq class :flag))) (setq worst (max worst (+ now (if (some (lambda (x) (>= x 256)) w) 13 5)))))
                   (finish (- now (or last now)))
                   (push bits out)
                   (setq last now now (+ now (case op ((:barrier :membar) 6) (:nop 2) (t 1))))))))
      (finish 15))
    (nreverse out)))

(defun nvt-asm (code)
  "The program CODE: a vector of 32-bit words, whole groups of eight instructions."
  (let* ((code (append (%nvt-expand code) (list :nvt-end '(nil :bra :nvt-end)))) (at 0) (labels nil) (words nil) (times nil))
    (dolist (i code) (if (symbolp i) (push (cons i at) labels) (incf at 16)))
    (loop repeat (mod (- (floor at 16)) 8) do (setq code (append code '((nil :nop)))))
    (setq times (%nvt-times code) at 0)
    (dolist (i code)
      (unless (symbolp i)
        (destructuring-bind (pred op . args) i
          (push (logior (%nvt-one op args at labels) (ash (if pred (%nvka-pred pred) 7) 12) (pop times)) words))
        (incf at 16)))
    (let ((v (make-array (* 4 (length words)))))
      (loop for w in (nreverse words) for i from 0 by 4
            do (dotimes (k 4) (setf (svref v (+ i k)) (ldb (byte 32 (* 32 k)) w))))
      v)))
