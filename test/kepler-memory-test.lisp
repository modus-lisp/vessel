;;;; kepler-memory-test.lisp -- pc-kepler-memory.lisp's writes against nouveau's, on a card that is only a table of registers.
;;;;   sbcl --script test/kepler-memory-test.lisp BIOS REGISTERS WRITES     (from vessel's root)
;;;;
;;;; REGISTERS: what a card's registers held, "address value" a line, hex.  WRITES: what nouveau's fb/ramgk104.c, compiled against
;;;; stand-ins for its register functions, does with them: "-- KHZ" before each change, then H ADDRESS VALUE (a write from
;;;; outside the change), W ADDRESS VALUE, P ADDRESS MASK WANTED NANOSECONDS, D NANOSECONDS, BLOCK, UNBLOCK.  None is here: a
;;;; BIOS is its maker's.

(in-package :cl-user)
(defvar *args* (rest sb-ext:*posix-argv*))
(defvar *rom* (with-open-file (s (or (first *args*) (error "which BIOS?")) :element-type '(unsigned-byte 8))
                (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
(defvar *registers* (make-hash-table)) (defvar *said* nil) (defvar *unknown* nil)
(defvar *bad* 0) (defvar *nvg* (list :seq 0)) (defun %nv-say (&rest r) (declare (ignore r)))
(defun hex (line) (loop with at = 0 for end = (position #\Space line :start at) collect (parse-integer line :start at :end end :radix 16) while end do (setq at (+ end 1))))
(with-open-file (s (second *args*)) (loop for l = (read-line s nil) while l do (destructuring-bind (a v) (hex l) (setf (gethash a *registers*) v))))
(defun nv-r (at)
  (cond ((<= #x300000 at (+ #x300000 (length *rom*) -4)) (loop for k below 4 sum (ash (aref *rom* (+ (- at #x300000) k)) (* 8 k))))
        (t (multiple-value-bind (v known) (gethash at *registers*) (unless known (pushnew at *unknown*)) (or v 0)))))
(defun nv-w (at v) (push (list :h at v) *said*) (setf (gethash at *registers*) v))
(defun nv-mask (at clear set) (nv-w at (logior (logandc2 (nv-r at) clear) set)))
(defun %nv-wait (pred ms) (declare (ignore ms)) (funcall pred))
(defpackage :modus-int (:export #:rdtsc #:%pc-tsc-hz)) (load "src/pc-kepler-clock.lisp") (load "src/pc-kepler-falcon.lisp") (load "src/pc-kepler-memory.lisp")
(load "test/falcon-machine.lisp")

(defvar *wanted*                        ; (khz . lines) in order; the init's before
  (with-open-file (s (third *args*))
    (let ((out nil))
      (loop for l = (read-line s nil) while l
            do (cond ((string= (subseq l 0 2) "--") (push (list (subseq l 3)) out))
                     ((member (char l 0) '(#\B #\E #\a #\S)) (when (search "BLOCK" l) (push :block (cdr (first out)))))
                     ((string= l "UNBLOCK") (push :unblock (cdr (first out))))
                     ((char= (char l 0) #\D) (push (list :d (/ (parse-integer l :start 2) 1000)) (cdr (first out))))
                     ((char= (char l 0) #\P) (let ((e (position #\Space l :from-end t))) (push (append (list :p) (hex (subseq l 2 e)) (list (/ (parse-integer l :start (+ e 1)) 1000))) (cdr (first out)))))
                     (t (push (cons (if (char= (char l 0) #\H) :h :w) (hex (subseq l 2))) (cdr (first out))))))
      (mapcar (lambda (x) (cons (first x) (reverse (rest x)))) (reverse out)))))

(defun lines (plan)
  "PLAN as the lines are, and its writes done."
  (let ((i 0) (out nil) (p plan))
    (flet ((g (k) (svref p (+ i k))))
      (loop while (< i (length p))
            do (ecase (g 0)
                 (0 (push (list :w (g 1) (g 2)) out) (setf (gethash (g 1) *registers*) (g 2)) (incf i 3))
                 (1 (push (list :p (g 1) (g 2) (g 3) (g 4)) out) (incf i 5))
                 (2 (push (list :d (g 1)) out) (incf i 2))
                 (3 (push :block out) (incf i)) (4 (push :unblock out) (incf i)))))
    (reverse out)))

(defvar *bad* 0)
(defun compare (what got wanted)
  (let ((at (mismatch got wanted :test #'equalp)))
    (when at (incf *bad*))
    (format t "~A: ~D lines, ~:[the same~;~:*DIFFERENT at ~D~%   here    ~{~X ~}~%   nouveau ~{~X ~}~]~%" what (length got) at
            (and at (subseq got at (min (length got) (+ at 4)))) (and at (subseq wanted at (min (length wanted) (+ at 4)))))))

(defun carried (plan &key stuck deaf)
  "PLAN as the power processor's program carries it out, and its state at the end.  STUCK: nobody lets go of the memory;
DEAF: no register waited for ever says what is wanted."
  (let ((out nil) (time 0) (at 0) (data 0) (own (make-hash-table)) (lines 0) (state 0) (asked nil) (from 0) (words (%nvm-words plan)) (code (%nvm-code)) (gate '(#x1620 #x26F0)) (wait nil)
        (waits (remove-if-not (lambda (x) (and (consp x) (eq (first x) :p))) (lines-kept plan))) (memory (make-array 6144 :initial-element 0)))
    (setf (gethash #x1620 own) #xAAF (gethash #x26F0 own) 1)
    (replace memory (second code)) (replace memory words :start1 64)
    (labels ((settle () (when wait (push (list :d (- time from)) out)) (setq wait nil)))
      (fm-run (first code) nil
              (lambda (io) (case io (#x108 (logior (ash #x60 9) #x60)) (#x2C (incf time 100)) (#x7AC 0) (#x7A4 data) (#x7C0 (if stuck 0 lines)) (t (error "read ~X" io))))
              (lambda (io v)
                (case io
                  (#x40 (setq state v)) (#x44 nil) (#x7A0 (setq at v)) (#x7A4 (setq data v))
                  (#x7E0 (setq lines (logior lines v)) (push :block out)) (#x7E4 (setq lines (logandc2 lines v)) (push :unblock out))
                  (#x7AC (cond ((= v #x10001)
                                (setq data (if (member at gate) (gethash at own)
                                               ;; the third look sees what is waited for
                                               (progn (if (eql (car asked) at) (incf (cdr asked)) (setq asked (cons at 1)))
                                                      (let ((p (first waits)))
                                                        (unless (or deaf (= (second p) at)) (error "it waits for ~X" at))
                                                        (cond (deaf (find-if (lambda (v) (notany (lambda (x) (and (= (second x) at) (= (logand v (third x)) (fourth x)))) waits)) '(0 #xFFFFFFFF #x55555555 #xAAAAAAAA)))
                                                              ((< (cdr asked) 3) (logxor (third p) (fourth p)))
                                                              (t (push (list :p at) out) (pop waits) (setq asked nil) (fourth p))))))))
                               ((= v #x100F2) (if (member at gate) (setf (gethash at own) data) (push (list :w at data) out)))
                               (t (error "order ~X" v))))
                  (t (error "wrote ~X" io))))
              :memory memory))
    (values (reverse out) state (list (gethash #x1620 own) (gethash #x26F0 own)) time)))
(defun lines-kept (plan)
  "LINES without doing the writes."
  (let ((was (make-hash-table))) (maphash (lambda (k v) (setf (gethash k was) v)) *registers*)
    (prog1 (lines plan) (setq *registers* was))))
(defun check-carried (plan)
  (let ((wanted (loop for x in (lines-kept plan) unless (and (consp x) (eq (first x) :d)) collect (if (and (consp x) (eq (first x) :p)) (list :p (second x)) x)))
        (pauses (loop for x in (lines-kept plan) when (and (consp x) (eq (first x) :d)) sum (second x))))
    (multiple-value-bind (got state gate time) (carried plan)
      (let ((right (and (equalp got wanted) (= state 2) (equal gate '(#xAAF 1)) (>= time (* 1000 pauses)))))
        (unless right (incf *bad*))
        (format t "   on the power processor: ~:[*DIFFERENT ~S~;the same~*~], state ~X, ~D us~%" right (let ((m (mismatch got wanted :test #'equalp))) (list m gate (and m (nth m got)) (and m (nth m wanted)))) state (floor time 1000))))
    (multiple-value-bind (got state gate) (carried plan :stuck t)
      (let ((right (and (equal (last got 2) '(:block :unblock)) (= (logand state #xFF) 2) (plusp (ash state -8)) (equal gate '(#xAAF 1)) (< (length got) 6))))
        (unless right (incf *bad*)) (format t "   memory never free: ~:[*WRONG ~S~;given up, all let go~*~], state ~X~%" right (last got 4) state)))
    (multiple-value-bind (got state gate) (carried plan :deaf t)
      (let ((right (and (= (count-if (lambda (x) (or (symbolp x) (eq (first x) :w))) wanted) (length got)) (= (logand state #xFF) 2) (or (notany (lambda (x) (and (consp x) (eq (first x) :p))) wanted) (plusp (ash state -8))) (equal gate '(#xAAF 1)))))
        (unless right (incf *bad*)) (format t "   a wait without end: ~:[*WRONG~;noted, all else done~], state ~X~%" right state)))))

(nvm-ready)
(format t "~S~%" (list :parts (getf *nvm* :parts) :odd (getf *nvm* :odd) :reference (getf *nvm* :reference) :volts (getf *nvm* :volts) :level (getf *nvm* :level)
                       :ranges (mapcar (lambda (r) (list (getf r :min) (getf r :max))) (getf *nvm* :rates)) :clock (nvm-clock)))
(let ((scripts '(#x11E67C #x11E680 #x11E684 #x11E688 #x11E708 #x11E70C #x11E710 #x11E714 #x11E6A0 #x11E6A4 #x11E6A8 #x11E6AC #x11E6B0 #x11E6B4)))
  (format t "the scripts wrote ~D registers~%" (count-if (lambda (x) (member (second x) scripts)) *said*))
  (compare "init" (remove-if (lambda (x) (member (second x) scripts)) (reverse *said*)) (rest (first *wanted*))))
(loop with from = 324000
      for (name . wanted) in (rest *wanted*) for khz = (parse-integer name)
      do (setq *said* nil)
         (let ((got nil))
           (loop for (rate . to) in (nvm-steps from khz)
                 do (let ((plan (nvm-plan rate to)))
                      ;; nouveau's lines have the change before the registers set around it, which are written first
                      (check-carried plan)
                      (setq got (append got (lines plan))) (setq *said* nil)
                      (%nvm-around (nvm-rate-of 1000)) (%nvm-around (nvm-rate-of to))
                      (setq got (append got (reverse *said*)))))
           (compare (format nil "~D to ~D kHz" from khz) got wanted)
           (format t "   the registers say ~D kHz~%" (nvm-clock)) (setq from khz)))
(when *unknown* (format t "read but not among the registers:~{ ~X~}~%" *unknown*))
(format t "~:[~D WRONG~;ok~]~%" (zerop *bad*) *bad*)
(sb-ext:exit :code (min *bad* 1))
