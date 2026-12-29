;;;; palm-payload.lisp OUT [--dir DIR]... [--feature F]... [--pre FILE]... [--extra FILE]... SYSTEM... -- a boot
;;;; payload ("MDPL", vessel kernel/iphone/iphone-payload.lisp) of ASDF SYSTEMs' sources, for a
;;;; Palm core save: what the saved core is to hold, loaded once on the big machine and, with the
;;;; native tier (MODUS_ARM32_JIT=1), translated there -- so the device starts with it native.
;;;;
;;;;   sbcl --script tools/palm/palm-payload.lisp payload.bin --dir ~/modus-lisp/natrium \
;;;;        --feature modus-limb26 --feature natrium-single-thread natrium/secp256k1
;;;;   modus scripts/arm32-core.py palm-desk.bin palm-desk-core.bin --board palmte2 --mb 48 \
;;;;        --qemu-arg -device --qemu-arg loader,file=payload.bin,addr=0x0,force-raw=on
;;;;
;;;; The systems' files in load order, as ASDF walks them with modus's features (:MODUS
;;;; :MODUS-MUL-SPLIT and each --feature), dependencies first; ASDF finds them under each --dir.
;;;; Around them: a first entry pushes the --features (an .asd's own PUSHNEW does not run here)
;;;; and notes the packages there are; a last one translates every function of every package the
;;;; files made ((COMPILE name): the native tier at once, not at a first call after the save) -- after
;;;; each file, so that the bytecode of what is native goes as it comes (the heap of the saving machine),
;;;; then JIT-PRUNE drops the bytecode and tables of what is native, and it says how much.
;;;; Last, what stays interpreted has its bytecode moved out of the heap to the native area's
;;;; top (modus jit-arm32-native %JIT-PAGE-OUT-BYTECODE), which palm-pack.lisp makes paged code.
;;;; --pre FILEs come before the systems (what a library looks for as it loads: natrium's entropy
;;;; source, CL-USER::%MODUS-HARDWARE-ENTROPY), --extra FILEs after them, as they are.  (:NATRIUM-SINGLE-THREAD: the Palm has one
;;;; thread, and natrium's pool lock would name SB-THREAD, which installs modus's whole SBCL
;;;; shim surface into the core.)

(require :asdf)

(defun octets-of (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))

(let* ((args (cdr sb-ext:*posix-argv*)) (out (pop args))
       (dirs '()) (features '()) (pres '()) (extras '()) (systems '()))
  (loop while args
        do (let ((a (pop args)))
             (cond ((string= a "--dir") (push (pop args) dirs))
                   ((string= a "--feature") (push (intern (string-upcase (pop args)) :keyword) features))
                   ((string= a "--pre") (push (pop args) pres))
                   ((string= a "--extra") (push (pop args) extras))
                   (t (push a systems)))))
  (setq dirs (nreverse dirs) features (nreverse features) pres (nreverse pres) extras (nreverse extras)
        systems (nreverse systems))
  (asdf:initialize-source-registry
   `(:source-registry ,@(mapcar (lambda (d) `(:tree ,(truename d))) dirs) :ignore-inherited-configuration))
  (let* ((feat (append (list :modus :modus-mul-split :common-lisp :ansi-cl) features))
         (seen '()) (files '()))
    (labels ((ok (e) (let ((*features* feat)) (or (null e) (asdf::featurep e))))
             (walk-c (c)
               (when (ok (asdf::component-if-feature c))
                 (typecase c
                   (asdf:cl-source-file (push (asdf:component-pathname c) files))
                   (asdf:module (mapc #'walk-c (asdf:component-children c))))))
             (walk (name)
               (let ((s (asdf:find-system name)))
                 (unless (member s seen)
                   (push s seen)
                   (dolist (d (asdf:system-depends-on s)) (when (stringp d) (walk d)))
                   (mapc #'walk-c (asdf:component-children s))))))
      (mapc #'walk systems))
    (setq files (nreverse files))
    (let* ((pre (format nil "(in-package :cl-user)~%~{(pushnew ~S *features*)~%~}~
                             (defvar cl-user::*payload-packages* (list-all-packages))~%~
                             (defvar cl-user::*payload-t0* (get-internal-real-time))~%~
(defvar cl-user::*payload-done* (make-hash-table :test 'eq))
(defvar cl-user::*payload-n* 0) (defvar cl-user::*payload-bad* 0)
(defun cl-user::%payload-step ()
  \"Every function the payload's packages hold that is not yet compiled, compiled; then JIT-PRUNE:
what is native drops its bytecode now, so that the heap holds one system's bytecode, not all of them.\"
  ;; a function asked for before it is compiled is one object from then on, which modus keeps, with its
  ;; name (*FN-OBJECTS*): what only this asked for is given back, 700 of them, 90 KB of the core
  (let* ((v (find-symbol \"*FN-OBJECTS*\" \"MODUS.MVM\")) (forget (find-symbol \"%FN-OBJECT-FORGET\" \"MODUS.MVM\"))
         (known (and v forget (boundp v) (fboundp forget))) (had (make-hash-table :test 'equal)) (new '()) (seen '()))
    (when (and known (symbol-value v)) (maphash (lambda (k p) (setf (gethash k had) p)) (symbol-value v)))
    (dolist (p (set-difference (list-all-packages) cl-user::*payload-packages*))
      (do-symbols (s p)
        (when (and (eq (symbol-package s) p) (fboundp s) (not (macro-function s))
                   (not (special-operator-p s)) (not (eq (gethash s cl-user::*payload-done*) (fdefinition s))))
          (if (ignore-errors (compile s) t) (incf cl-user::*payload-n*) (incf cl-user::*payload-bad*))
          (push s new))))
    (when (and known (symbol-value v))
      (maphash (lambda (k p) (declare (ignore p)) (unless (gethash k had) (push k seen))) (symbol-value v))
      (dolist (k seen) (funcall forget k)))
    (format t \"  ~~D compiled, ~~D objects given back~~%\" (length new) (length seen))
    (dolist (s new) (setf (gethash s cl-user::*payload-done*) (fdefinition s))))
  (let ((p (find-symbol \"JIT-PRUNE\" \"MODUS.MVM\")))
    (when (and p (fboundp p)) (funcall p)))
  ;; the native tier's code end after this file: the differences are each file's native code
  (let ((np (find-symbol \"*NARM-PTR*\" \"MODUS.MVM\")))
    (when (and np (boundp np) (integerp (symbol-value np)))
      (format t \"  native code to #x~~X~~%\" (symbol-value np)))))
(compile 'cl-user::%payload-step)~%" features))
           (post (format nil "(in-package :cl-user)~%~
(let ((t1 (get-internal-real-time)))
  (format t \"~~&payload: loaded in ~~,1F s~~%\"
          (/ (- t1 *payload-t0*) internal-time-units-per-second))
  (%payload-step)
  (format t \"payload: ~~D functions compiled (~~D refused), the last step ~~,1F s~~%\"
          *payload-n* *payload-bad* (/ (- (get-internal-real-time) t1) internal-time-units-per-second))
  (setq *payload-done* nil *payload-packages* nil)
  (let ((p (find-symbol \"%JIT-PAGE-OUT-BYTECODE\" \"MODUS.MVM\")))
    (when (and p (fboundp p)) (format t \"payload: bytecode paged out ~~S~~%\" (funcall p)))))~%"))
           ;; after each file: its functions compiled and their bytecode pruned (CL-USER::%PAYLOAD-STEP)
           (step (cons "payload-step.lisp" (sb-ext:string-to-octets "(cl-user::%payload-step)" :external-format :utf-8)))
           (entries (append (list (cons "payload-pre.lisp" (sb-ext:string-to-octets pre :external-format :utf-8)))
                            (mapcar (lambda (x) (cons (file-namestring x) (octets-of x))) pres)
                            (mapcan (lambda (p) (list (cons (format nil "~A/~A" (car (last (pathname-directory p)))
                                                                    (file-namestring p))
                                                            (octets-of p))
                                                      step))
                                    files)
                            (mapcar (lambda (x) (cons (file-namestring x) (octets-of x))) extras)
                            (list (cons "payload-post.lisp" (sb-ext:string-to-octets post :external-format :utf-8))))))
      (with-open-file (o out :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
        (flet ((u32 (x) (dotimes (k 4) (write-byte (ldb (byte 8 (* 8 k)) x) o)))
               (padded (v) (write-sequence v o) (dotimes (k (mod (- (length v)) 4)) (write-byte 0 o))))
          (write-sequence (map 'vector #'char-code "MDPL") o)
          (u32 (length entries))
          (dolist (e entries)
            (let ((name (sb-ext:string-to-octets (car e) :external-format :utf-8)))
              (u32 (length name)) (padded name) (u32 (length (cdr e))) (padded (cdr e))))
          (format t "~A: ~D entries, ~D bytes (~{~A~^ ~})~%" out (length entries) (file-position o) systems))))))
