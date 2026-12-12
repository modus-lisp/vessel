;;;; palm-payload.lisp OUT [--dir DIR]... [--feature F]... [--extra FILE]... SYSTEM... -- a boot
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
;;;; files made ((COMPILE name): the native tier at once, not at a first call after the save),
;;;; then JIT-PRUNE drops the bytecode and tables of what is native, and it says how much.
;;;; Last, what stays interpreted has its bytecode moved out of the heap to the native area's
;;;; top (modus jit-arm32-native %JIT-PAGE-OUT-BYTECODE), which palm-pack.lisp makes paged code.
;;;; --extra FILEs follow the systems, as they are.  (:NATRIUM-SINGLE-THREAD: the Palm has one
;;;; thread, and natrium's pool lock would name SB-THREAD, which installs modus's whole SBCL
;;;; shim surface into the core.)

(require :asdf)

(defun octets-of (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))

(let* ((args (cdr sb-ext:*posix-argv*)) (out (pop args))
       (dirs '()) (features '()) (extras '()) (systems '()))
  (loop while args
        do (let ((a (pop args)))
             (cond ((string= a "--dir") (push (pop args) dirs))
                   ((string= a "--feature") (push (intern (string-upcase (pop args)) :keyword) features))
                   ((string= a "--extra") (push (pop args) extras))
                   (t (push a systems)))))
  (setq dirs (nreverse dirs) features (nreverse features) extras (nreverse extras) systems (nreverse systems))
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
                             (defvar cl-user::*payload-t0* (get-internal-real-time))~%" features))
           (post (format nil "(in-package :cl-user)~%~
(let ((n 0) (bad 0) (t1 (get-internal-real-time)))
  (format t \"~~&payload: loaded in ~~,1F s~~%\"
          (/ (- t1 *payload-t0*) internal-time-units-per-second))
  (dolist (p (set-difference (list-all-packages) *payload-packages*))
    (do-symbols (s p)
      (when (and (eq (symbol-package s) p) (fboundp s) (not (macro-function s))
                 (not (special-operator-p s)))
        (if (ignore-errors (compile s) t) (incf n) (incf bad)))))
  (format t \"payload: ~~D functions compiled (~~D refused) in ~~,1F s~~%\" n bad
          (/ (- (get-internal-real-time) t1) internal-time-units-per-second))
  (let ((p (find-symbol \"JIT-PRUNE\" \"MODUS.MVM\")))
    (when (and p (fboundp p)) (format t \"payload: pruned ~~S~~%\" (funcall p))))
  (let ((p (find-symbol \"%JIT-PAGE-OUT-BYTECODE\" \"MODUS.MVM\")))
    (when (and p (fboundp p)) (format t \"payload: bytecode paged out ~~S~~%\" (funcall p)))))~%"))
           (entries (append (list (cons "payload-pre.lisp" (sb-ext:string-to-octets pre :external-format :utf-8)))
                            (mapcar (lambda (p) (cons (format nil "~A/~A" (car (last (pathname-directory p)))
                                                              (file-namestring p))
                                                      (octets-of p)))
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
