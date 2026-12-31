;;;; test/keywords-test.lisp -- no function of src/ calls another with a keyword it does not take.
;;;;
;;;; Most of src/ runs only on a machine of its own, so no test here draws its windows; and a call with a keyword
;;;; too many is found when it is made, by a window that stays half empty (Memory's buttons, 2026-12-31).  SBCL's
;;;; compiler sees it in a function's own local ones, and in calls of what glass has.  So each form is compiled, not
;;;; loaded, with packages made up as they are named, and only that complaint is listened to.
;;;;   LISP_WORKSPACE=... sbcl --script test/keywords-test.lisp [FILE...]        (exits 0 iff none)
(require :asdf)
(let ((ws (sb-ext:posix-getenv "LISP_WORKSPACE")))
  (when ws (asdf:initialize-source-registry `(:source-registry (:exclude "vendor" "deps" ".git" "test-data") (:tree ,(uiop:ensure-directory-pathname ws)) :inherit-configuration))))
(handler-bind ((warning #'muffle-warning)) (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system "glass/wm")))

(defvar *forms* 0) (defvar *bad* 0)
(defun package-named (name) (or (find-package name) (make-package name :use '(:cl))))
(defun next-form (in)
  "The next form of IN, the packages and exported symbols it names made as they are met."
  (loop with at = (file-position in) repeat 2000
        do (handler-case (return (read in nil :eof))
             (sb-int:simple-reader-package-error (e)
               (let* ((p (package-error-package e)) (p (if (packagep p) p (package-named (string p))))
                      (s (find-if (lambda (x) (and (stringp x) (string/= x (package-name p)))) (simple-condition-format-arguments e))))
                 (when s
                   (handler-bind ((sb-ext:name-conflict (lambda (c) (invoke-restart (or (find-restart 'sb-impl::take-new c) (first (compute-restarts c)))))))
                     (sb-ext:without-package-locks (export (intern s p) p)))))
               (file-position in at)))
        finally (error "cannot be read from ~D" at)))
(defun check-form (form file)
  (handler-bind ((warning (lambda (c)
                            (let ((s (princ-to-string c)))
                              (when (search "unknown argument keyword" s)
                                (incf *bad*)
                                (format t "~&KEYWORDS FAIL ~A, ~A: ~A~%" (file-namestring file) (second form) (substitute #\Space #\Newline s))))
                            (muffle-warning c))))
    (ignore-errors (let ((*error-output* (make-broadcast-stream))) (compile nil `(lambda () ,form))))))
(defun check-file (file)
  (let ((*package* (find-package :cl-user)))
    (with-open-file (in file :external-format :utf-8)
      (loop for form = (next-form in) until (eq form :eof)
            do (incf *forms*)
               (case (and (consp form) (car form))
                 (in-package (setq *package* (package-named (string (second form)))))
                 ((defpackage defmacro define-symbol-macro) (handler-bind ((warning #'muffle-warning)) (ignore-errors (eval form))))
                 (defun (check-form form file)))))))
(dolist (file (or (rest sb-ext:*posix-argv*)
                  (directory (merge-pathnames "../src/*.lisp" (or *load-truename* *default-pathname-defaults*)))))
  (handler-case (check-file file)
    (error (e) (incf *bad*) (format t "~&KEYWORDS FAIL ~A: ~A~%" (file-namestring file) e))))
(format t "~&KEYWORDS ~D forms read, ~D failure~:P~%" *forms* *bad*)
(sb-ext:exit :code (if (and (zerop *bad*) (plusp *forms*)) 0 1))
