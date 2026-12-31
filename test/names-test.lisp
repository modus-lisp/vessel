;;;; names-test.lisp -- no function has two definitions in the PC desk's own files, src/pc-*.lisp: they are
;;;; all in one image and one package, where the later one silently takes the place of the other.
;;;; pc-bootstrap.lisp is not looked at: it is the end of a small system of its own, without the desk (kiln bootstrap).
;;;;   sbcl --script test/names-test.lisp
(let ((seen (make-hash-table :test 'equal)) (bad 0) (files 0)
      (src (merge-pathnames "../src/" (make-pathname :name nil :type nil :defaults (or *load-truename* *default-pathname-defaults*)))))
  (dolist (file (remove "pc-bootstrap" (directory (merge-pathnames "pc-*.lisp" src)) :key #'pathname-name :test #'equal))
    (incf files)
    (with-open-file (in file :external-format :utf-8)
      (loop for line = (read-line in nil) while line
            do (when (and (> (length line) 7) (string= "(defun " line :end2 7))
                 (let* ((name (string-downcase (subseq line 7 (position #\Space line :start 7)))) (old (gethash name seen)))
                   (when (and old (not (equal old (pathname-name file))))
                     (incf bad) (format t "FAIL ~A is defined in ~A and in ~A~%" name old (pathname-name file)))
                   (setf (gethash name seen) (pathname-name file)))))))
  (format t "names-test: ~D functions of ~D files, ~D defined twice: ~:[FAIL~;PASS~]~%" (hash-table-count seen) files bad (and (zerop bad) (> files 10)))
  (unless (and (zerop bad) (> files 10)) (sb-ext:exit :code 1)))
