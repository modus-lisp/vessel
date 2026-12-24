;;;; palm-prc.lisp OUT-DIR: the Palm OS launcher, without building an image -- OUT-DIR/MODUS.PRC, the
;;;; second stage it carries (OUT-DIR/loader), and OUT-DIR/harness, the same ARM code to start under QEMU
;;;; (desk-run.py --loader, loader-test.py).  From modus boot/boot-arm32-palm-prc.lisp, which says what
;;;; the variables do: MODUS_PALM_AUTOSTART=1, MODUS_PALM_TRY=CODE.
;;;;   MODUS_DIR=../modus sbcl --script tools/palm/palm-prc.lisp OUT-DIR
(setf sb-ext:*evaluator-mode* :interpret)   ; only these files, interpreted: seconds
(let ((m (concatenate 'string (or (sb-ext:posix-getenv "MODUS_DIR") "../modus") "/")))
  (handler-bind ((warning #'muffle-warning))
    (dolist (f '("mvm/packages" "mvm/x64-asm" "mvm/x64-asm-host" "mvm/mvm" "mvm/kernel-packages" "mvm/target"
                 "mvm/translate-arm32" "boot/boot-linux-arm32" "boot/boot-arm32-cl" "boot/boot-arm32-palm-loader"
                 "boot/boot-arm32-palm-prc"))
      (load (concatenate 'string m f ".lisp"))
      (when (search "kernel-packages" f) (funcall (find-symbol "%ENSURE-KERNEL-PACKAGES" "MODUS.MVM"))))))
(in-package :modus.mvm)
(setf *arm32-cl-board* :palmte2)
(let ((d (concatenate 'string (or (second sb-ext:*posix-argv*) (error "usage: palm-prc.lisp OUT-DIR")) "/")))
  (ensure-directories-exist d)
  (loop for (name bytes) in (list (list "loader" (palmte2-sd-loader-bytes)) (list "MODUS.PRC" (palmte2-prc-bytes))
                                  (list "harness" (palmte2-prc-harness-bytes)))
        do (with-open-file (o (concatenate 'string d name) :direction :output :if-exists :supersede
                                                           :element-type '(unsigned-byte 8))
             (write-sequence bytes o))
           (format t "~A~A ~D bytes~%" d name (length bytes))))
