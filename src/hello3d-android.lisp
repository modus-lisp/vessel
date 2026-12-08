;;;; hello3d-android.lisp -- hello, world in 3D (hello3d.lisp) on Android, as vessel's Android app runs it:
;;;;
;;;;   host/android/hello3d-apk.sh IMAGE OUT.apk
;;;;
;;;; The Mac's world file is kiln's boot/hello3d-world.lisp, Windows' hello3d-windows.lisp; this loads the same vessel
;;;; files on top of android-host.lisp, which answers what modus's Swift host answers there.  A phone's hello3d: two
;;;; thumbs on the glass (MAIN :TOUCH T), a game controller, the GPU on OpenGL ES (hello3d.lisp's GLSL shaders).
;;;; With an asset hello3d-test, android-hello3d-test.lisp checks it from the inside while it runs.

(defvar *workspace* (namestring (make-pathname :name nil :type nil :defaults *load-truename*)))
(defun workspace-file (rel) (concatenate 'string *workspace* rel))
(defun asset-text (name)
  (with-open-file (s (workspace-file name) :if-does-not-exist nil)
    (and s (string-trim '(#\Space #\Newline #\Return #\Tab) (read-line s nil "")))))

;; seal: a kiln world has it.  A bare image gets the two calls the components use, rather than loading seal and
;; what it needs (half a minute on a phone).
(unless (find-package "SEAL")
  (defpackage #:seal (:use #:cl) (:export #:utf8-encode #:utf8-decode)))
(unless (fboundp 'seal:utf8-encode)                  ; read once the package is there
  (defun seal:utf8-encode (s)
    (let ((out (make-array (length s) :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
      (loop for ch across s
            for c = (char-code ch)
            do (flet ((b (x) (vector-push-extend x out)))
                 (cond ((< c #x80) (b c))
                       ((< c #x800) (b (logior #xC0 (ash c -6))) (b (logior #x80 (logand c #x3F))))
                       ((< c #x10000) (b (logior #xE0 (ash c -12))) (b (logior #x80 (logand (ash c -6) #x3F)))
                        (b (logior #x80 (logand c #x3F))))
                       (t (b (logior #xF0 (ash c -18))) (b (logior #x80 (logand (ash c -12) #x3F)))
                          (b (logior #x80 (logand (ash c -6) #x3F))) (b (logior #x80 (logand c #x3F)))))))
      (coerce out '(simple-array (unsigned-byte 8) (*)))))
  (defun seal:utf8-decode (bytes &key (start 0) (end (length bytes)))
    (with-output-to-string (s)
      (let ((i start))
        (loop while (< i end)
              do (let* ((b (aref bytes i))
                        (more (cond ((>= b #xF0) 3) ((>= b #xE0) 2) ((>= b #xC0) 1) (t 0)))
                        (c (if (zerop more) b (logand b (ash #x3F (- more))))))
                   (incf i)
                   (dotimes (k more) (when (< i end) (setf c (logior (ash c 6) (logand (aref bytes i) #x3F))) (incf i)))
                   (write-char (code-char c) s)))))))

;; what the Mac world defines for the bridges: the frame hooks, and the term decoder's cursor
(defvar *kiln-frame-hooks* nil)
(defvar *term-cursor* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defun decode-ptr-addr ()
  (+ (modus-int::%gc-word-of *term-cursor* (modus-int::%conv-addr #x100050A0)) 7))
(load (workspace-file "modus/net/term.lisp"))
(load (workspace-file "vessel/src/android-jni.lisp"))
(load (workspace-file "vessel/src/android-host.lisp"))
(load (workspace-file "vessel/src/android-ui-widgets.lisp"))
(load (workspace-file "vessel/src/qr.lisp"))                 ; android-ui-app's QR views
(load (workspace-file "vessel/src/android-ui-app.lisp"))
(load (workspace-file "vessel/src/android-services.lisp"))   ; speech, and the services that are not views
(vessel-android:open-host)
(load (workspace-file "vessel/src/ios-swift.lisp"))
(vessel-android:install-bridge)
;; pigment decodes a picture dropped on a Mac's window for the cubes' faces: nothing is dropped on a phone
(unless (find-package "PIGMENT")
  (defpackage #:pigment (:use #:cl) (:export #:decode-image-bytes #:img-w #:img-h #:img-rgba))
  (eval (read-from-string "(progn (defun pigment:decode-image-bytes (b) (declare (ignore b)) nil)
                                  (defun pigment:img-w (i) (declare (ignore i)) 0)
                                  (defun pigment:img-h (i) (declare (ignore i)) 0)
                                  (defun pigment:img-rgba (i) (declare (ignore i)) nil))")))
(dolist (f '("mac-window" "gpu" "gamepad" "sound" "notify" "location" "motion" "link" "hello3d"))
  (load (workspace-file (concatenate 'string "vessel/src/" f ".lisp"))))
(when (asset-text "hello3d-test")
  (load (workspace-file "vessel/src/android-hello3d-test.lisp")))
(format t "~&hello3d: starting~%")
(finish-output)
(hello3d:main :touch t)
