;;;; storybook-android.lisp -- the storybook (ios-storybook.lisp: every native component, a story at a time) on
;;;; Android, as vessel's Android app runs it:
;;;;
;;;;   host/android/storybook-apk.sh IMAGE OUT.apk [tour]
;;;;
;;;; which packs this file and what it loads as the app's assets (the workspace's files, in the app's data dir: this
;;;; file's own directory).  android-host.lisp answers the components' calls with Android's views.
;;;;
;;;; With an asset named storybook-tour the storybook shows every story of every page in turn, a few seconds each,
;;;; logging "storybook: shown PAGE K NAME" as each is up: host/android/storybook-tour.sh pictures them from outside
;;;; (an app cannot screenshot its own panel window).  An asset storybook-story names a story to open at, and one
;;;; named storybook-test runs storybook-android-test.lisp (lines "== ...") once the storybook is open.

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
(load (workspace-file "vessel/src/qr.lisp"))                 ; the invoice's QR code
(load (workspace-file "vessel/src/android-ui-app.lisp"))
(load (workspace-file "vessel/src/android-services.lisp"))   ; speech, and the services that are not views
(vessel-android:open-host)
(load (workspace-file "vessel/src/ios-swift.lisp"))
(vessel-android:install-bridge)
(load (workspace-file "vessel/src/ios-native.lisp"))   ; kiln-native: the stories of page 10 (alerts, forms, screens)

;; THE VOICE PROTOCOL, a stand-in (as storybook-windows.lisp: glass.desk's generic functions, when glass is not here)
(unless (find-package "GLASS.DESK")
  (defpackage #:glass.desk
    (:use #:cl)
    (:export #:*voice* #:*ear* #:voice-say #:voice-hush #:voice-state #:voice-report
             #:ear-start #:ear-stop #:ear-clear #:ear-state #:ear-report #:ear-text #:ear-level))
  (eval (read-from-string
         "(progn (defvar glass.desk:*voice* nil) (defvar glass.desk:*ear* nil)
            (dolist (f '(glass.desk:voice-say)) (eval `(defgeneric ,f (v text))))
            (dolist (f '(glass.desk:voice-hush glass.desk:voice-state glass.desk:voice-report
                         glass.desk:ear-start glass.desk:ear-stop glass.desk:ear-clear glass.desk:ear-state
                         glass.desk:ear-report glass.desk:ear-text glass.desk:ear-level))
              (eval `(defgeneric ,f (x)))))")))

(dolist (f '("gpu" "camera" "microphone" "speech" "now-playing" "motion" "location" "notify" "gamepad" "ios-storybook"))
  (handler-case (load (workspace-file (concatenate 'string "vessel/src/" f ".lisp")))
    (error (e) (format t "~&storybook: ~A.lisp: ~A~%" f e))))
(ignore-errors (funcall (find-symbol "INSTALL-PLATFORM-SPEECH" "KILN-SPEECH")))

(let ((story (asset-text "storybook-story")))
  (kiln-storybook:storybook (and story (plusp (length story)) story)))
(format t "~&storybook: open~%")
(finish-output)

(when (asset-text "storybook-tour")
  (vessel-android:frames 30)
  (loop for page from 1 to (length kiln-storybook::*pages*)
        do (handler-case (kiln-storybook::%show-page page)
             (error (e) (format t "~&storybook: page ~D failed: ~A~%" page e)))
           (loop for (name . nil) in (kiln-storybook::%page-stories page) for k from 1
                 do (handler-case
                        (progn (kiln-storybook::%show name)
                               (vessel-android:frames 40)
                               (format t "~&storybook: shown ~D ~2,'0D ~A~%" page k name)
                               (finish-output)
                               (vessel-android:frames 120))
                      (error (e) (format t "~&storybook: ~A failed: ~A~%" name e) (finish-output)))))
  (format t "~&storybook: tour done~%")
  (finish-output))

;; an asset storybook-test: the suite that works the stories' views (storybook-android-test.lisp)
(when (asset-text "storybook-test")
  (vessel-android:frames 30)
  (handler-case (load (workspace-file "vessel/src/storybook-android-test.lisp"))
    (error (e) (format t "~&== the suite stopped: ~A~%" e)))
  (finish-output))

;; the app's loop: the next refresh, then the frame hooks (SWIFT-PUMP delivers the components' events)
(loop
  (cl-user::%kiln-sys 1008 34 0 0)
  (dolist (hook *kiln-frame-hooks*)
    (handler-case (funcall hook)
      (error (e) (format t "~&storybook: ~A~%" e)))))
