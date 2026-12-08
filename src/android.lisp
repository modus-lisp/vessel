;;;; android.lisp — the Android app's entry point: glass on the phone's own screen, and the phone's own views.
;;;; The app itself is src/app.lisp; this is Android's way to the screen.
;;;;
;;;; Loaded into the world `kiln android' snapshots (kiln's boot/ios-world.lisp with
;;;; KILN_APP=android).  The app's modus.args say
;;;;   --core @kiln.core --eval (kiln-android-main)
;;;; On Android the image is not alone in its process: it is the CHILD of the
;;;; app's launcher (vessel's host/android/modus-launcher.c), which owns the
;;;; window, the touches, the keyboard and the speaker.  So the calls are not
;;;; syscalls but 16-byte records <op a b c> on fd 3, a socket to the launcher;
;;;; 1001, 1004, 1010 and 1012 read an 8-byte reply.  1005 and 1011 hand iOS's
;;;; shim an ADDRESS; the launcher cannot read our memory, so the data follows
;;;; the record instead -- one tagged 64-bit word per element, written straight
;;;; from the vector (a blit row by row: its rows are STRIDE apart).
;;;;
;;;; THE PHONE'S OWN VIEWS.  Record 1030 is Java, by name (android-jni.lisp), and
;;;; android-host.lisp answers vessel's native components with Android views over it
;;;; -- android-ui-widgets.lisp the rest of the storybook's, android-ui-app.lisp the
;;;; app layer (ios-native.lisp's screens, tables, forms, browser).  The host's
;;;; %KILN-SYS is the one the app calls: the records above, and listener calls run
;;;; while it waits for the next frame.  Its panel and the bridge are set up when the
;;;; app starts (KILN-ANDROID-MAIN): a snapshot carries no window and no mappings.
;;;;
;;;; In CL-USER on purpose, as app.lisp is.

(let ((here (make-pathname :name nil :type nil :defaults *load-truename*)))
  (dolist (f '("android-jni" "android-host" "android-ui-widgets" "qr" "android-ui-app" "android-services"))
    (load (merge-pathnames (make-pathname :name f :type "lisp") here))))

(defun kiln-android-main (&key autoplay)
  "The Android app (src/app.lisp).  The window is full-screen: no status bar above it.  The panel for the phone's
   own views goes up first, and the components' calls go to it (vessel-android's bridge); without it (a phone whose
   window would not take the panel) the desk still runs, and the components answer nothing."
  (handler-case (progn (vessel-android:open-host) (vessel-android:install-bridge))
    (error (e) (format t "~&kiln: no native views: ~A~%" e)))
  (kiln-app-main :autoplay autoplay :top 0))
