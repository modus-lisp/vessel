;;;; watch.lisp -- the watch app on a real watch: the storybook of its native components, and nothing else.
;;;;
;;;; A watch (arm64_32: 4 GB of address space, ~300 MB of memory) carries a world of its own, kiln's
;;;; boot/watch-world.lisp: modus, the term codec, the components' calls (ios-swift.lisp's names, made in Lisp by
;;;; darwin-ui.lisp on watchOS's own UIKit), the screen (darwin-host.lisp) and the watch storybook -- no desk, no glass,
;;;; no media.  So no desk frame loop either: this file is the little of app.lisp and ios.lisp the components need --
;;;; the pseudo-syscall, the frame hooks -- and a loop that runs them.
;;;;
;;;; The app's modus.args say  --core @kiln.core --eval (kiln-watch-run)

(defvar *kiln-host-sys* nil
  "As ios.lisp's: the image's own screen (darwin-host.lisp) answers 1001, 1004 and 1006 -- or :PASS, for the host.")
(defvar *kiln-host-opened* nil "As ios.lisp's: the files opened with the app (1009).")
(defvar *kiln-host-copy* nil "As ios.lisp's: the pasteboard (1007).")

(defun %kiln-sys (n a b c &optional (d 0) (e 8))
  "Pseudo-syscall N, as ios.lisp's: the image's own host first, for what it answers, then modus's shim."
  (let* ((d (if (= e 4) (logior d (ash 1 32)) d))
         (r (if (and *kiln-host-sys* (member n '(1001 1004 1006))) (funcall *kiln-host-sys* n a b c d) :pass)))
    (if (eq r :pass) (modus-int::%gc-safe-block-6 n a b c d) r)))

(defvar *kiln-frame-hooks* nil
  "Functions run each frame (app.lisp's): the components' event pump puts itself here.")

(defvar *kiln-frame-seconds* 1/30
  "How long a frame of the watch loop sleeps: the events wait at most this long.")

(defun kiln-watch-run ()
  "The watch app: the screen made (darwin-host.lisp, when first asked for: the storybook's views go into its window),
   the storybook opened, then its events delivered, a frame at a time, for good."
  (%kiln-sys 1001 0 0 0)
  (funcall (find-symbol "WATCH-STORYBOOK" "KILN-WATCH-STORYBOOK"))
  (loop
    (dolist (f *kiln-frame-hooks*)
      (handler-case (funcall f)
        (error (e) (format t "~&watch: frame hook ~A: ~A~%" f e))))
    (sleep *kiln-frame-seconds*)))
