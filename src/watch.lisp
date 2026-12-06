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
  "How long a frame of the watch loop sleeps where there is no display refresh to wait for (%WATCH-WAIT).")

(defun %watch-env (name)
  (let ((v (modus-int::%cli-getenv name))) (and v (plusp (length v)) v)))

(defun %watch-ms (since) (round (* 1000 (- (get-internal-real-time) since)) internal-time-units-per-second))

(defun kiln-watch-run ()
  "The watch app: the screen made (darwin-host.lisp, when first asked for: the storybook's views go into its window),
   the storybook opened, then its events delivered, a frame at a time, for good.
   KILN_EVAL: a form read and evaluated first (a measurement on the device).  KILN_WATCH_STATS: how long the start
   took, and every five seconds the frames run and the time the hooks took, on stdout (Documents/modus.log)."
  (let ((t0 (get-internal-real-time)) (stats (%watch-env "KILN_WATCH_STATS")) (form (%watch-env "KILN_EVAL")))
    (when form
      (handler-case (format t "~&watch: eval: ~S~%" (eval (read-from-string form)))
        (error (e) (format t "~&watch: eval: ~A~%" e)))
      (finish-output))
    (%kiln-sys 1001 0 0 0)
    (when stats (format t "~&watch: screen in ~D ms~%" (%watch-ms t0)) (finish-output))
    (funcall (find-symbol "WATCH-STORYBOOK" "KILN-WATCH-STORYBOOK"))
    (when stats (format t "~&watch: storybook in ~D ms~%" (%watch-ms t0)) (finish-output))
    (let ((frames 0) (busy 0) (worst 0) (since (get-internal-real-time)))
      (loop
        (let ((f0 (get-internal-real-time)))
          (dolist (f *kiln-frame-hooks*)
            (handler-case (funcall f)
              (error (e) (format t "~&watch: frame hook ~A: ~A~%" f e))))
          (when stats
            (let ((ms (%watch-ms f0)))
              (incf frames) (incf busy ms) (setf worst (max worst ms)))
            (when (>= (%watch-ms since) 5000)
              (format t "~&watch: ~D frames in ~D ms, hooks ~D ms (worst ~D)~%" frames (%watch-ms since) busy worst)
              (finish-output)
              (setf frames 0 busy 0 worst 0 since (get-internal-real-time)))))
        (%watch-wait)))))

(defun %watch-wait ()
  "Wait for the next frame, ANSWERING UIKIT'S CALLBACKS meanwhile: the main thread waits in each one (a tap, a scroll,
   the scene going to the background) until this thread answers, and a watch ends an app whose main thread is kept
   waiting ten seconds.  darwin-c.lisp's WAIT-FRAME-SERVING (the display's refresh, as the phone's frame loop waits)
   where it is loaded; else a plain sleep."
  (let* ((s (find-symbol "*KILN-VSYNC-WAIT*" "CL-USER"))
         (w (and s (boundp s) (symbol-value s))))
    (if w (funcall w) (sleep *kiln-frame-seconds*))))
