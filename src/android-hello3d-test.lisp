;;;; android-hello3d-test.lisp -- hello3d on Android, checked from the inside while it runs (hello3d-android.lisp
;;;; loads it when the app has the asset hello3d-test): RENDER is wrapped, and after some frames the checks look at the
;;;; game and at the view's own pixels (its TextureView's bitmap), each a line "== ok NAME" or "== FAIL NAME (detail)"
;;;; in logcat, then "== hello3d-android: N passed, M failed".  The game goes on running.

(defpackage #:hello3d-android-test (:use #:cl))
(in-package #:hello3d-android-test)

(defvar *passed* 0)
(defvar *failed* 0)

(defun check (name ok &optional detail)
  (if ok (incf *passed*) (incf *failed*))
  (format t "~&== ~:[FAIL~;ok  ~] ~A~@[ ~S~]~%" ok name (and (not ok) detail))
  (finish-output))

(defun view-colours (view)
  "The distinct colours on a 9 x 9 grid across VIEW's pixels, its TextureView's bitmap (NIL: none yet)."
  (let* ((ctl (gethash view vessel-android::*ctls*))
         (tv (and ctl (vessel-android::ctl-view ctl)))
         (bm (and tv (modus-jni:jcall tv "getBitmap" "()Landroid/graphics/Bitmap;"))))
    (when bm
      (prog1 (let ((w (modus-jni:jcall bm "getWidth" "()I")) (h (modus-jni:jcall bm "getHeight" "()I")))
               (remove-duplicates
                (loop for i from 1 to 9
                      nconc (loop for j from 1 to 9
                                  collect (logand #xFFFFFF (modus-jni:jcall bm "getPixel" "(II)I"
                                                                            (floor (* i w) 10) (floor (* j h) 10)))))))
        (modus-jni:jfree bm)))))

(defun handles-of (kind)
  (loop for h being the hash-keys of vessel-android::*ctls* using (hash-value c)
        when (eq (vessel-android::ctl-kind c) kind) collect h))

(defun run-checks ()
  ;; hello3d keeps its game in MAIN's frame: what it made is found among the host's handles
  (check "hello3d: two pipelines (GLSL), the world's and the lines'" (>= (length (handles-of :pipeline)) 2)
         (length (handles-of :pipeline)))
  (let ((view (first (handles-of :gpu-view))))
    (check "hello3d: a GPU view" view)
    (when view
      (multiple-value-bind (w h) (kiln-gpu:gpu-view-size view)
        (check "hello3d: the view fills the screen" (and (> w 500) (> h 500)) (list w h)))
      (let ((colours (view-colours view)))
        ;; the dusk, the fog, the floor's checks and the lit cubes: many colours, not one cleared one
        (check "hello3d: a scene in the view's pixels" (> (length colours) 12) (length colours)))))
  (format t "~&== hello3d-android: ~D passed, ~D failed~%" *passed* *failed*)
  (finish-output))

;; a frame hook (1008 runs them, hello3d's loop calling it each frame): the checks once 150 frames have gone by
(defvar *frames* 0)

(defun watch ()
  (when (= (incf *frames*) 150)
    (handler-case (run-checks)
      (error (e) (check "hello3d: the checks ran" nil (princ-to-string e))))))

(push 'watch cl-user::*kiln-frame-hooks*)
