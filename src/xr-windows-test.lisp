;;;; xr-windows-test.lisp -- kiln-xr on Windows against a headset with a script: xrsim (host/xrsim).
;;;;
;;;;   host\xrsim\install.cmd                      xrsim the active OpenXR runtime (an elevated shell reads only that)
;;;;   set XRSIM_SCRIPT=src\vessel\host\xrsim\xr-windows-test.script
;;;;   set XRSIM_DUMP=C:\tmp\xrtest  (frame 30: both eyes, as submitted)
;;;;   modus.exe --script vessel\src\xr-windows-test.lisp      (openxr_loader.dll beside modus.exe, or KILN_OPENXR_LOADER)
;;;;
;;;; It starts a session, and each frame clears the left eye red and the right blue, reads both controllers and the
;;;; eyes, buzzes the right controller when its trigger is pulled; the script pulls the trigger, pushes the left stick
;;;; and presses A, turns the head, puts the left controller down (the hand tracked as one: XR_EXT_hand_tracking)
;;;; and pinches, then asks the app to stop.  Checks what came back, prints `xr-test: PASS' or the
;;;; failures, and exits 0 or 1.

(defvar *workspace*
  (let ((w (modus-int::%cli-getenv "VESSEL_WORKSPACE")))
    (if (and w (> (length w) 0))
        (if (member (char w (1- (length w))) '(#\/ #\\)) w (concatenate 'string w "/"))
        (namestring (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *load-truename*))))))

(defun workspace-file (rel) (concatenate 'string *workspace* rel))

(dolist (repo '("seal" "natrium" "cl-transport"))
  (push (workspace-file (concatenate 'string repo "/")) asdf:*central-registry*))
(asdf:load-system "seal")

(defvar *kiln-frame-hooks* nil)
(defvar *term-cursor* (make-array 8 :element-type '(unsigned-byte 8) :initial-element 0))
(defun decode-ptr-addr ()
  (+ (modus-int::%gc-word-of *term-cursor* (modus-int::%conv-addr #x100050A0)) 7))
(load (workspace-file "modus/net/term.lisp"))

(load (workspace-file "vessel/src/win-host.lisp"))
(load (workspace-file "vessel/src/win-xr.lisp"))
(vessel-windows:open-window "kiln-xr test" 640 400)
(load (workspace-file "vessel/src/ios-swift.lisp"))
(vessel-windows:install-bridge)
(dolist (f '("gpu" "xr")) (load (workspace-file (concatenate 'string "vessel/src/" f ".lisp"))))

(defpackage #:xr-test (:use #:cl #:kiln-gpu #:kiln-xr))
(in-package #:xr-test)

(defvar *failures* '())
(defun check (ok what) (unless ok (push what *failures*) (format t "~&xr-test: FAIL ~A~%" what)) ok)

(defun run ()
  (unless (check (xr-start :name "kiln-xr test") "a session started (is xrsim the active runtime?)")
    (return-from run))
  (format t "~&xr-test: runtime ~S, ~(~A~) space~%" (xr-runtime) (xr-space))
  (let ((eye (make-array 13 :element-type 'single-float)) (hand (make-array 20 :element-type 'single-float))
        (joints (make-array 208 :element-type 'single-float))
        (drawn 0) (skipped 0) (trigger-seen nil) (stick-seen nil) (a-seen nil) (buzzed nil) (yaws '()) (first-eye nil)
        (bare-seen nil) (pinch-seen nil) (bare-untracked t) (states '()) (recenters 0))
    (loop for frame from 0 below 2000
          do (ecase (xr-frame)
               (:draw
                (incf drawn)
                (multiple-value-bind (state n) (xr-session)
                  (pushnew state states) (setf recenters (max recenters (or n 0))))
                (dotimes (i (xr-eye-count))
                  (xr-eye i eye)
                  (when (and (= i 0) (not first-eye)) (setf first-eye (copy-seq eye)))
                  (with-gpu-pass (p (xr-eye-view i) :clear (if (= i 0) #xC03020 #x2040C0))
                    (declare (ignorable p))))
                ;; the head's yaw from the left eye's orientation (x y z w at 3..6): 2 atan2(y, w)
                (push (* 2 (atan (aref eye 4) (aref eye 6))) yaws)
                (xr-hand 1 hand)
                (when (> (aref hand 14) 0.9)
                  (setf trigger-seen t)
                  (unless buzzed (setf buzzed (xr-haptic 1 0.8 0.05))))
                (when (logbitp 0 (round (aref hand 18))) (setf a-seen t))
                (xr-hand 0 hand)
                (when (> (aref hand 17) 0.9) (setf stick-seen t))
                (when (xr-hand-joints 0 joints)
                  (setf bare-seen t)
                  (when (logbitp 0 (round (aref hand 19))) (setf bare-untracked nil))   ; the controller put down
                  ;; the thumb's tip (joint 5) to the forefinger's (10)
                  (let ((d (sqrt (loop for k below 3 sum (expt (- (aref joints (+ 40 k)) (aref joints (+ 80 k))) 2)))))
                    (when (< d 0.01) (setf pinch-seen t))))
                (xr-frame-end))
               (:skip (incf skipped) (xr-frame-end))
               (:idle (vessel-windows::wait-frame 16))
               (:exit (return))))
    (xr-stop)
    (format t "~&xr-test: ~D frames drawn, ~D skipped~%" drawn skipped)
    (check (> drawn 50) "frames drawn")
    (check first-eye "the eyes were located")
    (when first-eye
      (format t "~&xr-test: left eye at ~,3F ~,3F ~,3F, fov ~,3F ~,3F ~,3F ~,3F, ~Dx~D~%"
              (aref first-eye 0) (aref first-eye 1) (aref first-eye 2)
              (aref first-eye 7) (aref first-eye 8) (aref first-eye 9) (aref first-eye 10)
              (round (aref first-eye 11)) (round (aref first-eye 12)))
      (check (< (abs (- (aref first-eye 1) 1.6)) 0.01) "the head 1.6 m up (STAGE space)")
      (check (< (aref first-eye 7) 0 (aref first-eye 8)) "the field of view's left and right")
      (check (= (round (aref first-eye 11)) 1440) "the eye's width as recommended"))
    (check (member :focused states) "the session focused")
    (check (member :visible states) "the system's menu took the focus (/session/focus 0)")
    (check (= recenters 1) "a recentre seen (REFERENCE_SPACE_CHANGE_PENDING for the app's space, once)")
    (check trigger-seen "the right trigger read")
    (check stick-seen "the left stick read")
    (check a-seen "the A button read")
    (check buzzed "a haptic pulse taken")
    (check bare-seen "the left hand's joints read (XR_EXT_hand_tracking)")
    (check bare-untracked "its controller not tracked while it is a bare hand")
    (check pinch-seen "a pinch: the thumb's tip at the forefinger's")
    (let ((turned (find-if (lambda (y) (> y 0.4)) yaws)))
      (check turned "the head turned (yaw past 0.4 rad)"))))

(handler-case (run)
  (error (e) (check nil (format nil "an error: ~A" e))))
(format t "~&xr-test: ~:[PASS~;~:*~D failure~:P~]~%" (and *failures* (length *failures*)))
(finish-output)
(modus-int::%cli-exit (if *failures* 1 0))
