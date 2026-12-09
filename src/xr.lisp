;;;; xr.lisp -- kiln-xr: a VR headset, for an app that draws with kiln-gpu.  Load after gpu.lisp.
;;;;
;;;; OpenXR underneath, so one app reaches every headset a PC drives -- SteamVR (Index, Vive, a Quest over Steam
;;;; Link), Meta's runtime (a Quest over Link or Air Link), Virtual Desktop, Windows Mixed Reality: win-xr.lisp, on
;;;; Direct3D 11 -- and, on a Quest itself, the headset's own runtime (the Android host).  Where there is none (a Mac,
;;;; a phone), XR-START says so and the app goes on in its window.
;;;;
;;;;   (xr-start :name "My game")      T when a headset is there and a session started; NIL when not
;;;;   (loop (case (xr-frame)          each frame: waits for the headset's next one (it sets the pace: 72-144 Hz)
;;;;           (:draw                  draw each eye ...
;;;;             (dotimes (i (xr-eye-count))
;;;;               (xr-eye i pose)     ... where it is: POSE, 13 floats (below)
;;;;               (with-gpu-pass (p (xr-eye-view i))  ...))   ... into its view, as into a window's
;;;;             (xr-frame-end))
;;;;           (:skip (xr-frame-end))  the headset shows nothing of ours now (off the head, a system menu): no drawing
;;;;           (:idle ...)             no session running (not yet, or the user stopped it): draw the window
;;;;           (:exit (xr-stop) (return))))
;;;;   (xr-hand 1 hand)                the right controller: 20 floats (below); 0 is the left
;;;;   (xr-haptic 1 0.5 0.1)           buzz it: amplitude 0..1, seconds
;;;;   (xr-hand-joints 1 joints)       the right hand's 26 joints, when it is tracked as a hand (below); else NIL
;;;;
;;;; AN EYE (XR-EYE): position x y z, orientation x y z w (a quaternion), its field of view's four angles from the
;;;; view direction -- left right up down, radians, left and down negative (an eye sees more outward than inward) --
;;;; and its image's width and height in pixels.  In the tracking space: metres, +Y up, -Z ahead; its origin on the
;;;; floor at the play area's centre (XR-SPACE :STAGE), or where the head started (:LOCAL: the floor about 1.6 m below).
;;;; A projection from the angles: XR-PROJECTION.
;;;;
;;;; A HAND (XR-HAND, 20 floats): the grip's pose (7: position, orientation -- the controller in the fist), the aim's (7: a ray
;;;; from it, -Z ahead), trigger 0..1, squeeze (grip) 0..1, stick x y -1..1, buttons (bits: 0 primary -- A on the
;;;; right, X on the left; 1 secondary -- B, Y; 2 the stick pressed; 3 menu), tracked (bits: 0 grip, 1 aim).  The
;;;; same for Touch, Index, Vive and Windows controllers: the host binds each profile to these.
;;;;
;;;; A HAND'S JOINTS (XR-HAND-JOINTS, 208 floats): XR_EXT_hand_tracking's 26 in its order (palm, wrist, the thumb's
;;;; four, then each finger's five from the metacarpal to the tip), each position (3), orientation x y z w (4) -- -Z
;;;; toward the tip, +Y the back of the hand -- and radius, in the same space as the eyes.  Where the runtime tracks
;;;; hands (a Quest's, SteamVR's with an Index's fingers) and this hand is tracked as one.

(defpackage #:kiln-xr
  (:use #:cl)
  (:export #:xr-start #:xr-stop #:xr-running-p #:xr-frame #:xr-frame-end #:xr-eye-count #:xr-eye #:xr-eye-view
           #:xr-hand #:xr-hand-joints #:xr-haptic #:xr-space #:xr-runtime #:xr-projection #:xr-session))

(in-package #:kiln-xr)

(defvar *running* nil)

(defun %darwin-p () #+kiln-c t #-kiln-c nil)

(defun %call (name &rest args)
  "The host's answer, or NIL: no host (a Mac), or the call failed (the host said why on the log)."
  (unless (%darwin-p) (ignore-errors (apply #'kiln-swift:swift-call name args))))

(defun xr-start (&key (name "kiln") (space :stage))
  "Find a headset and start a session on it.  T when there is one; NIL when there is no runtime, no headset, or this
   platform has none.  SPACE :STAGE (the floor's centre, when the runtime has a play area) or :LOCAL."
  (let* ((b (map '(vector (unsigned-byte 8)) #'char-code name))
         (r (%call "xr_start" (kiln-swift::%addr b) (length b) (if (eq space :local) 2 1))))
    (setf *running* (eql r 1))))

(defun xr-running-p () *running*)

(defun xr-stop ()
  "End the session and let the headset go."
  (when *running* (%call "xr_stop") (setf *running* nil))
  nil)

(defun xr-frame ()
  "Wait for the headset's next frame: :DRAW (draw each eye, then XR-FRAME-END), :SKIP (nothing shown: XR-FRAME-END),
   :IDLE (no session running yet, or paused: draw the window), :EXIT (it is over: XR-STOP)."
  (if (not *running*)
      :exit
      (case (%call "xr_frame_begin") (2 :draw) (1 :skip) (0 :idle) (t :exit))))

(defun xr-frame-end ()
  "Hand the eyes drawn (or none, after :SKIP) to the headset."
  (when *running* (%call "xr_frame_end"))
  nil)

(defun xr-eye-count () (if *running* 2 0))

(defun xr-eye-view (i)
  "Eye I's kiln-gpu view: a pass on it draws into the headset's image for this frame (between :DRAW and XR-FRAME-END)."
  (let ((h (%call "xr_eye_view" i))) (and (integerp h) (plusp h) h)))

(defun xr-eye (i &optional (into (make-array 13 :element-type 'single-float :initial-element 0.0)))
  "Eye I this frame, into INTO (13 single-floats; see the top of this file).  INTO, or NIL with no session."
  (and *running* (eql 1 (%call "xr_eye" i (kiln-swift::%addr into))) into))

(defun xr-hand (i &optional (into (make-array 20 :element-type 'single-float :initial-element 0.0)))
  "Controller I (0 left, 1 right) this frame, into INTO (20 single-floats; see the top).  INTO, or NIL."
  (and *running* (eql 1 (%call "xr_hand" i (kiln-swift::%addr into))) into))

(defun xr-hand-joints (i &optional (into (make-array 208 :element-type 'single-float :initial-element 0.0)))
  "Hand I's (0 left, 1 right) joints this frame, into INTO (208 single-floats; see the top), when it is tracked as a
   hand.  INTO, or NIL: a controller in it, no hand tracking, no session."
  (and *running* (eql 1 (%call "xr_hand_joints" i (kiln-swift::%addr into))) into))

(defun xr-haptic (i amplitude seconds &optional (frequency 0))
  "Buzz controller I: AMPLITUDE 0..1 for SECONDS (0: the shortest it can), at FREQUENCY Hz (0: its own)."
  (and *running*
       (eql 1 (%call "xr_haptic" i (round (* 1000 (max 0 (min 1 amplitude)))) (round (* 1000 seconds)) (round frequency)))))

(defparameter *session-states*
  #(nil :idle :ready :synchronized :visible :focused :stopping :loss-pending :exiting)
  "OpenXR's XrSessionState values, from 1.")

(defun xr-session ()
  "The session now: (values STATE RECENTERS PERFORMANCE FOVEATION).  STATE is :FOCUSED (the app has the controllers),
   :VISIBLE (shown, but the system's menu or the Guardian has them), :SYNCHRONIZED, :IDLE ...; RECENTERS counts the
   times the space moved under the app (the user recentred); PERFORMANCE and FOVEATION whether the headset took the
   asks for sustained clocks and foveated rendering.  NIL with no session, or a host that cannot say."
  (let ((r (and *running* (%call "xr_session"))))
    (when (and (integerp r) (plusp r))
      (values (or (and (< (logand r 255) (length *session-states*)) (aref *session-states* (logand r 255))) :unknown)
              (ldb (byte 16 8) r) (logbitp 24 r) (logbitp 25 r)))))

(defun xr-space () (if (and *running* (eql 2 (%call "xr_space"))) :local :stage))

(defun xr-runtime ()
  "The runtime's name (\"SteamVR/OpenXR\", \"Oculus\", ...), or NIL."
  (when *running*
    (let* ((b (make-array 128 :element-type '(unsigned-byte 8) :initial-element 0))
           (n (%call "xr_runtime" (kiln-swift::%addr b) 128)))
      (and (integerp n) (map 'string #'code-char (subseq b 0 (min n 128)))))))

(defun xr-projection (eye near far)
  "EYE's projection (an XR-EYE vector): a column-major 4x4 (16 single-floats), right-handed, depth 0 at NEAR to 1 at
   FAR -- as kiln-gpu's conventions (Metal's, Direct3D's)."
  (let* ((l (* near (tan (aref eye 7)))) (r (* near (tan (aref eye 8))))
         (u (* near (tan (aref eye 9)))) (d (* near (tan (aref eye 10))))
         (m (make-array 16 :element-type 'single-float :initial-element 0.0)))
    (setf (aref m 0) (float (/ (* 2 near) (- r l)) 1.0)
          (aref m 5) (float (/ (* 2 near) (- u d)) 1.0)
          (aref m 8) (float (/ (+ r l) (- r l)) 1.0)
          (aref m 9) (float (/ (+ u d) (- u d)) 1.0)
          (aref m 10) (float (/ far (- near far)) 1.0)
          (aref m 11) -1.0
          (aref m 14) (float (/ (* near far) (- near far)) 1.0))
    m))
