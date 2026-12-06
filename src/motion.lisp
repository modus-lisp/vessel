;;;; motion.lisp -- how the device itself is held, from Lisp: its turn against how it was held when following began
;;;; (or was last recentered), as a rotation.  The headphones' turn is SOUND.LISP's SPATIAL-HEAD-ATTITUDE; this is
;;;; the phone's and the watch's, beside it: CoreMotion from here (darwin-c.lisp).  A Mac has none: DEVICE-MOTION
;;;; is NIL there.
;;;;
;;;;   (device-motion on)                   follow the device (ON) or stop; T if it can be followed here
;;;;   (device-attitude)                    a 3x3 rotation, row-major (a vector of nine), from the device's own axes
;;;;                                        (x to the right of its screen held upright, y to its top, z out of it)
;;;;                                        to the screen's at the neutral pose (x right, y up, z out, as the GPU's,
;;;;                                        in the interface's orientation); NIL while nothing is reported
;;;;   (device-recenter)                    how it is held now is neutral
;;;;   (device-heading)                     the compass: degrees clockwise from magnetic north that the device's top
;;;;                                        points, while following; NIL where there is no magnetometer or no reading

(defpackage #:kiln-motion
  (:use #:cl)
  (:export #:device-motion #:device-attitude #:device-recenter #:device-heading))

(in-package #:kiln-motion)

;;; ON THE PHONE AND THE MAC, CoreMotion from here (darwin-c.lisp): a CMMotionManager whose DEVICEMOTION is read
;;; when asked -- no handler, nothing native.  As Motion.swift did: the first half second's reports settle the
;;; neutral pose, and the screen's turn in the hand (the interface's orientation) is taken with it.  A Mac reports
;;; no device motion.  Without darwin-c.lisp (a world that has none) the host's device_* calls, by SWIFT-CALL.

(defun %darwin-p ()
  "True where darwin-c.lisp was loaded first (it pushes :KILN-C): the phone, the watch, the Mac, the TV.  Elsewhere
   -- Windows -- the code below is not even read."
  #+kiln-c t #-kiln-c nil)

#+kiln-c
(progn

(defvar *m* (make-array 2 :initial-element 0) "0 the CMMotionManager, 1 when the neutral pose stops settling")
(defvar *reference* (make-array 9 :initial-element 0d0) "the neutral pose's rotation matrix (CoreMotion's, rows)")
(defvar *screen* (make-array 4 :initial-element 0) "the interface's right and up in the device's own x, y")
(defvar *settled* (make-array 1 :initial-element 0) "1 once a reference is held")

(defun %manager ()
  (if (plusp (svref *m* 0))
      (svref *m* 0)
      (progn
        (kiln-c:c-library "/System/Library/Frameworks/CoreMotion.framework/CoreMotion")
        (setf (svref *m* 0) (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "CMMotionManager") "alloc" :pointer)
                                              "init" :pointer)))))

(defun %settle-from-now ()
  (setf (svref *settled* 0) 0
        (svref *m* 1) (+ (get-internal-real-time) (floor internal-time-units-per-second 2))))

(defun %interface-axes ()
  "The interface's right and up in the device's own x, y: (rx ry ux uy), as the scene is turned in the hand."
  (let ((app (kiln-c:objc-class "UIApplication")))
    (if (zerop app)
        '(1 0 0 1)                                                     ; a Mac
        (case (let* ((shared (kiln-c:objc-send-main app "sharedApplication" :pointer))
                     ;; retained where answered: the main queue lets its autoreleased objects go block by block
                     (scenes (kiln-c:objc-send-main shared "connectedScenes" :retained))
                     (scene (kiln-c:objc-send-main scenes "anyObject" :retained)))
                (prog1 (if (zerop scene) 1 (kiln-c:objc-send-main scene "interfaceOrientation" :s64))
                  (kiln-c:objc-release scene) (kiln-c:objc-release scenes)))
          (2 '(-1 0 0 -1))                                             ; upside down
          (4 '(0 -1 1 0))                                              ; landscape right: the top to the left
          (3 '(0 1 -1 0))                                              ; landscape left
          (t '(1 0 0 1))))))

(defun %darwin-motion (on)
  (let ((m (%manager)))
    (cond ((not (kiln-c:objc-send m "isDeviceMotionAvailable" :bool)) nil)
          ((not on) (kiln-c:objc-send m "stopDeviceMotionUpdates" :void) t)
          (t (unless (kiln-c:objc-send m "isDeviceMotionActive" :bool)
               (%settle-from-now)
               (kiln-c:objc-send m "setDeviceMotionUpdateInterval:" :void (/ 1d0 60))
               ;; x toward magnetic north (4) where there is a magnetometer, for DEVICE-HEADING; else arbitrary (1).
               ;; Either way z is vertical, and the attitude is read against the neutral pose's, so the same
               (kiln-c:objc-send m "startDeviceMotionUpdatesUsingReferenceFrame:" :void (if (%north-p) 4 1)))
             t))))

(defun %north-p ()
  "Whether this device's motion can be referred to magnetic north (CMAttitudeReferenceFrameXMagneticNorthZVertical)."
  (logtest 4 (kiln-c:objc-send (kiln-c:objc-class "CMMotionManager") "availableAttitudeReferenceFrames" :u64)))

(defun %darwin-heading ()
  (when (%north-p)
    (let ((h (kiln-c:with-autorelease-pool ()
               (let ((dm (kiln-c:objc-send (%manager) "deviceMotion" :pointer)))
                 (if (zerop dm) -1d0 (kiln-c:objc-send dm "heading" :double))))))
      (and (>= h 0d0) h))))

(defun %darwin-attitude (out)
  (let ((now (kiln-c:with-autorelease-pool ()
               (let ((dm (kiln-c:objc-send (%manager) "deviceMotion" :pointer)))
                 (unless (zerop dm)
                   (kiln-c:objc-send (kiln-c:objc-send dm "attitude" :pointer) "rotationMatrix" '(:struct-doubles 9)))))))
    (when now
      (when (or (zerop (svref *settled* 0)) (< (get-internal-real-time) (svref *m* 1)))
        (replace *reference* now)
        (replace *screen* (%interface-axes))
        (setf (svref *settled* 0) 1))
      (%attitude-from *reference* now *screen* out))))

(defun %attitude-from (reference now screen out)
  "OUT (nine floats) := the device's turn from REFERENCE to NOW (CoreMotion rotation matrices, rows: the world's
   coordinates to the device's), in the screen's axes at the neutral pose (SCREEN: the interface's right and up in
   the device's own x, y).  The device's now to its neutral pose's is REF . NOW^T; then the neutral pose's axes to
   the screen's."
  (let ((b (coerce now 'simple-vector)) (r (coerce reference 'simple-vector)) (mm (make-array 9)))
    (dotimes (i 3)
      (dotimes (j 3)
        (setf (svref mm (+ (* 3 i) j)) (loop for k below 3 sum (* (svref r (+ (* 3 i) k)) (svref b (+ (* 3 j) k)))))))
    (let ((to (vector (elt screen 0) (elt screen 1) 0 (elt screen 2) (elt screen 3) 0 0 0 1)))
      (dotimes (i 3)
        (dotimes (j 3)
          (setf (aref out (+ (* 3 i) j))
                (float (loop for k below 3 sum (* (svref to (+ (* 3 i) k)) (svref mm (+ (* 3 k) j)))) 1.0)))))
    out))
)   ; #+kiln-c

(defun %call (name &rest args)
  (and (find-package "KILN-SWIFT") (apply #'kiln-swift:swift-call name args)))

(defun device-motion (on)
  "Follow the device's motion (ON), or stop.  T if it can be followed here (no permission is asked)."
  (if (%darwin-p) (%darwin-motion on) (eql 1 (%call "device_motion" (if on 1 0)))))

(defvar *rotation* (make-array 9 :element-type 'single-float :initial-element 0.0))

(defun device-attitude ()
  "The device's turn since its neutral pose, a 3x3 rotation (nine floats, row-major) from its own axes to the
   screen's; NIL while nothing is reported.  The vector is reused: read it before asking again."
  (if (%darwin-p)
      (%darwin-attitude *rotation*)
      (when (eql 1 (%call "device_attitude" (kiln-swift::%addr *rotation*)))
        *rotation*)))

(defun device-heading ()
  "The compass, while following (DEVICE-MOTION): degrees clockwise from magnetic north that the device's top points
   (CoreMotion's heading), or NIL."
  (and (%darwin-p) (%darwin-heading)))

(defun device-recenter ()
  "How the device is held now is neutral."
  (if (%darwin-p) (progn (%settle-from-now) t) (%call "device_recenter")))
