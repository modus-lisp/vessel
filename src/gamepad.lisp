;;;; gamepad.lisp -- game controllers from Lisp: an Xbox, PlayStation or Switch Pro controller, an MFi pad, the Apple
;;;; TV remote.  GameController called from here (darwin-c.lisp), the same on the Mac, the phone and the TV;
;;;; win-host.lisp's pad_* on Windows.  POLLED, as a game reads its input: once a frame, PAD-READ, then ask the state what it says.
;;;;
;;;;   (pad-count)                     controllers connected
;;;;   (pad-name index)                "Xbox Wireless Controller" ...
;;;;   (pad-read index &optional state)   its state now (a vector, reused when STATE is given), or NIL
;;;;   (pad-axis state :left-x)        -1..1 (up and right positive) past a small dead zone: :left-x :left-y
;;;;                                   :right-x :right-y :dpad-x :dpad-y; and 0..1 for :left-trigger :right-trigger
;;;;   (pad-button state :a)           true while held: :a :b :x :y (south east west north), :left-shoulder
;;;;                                   :right-shoulder :left-stick :right-stick :menu :options :home
;;;;   (pad-light index #xRRGGBB)      a PlayStation controller's light bar
;;;;   (pad-rumble index strength ms)  a buzz, STRENGTH 0.0..1.0, where the controller can

(defpackage #:kiln-pad
  (:use #:cl)
  (:export #:pad-count #:pad-name #:pad-read #:pad-axis #:pad-button #:pad-light #:pad-rumble #:*dead-zone*))

(in-package #:kiln-pad)

(defconstant +floats+ 19 "The state's length (as win-host.lisp's pad_state fills it).")

(defparameter *dead-zone* 0.12 "How far a stick moves before it counts: a resting stick is never quite still.")

(defparameter *axes* '(:left-x 0 :left-y 1 :right-x 2 :right-y 3 :left-trigger 4 :right-trigger 5 :dpad-x 6 :dpad-y 7))
(defparameter *buttons* '(:a 8 :b 9 :x 10 :y 11 :left-shoulder 12 :right-shoulder 13 :left-stick 14 :right-stick 15
                          :menu 16 :options 17 :home 18))

;;; ON APPLE'S SYSTEMS, GameController from here (darwin-c.lisp): GCController's controllers and their elements' values
;;; read by objc_msgSend each frame; a buzz by CoreHaptics.  Nothing native.  Elsewhere (Windows: win-host.lisp
;;; answers the same names) the host's pad_* calls, by SWIFT-CALL, as before.

(defun %darwin-p ()
  "True where darwin-c.lisp was loaded first (it pushes :KILN-C): the phone, the Mac, the TV.  Elsewhere -- Windows,
   the watch -- the code below is not even read."
  #+kiln-c t #-kiln-c nil)

#+kiln-c
(progn

(defvar *gc* (make-array 1 :initial-element 0) "1 once GameController is loaded")

(defun %gc ()
  (when (zerop (svref *gc* 0))
    (kiln-c:c-library "/System/Library/Frameworks/GameController.framework/GameController")
    (kiln-c:c-library "/System/Library/Frameworks/CoreHaptics.framework/CoreHaptics")
    (when (zerop (kiln-c:objc-class "UIApplication"))            ; a Mac: input while in front only
      (kiln-c:objc-send (kiln-c:objc-class "GCController") "setShouldMonitorBackgroundEvents:" :void 0))
    (setf (svref *gc* 0) 1)))

(defun %pads ()
  "The controllers with a gamepad profile (extended or micro), retained objects -- inside an autorelease pool."
  (%gc)
  (let* ((all (kiln-c:objc-send (kiln-c:objc-class "GCController") "controllers" :pointer))
         (n (kiln-c:objc-send all "count" :u64)))
    (loop for i below n
          for c = (kiln-c:objc-send all "objectAtIndex:" :pointer i)
          when (or (plusp (kiln-c:objc-send c "extendedGamepad" :pointer))
                   (plusp (kiln-c:objc-send c "microGamepad" :pointer)))
            collect c)))

(defun %value (input) (if (zerop input) 0.0 (kiln-c:objc-send input "value" :float)))
(defun %element (pad name) (kiln-c:objc-send pad name :pointer))

(defun %darwin-state (index s)
  (kiln-c:with-autorelease-pool ()
    (let ((pad (nth index (%pads))))
      (when pad
        (fill s 0.0)
        (let ((g (kiln-c:objc-send pad "extendedGamepad" :pointer)))
          (flet ((put (i v) (when (< i (length s)) (setf (aref s i) v)))
                 (axis (stick which) (%value (%element (%element g stick) which))))
            (if (plusp g)
                (progn
                  (put 0 (axis "leftThumbstick" "xAxis"))  (put 1 (axis "leftThumbstick" "yAxis"))
                  (put 2 (axis "rightThumbstick" "xAxis")) (put 3 (axis "rightThumbstick" "yAxis"))
                  (put 4 (%value (%element g "leftTrigger"))) (put 5 (%value (%element g "rightTrigger")))
                  (put 6 (axis "dpad" "xAxis")) (put 7 (axis "dpad" "yAxis"))
                  (loop for name in '("buttonA" "buttonB" "buttonX" "buttonY" "leftShoulder" "rightShoulder"
                                      "leftThumbstickButton" "rightThumbstickButton" "buttonMenu" "buttonOptions"
                                      "buttonHome")
                        for i from 8
                        do (put i (%value (%element g name)))))
                (let ((m (kiln-c:objc-send pad "microGamepad" :pointer)))   ; an Apple TV remote
                  (put 0 (%value (%element (%element m "dpad") "xAxis")))
                  (put 1 (%value (%element (%element m "dpad") "yAxis")))
                  (put 8 (%value (%element m "buttonA"))) (put 10 (%value (%element m "buttonX")))
                  (put 16 (%value (%element m "buttonMenu")))))))
        s))))

(defvar *engines* (make-hash-table) "a controller (its address) -> its CHHapticEngine, retained")

(defun %engine (pad)
  (or (gethash pad *engines*)
      (let ((haptics (kiln-c:objc-send pad "haptics" :pointer)))
        (if (zerop haptics)
            (progn (format *error-output* "~&modus: rumble: the controller has no haptics~%") nil)
            (let* ((handles (kiln-c:c-variable "GCHapticsLocalityHandles"))
                   (localities (kiln-c:objc-send haptics "supportedLocalities" :pointer))
                   (locality (if (kiln-c:objc-send localities "containsObject:" :bool handles)
                                 handles (kiln-c:c-variable "GCHapticsLocalityDefault")))
                   (engine (kiln-c:objc-send haptics "createEngineWithLocality:" :pointer locality)))
              (unless (zerop engine)
                (kiln-c:objc-retain engine)
                (kiln-c:objc-send engine "setAutoShutdownEnabled:" :void 1)
                (setf (gethash pad *engines*) engine)))))))

(defun %darwin-rumble (index strength ms)
  (kiln-c:with-autorelease-pool ()
    (let* ((pad (nth index (%pads))) (engine (and pad (%engine pad))) (err (kiln-c:c-alloc 8)))
      (unwind-protect
           (when engine
             (kiln-c:objc-send engine "startAndReturnError:" :bool err)   ; nothing if it runs: a stopped one plays nothing
             (flet ((param (id value)
                      (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "CHHapticEventParameter") "alloc" :pointer)
                                        "initWithParameterID:value:" :pointer (kiln-c:c-variable id) (float value 1.0)))
                    (array (&rest objects)
                      (let ((a (kiln-c:objc-send (kiln-c:objc-class "NSMutableArray") "array" :pointer)))
                        (dolist (o objects a) (kiln-c:objc-send a "addObject:" :void o)))))
               (let* ((event (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "CHHapticEvent") "alloc" :pointer)
                                               "initWithEventType:parameters:relativeTime:duration:" :pointer
                                               (kiln-c:c-variable "CHHapticEventTypeHapticContinuous")
                                               (array (param "CHHapticEventParameterIDHapticIntensity" strength)
                                                      (param "CHHapticEventParameterIDHapticSharpness" 0.5))
                                               0d0 (/ (max ms 20) 1000d0)))
                      (pattern (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "CHHapticPattern") "alloc" :pointer)
                                                 "initWithEvents:parameters:error:" :pointer (array event) (array) err))
                      (player (and (plusp pattern)
                                   (kiln-c:objc-send engine "createPlayerWithPattern:error:" :pointer pattern err))))
                 (if (and player (plusp player) (kiln-c:objc-send player "startAtTime:error:" :bool 0d0 err))
                     1
                     (progn (remhash pad *engines*) 0)))))     ; made again on the next buzz
        (kiln-c:c-free err)))))

(defun %darwin-count () (kiln-c:with-autorelease-pool () (length (%pads))))

(defun %darwin-name (index)
  (kiln-c:with-autorelease-pool ()
    (let ((pad (nth index (%pads))))
      (if (null pad) ""
          (let ((v (kiln-c:objc-send pad "vendorName" :pointer)))
            (if (zerop v) "controller" (kiln-c:c-string (kiln-c:objc-send v "UTF8String" :pointer))))))))

(defun %darwin-light (index rgb)
  (kiln-c:with-autorelease-pool ()
    (let* ((pad (nth index (%pads))) (light (if pad (kiln-c:objc-send pad "light" :pointer) 0)))
      (if (zerop light) 0
          (progn (kiln-c:objc-send light "setColor:" :void
                                   (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "GCColor") "alloc" :pointer)
                                                     "initWithRed:green:blue:" :pointer
                                                     (/ (ldb (byte 8 16) rgb) 255.0) (/ (ldb (byte 8 8) rgb) 255.0)
                                                     (/ (ldb (byte 8 0) rgb) 255.0)))
                 1)))))
)   ; #+kiln-c

(defun %call (name &rest args) (apply #'kiln-swift:swift-call name args))

(defun pad-count ()
  (if (%darwin-p) (%darwin-count) (%call "pad_count")))

(defun pad-name (index)
  (if (%darwin-p)
      (%darwin-name index)
      (let* ((buf (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
             (n (%call "pad_name" index (kiln-swift::%addr buf) 256)))
        (if (< 0 n 257) (seal:utf8-decode buf :end n) ""))))

(defun pad-read (index &optional state)
  "Controller INDEX's state now, into STATE (a single-float vector of at least 19) or a new one; NIL when there
   is no such controller."
  (let ((s (or state (make-array +floats+ :element-type 'single-float :initial-element 0.0))))
    (if (%darwin-p)
        (%darwin-state index s)
        (and (plusp (%call "pad_state" index (kiln-swift::%addr s) (min (length s) +floats+)))
             s))))

(defun pad-axis (state axis)
  "AXIS of STATE: a stick or the d-pad -1..1, a trigger 0..1, zero within *DEAD-ZONE* of rest."
  (let ((v (aref state (getf *axes* axis))))
    (if (< (abs v) *dead-zone*) 0.0 v)))

(defun pad-button (state button)
  "Is BUTTON held in STATE?"
  (> (aref state (getf *buttons* button)) 0.5))

(defun pad-light (index rgb)
  (if (%darwin-p)
      (%darwin-light index rgb)
      (%call "pad_light" index rgb)))

(defun pad-rumble (index strength ms)
  (if (%darwin-p)
      (%darwin-rumble index (max 0.0 (min 1.0 strength)) ms)
      (%call "pad_rumble" index (round (* 1000 (max 0.0 (min 1.0 strength)))) (round ms))))
