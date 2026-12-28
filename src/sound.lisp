;;;; sound.lisp -- a game's sounds, from Lisp: sounds made (or loaded) once, played as voices -- each with its own
;;;; gain and pan, changed every frame for a sound that moves -- mixed here into stereo and written to the speaker
;;;; (pseudo-syscalls 1010-1012, vessel's host/macos/modus-audio.c, opened with two channels).  No glass: a game has
;;;; its own loop, and calls SOUND-PUMP once a frame to keep the speaker fed.
;;;;
;;;;   (sound-open)                         the speaker, stereo, 48 kHz; NIL if there is none
;;;;   (tone frequency &key seconds timbre) a sound: a steady tone (whole cycles, so it loops without a click)
;;;;   (pluck frequency &key seconds)       a sound: a note that dies away
;;;;   (play sound &key gain pan loop)      a voice, playing; PAN -1 left .. 1 right
;;;;   (voice-set voice &key gain pan)      a voice's new gain and pan (a moving thing): ramped over the next mix,
;;;;                                        so a step is not a click
;;;;   (voice-stop voice)
;;;;   (sound-pump)                         once a frame: mix and write until the speaker holds *CUSHION* ahead
;;;;   (place listener-x listener-z yaw source-x source-y source-z &key loudness)
;;;;                                        (values gain pan) for a source heard from a listener facing YAW
;;;;
;;;; SPATIAL: sound placed in three dimensions by Apple's binaural renderer (the former Spatial.swift):
;;;; in front, behind, above, below -- and with AirPods, held still in the world as the head turns.  The samples
;;;; are still Lisp's (TONE, PLUCK); the placing and the rendering are the platform's.
;;;;   (spatial-open)                       T when the renderer is there
;;;;   (spatial-voice sound &key loop)      a voice, from a sound handed over once
;;;;   (spatial-place voice x y z &key gain)   where it is, each frame
;;;;   (spatial-listener x y z yaw pitch)   where the listener is and which way it faces (yaw 0 down -Z)
;;;;   (spatial-stop voice)   (spatial-volume 0.0..1.0)
;;;;   (spatial-head on)                    follow the listener's head (AirPods): off until asked
;;;;   (spatial-head-attitude)              the head's (values yaw pitch roll) in radians, or NIL when not following
;;;;   (spatial-head-permission)            :not-asked :allowed :refused, or :not-needed (a Mac): ask the person,
;;;;                                        saying what for, before the system does

(defpackage #:kiln-sound
  (:use #:cl)
  (:export #:sound-open #:tone #:pluck #:play #:voice-set #:voice-stop #:sound-pump #:place #:*rate* #:*cushion*
           #:*master*
           #:spatial-open #:spatial-voice #:spatial-place #:spatial-listener #:spatial-stop #:spatial-volume
           #:spatial-head #:spatial-head-permission #:spatial-head-attitude #:spatial-head-recenter))

(in-package #:kiln-sound)

(defvar *rate* 48000)
(defparameter *cushion* 2400 "Frames kept queued ahead: 50 ms at 48 kHz, enough to ride out a slow frame.")
(defparameter *chunk* 480 "Frames mixed at a time: 10 ms.")
(defvar *master* 1.0 "Every voice's gain is scaled by this: 0 is silence.")
(defvar *open* nil)
(defvar *voices* '())
;; the mix, reused: two float lanes, and the interleaved 16-bit samples the speaker takes
(defvar *left* nil)
(defvar *right* nil)
(defvar *out* nil)

(defun %sys (n a b c) (cl-user::%kiln-sys n a b c))

(defun sound-open (&optional (rate 48000))
  "The speaker, stereo at RATE; T, or NIL when there is none."
  (setf *rate* rate
        *left* (make-array *chunk* :element-type 'single-float :initial-element 0.0)
        *right* (make-array *chunk* :element-type 'single-float :initial-element 0.0)
        ;; (SIGNED-BYTE 16) as modus stores it: a fixnum a word, as AUDIO-WRITE reads
        *out* (make-array (* 2 *chunk*) :element-type '(signed-byte 16) :initial-element 0)
        *open* (zerop (%sys 1010 rate 2 0))))

;;; ---- sounds -------------------------------------------------------------------------------------------------------

(defun %sound (frames fn)
  (let ((s (make-array frames :element-type 'single-float)))
    (dotimes (i frames s) (setf (aref s i) (float (funcall fn i) 1.0)))))

(defun tone (frequency &key (seconds 1) (timbre '(0.6 0.25 0.1)))
  "A steady tone at FREQUENCY (Hz, a whole number, so SECONDS hold whole cycles and it loops cleanly), its
   harmonics at the strengths in TIMBRE."
  (let ((w (/ (* 2 pi frequency) *rate*)))
    (%sound (round (* seconds *rate*))                       ; a frame count, whatever SECONDS is (0.6, 1/2)
            (lambda (i) (loop for a in timbre for k from 1 sum (* a (sin (* k w i))))))))

(defun pluck (frequency &key (seconds 0.25))
  "A note that starts bright and dies away: a blip, a click, a ping."
  (let ((w (/ (* 2 pi frequency) *rate*)) (n (round (* seconds *rate*))))
    (%sound n (lambda (i)
                (let ((decay (exp (/ (* -6.0 i) n))))
                  (* decay (+ (* 0.7 (sin (* w i))) (* 0.3 (sin (* 2 w i))))))))))

;;; ---- voices -------------------------------------------------------------------------------------------------------

(defstruct voice
  (samples nil) (at 0) (loop nil)
  ;; the gains each side mixes at now, and what they ramp to over the next mix
  (l 0.0) (r 0.0) (to-l 0.0) (to-r 0.0)
  (live t))

(defun %gains (gain pan)
  "Constant-power pan: GAIN at PAN (-1 left .. 1 right) as (values left right)."
  (let ((a (* (/ pi 4) (+ 1 (max -1.0 (min 1.0 pan))))))
    (values (float (* gain (cos a)) 1.0) (float (* gain (sin a)) 1.0))))

(defun play (sound &key (gain 1.0) (pan 0.0) loop)
  "SOUND, playing from its start: a voice."
  (multiple-value-bind (l r) (%gains gain pan)
    (let ((v (make-voice :samples sound :loop loop :l l :r r :to-l l :to-r r)))
      (push v *voices*)
      v)))

(defun voice-set (voice &key (gain 1.0) (pan 0.0))
  (multiple-value-bind (l r) (%gains gain pan)
    (setf (voice-to-l voice) l (voice-to-r voice) r)))

(defun voice-stop (voice) (setf (voice-live voice) nil))

;;; ---- the mix ------------------------------------------------------------------------------------------------------

(defun %mix-voice (v n)
  "V's next N frames into the mix, its gains ramped from where they were to where they are going."
  (declare (type fixnum n))
  (let* ((s (voice-samples v)) (len (length s)) (at (voice-at v))
         (l (voice-l v)) (r (voice-r v))
         (dl (/ (- (voice-to-l v) l) n)) (dr (/ (- (voice-to-r v) r) n))
         (left *left*) (right *right*))
    (declare (type (simple-array single-float (*)) s left right) (type fixnum len at)
             (type single-float l r dl dr))
    ;; silent, and staying so (a hum held at nothing until it is wanted): only its place moves on, nothing is added
    (when (and (zerop l) (zerop r) (zerop dl) (zerop dr))
      (let ((to (+ at n)))
        (declare (type fixnum to))
        (cond ((< to len) (setf (voice-at v) to))
              ((voice-loop v) (setf (voice-at v) (if (plusp len) (mod to len) 0)))
              (t (setf (voice-at v) len (voice-live v) nil))))
      (return-from %mix-voice nil))
    (dotimes (i n)
      (when (>= at len)
        (if (voice-loop v) (setf at 0) (progn (setf (voice-live v) nil) (return))))
      (let ((x (aref s at)))
        (incf (aref left i) (* x l))
        (incf (aref right i) (* x r)))
      (incf l dl) (incf r dr) (incf at))
    (setf (voice-at v) at (voice-l v) (voice-to-l v) (voice-r v) (voice-to-r v))))

(defun %mix (n)
  "N frames of every voice, into *OUT* as 16-bit stereo."
  (fill *left* 0.0) (fill *right* 0.0)
  (dolist (v *voices*) (when (voice-live v) (%mix-voice v n)))
  (setf *voices* (delete-if-not #'voice-live *voices*))
  (let ((out *out*) (left *left*) (right *right*) (m (float (* 32767.0 *master*) 1.0)))
    (declare (type (simple-array single-float (*)) left right) (type single-float m) (type fixnum n))
    ;; (declared: 96,000 of these a second, each a boxed float or two otherwise)
    (dotimes (i n)
      ;; a soft limit, so a crowd of voices bends rather than clips
      ;; (TRUNCATE, not ROUND: three times as quick here, and a step of a 16-bit sample is not heard)
      (flet ((s16 (x) (declare (type single-float x)) (truncate (* m (/ x (+ 1.0 (abs x)))))))
        (setf (aref out (* 2 i)) (s16 (aref left i))
              (aref out (1+ (* 2 i))) (s16 (aref right i)))))))

(defun %out-at ()
  "Where *OUT*'s samples are."
  ;; on the bare desk the scratch word %GC-WORD-OF is given here is somebody's heap
  (+ (if (fboundp 'cl-user::%t4-present) (modus-int::%val->word *out*) (modus-int::%gc-word-of *out* (modus-int::%conv-addr #x100050A0))) 7))

(defun sound-pump ()
  "Once a frame: mix and write until the speaker holds *CUSHION* frames ahead."
  (when *open*
    (loop repeat 20
          while (< (floor (%sys 1012 0 0 0) 2) *cushion*)
          do (%mix *chunk*)
             (%sys 1011 (%out-at) (* 2 *chunk*) 0))))

;;; ---- where a sound is ---------------------------------------------------------------------------------------------

(defun place (lx lz yaw sx sy sz &key (loudness 1.0) (near 2.5) (ly 1.6))
  "A source at SX SY SZ heard from a listener at LX LY LZ facing YAW (0 down -Z, as hello3d's camera): (values gain
   pan).  Louder near (full within NEAR), fainter as the square of distance past it; panned by how far to the
   listener's right it lies."
  (let* ((dx (- sx lx)) (dy (- sy ly)) (dz (- sz lz))
         (d (sqrt (+ (* dx dx) (* dy dy) (* dz dz))))
         (gain (* loudness (/ 1.0 (+ 1.0 (expt (/ (max 0.0 (- d near)) near) 2)))))
         ;; the listener's right, level: (cos yaw, -sin yaw) in x z
         (pan (if (< d 1e-3) 0.0 (/ (+ (* dx (cos yaw)) (* dz (- (sin yaw)))) d))))
    (values (float gain 1.0) (float pan 1.0))))

;;; ---- spatial ------------------------------------------------------------------------------------------------------

(defvar *spatial* nil "True once the platform's 3D renderer is running.")
(defvar *spatial-sounds* (make-hash-table :test 'eq) "A sound's handle there, by the sound: handed over once.")
(defvar *args* (make-array 9 :element-type 'single-float :initial-element 0.0) "Floats for a call, reused.")

;;; Where Lisp calls C (darwin-c.lisp: the phone, the Mac, the TV), the renderer is made here, from AVFAudio's
;;; environment node and CoreMotion's headphone motion; elsewhere it is the host's (modus's Spatial.swift, or
;;; Windows' own in win-host.lisp), through SWIFT-CALL.

(defun %call (name &rest args) (apply #'kiln-swift:swift-call name args))
(defun %addr (v) (kiln-swift::%addr v))

(defun %swift-spatial-open ()
  "The platform's 3D sound renderer: T when it is there and running."
  (or *spatial*
      (setf *spatial* (and (find-package "KILN-SWIFT") (eql 1 (ignore-errors (%call "spatial_start")))))))

(defun %swift-spatial-sound (sound)
  (or (gethash sound *spatial-sounds*)
      (setf (gethash sound *spatial-sounds*) (%call "spatial_sound" (%addr sound) (length sound) *rate*))))

(defun %swift-spatial-voice (sound &key loop)
  "SOUND (a TONE or PLUCK) playing in 3D, at the listener until placed: a voice, or NIL."
  (when (spatial-open)
    (let ((v (%call "spatial_voice" (%swift-spatial-sound sound) (if loop 1 0))))
      (and (plusp v) v))))

(defun %swift-spatial-place (voice x y z &key (gain 1.0))
  (let ((a *args*))
    (setf (aref a 0) (float x 1.0) (aref a 1) (float y 1.0) (aref a 2) (float z 1.0) (aref a 3) (float gain 1.0))
    (%call "spatial_place" voice (%addr a))))

(defun %swift-spatial-listener (x y z yaw &optional (pitch 0.0))
  "The listener at X Y Z, facing YAW (about the vertical; 0 is down -Z, positive turns left) and PITCH (up)."
  (let* ((a *args*) (cp (cos pitch))
         (fx (* -1 (sin yaw) cp)) (fy (sin pitch)) (fz (* -1 (cos yaw) cp))
         ;; up: perpendicular to forward, in the plane of forward and the world's up
         (ux (* (sin yaw) (sin pitch))) (uy cp) (uz (* (cos yaw) (sin pitch))))
    (loop for v in (list x y z fx fy fz ux uy uz) for i from 0 do (setf (aref a i) (float v 1.0)))
    (%call "spatial_listener" (%addr a))))

(defun %swift-spatial-stop (voice) (%call "spatial_stop" voice))

(defun %swift-spatial-volume (v) (%call "spatial_volume" (round (* 1000 (max 0.0 (min 1.0 v))))))

(defun %swift-spatial-head (on)
  "Follow the listener's head through their headphones (ON), or stop.  On a phone the first time asks for Motion &
   Fitness: see SPATIAL-HEAD-PERMISSION."
  (%call "spatial_head" (if on 1 0)))

(defun %swift-spatial-head-permission ()
  (case (%call "spatial_head_permission") (0 :not-asked) (1 :allowed) (2 :refused) (t :not-needed)))

(defvar *attitude* (make-array 3 :element-type 'single-float :initial-element 0.0))

(defun %swift-spatial-head-attitude ()
  "The listener's head as the headphones report it: (values yaw pitch roll) in radians -- yaw from where it was when
   following began, positive turning left; pitch positive looking up -- or NIL when nothing is following it."
  (when (eql 1 (%call "spatial_head_attitude" (%addr *attitude*)))
    (values (aref *attitude* 0) (aref *attitude* 1) (aref *attitude* 2))))

(defun %swift-spatial-head-recenter ()
  "Where the head faces now is ahead."
  (%call "spatial_head_recenter"))

#+kiln-c
(progn
(defstruct (sp (:conc-name sp%-)) engine environment (sounds (make-hash-table)) (voices (make-hash-table)) (next 4000000)
  head head-block (head-reader (kiln-c:make-ring-reader)) reference (settle-until 0) (yaw 0d0) (pitch 0d0) (roll 0d0)
  (orientation (make-array 6 :element-type 'single-float :initial-element 0.0)))
(defvar *sp* nil)

(defun %m (object selector return &rest args)
  (kiln-c::%call-main (kiln-c:c-symbol "objc_msgSend") return (list* object (kiln-c:objc-sel selector) args)))
(defun %new-object (class) (%m (%m (kiln-c:objc-class class) "alloc" :pointer) "init" :pointer))
(defun %now-s () (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun %sp-start ()
  (or *sp*
      (progn
        (dolist (f '("AVFAudio" "CoreMotion"))
          (kiln-c:c-library (format nil "/System/Library/Frameworks/~a.framework/~a" f f)))
        (let* ((engine (%new-object "AVAudioEngine")) (env (%new-object "AVAudioEnvironmentNode")))
          (%m engine "attachNode:" :void env)
          (%m engine "connect:to:format:" :void env (%m engine "mainMixerNode" :pointer) 0)
          ;; full within 2.5 m, then fading as the inverse of distance, gone by 80
          (let ((d (%m env "distanceAttenuationParameters" :pointer)))
            (%m d "setDistanceAttenuationModel:" :void 2)                   ; inverse
            (%m d "setReferenceDistance:" :void 2.5)
            (%m d "setMaximumDistance:" :void 80.0)
            (%m d "setRolloffFactor:" :void 1.0))
          (let ((session (kiln-c:objc-class "AVAudioSession")))             ; the phone's and the TV's: playback, mixed
            (unless (zerop session)
              (let ((s (%m session "sharedInstance" :pointer)))
                (%m s "setCategory:mode:options:error:" :bool (kiln-c:c-variable "AVAudioSessionCategoryPlayback")
                    (kiln-c:c-variable "AVAudioSessionModeDefault") 1 0)
                (%m s "setActive:error:" :bool 1 0))))
          (if (%m engine "startAndReturnError:" :bool 0)
              (setf *sp* (make-sp :engine engine :environment env))
              (progn (format t "~&spatial: the engine does not start~%") nil))))))

(defun %sp-sound (samples frames rate)
  (let* ((sp *sp*)
         (format (%m (%m (kiln-c:objc-class "AVAudioFormat") "alloc" :pointer) "initStandardFormatWithSampleRate:channels:"
                     :pointer (float rate 1d0) 1))
         (buffer (%m (%m (kiln-c:objc-class "AVAudioPCMBuffer") "alloc" :pointer) "initWithPCMFormat:frameCapacity:"
                     :pointer format frames)))
    (kiln-c:objc-release format)
    (%m buffer "setFrameLength:" :void frames)
    (let ((out (kiln-c:c-ref (kiln-c:objc-send buffer "floatChannelData" :pointer) 0))
          (floats (coerce samples '(simple-array single-float (*)))))
      (kiln-c:c-call "memcpy" :pointer out floats (* 4 frames)))
    (let ((h (sp%-next sp))) (incf (sp%-next sp)) (setf (gethash h (sp%-sounds sp)) buffer) h)))

(defun %sp-voice (sound loop)
  (let* ((sp *sp*) (buffer (gethash sound (sp%-sounds sp))))
    (if (null buffer)
        0
        (let ((player (%new-object "AVAudioPlayerNode")) (engine (sp%-engine sp)))
          (%m engine "attachNode:" :void player)
          (%m engine "connect:to:format:" :void player (sp%-environment sp) (%m buffer "format" :pointer))   ; mono: placed
          (%m player "setRenderingAlgorithm:" :void 7)        ; auto: binaural on headphones, what suits the speakers
          (%m player "setSourceMode:" :void 2)                ; a point source
          (%m player "scheduleBuffer:atTime:options:completionHandler:" :void buffer 0 (if loop 1 0) 0)
          ;; NOT PLAYED YET: placed first, or it starts inside the listener's head and sweeps out to where it is
          (let ((h (sp%-next sp))) (incf (sp%-next sp)) (setf (gethash h (sp%-voices sp)) player) h)))))

(defun %sp-place (voice x y z gain)
  (let ((player (gethash voice (sp%-voices *sp*))))
    (when player
      (%m player "setPosition:" :void (float x 1.0) (float y 1.0) (float z 1.0))
      (%m player "setVolume:" :void (float (max 0 gain) 1.0))
      (unless (%m player "isPlaying" :bool) (%m player "play" :void)))   ; its first place: it starts where it is
    (if player 1 0)))

(defun %turned-by-head (f u)
  "FORWARD and UP (lists of three) turned by the head: by its yaw about UP (positive: turned left), then its pitch about
   the listener's right (positive: looking up)."
  (let ((yaw (sp%-yaw *sp*)) (pitch (sp%-pitch *sp*)))
    (if (and (zerop yaw) (zerop pitch))
        (values f u)
        (destructuring-bind ((f0 f1 f2) (u0 u1 u2)) (list f u)
          (let* ((l0 (- (* u1 f2) (* u2 f1))) (l1 (- (* u2 f0) (* u0 f2))) (l2 (- (* u0 f1) (* u1 f0)))   ; up x forward
                 (cy (cos yaw)) (sy (sin yaw)) (cp (cos pitch)) (sp (sin pitch))
                 (g0 (+ (* f0 cy) (* l0 sy))) (g1 (+ (* f1 cy) (* l1 sy))) (g2 (+ (* f2 cy) (* l2 sy))))
            (values (list (+ (* g0 cp) (* u0 sp)) (+ (* g1 cp) (* u1 sp)) (+ (* g2 cp) (* u2 sp)))
                    (list (- (* u0 cp) (* g0 sp)) (- (* u1 cp) (* g1 sp)) (- (* u2 cp) (* g2 sp)))))))))

(defun %sp-listener (x y z f u)
  (let* ((sp *sp*) (env (sp%-environment sp)) (o (sp%-orientation sp)))
    (%sp-head-poll)
    (%m env "setListenerPosition:" :void (float x 1.0) (float y 1.0) (float z 1.0))
    (multiple-value-bind (f2 u2) (%turned-by-head f u)
      (loop for v in (append f2 u2) for i from 0 do (setf (aref o i) (float v 1.0))))
    ;; six floats are more than a struct passed in registers: it goes by its address
    (%m env "setListenerVectorOrientation:" :void o)
    1))

(defun %sp-stop (voice)
  (let* ((sp *sp*) (player (gethash voice (sp%-voices sp))))
    (when player
      (remhash voice (sp%-voices sp))
      (%m player "stop" :void)
      (%m (sp%-engine sp) "detachNode:" :void player)
      (kiln-c:objc-release player))
    (if player 1 0)))

;; THE HEAD, READ HERE: the AirPods' attitude (CMHeadphoneMotionManager) turns the listener -- from its neutral pose,
;; where it was when following began or was recentered; the first half second settles it (the first reports are
;; still finding the head).  A TV has no headphone motion: there the environment's own following is used.

(defun %sp-head-manager ()
  (let ((sp *sp*))
    (or (sp%-head sp)
        (and (plusp (kiln-c:objc-class "CMHeadphoneMotionManager"))
             (setf (sp%-head sp) (%new-object "CMHeadphoneMotionManager"))))))

(defun %sp-head (on)
  (let ((m (%sp-head-manager)) (sp *sp*))
    (cond ((null m)
           (when (%m (sp%-environment sp) "respondsToSelector:" :bool (kiln-c:objc-sel "setListenerHeadTrackingEnabled:"))
             (%m (sp%-environment sp) "setListenerHeadTrackingEnabled:" :void (if on 1 0))))
          (on
           (when (and (%m m "isDeviceMotionAvailable" :bool) (not (%m m "isDeviceMotionActive" :bool)))
             (unless (sp%-head-block sp) (setf (sp%-head-block sp) (kiln-c:c-block 64 :retain '(1))))
             (%sp-head-recenter)
             (%m m "startDeviceMotionUpdatesToQueue:withHandler:" :void
                 (%m (kiln-c:objc-class "NSOperationQueue") "mainQueue" :pointer) (sp%-head-block sp))))
          (t (%m m "stopDeviceMotionUpdates" :void)
             (setf (sp%-yaw sp) 0d0 (sp%-pitch sp) 0d0 (sp%-roll sp) 0d0)))
    1))

(defun %sp-head-recenter ()
  (let ((sp *sp*))
    (when (sp%-reference sp) (kiln-c:objc-release (sp%-reference sp)))
    (setf (sp%-reference sp) nil (sp%-settle-until sp) (+ (%now-s) 0.5d0))
    1))

(defun %sp-head-poll ()
  "The headphones' reports since the last look: the newest sets the head's yaw, pitch and roll."
  (let* ((sp *sp*) (b (sp%-head-block sp)))
    (when b
      (let ((calls (kiln-c:c-ring-take (kiln-c:c-block-ring b) (sp%-head-reader sp))))
        (loop for (call . more) on calls
              do (let ((motion (second call)))
                   (when (and (null more) (plusp motion))
                     (let ((a (kiln-c:objc-send motion "attitude" :pointer)))
                       (when (or (null (sp%-reference sp)) (< (%now-s) (sp%-settle-until sp)))
                         (when (sp%-reference sp) (kiln-c:objc-release (sp%-reference sp)))
                         (setf (sp%-reference sp) (kiln-c:objc-send a "copy" :pointer)))
                       (let ((relative (kiln-c:objc-send a "copy" :pointer)))
                         (kiln-c:objc-send relative "multiplyByInverseOfAttitude:" :void (sp%-reference sp))
                         (setf (sp%-yaw sp) (kiln-c:objc-send relative "yaw" :double)
                               (sp%-pitch sp) (kiln-c:objc-send relative "pitch" :double)
                               (sp%-roll sp) (kiln-c:objc-send relative "roll" :double))
                         (kiln-c:objc-release relative))))
                   (kiln-c:objc-release motion)))))))

(defun %sp-head-attitude ()
  (%sp-head-poll)
  (let ((m (%sp-head-manager)) (sp *sp*))
    (and m (%m m "isDeviceMotionActive" :bool) (values (sp%-yaw sp) (sp%-pitch sp) (sp%-roll sp)))))

(defun %sp-head-permission ()
  (if (zerop (kiln-c:objc-class "CMHeadphoneMotionManager"))
      :not-needed
      (case (kiln-c:objc-send (kiln-c:objc-class "CMHeadphoneMotionManager") "authorizationStatus" :s64)
        (0 :not-asked) (3 :allowed) (t :refused))))
) ; #+kiln-c

(defmacro %either (here swift)
  #+kiln-c `(if (find-package "KILN-C") ,here ,swift)
  #-kiln-c (declare (ignore here))
  #-kiln-c swift)

(defun spatial-open ()
  "The platform's 3D sound renderer: T when it is there and running."
  (%either (or *spatial* (setf *spatial* (and (%sp-start) t))) (%swift-spatial-open)))

(defun %spatial-sound (sound)
  (%either (or (gethash sound *spatial-sounds*)
               (setf (gethash sound *spatial-sounds*) (%sp-sound sound (length sound) *rate*)))
           (%swift-spatial-sound sound)))

(defun spatial-voice (sound &key loop)
  "SOUND (a TONE or PLUCK) playing in 3D, at the listener until placed: a voice, or NIL."
  (%either (when (spatial-open) (let ((v (%sp-voice (%spatial-sound sound) loop))) (and (plusp v) v)))
           (%swift-spatial-voice sound :loop loop)))

(defun spatial-place (voice x y z &key (gain 1.0))
  (%either (if *sp* (%sp-place voice x y z gain) 0) (%swift-spatial-place voice x y z :gain gain)))

(defun spatial-listener (x y z yaw &optional (pitch 0.0))
  "The listener at X Y Z, facing YAW (about the vertical; 0 is down -Z, positive turns left) and PITCH (up)."
  (%either (if (null *sp*) 0 (let ((cp (cos pitch)))
             (%sp-listener x y z
                           (list (* -1 (sin yaw) cp) (sin pitch) (* -1 (cos yaw) cp))
                           ;; up: perpendicular to forward, in the plane of forward and the world's up
                           (list (* (sin yaw) (sin pitch)) cp (* (cos yaw) (sin pitch))))))
           (%swift-spatial-listener x y z yaw pitch)))

(defun spatial-stop (voice) (%either (if *sp* (%sp-stop voice) 0) (%swift-spatial-stop voice)))

(defun spatial-volume (v)
  (%either (progn (when *sp* (%m (sp%-environment *sp*) "setOutputVolume:" :void (float (max 0.0 (min 1.0 v)) 1.0))) 1)
           (%swift-spatial-volume v)))

(defun spatial-head (on)
  "Follow the listener's head through their headphones (ON), or stop.  On a phone the first time asks for Motion &
   Fitness: see SPATIAL-HEAD-PERMISSION."
  (%either (if (or *sp* (%sp-start)) (%sp-head on) 0) (%swift-spatial-head on)))

(defun spatial-head-permission ()
  (%either (%sp-head-permission) (%swift-spatial-head-permission)))

(defun spatial-head-attitude ()
  "The listener's head as the headphones report it: (values yaw pitch roll) in radians -- yaw from where it was when
   following began, positive turning left; pitch positive looking up -- or NIL when nothing is following it."
  (%either (and *sp* (%sp-head-attitude)) (%swift-spatial-head-attitude)))

(defun spatial-head-recenter ()
  "Where the head faces now is ahead."
  (%either (if *sp* (%sp-head-recenter) 0) (%swift-spatial-head-recenter)))
