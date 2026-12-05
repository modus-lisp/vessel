;;;; camera.lisp -- the camera, from Lisp: a live preview, the frames themselves, a photo, a video.  On the phone it is
;;;; made here, from AVFoundation by C (darwin-c.lisp): the capture session's delegate is a recorder, whose calls --
;;;; a frame, a photo, a recording begun or ended -- are taken each frame, the latest frame kept and the rest let go,
;;;; so the capture queue never waits for Lisp.  On the Mac it is made here too where the image makes its window (the
;;;; host built with no Apple tool: vessel's mac-host.lisp, the preview an AppKit view of mac-ui.lisp's); elsewhere on
;;;; the Mac it is still modus's Camera.swift (cam_*), through SWIFT-CALL.
;;;;
;;;;   (camera-names)                    -> ("FaceTime HD Camera" ...)
;;;;   (camera-open &optional index)     -> cam; then a :camera event, value 1 (allowed) or 0 -- the first open asks
;;;;   (camera-preview cam x y w h)      -> a UI handle: the camera, live, in the window
;;;;   (camera-frame cam)                -> the latest frame: a byte vector of BGRA rows, its width, its height
;;;;                                        (three values); NIL when none has come since the last one read
;;;;   (camera-photo cam path)           a JPEG at PATH; then :photo, value the path ("" if it failed)
;;;;   (camera-record cam path)          video (with sound, if the microphone may be used) to PATH, a .mov; then
;;;;                                        :recording, value the path, once it has started (a second or so later)
;;;;   (camera-stop cam)                 the recording ends; then :recorded, value the path ("" if it failed)
;;;;   (camera-close cam)
;;;;   (camera-folder)                   the app's own folder, where a photo or a video can go

(defpackage #:kiln-camera
  (:use #:cl)
  (:export #:camera-names #:camera-open #:camera-preview #:camera-frame #:camera-photo #:camera-record
           #:camera-stop #:camera-close #:camera-folder))

(in-package #:kiln-camera)

(defun %read-text (name &optional (cap 4096))
  "The UTF-8 text the Swift function NAME writes into a buffer, as a string (\"\" for none)."
  (let* ((buf (make-array cap :element-type '(unsigned-byte 8) :initial-element 0))
         (n (kiln-swift:swift-call name buf cap)))
    (cond ((zerop n) "")
          ((> n cap) (%read-text name n))
          (t (seal:utf8-decode buf :end n)))))

(defun %text-call (name cam text)
  (let ((b (kiln-swift::%octets text)))
    (kiln-swift:swift-call name cam (kiln-swift::%addr b) (length b))))

(defun %swift-camera-names ()
  "The cameras there are, by name, in the order CAMERA-OPEN numbers them."
  (let ((text (%read-text "cam_devices")))
    (when (plusp (length text))
      (loop with start = 0
            for end = (position #\Newline text :start start)
            collect (subseq text start end)
            while end
            do (setf start (1+ end))))))

(defun %swift-camera-open (&optional (index 0))
  "Camera INDEX (0, the first), a handle; NIL if there is no such camera.  A :camera event says whether it may be used."
  (let ((cam (kiln-swift:swift-call "cam_open" index)))
    (if (zerop cam) nil cam)))

(defun %swift-camera-preview (cam x y w h)
  "A live preview of CAM in the window, at X Y, W x H points: a UI handle."
  (kiln-swift:swift-call "cam_preview_new" cam x y w h))

(defvar *frame* nil "The buffer the frames are read into, kept and reused: a frame is megabytes.")

(defun %swift-camera-frame (cam)
  "The latest frame: (values bytes width height), the bytes BGRA rows (reused by the next call: copy to keep); NIL
   when no frame has come since the last one read."
  (let* ((size (kiln-swift:swift-call "cam_frame_size" cam))
         (w (logand size #xFFFF))
         (h (ash size -16))
         (need (* w h 4)))
    (when (plusp need)
      (unless (and *frame* (>= (length *frame*) need))
        (setf *frame* (make-array need :element-type '(unsigned-byte 8) :initial-element 0)))
      (let ((n (kiln-swift:swift-call "cam_frame" cam (kiln-swift::%addr *frame*) (length *frame*))))
        ;; 0: nothing new; more than the buffer: the camera changed size between the two calls (next time)
        (when (and (plusp n) (= n need))
          (values *frame* w h))))))

(defun %swift-camera-photo (cam path)
  "A still from CAM, as a JPEG at PATH; a :photo event follows, its value the path, or \"\" if it failed."
  (%text-call "cam_photo" cam path))

(defun %swift-camera-record (cam path)
  "Start recording video from CAM to PATH (a .mov), with sound if the microphone may be used.  A :recording event
   follows when it has started: the first second or so is not in it."
  (%text-call "cam_record" cam path))

(defun %swift-camera-stop (cam)
  "Stop recording; a :recorded event follows, its value the path, or \"\" if it failed."
  (kiln-swift:swift-call "cam_stop" cam))

(defun %swift-camera-close (cam)
  (kiln-swift:swift-call "cam_close" cam))

(defun camera-folder ()
  "The app's own folder (the phone's Documents; on a Mac, its folder in Application Support)."
  (%read-text "files_documents"))

;;; ---- made here (the phone) ------------------------------------------------------------------------------------

(defun %here-p ()
  "The camera made from Lisp: where Lisp calls C and UIKit is there to show its preview -- or AppKit, in the window
   the image made (mac-host.lisp's)."
  (and (find-package "KILN-C")
       (or (plusp (funcall (find-symbol "OBJC-CLASS" "KILN-C") "UIView"))
           (let ((mac (find-symbol "ACTIVE-P" "KILN-MAC-UI"))) (and mac (funcall mac))))))

(defun %mac-p () (zerop (funcall (find-symbol "OBJC-CLASS" "KILN-C") "UIView")))

#+kiln-c
(progn

(defstruct (cam (:conc-name cam%-)) handle device session frames photos movie delegate (reader (kiln-c:make-ring-reader))
  (latest 0) photo-path recording audio-added)

(defvar *cams* (make-hash-table) "a camera's handle: its CAM")
(defvar *next-cam* (make-array 1 :initial-element 3000000))

(defmacro with-objects ((&rest bindings) &body body)
  `(let ,bindings (unwind-protect (progn ,@body) (mapc #'kiln-c:objc-release (list ,@(mapcar #'first bindings))))))

(defun %main (object selector return &rest args)
  (kiln-c::%call-main (kiln-c:c-symbol "objc_msgSend") return (list* object (kiln-c:objc-sel selector) args)))
(defun %cls (name) (kiln-c:objc-class name))
(defun %ns (text) (kiln-c:objc-retain (kiln-c:with-autorelease-pool () (kiln-c:objc-retain (kiln-c:objc-string text)))))
(defun %lisp-text (ns) (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))
(defun %new (class &optional (init "init") &rest args)
  (kiln-c::%call-main (kiln-c:c-symbol "objc_msgSend") :pointer
                      (list* (%main (%cls class) "alloc" :pointer) (kiln-c:objc-sel init) args)))

(defun %delegate-class ()
  (kiln-c:c-library "/System/Library/Frameworks/AVFoundation.framework/AVFoundation")
  (kiln-c:objc-define-recorder-class
   "ModusCameraDelegate" nil
   ;; the sample buffer named an object (@), so the recorder keeps it (a CF object is one) until Lisp has read it
   '(("captureOutput:didOutputSampleBuffer:fromConnection:" . "v@:@@@")
     ("captureOutput:didFinishProcessingPhoto:error:" . "v@:@@@")
     ("captureOutput:didStartRecordingToOutputFileAtURL:fromConnections:" . "v@:@@@")
     ("captureOutput:didFinishRecordingToOutputFileAtURL:fromConnections:error:" . "v@:@@@@"))))

(defun %devices ()
  "The cameras (AVCaptureDevices, the session's own): wide, ultra-wide, telephoto -- a Mac's built in, plugged in,
   or a phone nearby (Continuity Camera)."
  (%delegate-class)
  (with-objects ((types (let ((a (%main (%cls "NSMutableArray") "array" :retained)))
                          (dolist (v (if (%mac-p)
                                         '("AVCaptureDeviceTypeBuiltInWideAngleCamera" "AVCaptureDeviceTypeExternal"
                                           "AVCaptureDeviceTypeContinuityCamera")
                                         '("AVCaptureDeviceTypeBuiltInWideAngleCamera" "AVCaptureDeviceTypeBuiltInUltraWideCamera"
                                           "AVCaptureDeviceTypeBuiltInTelephotoCamera")))
                            (let ((c (kiln-c:c-variable v))) (unless (zerop c) (%main a "addObject:" :void c))))
                          a)))
    (let ((discovery (%main (%cls "AVCaptureDeviceDiscoverySession") "discoverySessionWithDeviceTypes:mediaType:position:"
                            :retained types (kiln-c:c-variable "AVMediaTypeVideo") 0)))
      (prog1 (with-objects ((devices (%main discovery "devices" :retained)))
               (loop for i below (%main devices "count" :u64)
                     collect (kiln-c:objc-retain (%main devices "objectAtIndex:" :pointer i))))
        (kiln-c:objc-release discovery)))))

(defun %camera-names ()
  (let ((devices (%devices)))
    (prog1 (mapcar (lambda (d) (with-objects ((n (%main d "localizedName" :retained))) (%lisp-text n))) devices)
      (mapc #'kiln-c:objc-release devices))))

(defun %access (media then)
  "THEN with whether MEDIA (\"AVMediaTypeVideo\", ...) may be used -- asked, the first time."
  (let* ((type (kiln-c:c-variable media))
         (status (%main (%cls "AVCaptureDevice") "authorizationStatusForMediaType:" :s64 type)))
    (case status
      (3 (funcall then t))                                         ; authorized
      (0 (let ((b (kiln-c:c-block 2)) (reader (kiln-c:make-ring-reader)))   ; not determined: asked
           (%main (%cls "AVCaptureDevice") "requestAccessForMediaType:completionHandler:" :void type b)
           (kiln-swift:add-poller (lambda ()
                                    (let ((call (first (kiln-c:c-ring-take (kiln-c:c-block-ring b) reader))))
                                      (when call (funcall then (logbitp 0 (second call))) t))))))
      (t (funcall then nil)))))

(defun %start (c)
  "The session: the camera in, frames and photos out (the movie's output is swapped in to record).  startRunning
   blocks until the camera is up: a thread of its own calls it."
  (let ((session (cam%-session c)))
    (%main session "beginConfiguration" :void)
    (let ((preset (kiln-c:c-variable "AVCaptureSessionPreset1280x720")))
      (when (%main session "canSetSessionPreset:" :bool preset) (%main session "setSessionPreset:" :void preset)))
    (let ((input (%main (%cls "AVCaptureDeviceInput") "deviceInputWithDevice:error:" :retained (cam%-device c) 0)))
      (when (and (plusp input) (%main session "canAddInput:" :bool input)) (%main session "addInput:" :void input))
      (kiln-c:objc-release input))
    (let ((frames (cam%-frames c)))
      (with-objects ((bgra (%main (%cls "NSNumber") "numberWithUnsignedInt:" :retained #x42475241)))   ; 'BGRA'
        (with-objects ((d (%main (%cls "NSDictionary") "dictionaryWithObject:forKey:" :retained
                                 bgra (kiln-c:c-variable "kCVPixelBufferPixelFormatTypeKey"))))
          (%main frames "setVideoSettings:" :void d)))
      (%main frames "setAlwaysDiscardsLateVideoFrames:" :void 1)
      (%main frames "setSampleBufferDelegate:queue:" :void (cam%-delegate c)
             (kiln-c:c-call "dispatch_queue_create" :pointer (kiln-c::%octets "modus.camera") 0))
      (when (%main session "canAddOutput:" :bool frames) (%main session "addOutput:" :void frames)))
    (when (%main session "canAddOutput:" :bool (cam%-photos c)) (%main session "addOutput:" :void (cam%-photos c)))
    (%main session "commitConfiguration" :void)
    (let ((run (kiln-c:c-symbol "objc_msgSend")) (sel (kiln-c:objc-sel "startRunning")))
      (sb-thread:make-thread (lambda () (kiln-c:c-call run :void session sel)) :name "camera"))))

(defun %poll-cam (c)
  "C's recorded calls: the newest frame kept (the rest let go), photos written, recordings begun and ended."
  (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (cam%-delegate c)) (cam%-reader c)))
    (let ((name (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call)))) (keep nil))
      (cond ((string= name "captureOutput:didOutputSampleBuffer:fromConnection:")
             (unless (zerop (cam%-latest c)) (kiln-c:objc-release (cam%-latest c)))
             (setf (cam%-latest c) (fourth call) keep t))
            ((string= name "captureOutput:didFinishProcessingPhoto:error:")
             (let* ((path (or (cam%-photo-path c) "")) (photo (fourth call)) (written ""))
               (setf (cam%-photo-path c) nil)
               (when (zerop (fifth call))
                 (let ((data (kiln-c:objc-send photo "fileDataRepresentation" :pointer)))
                   (when (and (plusp data)
                              (with-objects ((p (%ns path))) (kiln-c:objc-send data "writeToFile:atomically:" :bool p 1)))
                     (setf written path))))
               (kiln-swift::%deliver :photo (cam%-handle c) written)))
            ((string= name "captureOutput:didStartRecordingToOutputFileAtURL:fromConnections:")
             (kiln-swift::%deliver :recording (cam%-handle c)
                                   (with-objects ((p (kiln-c:objc-send (fourth call) "path" :retained))) (%lisp-text p))))
            ((string= name "captureOutput:didFinishRecordingToOutputFileAtURL:fromConnections:error:")
             ;; an error can still leave a playable file (the disk filled): its user info says so
             (let* ((err (sixth call))
                    (ok (or (zerop err)
                            (let ((v (kiln-c:objc-send (kiln-c:objc-send err "userInfo" :pointer) "objectForKey:" :pointer
                                                       (kiln-c:c-variable "AVErrorRecordingSuccessfullyFinishedKey"))))
                              (and (plusp v) (kiln-c:objc-send v "boolValue" :bool)))))
                   (path (with-objects ((p (kiln-c:objc-send (fourth call) "path" :retained))) (%lisp-text p))))
               (%swap c nil)
               (setf (cam%-recording c) nil)
               (kiln-swift::%deliver :recorded (cam%-handle c) (if ok path "")))))
      ;; the frame's sample buffer stays (the newest); everything else the recorder kept goes now
      (if keep
          (progn (kiln-c:objc-release (third call)) (kiln-c:objc-release (fifth call)))
          (kiln-c:objc-release-recorded call))))
  (null (gethash (cam%-handle c) *cams*)))

(defun %swap (c movie)
  "The phone cannot record a movie and hand out frames at once: MOVIE, the movie's output in place of the frames' (and
   the microphone's sound, the first time it may be used); else the frames' back."
  (let ((session (cam%-session c)))
    (%main session "beginConfiguration" :void)
    (if movie
        (progn
          (when (and (not (cam%-audio-added c))
                     (= 3 (%main (%cls "AVCaptureDevice") "authorizationStatusForMediaType:" :s64 (kiln-c:c-variable "AVMediaTypeAudio"))))
            (let* ((mic (%main (%cls "AVCaptureDevice") "defaultDeviceWithMediaType:" :retained (kiln-c:c-variable "AVMediaTypeAudio")))
                   (input (if (zerop mic) 0 (%main (%cls "AVCaptureDeviceInput") "deviceInputWithDevice:error:" :retained mic 0))))
              (kiln-c:objc-release mic)
              (when (and (plusp input) (%main session "canAddInput:" :bool input))
                (%main session "addInput:" :void input)
                (setf (cam%-audio-added c) t))
              (kiln-c:objc-release input)))
          (%main session "removeOutput:" :void (cam%-frames c))
          (when (%main session "canAddOutput:" :bool (cam%-movie c)) (%main session "addOutput:" :void (cam%-movie c))))
        (progn
          (%main session "removeOutput:" :void (cam%-movie c))
          (when (%main session "canAddOutput:" :bool (cam%-frames c)) (%main session "addOutput:" :void (cam%-frames c)))))
    (%main session "commitConfiguration" :void)))

(defun %camera-open (index)
  (let* ((devices (%devices)) (device (nth index devices)))
    (dolist (d devices) (unless (eql d device) (kiln-c:objc-release d)))
    (if (null device)
        nil
        (let* ((h (prog1 (svref *next-cam* 0) (incf (svref *next-cam* 0))))
               (c (make-cam :handle h :device device :session (%new "AVCaptureSession")
                            :frames (%new "AVCaptureVideoDataOutput") :photos (%new "AVCapturePhotoOutput")
                            :movie (%new "AVCaptureMovieFileOutput")
                            :delegate (kiln-c:objc-recorder (%delegate-class) 16))))
          (setf (gethash h *cams*) c)
          (%access "AVMediaTypeVideo"
                   (lambda (allowed)
                     (when allowed (%start c))
                     (kiln-swift::%deliver :camera h (if allowed 1 0))))
          (kiln-swift:add-poller (lambda () (%poll-cam c)))
          h))))

(defun %camera-preview (cam x y w h)
  (let ((c (gethash cam *cams*)))
    (cond
      ((null c) 0)
      ((%mac-p)
       ;; a layer-hosting view: the preview layer is its layer (Camera.swift's CameraPreview on a Mac)
       (let ((v (%new "NSView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)))
             (layer (%main (%cls "AVCaptureVideoPreviewLayer") "layerWithSession:" :retained (cam%-session c))))
         (%main layer "setVideoGravity:" :void (kiln-c:c-variable "AVLayerVideoGravityResizeAspectFill"))
         (%main v "setLayer:" :void layer)
         (%main v "setWantsLayer:" :void 1)
         (kiln-c:objc-release layer)
         (funcall (find-symbol "%ADOPT" "KILN-MAC-UI") v :camera)))
      (t
        (let ((v (%new "UIView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)))
              (layer (%main (%cls "AVCaptureVideoPreviewLayer") "layerWithSession:" :retained (cam%-session c))))
          (%main layer "setVideoGravity:" :void (kiln-c:c-variable "AVLayerVideoGravityResizeAspectFill"))
          (%main layer "setFrame:" :void 0d0 0d0 (float w 1d0) (float h 1d0))
          (%main (%main v "layer" :pointer) "addSublayer:" :void layer)
          (kiln-c:objc-release layer)
          (funcall (find-symbol "%ADOPT" "KILN-UI") v :view))))))

(defun %camera-frame (cam)
  (let ((c (gethash cam *cams*)))
    (when (and c (plusp (cam%-latest c)))
      (let* ((sample (shiftf (cam%-latest c) 0))
             (pixels (kiln-c:c-call "CMSampleBufferGetImageBuffer" :pointer sample)))
        (unwind-protect
             (unless (zerop pixels)
               (kiln-c:c-call "CVPixelBufferLockBaseAddress" :s32 pixels 1)
               (unwind-protect
                    (let* ((base (kiln-c:c-call "CVPixelBufferGetBaseAddress" :pointer pixels))
                           (w (kiln-c:c-call "CVPixelBufferGetWidth" :u64 pixels))
                           (h (kiln-c:c-call "CVPixelBufferGetHeight" :u64 pixels))
                           (row (kiln-c:c-call "CVPixelBufferGetBytesPerRow" :u64 pixels))
                           (need (* w h 4)))
                      (when (and (plusp base) (plusp need))
                        (unless (and *frame* (>= (length *frame*) need))
                          (setf *frame* (make-array need :element-type '(unsigned-byte 8) :initial-element 0)))
                        (if (= row (* w 4))
                            (kiln-c:c-copy-out base *frame* :start 0 :end need)
                            (dotimes (y h)
                              (kiln-c:c-copy-out (+ base (* y row)) *frame* :start (* y w 4) :end (* (1+ y) w 4))))
                        (values *frame* w h)))
                 (kiln-c:c-call "CVPixelBufferUnlockBaseAddress" :s32 pixels 1)))
          (kiln-c:objc-release sample))))))

(defun %camera-photo (cam path)
  (let ((c (gethash cam *cams*)))
    (cond ((or (null c) (cam%-photo-path c) (not (%main (cam%-session c) "isRunning" :bool)))
           (when c (kiln-swift::%deliver :photo cam "")))
          (t (setf (cam%-photo-path c) path)
             (with-objects ((jpeg (%main (%cls "NSDictionary") "dictionaryWithObject:forKey:" :retained
                                         (kiln-c:c-variable "AVVideoCodecTypeJPEG") (kiln-c:c-variable "AVVideoCodecKey"))))
               (with-objects ((settings (%main (%cls "AVCapturePhotoSettings") "photoSettingsWithFormat:" :retained jpeg)))
                 (%main (cam%-photos c) "capturePhotoWithSettings:delegate:" :void settings (cam%-delegate c))))))
    1))

(defun %camera-record (cam path)
  (let ((c (gethash cam *cams*)))
    (when c
      (flet ((go ()
               ;; THE SESSION IS CHANGED only when it must be: a reconfiguration costs the movie's start a second
               (%swap c t)
               (ignore-errors (delete-file path))
               (with-objects ((p (%ns path)))
                 (with-objects ((url (kiln-c:objc-send (%cls "NSURL") "fileURLWithPath:" :retained p)))
                   (setf (cam%-recording c) t)
                   (%main (cam%-movie c) "startRecordingToOutputFileURL:recordingDelegate:" :void url (cam%-delegate c))))))
        (if (zerop (%main (%cls "AVCaptureDevice") "authorizationStatusForMediaType:" :s64 (kiln-c:c-variable "AVMediaTypeAudio")))
            (%access "AVMediaTypeAudio" (lambda (allowed) (declare (ignore allowed)) (go)))
            (go))))
    1))

(defun %camera-stop (cam)
  (let ((c (gethash cam *cams*)))
    (when (and c (%main (cam%-movie c) "isRecording" :bool)) (%main (cam%-movie c) "stopRecording" :void))
    0))

(defun %camera-close (cam)
  (let ((c (gethash cam *cams*)))
    (when c
      (remhash cam *cams*)
      (when (%main (cam%-movie c) "isRecording" :bool) (%main (cam%-movie c) "stopRecording" :void))
      (let ((run (kiln-c:c-symbol "objc_msgSend")) (sel (kiln-c:objc-sel "stopRunning")) (session (cam%-session c)))
        (sb-thread:make-thread (lambda () (kiln-c:c-call run :void session sel)) :name "camera off"))
      (unless (zerop (cam%-latest c)) (kiln-c:objc-release (shiftf (cam%-latest c) 0))))
    0))
) ; #+kiln-c

;;; ---- the calls: here, or Swift's -------------------------------------------------------------------------------

(defmacro %either (here swift)
  #+kiln-c `(if (%here-p) ,here ,swift)
  #-kiln-c (declare (ignore here))
  #-kiln-c swift)

(defun camera-names ()
  "The cameras there are, by name, in the order CAMERA-OPEN numbers them."
  (%either (%camera-names) (%swift-camera-names)))
(defun camera-open (&optional (index 0))
  "Camera INDEX (0, the first), a handle; NIL if there is no such camera.  A :camera event says whether it may be used."
  (%either (%camera-open index) (%swift-camera-open index)))
(defun camera-preview (cam x y w h)
  "A live preview of CAM in the window, at X Y, W x H points: a UI handle."
  (%either (%camera-preview cam x y w h) (%swift-camera-preview cam x y w h)))
(defun camera-frame (cam)
  "The latest frame: (values bytes width height), the bytes BGRA rows (reused by the next call: copy to keep); NIL
   when no frame has come since the last one read."
  (%either (%camera-frame cam) (%swift-camera-frame cam)))
(defun camera-photo (cam path)
  "A still from CAM, as a JPEG at PATH; a :photo event follows, its value the path, or \"\" if it failed."
  (%either (%camera-photo cam path) (%swift-camera-photo cam path)))
(defun camera-record (cam path)
  "Start recording video from CAM to PATH (a .mov), with sound if the microphone may be used.  A :recording event
   follows when it has started: the first second or so is not in it."
  (%either (%camera-record cam path) (%swift-camera-record cam path)))
(defun camera-stop (cam)
  "Stop recording; a :recorded event follows, its value the path, or \"\" if it failed."
  (%either (%camera-stop cam) (%swift-camera-stop cam)))
(defun camera-close (cam) (%either (%camera-close cam) (%swift-camera-close cam)))
