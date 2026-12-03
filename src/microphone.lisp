;;;; microphone.lisp -- the microphone's own sound, from Lisp: mono signed 16-bit samples, the speaker's format, at
;;;; the rate asked for.  Where Lisp calls C (darwin-c.lisp, :KILN-C: the phone and the Mac) it is made here, from
;;;; AVAudioEngine: the input's tap records each buffer it is handed (retained, into a block's ring -- the audio
;;;; thread never waits for Lisp), and each frame Lisp takes them, mixes them down to one channel, resamples them to
;;;; the rate asked for and keeps them.  Elsewhere it is modus's Swift (mic_*), through SWIFT-CALL.  Polled: read what
;;;; has come, once a frame or so; four seconds are kept waiting, and after that the oldest give way (MIC-DROPPED).
;;;;
;;;;   (mic-start &optional rate)   ask for the microphone (the first time), then capture at RATE Hz (48000)
;;;;   (mic-state)                  :off :asking :capturing :denied :failed
;;;;   (mic-read &optional buffer)  the samples waiting, into BUFFER (a (signed-byte 16) vector; one kept and reused
;;;;                                if none): (values buffer count)
;;;;   (mic-waiting)                how many samples are waiting
;;;;   (mic-level)                  the input level now, 0.0 to 1.0 (RMS)
;;;;   (mic-dropped)                samples lost since the start, read too slowly
;;;;   (mic-stop)

(defpackage #:kiln-mic
  (:use #:cl)
  (:export #:mic-start #:mic-state #:mic-read #:mic-waiting #:mic-level #:mic-dropped #:mic-stop))

(in-package #:kiln-mic)

;;; ---- made here, by C (the phone and the Mac) ------------------------------------------------------------------

#+kiln-c
(progn

(defstruct (mic (:conc-name mic%-)) (state :off) engine format (rate 48000) (from-rate 48000d0) (channels 1)
  permission (permission-reader (kiln-c:make-ring-reader))
  tap (tap-reader (kiln-c:make-ring-reader))
  ring (head 0) (count 0) (dropped 0) (level 0d0)
  (phase 1d0) (prev 0d0))                                ; the resampling: where the next sample falls, the last one

(defvar *mic* (make-mic))

(defun %framework (name)
  (kiln-c:c-library (format nil "/System/Library/Frameworks/~a.framework/~a" name name)))

(defun %main (object selector return &rest args)
  (kiln-c::%call-main (kiln-c:c-symbol "objc_msgSend") return (list* object (kiln-c:objc-sel selector) args)))

(defun %poll-mic ()
  "Each frame, while it is asked for or running: the permission's answer, then the buffers the tap has recorded.
   True when there is nothing more to do (it has stopped)."
  (let ((m *mic*))
    (case (mic%-state m)
      (:asking
       (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring (mic%-permission m)) (mic%-permission-reader m)))
         (if (logbitp 0 (second call)) (%mic-run m) (setf (mic%-state m) :denied)))
       (not (member (mic%-state m) '(:asking :capturing))))
      (:capturing
       (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring (mic%-tap m)) (mic%-tap-reader m)))
         (let ((buffer (second call)))                   ; retained as it was recorded
           (%mic-take m buffer)
           (kiln-c:objc-release buffer)))
       nil)
      (t t))))

(defun %mic-run (m)
  (%framework "AVFAudio")
  (let ((session-class (kiln-c:objc-class "AVAudioSession")))
    (unless (zerop session-class)                        ; the phone's: play and record, to the speaker, mixed
      (let ((session (%main session-class "sharedInstance" :pointer)))
        (%main session "setCategory:mode:options:error:" :bool (kiln-c:c-variable "AVAudioSessionCategoryPlayAndRecord")
               (kiln-c:c-variable "AVAudioSessionModeDefault") (logior 1 8 32) 0)   ; mix, speaker, A2DP
        (%main session "setActive:error:" :bool 1 0))))
  (let* ((engine (%main (%main (kiln-c:objc-class "AVAudioEngine") "alloc" :pointer) "init" :pointer))
         (input (%main engine "inputNode" :pointer))
         (format (%main input "outputFormatForBus:" :retained 0))
         (rate (if (zerop format) 0d0 (%main format "sampleRate" :double))))
    (if (<= rate 0)
        (progn (format t "~&microphone: no input to capture~%")
               (kiln-c:objc-release format) (kiln-c:objc-release engine)
               (setf (mic%-state m) :failed))
        (progn
          (setf (mic%-ring m) (make-array (* 4 (mic%-rate m)) :element-type '(signed-byte 16) :initial-element 0)
                (mic%-head m) 0 (mic%-count m) 0 (mic%-dropped m) 0 (mic%-phase m) 1d0 (mic%-prev m) 0d0
                (mic%-from-rate m) rate (mic%-channels m) (%main format "channelCount" :u32)
                (mic%-format m) format)
          (unless (mic%-tap m)                            ; (block buffer when), the buffer retained: 256, five seconds
            (setf (mic%-tap m) (kiln-c:c-block 256 :retain '(1))))
          (setf (mic%-tap-reader m) (kiln-c:make-ring-reader))
          (kiln-c:c-ring-take (kiln-c:c-block-ring (mic%-tap m)) (mic%-tap-reader m))   ; from now
          (%main input "installTapOnBus:bufferSize:format:block:" :void 0 1024 format (mic%-tap m))
          (%main engine "prepare" :void)
          (if (%main engine "startAndReturnError:" :bool 0)
              (setf (mic%-engine m) engine (mic%-state m) :capturing)
              (progn (format t "~&microphone: the microphone does not start~%")
                     (%main input "removeTapOnBus:" :void 0)
                     (kiln-c:objc-release engine)
                     (setf (mic%-state m) :failed)))))))

(defun %mic-put (m sample)
  (let* ((ring (mic%-ring m)) (cap (length ring)))
    (when (= (mic%-count m) cap)                         ; the oldest gives way
      (setf (mic%-head m) (mod (1+ (mic%-head m)) cap))
      (decf (mic%-count m))
      (incf (mic%-dropped m)))
    (setf (aref ring (mod (+ (mic%-head m) (mic%-count m)) cap)) sample)
    (incf (mic%-count m))))

(defun %mic-take (m buffer)
  "BUFFER's frames (an AVAudioPCMBuffer of floats, a channel apiece): its level, and its samples mixed to one channel
   and resampled -- linearly, carrying the last sample and the phase from one buffer to the next -- into the ring."
  (let* ((n (kiln-c:objc-send buffer "frameLength" :u32))
         (data (kiln-c:objc-send buffer "floatChannelData" :pointer))
         (channels (max 1 (mic%-channels m))))
    (when (and (plusp n) (plusp data))
      (let ((mono (make-array (1+ n) :element-type 'double-float :initial-element 0d0))
            (pointers (loop for c below channels collect (kiln-c:c-ref data (* 8 c))))
            (sum 0d0))
        (setf (aref mono 0) (mic%-prev m))
        (loop for p in pointers for c from 0
              do (dotimes (i n)
                   (let ((v (float (kiln-c::%bits-single (kiln-c:c-ref-u32 p (* 4 i))) 1d0)))
                     (when (zerop c) (incf sum (* v v)))
                     (incf (aref mono (1+ i)) (/ v channels)))))
        (setf (mic%-level m) (sqrt (/ sum n)))
        (let ((step (/ (mic%-from-rate m) (mic%-rate m))) (pos (mic%-phase m)))
          (loop while (< pos n)
                do (let* ((i (floor pos)) (f (- pos i))
                          (v (+ (aref mono i) (* f (- (aref mono (1+ i)) (aref mono i))))))
                     (%mic-put m (max -32768 (min 32767 (round (* v 32767)))))
                     (incf pos step)))
          (setf (mic%-phase m) (- pos n) (mic%-prev m) (aref mono n)))))))

(defun mic-start (&optional (rate 48000))
  "Ask for the microphone and capture from it at RATE Hz.  MIC-STATE says when it has started (or may not)."
  (let ((m *mic*))
    (unless (member (mic%-state m) '(:asking :capturing))
      (%framework "AVFAudio")
      (setf (mic%-state m) :asking (mic%-rate m) (if (plusp rate) rate 48000))
      (unless (mic%-permission m) (setf (mic%-permission m) (kiln-c:c-block 4)))
      (kiln-c:c-ring-take (kiln-c:c-block-ring (mic%-permission m)) (mic%-permission-reader m))   ; from now
      (kiln-c:objc-send (kiln-c:objc-class "AVAudioApplication") "requestRecordPermissionWithCompletionHandler:" :void
                        (mic%-permission m))
      (kiln-swift:add-poller '%poll-mic))
    t))

(defun mic-state () (mic%-state *mic*))

(defvar *samples* nil "The buffer MIC-READ reads into when given none: a second at 48 kHz, kept and reused.")

(defun mic-read (&optional buffer)
  "The samples waiting, oldest first, into BUFFER (default: one kept and reused -- copy what is to be kept), as many
   as fit: (values buffer count)."
  (let* ((buf (or buffer *samples*
                  (setf *samples* (make-array 48000 :element-type '(signed-byte 16) :initial-element 0))))
         (m *mic*) (ring (mic%-ring m)) (n (if ring (min (length buf) (mic%-count m)) 0)))
    (dotimes (i n) (setf (aref buf i) (aref ring (mod (+ (mic%-head m) i) (length ring)))))
    (when (plusp n)
      (setf (mic%-head m) (mod (+ (mic%-head m) n) (length ring)))
      (decf (mic%-count m) n))
    (values buf n)))

(defun mic-waiting () (mic%-count *mic*))
(defun mic-dropped () (mic%-dropped *mic*))

(defun mic-level ()
  "The input level now, as RMS of full scale: 0.0 silence, 1.0 the loudest."
  (float (min 1d0 (mic%-level *mic*)) 1.0))

(defun mic-stop ()
  (let ((m *mic*))
    (when (mic%-engine m)
      (%main (mic%-engine m) "stop" :void)
      (%main (%main (mic%-engine m) "inputNode" :pointer) "removeTapOnBus:" :void 0)
      (kiln-c:objc-release (mic%-engine m))
      (setf (mic%-engine m) nil))
    (when (mic%-format m) (kiln-c:objc-release (mic%-format m)) (setf (mic%-format m) nil))
    (when (mic%-tap m)                                     ; what was recorded and not taken: let go
      (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring (mic%-tap m)) (mic%-tap-reader m)))
        (kiln-c:objc-release (second call))))
    (setf (mic%-level m) 0d0)
    (unless (eq (mic%-state m) :denied) (setf (mic%-state m) :off))
    t))

) ; #+kiln-c

;;; ---- elsewhere, modus's Swift -----------------------------------------------------------------------------------

#-kiln-c
(progn

(defun mic-start (&optional (rate 48000))
  "Ask for the microphone and capture from it at RATE Hz.  MIC-STATE says when it has started (or may not)."
  (kiln-swift:swift-call "mic_start" rate)
  t)

(defun mic-state ()
  (case (kiln-swift:swift-call "mic_state")
    (0 :off) (1 :asking) (2 :capturing) (3 :denied) (t :failed)))

(defvar *samples* nil "The buffer MIC-READ reads into when given none: a second at 48 kHz, kept and reused.")

(defun mic-read (&optional buffer)
  "The samples waiting, oldest first, into BUFFER (default: one kept and reused -- copy what is to be kept), as many
   as fit: (values buffer count)."
  (let ((buf (or buffer
                 *samples*
                 (setf *samples* (make-array 48000 :element-type '(signed-byte 16) :initial-element 0)))))
    (values buf (kiln-swift:swift-call "mic_read" (kiln-swift::%addr buf) (length buf)))))

(defun mic-waiting () (kiln-swift:swift-call "mic_waiting"))

(defun mic-dropped () (kiln-swift:swift-call "mic_dropped"))

(defun mic-level ()
  "The input level now, as RMS of full scale: 0.0 silence, 1.0 the loudest."
  (/ (kiln-swift:swift-call "mic_level") 1000000.0))

(defun mic-stop () (kiln-swift:swift-call "mic_stop") t)

) ; #-kiln-c
