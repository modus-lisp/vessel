;;;; android-services.lisp -- the phone's services behind vessel's calls on Android, as Speech.swift and its kin are
;;;; on an iPhone: what is not a view.  On top of android-host.lisp (its JNI, listeners and DEFSWIFT).
;;;;
;;;; SPEECH (speech.lisp's calls).  The voice is the platform's TextToSpeech, with whatever engine the device has: one
;;;; is made at the first call, and what is said (or said to a file) before its engine is up is said when it is (its
;;;; OnInitListener).  A device with no engine says nothing and stays "Ready" (Cuttlefish has none; for tests,
;;;; host/android/test-tts-apk.sh is one).  Saying to a file is
;;;; synthesizeToFile, its end an utterance's OnUtteranceCompletedListener.  The ear (ear_*) is not here yet: the
;;;; microphone needs a permission asked at run time, so it answers "the microphone did not start".

(in-package #:vessel-android)

;;; ---- the voice -------------------------------------------------------------------------------------------------------

(defvar *tts* nil "The TextToSpeech, once made.")
(defvar *tts-state* nil "NIL until its engine answers: then :OK or :FAILED.")
(defvar *tts-pending* nil "What was said before the engine was up, the latest only.")
(defvar *tts-files* (make-hash-table :test 'equal) "An utterance id -> (handle . state): 0 writing, 1 written, -1 failed.")
(defvar *tts-files-pending* nil "Files asked for before the engine was up: TTS-FILE's arguments, latest first.")

(defun tts ()
  (or *tts*
      (let ((done (listener "android.speech.tts.TextToSpeech$OnUtteranceCompletedListener"
                            (lambda (method args)
                              (when (string= method "onUtteranceCompleted")
                                (let ((f (gethash (first args) *tts-files*)))
                                  (when f (setf (cdr f) 1))))))))
        (setf *tts* (jnew "android.speech.tts.TextToSpeech"
                          "(Landroid/content/Context;Landroid/speech/tts/TextToSpeech$OnInitListener;)V"
                          +activity+
                          (listener "android.speech.tts.TextToSpeech$OnInitListener"
                                    (lambda (method args)
                                      (when (string= method "onInit")
                                        (setf *tts-state* (if (eql (first args) 0) :ok :failed))
                                        (if (eq *tts-state* :ok)
                                            (when *tts-pending* (tts-speak (shiftf *tts-pending* nil)))
                                            (format t "~&vessel-android: no speech engine here~%"))
                                        (dolist (f (nreverse (shiftf *tts-files-pending* nil)))
                                          (apply #'tts-file f)))))))
        (jcall *tts* "setOnUtteranceCompletedListener"
               "(Landroid/speech/tts/TextToSpeech$OnUtteranceCompletedListener;)I" done)
        *tts*)))

(defun tts-speak (text)
  (jcall (tts) "speak" "(Ljava/lang/CharSequence;ILandroid/os/Bundle;Ljava/lang/String;)I" text 0 nil "modus"))

(defun speech-say (text)
  (tts)
  (case *tts-state*
    (:ok (tts-speak text))
    ((nil) (setf *tts-pending* text)))
  1)

(defun speech-to-file (text path)
  "A handle; speech_file_done answers 0 while the file is written, 1 when it is, -1 when it failed."
  (tts)
  (let* ((h (new-handle (make-ctl :kind :speech-file)))
         (id (format nil "file-~D" h))
         (entry (cons h 0)))
    (setf (gethash id *tts-files*) entry)
    (if *tts-state*
        (tts-file text path id entry)
        (push (list text path id entry) *tts-files-pending*))   ; said to the file once the engine is up
    h))

(defun tts-file (text path id entry)
  (if (eq *tts-state* :failed)
      (setf (cdr entry) -1)
      (let ((f (jnew "java.io.File" "(Ljava/lang/String;)V" path)))
        (unless (eql 0 (jcall (tts) "synthesizeToFile"
                              "(Ljava/lang/CharSequence;Landroid/os/Bundle;Ljava/io/File;Ljava/lang/String;)I"
                              text nil f id))
          (setf (cdr entry) -1))
        (jfree f))))

(defun speech-file-done (h)
  (loop for e being the hash-values of *tts-files*
        when (eql (car e) h) return (cdr e)
        finally (return -1)))

(defswift "speech_say" (a n) (speech-say (utf8-text a n)))
(defswift "speech_hush" () (when (eq *tts-state* :ok) (jcall *tts* "stop" "()I")) 1)
(defswift "speech_speaking" () (if (and (eq *tts-state* :ok) (jcall *tts* "isSpeaking" "()Z")) 1 0))
(defswift "speech_to_file" (a n pa pn) (speech-to-file (utf8-text a n) (utf8-text pa pn)))
(defswift "speech_file_done" (h) (speech-file-done h))

;;; ---- the ear: not yet (the microphone's permission) --------------------------------------------------------------------

(defvar *ear-state* 0)
(defswift "ear_start" () (setf *ear-state* 4) 0)                     ; "The microphone did not start"
(defswift "ear_stop" () (setf *ear-state* 0) 0)
(defswift "ear_clear" () 0)
(defswift "ear_file" (a n) (declare (ignore a n)) (setf *ear-state* 0) 0)
(defswift "ear_state" () *ear-state*)
(defswift "ear_text" (buf cap) (answer-text "" buf cap))
(defswift "ear_partial" (buf cap) (answer-text "" buf cap))
(defswift "ear_level" () 0)

;;; ---- motion (motion.lisp's device_* calls) ----------------------------------------------------------------------------
;;; The device's game rotation vector, kept by the launcher (1013) and read when asked: its quaternion, the device's
;;; axes to the world's.  As CoreMotion's way in motion.lisp: the first half second's reports settle the neutral pose,
;;; and the turn is from it, in the screen's axes (the app is upright: the device's own).

(defvar *motion-reference* nil "The neutral pose: the world to the device's axes, nine doubles in rows.")
(defvar *motion-settle* 0 "Until this internal time, a report becomes the neutral pose.")

(defun motion-matrix ()
  "The latest report as a rotation, the world's axes to the device's (rows), or NIL before there is one."
  (let ((w (cl-user::%kiln-sys 1013 2 0 0)))
    (unless (zerop w)
      (flet ((c (i) (let ((v (ldb (byte 16 (* 16 i)) w))) (/ (if (>= v 32768) (- v 65536) v) 32767d0))))
        (let ((x (c 0)) (y (c 1)) (z (c 2)) (q (c 3)))
          ;; R, the device's axes to the world's (Android's getRotationMatrixFromVector); the world's to the device's
          ;; is its transpose
          (let ((r (vector (- 1 (* 2 (+ (* y y) (* z z)))) (* 2 (- (* x y) (* z q))) (* 2 (+ (* x z) (* y q)))
                           (* 2 (+ (* x y) (* z q))) (- 1 (* 2 (+ (* x x) (* z z)))) (* 2 (- (* y z) (* x q)))
                           (* 2 (- (* x z) (* y q))) (* 2 (+ (* y z) (* x q))) (- 1 (* 2 (+ (* x x) (* y y)))))))
            (let ((m (make-array 9)))
              (dotimes (i 3) (dotimes (j 3) (setf (svref m (+ (* 3 i) j)) (svref r (+ (* 3 j) i)))))
              m)))))))

(defun motion-settle () (setf *motion-reference* nil *motion-settle* (+ (get-internal-real-time) (floor internal-time-units-per-second 2))))

(defun motion-attitude (out)
  "OUT (nine single-floats) := the device's turn from the neutral pose to now, REF . NOW^T (motion.lisp's); 1, or 0
   while nothing is reported."
  (let ((now (motion-matrix)))
    (if (null now)
        0
        (progn
          (when (or (null *motion-reference*) (< (get-internal-real-time) *motion-settle*))
            (setf *motion-reference* now))
          (let ((r *motion-reference*))
            (dotimes (i 3)
              (dotimes (j 3)
                (setf (aref out (+ (* 3 i) j))
                      (float (loop for k below 3 sum (* (svref r (+ (* 3 i) k)) (svref now (+ (* 3 j) k)))) 1.0)))))
          1))))

(defswift "device_motion" (on)
  (if (eql on 1)
      (progn (motion-settle) (if (eql 1 (cl-user::%kiln-sys 1013 1 0 0)) 1 0))
      (progn (cl-user::%kiln-sys 1013 0 0 0) 1)))
(defswift "device_attitude" (out) (let ((v (token-array out))) (if (vectorp v) (motion-attitude v) 0)))
(defswift "device_recenter" () (motion-settle) 1)

;;; ---- now playing (now-playing.lisp's np_* calls) ----------------------------------------------------------------------
;;; A MediaSession says what is playing -- its metadata and playback state, which the system shows and the media keys
;;; and headphone buttons reach -- with a media-style notification for its controls (a media session's notification
;;; needs no permission).  Its buttons come to a MediaCallback (app-dex.py), whose listener makes them :media and
;;; :seek events on the handle np_enable gave, as NowPlaying.swift sent them.

(defvar *np* nil "(handle session callback), once np_enable has made them.")
(defvar *np-text* (vector "" "" "") "title, artist, album")
(defvar *np-art* nil "The artwork: a Bitmap, or NIL.")
(defconstant +np-notification+ 7002)

(defun np-enable ()
  (if *np*
      (first *np*)
      (let* ((h (new-handle (make-ctl :kind :now-playing)))
             (session (jnew "android.media.session.MediaSession" "(Landroid/content/Context;Ljava/lang/String;)V"
                            +activity+ "modus"))
             (cb (jnew "org.modus_lisp.MediaCallback" "()V")))
        (jset cb "id" "I"
              (listener-id (lambda (method args)
                             (let ((cmd (cdr (assoc method '(("onPlay" . "play") ("onPause" . "pause") ("onStop" . "stop")
                                                             ("onSkipToNext" . "next") ("onSkipToPrevious" . "previous"))
                                                    :test #'string=))))
                               (cond (cmd (ui-event (list :media h cmd)))
                                     ((string= method "onSeekTo") (ui-event (list :seek h (first args)))))))))
        (jcall session "setCallback" "(Landroid/media/session/MediaSession$Callback;)V" cb)
        (setf *np* (list h session cb))
        h)))

(defun np-session () (second *np*))

(defun np-bitmap-file (path)
  (when *np-art* (jfree *np-art*))
  (setf *np-art* (and (plusp (length path)) (probe-file path)
                      (jcall "android.graphics.BitmapFactory" "decodeFile" "(Ljava/lang/String;)Landroid/graphics/Bitmap;" path)))
  0)

(defun np-bitmap-bytes (bytes)
  "BYTES (an image's own) to a file in the cache, and from there a Bitmap."
  (let* ((cache (jcall +activity+ "getCacheDir" "()Ljava/io/File;"))
         (path (concatenate 'string (jcall cache "getAbsolutePath" "()Ljava/lang/String;") "/now-playing-art")))
    (jfree cache)
    (with-open-file (out path :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence bytes out))
    (np-bitmap-file path)))

(defun np-notify (playing)
  "The session's notification: its controls, its title and artist."
  (let* ((nm (jcall +activity+ "getSystemService" "(Ljava/lang/String;)Ljava/lang/Object;" "notification"))
         (channel (jnew "android.app.NotificationChannel" "(Ljava/lang/String;Ljava/lang/CharSequence;I)V"
                        "media" "Now playing" 2))                               ; IMPORTANCE_LOW: no sound
         (token (jcall (np-session) "getSessionToken" "()Landroid/media/session/MediaSession$Token;"))
         (style (jnew "android.app.Notification$MediaStyle" "()V"))
         (b (jnew "android.app.Notification$Builder" "(Landroid/content/Context;Ljava/lang/String;)V" +activity+ "media")))
    (jcall nm "createNotificationChannel" "(Landroid/app/NotificationChannel;)V" channel)
    (jfree (jcall style "setMediaSession" "(Landroid/media/session/MediaSession$Token;)Landroid/app/Notification$MediaStyle;" token))
    (flet ((set (name sig &rest args) (jfree (apply #'jcall b name sig args))))
      (set "setSmallIcon" "(I)Landroid/app/Notification$Builder;"
           (jget "android.R$drawable" (if playing "ic_media_play" "ic_media_pause") "I"))
      (set "setContentTitle" "(Ljava/lang/CharSequence;)Landroid/app/Notification$Builder;" (aref *np-text* 0))
      (set "setContentText" "(Ljava/lang/CharSequence;)Landroid/app/Notification$Builder;" (aref *np-text* 1))
      (set "setStyle" "(Landroid/app/Notification$Style;)Landroid/app/Notification$Builder;" style)
      (set "setOngoing" "(Z)Landroid/app/Notification$Builder;" (and playing t))
      (when *np-art* (set "setLargeIcon" "(Landroid/graphics/Bitmap;)Landroid/app/Notification$Builder;" *np-art*)))
    (let ((n (jcall b "build" "()Landroid/app/Notification;")))
      (jcall nm "notify" "(ILandroid/app/Notification;)V" +np-notification+ n)
      (jfree n))
    (jfree nm channel token style b)))

(defun np-times (duration-ms position-ms playing)
  "Say what is playing: the text and artwork set before, DURATION-MS long, at POSITION-MS, PLAYING or paused."
  (np-enable)
  (let ((mb (jnew "android.media.MediaMetadata$Builder" "()V")))
    (flet ((put (key value) (jfree (jcall mb "putString" "(Ljava/lang/String;Ljava/lang/String;)Landroid/media/MediaMetadata$Builder;"
                                          key value))))
      (put "android.media.metadata.TITLE" (aref *np-text* 0))
      (put "android.media.metadata.ARTIST" (aref *np-text* 1))
      (put "android.media.metadata.ALBUM" (aref *np-text* 2)))
    (jfree (jcall mb "putLong" "(Ljava/lang/String;J)Landroid/media/MediaMetadata$Builder;"
                  "android.media.metadata.DURATION" duration-ms))
    (when *np-art*
      (jfree (jcall mb "putBitmap" "(Ljava/lang/String;Landroid/graphics/Bitmap;)Landroid/media/MediaMetadata$Builder;"
                    "android.media.metadata.ART" *np-art*)))
    (let ((m (jcall mb "build" "()Landroid/media/MediaMetadata;")))
      (jcall (np-session) "setMetadata" "(Landroid/media/MediaMetadata;)V" m)
      (jfree m mb)))
  (let ((sb (jnew "android.media.session.PlaybackState$Builder" "()V")))
    ;; stop, pause, play, previous, next, seek, play/pause
    (jfree (jcall sb "setActions" "(J)Landroid/media/session/PlaybackState$Builder;" (logior 1 2 4 16 32 256 512))
           (jcall sb "setState" "(IJF)Landroid/media/session/PlaybackState$Builder;"
                  (if playing 3 2) position-ms (if playing 1.0 0.0)))
    (let ((st (jcall sb "build" "()Landroid/media/session/PlaybackState;")))
      (jcall (np-session) "setPlaybackState" "(Landroid/media/session/PlaybackState;)V" st)
      (jfree st sb)))
  (jcall (np-session) "setActive" "(Z)V" t)
  (np-notify playing)
  0)

(defun np-clear ()
  (when *np*
    (jcall (np-session) "setActive" "(Z)V" nil)
    (let ((nm (jcall +activity+ "getSystemService" "(Ljava/lang/String;)Ljava/lang/Object;" "notification")))
      (jcall nm "cancel" "(I)V" +np-notification+)
      (jfree nm)))
  0)

(defswift "np_enable" () (np-enable))
(defswift "np_text" (field a n) (when (<= 0 field 2) (setf (aref *np-text* field) (utf8-text a n))) 0)
(defswift "np_artwork" (a n) (np-bitmap-file (utf8-text a n)))
(defswift "np_artwork_data" (a n) (let ((v (token-array a))) (if (vectorp v) (np-bitmap-bytes (subseq v 0 n)) 0)))
(defswift "np_times" (d p playing) (np-times d p (eql playing 1)))
(defswift "np_clear" () (np-clear))
