;;;; android-services.lisp -- the phone's services behind vessel's calls on Android, as Speech.swift and its kin are
;;;; on an iPhone: what is not a view.  On top of android-host.lisp (its JNI, listeners and DEFSWIFT).
;;;;
;;;; SPEECH (speech.lisp's calls).  The voice is the platform's TextToSpeech, with whatever engine the device has: one
;;;; is made at the first call, and what is said (or said to a file) before its engine is up is said when it is (its
;;;; OnInitListener).  A device with no engine says nothing and stays "Ready" (Cuttlefish has none; for tests,
;;;; host/android/test-speech-apk.sh is one).  Saying to a file is
;;;; synthesizeToFile, its end an utterance's OnUtteranceCompletedListener.  The ear is SpeechRecognizer, and the
;;;; microphone (mic_*) the launcher's AAudio input; both ask for the microphone's permission when first used.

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

;;; ---- permissions asked at run time ------------------------------------------------------------------------------------
;;; A "dangerous" permission (the microphone's) is asked for the first time it is needed, by the Picker activity (its
;;; answer reaches only the activity that asked, and the app's own is NativeActivity): the system's dialog, then the
;;; answer.  Asked once at a time; what wants it meanwhile waits for the same answer.

(defparameter +record-audio+ "android.permission.RECORD_AUDIO")

(defvar *asking* '() "Permissions being asked for: (permission . functions waiting for the answer).")

(defun permitted-p (permission)
  (eql 0 (jcall +activity+ "checkSelfPermission" "(Ljava/lang/String;)I" permission)))

(defun with-permission (permission fn &optional more)
  "Call FN with T once PERMISSION is the app's (asking for it, and the permissions MORE with it, the first time), or
   NIL when it is refused.  (MORE: location's precise permission beside its approximate one, which is enough.)"
  (cond ((permitted-p permission) (funcall fn t))
        ((assoc permission *asking* :test #'string=)
         (push fn (cdr (assoc permission *asking* :test #'string=))))
        (t
         (push (list permission fn) *asking*)
         (let ((id nil))
           (setf id (listener-id
                     (lambda (method args)
                       (when (string= method "onRequestPermissionsResult")
                         (remhash id *listeners*)
                         (when (third args) (jcall (third args) "finish" "()V"))
                         (let ((fns (cdr (assoc permission *asking* :test #'string=))))
                           (setf *asking* (remove permission *asking* :key #'car :test #'string=))
                           (dolist (f (reverse fns)) (funcall f (logbitp 0 (second args)))))))))
           (picker-start id "modus.permissions" "[Ljava/lang/String;" (cons permission more))))))

;;; ---- the microphone (microphone.lisp's mic_* calls) --------------------------------------------------------------------
;;; The launcher's AAudio input (1014): mono s16 at the rate asked for, four seconds kept, the oldest giving way.

(defvar *mic-state* 0 "As mic_state answers: 0 off, 1 asking, 2 capturing, 3 not allowed, 4 failed.")

(defun mic-start (rate)
  (when (member *mic-state* '(0 3 4))
    (setf *mic-state* 1)
    (with-permission +record-audio+
      (lambda (ok)
        (setf *mic-state* (cond ((not ok) 3)
                                ((zerop (cl-user::%kiln-sys 1014 1 (if (plusp rate) rate 48000) 0)) 2)
                                (t 4))))))
  1)

(defun mic-stop ()
  (when (= *mic-state* 2) (cl-user::%kiln-sys 1014 0 0 0))
  (setf *mic-state* 0)
  1)

(defun launcher-s16s (op a b sink)
  "Ask the launcher <OP A B>, whose reply is a count and that many s16: SINK gets each index and value.  How many."
  (modus-jni:ui-send op a b 0)
  (let ((n (modus-jni:ui-reply)))
    (when (plusp n)
      (let ((p (modus-jni::%buf (* 2 n))))
        (modus-jni::%read-all p (* 2 n))
        (flet ((s16 (u) (if (>= u 32768) (- u 65536) u)))
          (loop for i from 0 below n by 2
                for w = (mem-ref (+ p (* 2 i)) :u32)
                do (funcall sink i (s16 (logand w #xFFFF)))
                   (when (< (1+ i) n) (funcall sink (1+ i) (s16 (ash w -16))))))))
    (max n 0)))

(defun mic-read (buf cap)
  "The samples waiting, oldest first, into the vector BUF, at most CAP: how many."
  (let ((v (token-array buf)))
    (if (or (/= *mic-state* 2) (null v))
        0
        (launcher-s16s 1014 2 (min cap (length v)) (lambda (i x) (setf (aref v i) x))))))

(defun mic-ask (op) (if (= *mic-state* 2) (cl-user::%kiln-sys 1014 op 0 0) 0))

(defswift "mic_start" (rate) (mic-start rate))
(defswift "mic_state" () *mic-state*)
(defswift "mic_read" (buf cap) (mic-read buf cap))
(defswift "mic_waiting" () (mic-ask 3))
(defswift "mic_dropped" () (mic-ask 4))
(defswift "mic_level" () (mic-ask 5))
(defswift "mic_stop" () (mic-stop))

;;; ---- the ear (speech.lisp's ear_* calls) -------------------------------------------------------------------------------
;;; The platform's SpeechRecognizer, whatever recognition service the device has, on the microphone or on a file (its
;;; EXTRA_AUDIO_SOURCE).  One utterance an ear_start: its final words are added to the transcript, and the ear is
;;; idle again.  A device with no recognizer fails ("did not start"; Cuttlefish has none -- for tests,
;;; host/android/test-speech-apk.sh is one).

(defvar *ear* nil "The SpeechRecognizer, once made.")
(defvar *ear-state* 0 "As ear_state answers: 0 idle, 1 asking, 2 listening, 3 not allowed, 4 failed, 5 a file.")
(defvar *ear-text* "")
(defvar *ear-partial* "")
(defvar *ear-level* 0)
(defvar *ear-source* nil "The file being transcribed: its ParcelFileDescriptor.")

(defun ear-words (bundle)
  "The most likely words in a recognizer's results BUNDLE, or \"\"."
  (let ((l (and bundle (jcall bundle "getStringArrayList" "(Ljava/lang/String;)Ljava/util/ArrayList;"
                              "results_recognition"))))
    (if (null l)
        ""
        (prog1 (if (plusp (jcall l "size" "()I")) (text-of (jcall l "get" "(I)Ljava/lang/Object;" 0)) "")
          (jfree l)))))

(defun ear-done (state)
  (setf *ear-state* state *ear-level* 0 *ear-partial* "")
  (when *ear-source* (ignore-errors (jcall *ear-source* "close" "()V")) (jfree (shiftf *ear-source* nil))))

(defun ear-heard (method args)
  (cond ((string= method "onRmsChanged")                     ; dB, about -2 to 10
         (setf *ear-level* (round (* 1e6 (max 0 (min 1 (/ (+ (first args) 2) 12)))))))
        ((string= method "onPartialResults") (setf *ear-partial* (ear-words (first args))))
        ((string= method "onResults")
         (let ((w (ear-words (first args))))
           (when (plusp (length w))
             (setf *ear-text* (if (plusp (length *ear-text*)) (format nil "~A ~A" *ear-text* w) w))))
         (ear-done 0))
        ((string= method "onError")                          ; 6 nothing heard in time, 7 nothing recognized: done
         (ear-done (if (member (first args) '(6 7)) 0 4))
         (unless (member (first args) '(6 7)) (format t "~&vessel-android: speech recognition: error ~A~%" (first args))))))

(defun ear ()
  (or *ear*
      (when (jcall "android.speech.SpeechRecognizer" "isRecognitionAvailable" "(Landroid/content/Context;)Z" +activity+)
        (let ((r (jcall "android.speech.SpeechRecognizer" "createSpeechRecognizer"
                        "(Landroid/content/Context;)Landroid/speech/SpeechRecognizer;" +activity+)))
          (jcall r "setRecognitionListener" "(Landroid/speech/RecognitionListener;)V"
                 (listener "android.speech.RecognitionListener" #'ear-heard))
          (setf *ear* r)))))

(defun wav-format (path)
  "A WAV file's (channels rate bits), or NIL when PATH is not one."
  (ignore-errors
   (with-open-file (in path :element-type '(unsigned-byte 8))
     (let ((h (make-array 36 :element-type '(unsigned-byte 8))))
       (when (and (= (read-sequence h in) 36) (equal (map 'string #'code-char (subseq h 0 4)) "RIFF"))
         (flet ((le (i n) (loop for k below n sum (ash (aref h (+ i k)) (* 8 k)))))
           (list (le 22 2) (le 24 4) (le 34 2))))))))

(defun ear-listen (path)
  "Start the recognizer on the microphone, or on the file at PATH."
  (let ((r (ear)))
    (if (null r)
        (progn (format t "~&vessel-android: no speech recognizer here~%") (ear-done 4))
        (let ((in (jnew "android.content.Intent" "(Ljava/lang/String;)V" "android.speech.action.RECOGNIZE_SPEECH")))
          (flet ((put (key sig value)
                   (jfree (jcall in "putExtra" (format nil "(Ljava/lang/String;~A)Landroid/content/Intent;" sig) key value))))
            (put "android.speech.extra.LANGUAGE_MODEL" "Ljava/lang/String;" "free_form")
            (put "android.speech.extra.PARTIAL_RESULTS" "Z" t)
            (when path
              (let ((f (jnew "java.io.File" "(Ljava/lang/String;)V" path)) (fmt (wav-format path)))
                (setf *ear-source* (jcall "android.os.ParcelFileDescriptor" "open"
                                          "(Ljava/io/File;I)Landroid/os/ParcelFileDescriptor;" f #x10000000))
                (jfree f)
                (put "android.speech.extra.AUDIO_SOURCE" "Landroid/os/Parcelable;" *ear-source*)
                (when (and fmt (= (third fmt) 16))
                  (put "android.speech.extra.AUDIO_SOURCE_CHANNEL_COUNT" "I" (first fmt))
                  (put "android.speech.extra.AUDIO_SOURCE_SAMPLING_RATE" "I" (second fmt))
                  (put "android.speech.extra.AUDIO_SOURCE_ENCODING" "I" 2)))))   ; PCM 16-bit
          (setf *ear-state* (if path 5 2) *ear-partial* "")
          (handler-case (jcall r "startListening" "(Landroid/content/Intent;)V" in)
            (error (e) (format t "~&vessel-android: speech recognition: ~A~%" e) (ear-done 4)))
          (jfree in)))))

(defun ear-start (&optional path)
  (unless (member *ear-state* '(1 2 5))
    (setf *ear-state* 1)
    (with-permission +record-audio+
      (lambda (ok) (if ok (handler-case (ear-listen path) (error (e) (format t "~&vessel-android: ear: ~A~%" e)
                                                            (ear-done 4)))
                       (setf *ear-state* 3)))))
  0)

(defun ear-stop ()
  (when (and *ear* (member *ear-state* '(2 5))) (jcall *ear* "stopListening" "()V"))
  (when (= *ear-state* 2) (ear-done 0))
  0)

(defswift "ear_start" () (ear-start))
(defswift "ear_stop" () (ear-stop))
(defswift "ear_clear" () (setf *ear-text* "" *ear-partial* "") 0)
(defswift "ear_file" (a n) (ear-start (utf8-text a n)))
(defswift "ear_state" () *ear-state*)
(defswift "ear_text" (buf cap) (answer-text *ear-text* buf cap))
(defswift "ear_partial" (buf cap) (answer-text *ear-partial* buf cap))
(defswift "ear_level" () *ear-level*)

;;; ---- where the device is (location.lisp's location_* calls) -----------------------------------------------------------
;;; LocationManager's fused provider (else GPS, else the network's), followed while started; its last known fix first.
;;; Asked as the system asks: approximate location, with precise offered beside it -- approximate is enough.

(defparameter +coarse-location+ "android.permission.ACCESS_COARSE_LOCATION")
(defparameter +fine-location+ "android.permission.ACCESS_FINE_LOCATION")

(defvar *location-refused* nil "True once the question was answered no.")
(defvar *fix* nil "The latest fix: (latitude longitude accuracy altitude), degrees and metres.")
(defvar *locator* nil "While following: (the LocationManager its listener).")

(defun location-permission () (cond ((permitted-p +coarse-location+) 1) (*location-refused* 2) (t 0)))

(defun location-ask ()
  (with-permission +coarse-location+
    (lambda (ok)
      (setf *location-refused* (not ok))
      (ui-event (list :locationask 0 (if ok 1 0))))
    (list +fine-location+)))

(defun class-name-of (object)
  (let ((c (jcall object "getClass" "()Ljava/lang/Class;")))
    (prog1 (jcall c "getName" "()Ljava/lang/String;") (jfree c))))

(defun location-take (loc)
  "Keep LOC, a Location (or a List of them, the latest last), as the fix."
  (cond ((not (jref-p loc)))
        ((string= (class-name-of loc) "android.location.Location")
         (setf *fix* (list (jcall loc "getLatitude" "()D") (jcall loc "getLongitude" "()D")
                           (jcall loc "getAccuracy" "()F") (jcall loc "getAltitude" "()D"))))
        (t (let ((n (jcall loc "size" "()I")))
             (when (plusp n)
               (let ((last (jcall loc "get" "(I)Ljava/lang/Object;" (1- n))))
                 (location-take last)
                 (jfree last)))))))

(defun location-start ()
  (when (and (null *locator*) (permitted-p +coarse-location+))
    (let* ((lm (jcall +activity+ "getSystemService" "(Ljava/lang/String;)Ljava/lang/Object;" "location"))
           (provider (find-if (lambda (p) (jcall lm "isProviderEnabled" "(Ljava/lang/String;)Z" p))
                              '("fused" "gps" "network"))))
      (if (null provider)
          (progn (format t "~&vessel-android: no location provider is on~%") (jfree lm))
          (let ((l (listener "android.location.LocationListener"
                             (lambda (method args) (when (string= method "onLocationChanged") (location-take (first args))))))
                (last (jcall lm "getLastKnownLocation" "(Ljava/lang/String;)Landroid/location/Location;" provider))
                (main (jcall "android.os.Looper" "getMainLooper" "()Landroid/os/Looper;")))
            (when last (location-take last) (jfree last))
            (jcall lm "requestLocationUpdates"
                   "(Ljava/lang/String;JFLandroid/location/LocationListener;Landroid/os/Looper;)V" provider 1000 0.0 l main)
            (jfree main)
            (setf *locator* (list lm l)))))))

(defun location-stop ()
  (when *locator*
    (destructuring-bind (lm l) *locator*
      (jcall lm "removeUpdates" "(Landroid/location/LocationListener;)V" l)
      (jfree lm l))
    (setf *locator* nil)))

(defswift "location_permission" () (location-permission))
(defswift "location_ask" () (location-ask) 0)
(defswift "location_start" () (location-start) 0)
(defswift "location_stop" () (location-stop) 0)
(defswift "location_get" (a)
  (let ((v (token-array a)))
    (if (and *fix* v)
        (progn (loop for x in *fix* for i from 0 below (length v) do (setf (aref v i) (coerce x 'single-float))) 1)
        0)))

;;; ---- notifications (notify.lisp's notify_* calls) ----------------------------------------------------------------------
;;; The system's notifications, in a channel of the app's own; POST_NOTIFICATIONS is asked for as the microphone is.
;;; A tapped one opens the Picker activity with its handle (an activity, since a tap may not start one from a
;;; broadcast), which says so to *NOTIFY-ID*'s listener: a :notified event.  One for later waits on a Handler (while
;;; the app runs).  The badge: Android has no number of its own to set; the launcher counts notifications.

(defparameter +post-notifications+ "android.permission.POST_NOTIFICATIONS")

(defvar *notify-refused* nil)
(defvar *notify-id* nil "The listener a tapped notification's Picker tells.")
(defvar *notify-handler* nil "A Handler on the main looper, for notifications later.")

(defun notification-manager () (jcall +activity+ "getSystemService" "(Ljava/lang/String;)Ljava/lang/Object;" "notification"))

(defun notify-permission ()
  (let ((nm (notification-manager)))
    (prog1 (cond ((jcall nm "areNotificationsEnabled" "()Z") 1) (*notify-refused* 2) (t 0))
      (jfree nm))))

(defun notify-ask ()
  (with-permission +post-notifications+
    (lambda (ok)
      (setf *notify-refused* (not ok))
      (ui-event (list :notifyask 0 (if ok 1 0))))))

(defun notify-id ()
  (or *notify-id*
      (setf *notify-id* (listener-id (lambda (method args)
                                       (when (string= method "onNotified")
                                         (jcall (second args) "finish" "()V")
                                         (ui-event (list :notified (first args) 1))))))))

(defun notify-show (h title body)
  (let* ((nm (notification-manager))
         (channel (jnew "android.app.NotificationChannel" "(Ljava/lang/String;Ljava/lang/CharSequence;I)V"
                        "notes" "Notifications" 3))                             ; IMPORTANCE_DEFAULT
         (pk (jnew "android.content.Intent" "()V"))
         (pkg (jcall +activity+ "getPackageName" "()Ljava/lang/String;"))
         (b (jnew "android.app.Notification$Builder" "(Landroid/content/Context;Ljava/lang/String;)V" +activity+ "notes")))
    (jcall nm "createNotificationChannel" "(Landroid/app/NotificationChannel;)V" channel)
    (jfree (jcall pk "setClassName" "(Ljava/lang/String;Ljava/lang/String;)Landroid/content/Intent;" pkg "org.modus_lisp.Picker")
           (jcall pk "putExtra" "(Ljava/lang/String;I)Landroid/content/Intent;" "modus.notified" h)
           (jcall pk "putExtra" "(Ljava/lang/String;I)Landroid/content/Intent;" "modus.id" (notify-id))
           (jcall pk "addFlags" "(I)Landroid/content/Intent;" #x10000000))         ; FLAG_ACTIVITY_NEW_TASK
    (let ((tap (jcall "android.app.PendingIntent" "getActivity"
                      "(Landroid/content/Context;ILandroid/content/Intent;I)Landroid/app/PendingIntent;"
                      +activity+ h pk (logior #x04000000 #x08000000))))          ; IMMUTABLE, UPDATE_CURRENT
      (flet ((set (name sig &rest args) (jfree (apply #'jcall b name sig args))))
        (set "setSmallIcon" "(I)Landroid/app/Notification$Builder;" (jget "android.R$drawable" "ic_dialog_info" "I"))
        (set "setContentTitle" "(Ljava/lang/CharSequence;)Landroid/app/Notification$Builder;" title)
        (set "setContentText" "(Ljava/lang/CharSequence;)Landroid/app/Notification$Builder;" body)
        (set "setContentIntent" "(Landroid/app/PendingIntent;)Landroid/app/Notification$Builder;" tap)
        (set "setAutoCancel" "(Z)Landroid/app/Notification$Builder;" t))
      (let ((n (jcall b "build" "()Landroid/app/Notification;")))
        (jcall nm "notify" "(ILandroid/app/Notification;)V" (+ 1000 h) n)
        (jfree n tap)))
    (jfree nm channel pk b)))

(defun notify-post (title body after)
  "A notification now, or AFTER seconds from now: its handle."
  (let ((h (new-handle (make-ctl :kind :notification))))
    (if (plusp after)
        (let ((id nil))
          (unless *notify-handler*
            (let ((main (jcall "android.os.Looper" "getMainLooper" "()Landroid/os/Looper;")))
              (setf *notify-handler* (jnew "android.os.Handler" "(Landroid/os/Looper;)V" main))
              (jfree main)))
          (setf id (listener-id (lambda (method args)
                                  (declare (ignore args))
                                  (when (string= method "run")
                                    (remhash id *listeners*)
                                    (notify-show h title body)))))
          (jcall *notify-handler* "postDelayed" "(Ljava/lang/Runnable;J)Z" (jproxy "java.lang.Runnable" id nil)
                 (* 1000 after)))
        (notify-show h title body))
    h))

(defswift "notify_permission" () (notify-permission))
(defswift "notify_ask" () (notify-ask) 0)
(defswift "notify_post" (ta tn ba bn after) (notify-post (utf8-text ta tn) (utf8-text ba bn) after))
(defswift "notify_badge" (count) (declare (ignore count)) 0)

;;; ---- game controllers (gamepad.lisp's pad_* calls) ---------------------------------------------------------------------
;;; The input devices that are gamepads or joysticks, in the order InputDevice lists them; each one's state is the
;;; launcher's (1015: its events, from the activity's queue or the panel's root).  A buzz is the controller's own
;;; vibrator; a light bar has no call here.

(defvar *pad-ids* nil "PAD-DEVICES' last answer.")
(defvar *pad-ids-at* nil "When it was asked (GET-INTERNAL-REAL-TIME), or NIL.")

(defun pad-devices ()
  "The game controllers' input device ids, asked again at most once a second: a game polls PAD-COUNT and each pad's
   state every frame, and asking meant 2 + 3 JNI calls per input device (a Quest has a dozen) for each of those calls --
   16% of a frame in a headset.  A controller plugged in shows up within the second."
  (let ((now (get-internal-real-time)))
    (when (or (null *pad-ids-at*) (>= (- now *pad-ids-at*) internal-time-units-per-second) (< now *pad-ids-at*))
      (setf *pad-ids* (%pad-devices) *pad-ids-at* now))
    *pad-ids*))

(defun %pad-devices ()
  "The game controllers' input device ids, asked of InputDevice."
  (let* ((ids (jcall "android.view.InputDevice" "getDeviceIds" "()[I"))
         (n (jcall "java.lang.reflect.Array" "getLength" "(Ljava/lang/Object;)I" ids)))
    (prog1 (loop for i below n
                 for id = (jcall "java.lang.reflect.Array" "getInt" "(Ljava/lang/Object;I)I" ids i)
                 for d = (jcall "android.view.InputDevice" "getDevice" "(I)Landroid/view/InputDevice;" id)
                 when (and d (let ((src (jcall d "getSources" "()I")))
                               (or (= (logand src #x401) #x401) (= (logand src #x1000010) #x1000010))))
                   collect id
                 do (when d (jfree d)))
      (jfree ids))))

(defun pad-device (index) (nth index (pad-devices)))

(defun pad-name (index buf cap)
  (let ((id (pad-device index)))
    (if (null id)
        0
        (let ((d (jcall "android.view.InputDevice" "getDevice" "(I)Landroid/view/InputDevice;" id)))
          (prog1 (answer-text (jcall d "getName" "()Ljava/lang/String;") buf cap) (jfree d))))))

(defun pad-state (index a n)
  "Controller INDEX's state into the single-floats at A (gamepad.lisp's order: the eight axes, then eleven buttons)."
  (let ((id (pad-device index)) (v (token-array a)))
    (if (or (null id) (null v))
        0
        (let ((st (make-array 9 :initial-element 0)))
          (launcher-s16s 1015 1 id (lambda (i x) (setf (aref st i) x)))
          (let ((vals (append (loop for k below 8 collect (/ (aref st k) 32767.0))
                              (loop for b below 11 collect (if (logbitp b (logand (aref st 8) #xFFFF)) 1.0 0.0)))))
            (loop for x in vals for i below (min n (length v)) do (setf (aref v i) x)))
          1))))

(defun pad-rumble (index strength ms)
  (let ((id (pad-device index)))
    (when (and id (plusp ms))
      (let* ((d (jcall "android.view.InputDevice" "getDevice" "(I)Landroid/view/InputDevice;" id))
             (vm (jcall d "getVibratorManager" "()Landroid/os/VibratorManager;"))
             (vib (jcall vm "getDefaultVibrator" "()Landroid/os/Vibrator;")))
        (when (jcall vib "hasVibrator" "()Z")
          (let ((e (jcall "android.os.VibrationEffect" "createOneShot" "(JI)Landroid/os/VibrationEffect;"
                          ms (max 1 (min 255 (round (* 255 strength) 1000))))))
            (jcall vib "vibrate" "(Landroid/os/VibrationEffect;)V" e)
            (jfree e)))
        (jfree d vm vib))))
  0)

(defswift "pad_count" () (length (pad-devices)))
(defswift "pad_name" (i a cap) (pad-name i a cap))
(defswift "pad_state" (i a n) (pad-state i a n))
(defswift "pad_light" (i rgb) (declare (ignore i rgb)) 0)
(defswift "pad_rumble" (i strength ms) (pad-rumble i strength ms))

;;; ---- a TextureView's surface ------------------------------------------------------------------------------------------
;;; The camera's preview and the GPU's views draw into a TextureView's Surface, which comes once the view is first
;;; drawn: onSurfaceTextureAvailable says so, and each frame also asks the views still waiting (isAvailable), as that
;;; call has been seen not to reach Lisp once in a while.

(defvar *surface-waiters* '() "(TEXTURE-VIEW . FN): views whose surface has not come; FN gets it, a Surface.")

(defun surface-arrived (tv st)
  "TV's SurfaceTexture ST has come: its waiter, if it is still waiting, gets a Surface of it."
  (let ((w (assoc tv *surface-waiters*)))
    (when w
      (setf *surface-waiters* (remove w *surface-waiters*))
      (funcall (cdr w) (jnew "android.view.Surface" "(Landroid/graphics/SurfaceTexture;)V" st)))))

(defun surface-watch ()
  (dolist (w *surface-waiters*)
    (let ((tv (car w)))
      (when (jcall tv "isAvailable" "()Z")
        (let ((st (jcall tv "getSurfaceTexture" "()Landroid/graphics/SurfaceTexture;")))
          (surface-arrived tv st)
          (jfree st)))))
  (unless *surface-waiters*
    (setf cl-user::*kiln-frame-hooks* (remove 'surface-watch cl-user::*kiln-frame-hooks*))))

(defun texture-surface (tv handle on-surface on-gone)
  "Call ON-SURFACE with TV's Surface once it has one, and ON-GONE when it goes (the view leaving the screen).
   HANDLE is TV's: removed, it waits no more."
  (push (cons tv on-surface) *surface-waiters*)
  (push (lambda () (setf *surface-waiters* (remove tv *surface-waiters* :key #'car))) (gethash handle *on-remove*))
  (pushnew 'surface-watch cl-user::*kiln-frame-hooks*)
  (jcall tv "setSurfaceTextureListener" "(Landroid/view/TextureView$SurfaceTextureListener;)V"
         (listener "android.view.TextureView$SurfaceTextureListener"
                   (lambda (method args)
                     (cond ((string= method "onSurfaceTextureAvailable") (surface-arrived tv (first args)))
                           ((string= method "onSurfaceTextureDestroyed")
                            (setf *surface-waiters* (remove tv *surface-waiters* :key #'car))
                            (funcall on-gone))))
                   t)))

;;; ---- the camera (camera.lisp's cam_* calls) ----------------------------------------------------------------------------
;;; The launcher's NDK camera (1016): one camera open at a time, a capture session whose frames it keeps as BGRA (the
;;; latest), a preview into a TextureView's Surface, a still as a JPEG written by the launcher, and a recording by a
;;; MediaRecorder whose Surface the session feeds (H.264 in MPEG-4; video only, as on Windows).  CAMERA is asked for
;;; as the microphone is, at the first open; :camera answers.

(defparameter +camera+ "android.permission.CAMERA")

(defvar *cam* nil "The open camera's handle, or NIL.")
(defvar *main-handler* nil)

(defun after-ms (ms fn)
  "FN on the main thread's turn, MS milliseconds from now (from the event loop's callbacks)."
  (unless *main-handler*
    (let ((main (jcall "android.os.Looper" "getMainLooper" "()Landroid/os/Looper;")))
      (setf *main-handler* (jnew "android.os.Handler" "(Landroid/os/Looper;)V" main))
      (jfree main)))
  (let ((id nil))
    (setf id (listener-id (lambda (method args)
                            (declare (ignore args))
                            (when (string= method "run") (remhash id *listeners*) (funcall fn)))))
    (let ((r (jproxy "java.lang.Runnable" id nil)))
      (jcall *main-handler* "postDelayed" "(Ljava/lang/Runnable;J)Z" r ms)
      (jfree r))))

(defun cam-data (h) (let ((ctl (gethash h *ctls*))) (and ctl (eq (ctl-kind ctl) :camera) ctl)))
(defun cam-live-p (h) (and h (eql h *cam*) (cam-data h) (getf (ctl-data (cam-data h)) :open)))

(defun cam-devices ()
  (modus-jni:ui-send 1016 9 0 0)
  (let ((n (modus-jni:ui-reply)))
    (if (plusp n)
        (let ((p (modus-jni::%buf n)))
          (modus-jni::%read-all p n)
          (let ((s (make-string n)))
            (dotimes (i n s) (setf (char s i) (code-char (mem-ref (+ p i) :u8))))))
        "")))

(defun cam-surface (surface)
  "Point the launcher's preview at SURFACE (a JREF, or NIL: none)."
  (cl-user::%kiln-sys 1016 4 (if surface (jref-id surface) 0) 0))

(defun cam-open (index)
  (when *cam* (cam-close *cam*))
  (let ((h (new-handle (make-ctl :kind :camera))))
    (setf *cam* h)
    (with-permission +camera+
      (lambda (ok)
        (let ((ctl (cam-data h)))
          (when ctl
            (let ((opened (and ok (eql h *cam*) (zerop (cl-user::%kiln-sys 1016 1 index 0)))))
              (when opened
                (setf (getf (ctl-data ctl) :open) t)
                (let ((s (getf (ctl-data ctl) :surface))) (when s (cam-surface s))))
              (ui-event (list :camera h (if opened 1 0))))))))
    h))

(defun cam-preview-new (h x y w hh)
  "A TextureView whose Surface, once there is one, the camera previews into."
  (let* ((tv (jnew "android.view.TextureView" "(Landroid/content/Context;)V" +activity+))
         (handle (add-view :label tv x y w hh)))
    (texture-surface tv handle
                     (lambda (s)
                       (let ((ctl (cam-data h)))
                         (if (null ctl)
                             (jfree s)
                             (progn (setf (getf (ctl-data ctl) :surface) s)
                                    (when (cam-live-p h) (cam-surface s))))))
                     (lambda ()
                       (let ((ctl (cam-data h)))
                         (when ctl
                           (when (cam-live-p h) (cam-surface nil))
                           (jfree (getf (ctl-data ctl) :surface))
                           (setf (getf (ctl-data ctl) :surface) nil)))))
    handle))

(defun cam-frame-size (h)
  (if (cam-live-p h) (max 0 (cl-user::%kiln-sys 1016 2 0 0)) 0))

(defun cam-frame (h buf cap)
  "The latest frame's BGRA rows into the octet vector BUF: its bytes, or 0 when none has come since the last read."
  (let ((v (token-array buf)))
    (if (not (and (cam-live-p h) (vectorp v)))
        0
        (progn
          (modus-jni:ui-send 1016 3 0 0)
          (let ((n (modus-jni:ui-reply)))
            (cond ((<= n 0) 0)
                  ((> n (min cap (length v)))           ; the size changed since cam_frame_size: drop this one
                   (modus-jni::%read-all (modus-jni::%buf n) n)
                   0)
                  (t                                    ; straight into the vector: nothing allocates till it is read
                   (modus-jni::%read-all (+ (modus-int::%gc-word-of v (modus-int::%conv-addr #x100050A0)) 7) n)
                   n)))))))

(defun cam-photo (h path)
  "A still as a JPEG at PATH (the launcher writes it), then :photo with the path, or \"\"."
  (let ((ok nil))
    (when (cam-live-p h)
      (let* ((bytes (map 'vector #'char-code path)) (n (length bytes)) (p (modus-jni::%buf n)))
        (dotimes (i n) (setf (mem-ref (+ p i) :u8) (aref bytes i)))
        (modus-jni:ui-send 1016 5 0 n)
        (modus-jni:ui-write-all p n)
        (setf ok (zerop (modus-jni:ui-reply)))))
    (if (not ok)
        (ui-event (list :photo h ""))
        (let ((tries 0))
          (labels ((poll ()
                     (let ((st (if (cam-live-p h) (cl-user::%kiln-sys 1016 6 0 0) -1)))
                       (cond ((= st 1) (ui-event (list :photo h path)))
                             ((or (minusp st) (> (incf tries) 100)) (ui-event (list :photo h "")))
                             (t (after-ms 100 #'poll))))))
            (after-ms 100 #'poll))))
    1))

(defun cam-record (h path)
  "Record to PATH (H.264 in MPEG-4) from a MediaRecorder's Surface the camera feeds, then :recording with the path."
  (let ((ctl (cam-data h)) (rec nil))
    (if (not (and (cam-live-p h) (null (getf (ctl-data ctl) :recorder))))
        (ui-event (list :recorded h ""))
        (handler-case
            (let ((size (cam-frame-size h)))
              (setf rec (jnew "android.media.MediaRecorder" "(Landroid/content/Context;)V" +activity+))
              (jcall rec "setVideoSource" "(I)V" 2)                       ; SURFACE
              (jcall rec "setOutputFormat" "(I)V" 2)                      ; MPEG_4
              (jcall rec "setOutputFile" "(Ljava/lang/String;)V" path)
              (jcall rec "setVideoEncoder" "(I)V" 2)                      ; H264
              (jcall rec "setVideoEncodingBitRate" "(I)V" 2000000)
              (jcall rec "setVideoFrameRate" "(I)V" 30)
              (jcall rec "setVideoSize" "(II)V" (if (plusp size) (logand size #xFFFF) 640) (if (plusp size) (ash size -16) 480))
              (jcall rec "prepare" "()V")
              (let ((surface (jcall rec "getSurface" "()Landroid/view/Surface;")))
                (if (zerop (cl-user::%kiln-sys 1016 7 (jref-id surface) 0))
                    (progn
                      (jcall rec "start" "()V")
                      (setf (getf (ctl-data ctl) :recorder) (list rec surface path))
                      (ui-event (list :recording h path)))
                    (progn (jcall rec "release" "()V") (jfree rec surface)
                           (ui-event (list :recorded h ""))))))
          (error (e)
            (format t "~&vessel-android: recording: ~A~%" e)
            (when rec (ignore-errors (jcall rec "release" "()V")) (jfree rec))
            (ui-event (list :recorded h ""))))))
  1)

(defun cam-stop (h)
  "The recording ends: the recorder stopped, the camera back to its frames alone, then :recorded."
  (let* ((ctl (cam-data h)) (r (and ctl (getf (ctl-data ctl) :recorder))))
    (when r
      (setf (getf (ctl-data ctl) :recorder) nil)
      (destructuring-bind (rec surface path) r
        (let ((ok (handler-case (progn (jcall rec "stop" "()V") t) (error () nil))))
          (when (cam-live-p h) (cl-user::%kiln-sys 1016 7 0 0))
          (ignore-errors (jcall rec "release" "()V"))
          (jfree rec surface)
          (ui-event (list :recorded h (if ok path "")))))))
  1)

(defun cam-close (h)
  (cam-stop h)
  (when (eql h *cam*)
    (cl-user::%kiln-sys 1016 0 0 0)
    (setf *cam* nil))
  (let ((ctl (cam-data h))) (when ctl (setf (getf (ctl-data ctl) :open) nil)))
  1)

(defswift "cam_devices" (buf cap) (answer-text (cam-devices) buf cap))
(defswift "cam_open" (index) (cam-open index))
(defswift "cam_preview_new" (cam x y w h) (cam-preview-new cam x y w h))
(defswift "cam_frame_size" (cam) (cam-frame-size cam))
(defswift "cam_frame" (cam buf cap) (cam-frame cam buf cap))
(defswift "cam_photo" (cam a n) (cam-photo cam (utf8-text a n)))
(defswift "cam_record" (cam a n) (cam-record cam (utf8-text a n)))
(defswift "cam_stop" (cam) (cam-stop cam))
(defswift "cam_close" (cam) (cam-close cam))

;;; ---- the app's own folder (files_documents) -------------------------------------------------------------------------
;;; The phone's Documents is the app's private files directory: where a photo or a recording is kept.

(defun app-documents ()
  (let* ((dir (jcall +activity+ "getFilesDir" "()Ljava/io/File;"))
         (path (jcall dir "getAbsolutePath" "()Ljava/lang/String;")))
    (jfree dir)
    path))

(defswift "files_documents" (buf cap) (answer-text (app-documents) buf cap))

;;; ---- the GPU (gpu.lisp's gpu_* calls) ----------------------------------------------------------------------------------
;;; The launcher's OpenGL ES 3.1 (1017): a view is a TextureView whose Surface the launcher draws into; shaders are GLSL
;;; ES (gpu-language :glsl; the launcher's comment says how a module is written).  Every object is named by its handle
;;; here.  A request is its record, its u32 arguments, then its data: a vector's bytes, a single-float vector's as
;;; IEEE singles.

(defun vector-address (v) (+ (modus-int::%gc-word-of v (modus-int::%conv-addr #x100050A0)) 7))

;;; BATCHING.  Every request is a round trip to the launcher's GPU thread: two writes and a wait for its reply.  A
;;; mesh drawn is several (pipeline, buffers, constants, depth, cull, texture, the draw), and on a Quest those waits
;;; were a sixth of the frame.  The commands whose replies nothing reads -- +GPU-BATCHED+ -- are kept here and go as
;;; one request (sub 26: records <sub, n, n bytes padded to 4>) when a command that answers comes, and at each pass's
;;; end, so the order the GPU sees is the order they were made in.  Large data (over *GPU-BATCH-INLINE* bytes) goes
;;; on its own, after the queue.

(defconstant +gpu-batched+
  (loop for s in '(7 9 12 13 14 15 16 17 18 19 20 22 23 24 25) sum (ash 1 s))
  "The subs batched: a buffer's write and free, a pass's end, pipeline, buffer, constants, draws, depth, cull,
   texture, dispatch, a compute pass's end, viewport and scissor.")
(defvar *gpu-batching* t "NIL: every request on its own, as before.")
(defparameter *gpu-batch-inline* 4096 "The most data a batched command copies into the queue.")
(defvar *gpu-batch* nil "The queue: a raw buffer.")
(defvar *gpu-batch-cap* 0)
(defvar *gpu-batch-used* 0)

(defun gpu-flush ()
  "Send the queued commands, if any: the first failure's reply, else 0."
  (if (zerop *gpu-batch-used*)
      0
      (let ((n *gpu-batch-used*))
        (setf *gpu-batch-used* 0)
        (modus-jni:ui-send 1017 26 n 0)
        (modus-jni:ui-write-all *gpu-batch* n)
        (modus-jni:ui-reply))))

(defun %gpu-batch-room (n)
  "Room for N more bytes in the queue (sent first when it is full): the address to write them at."
  (when (null *gpu-batch*)
    (setf *gpu-batch-cap* 262144 *gpu-batch* (modus-jni::sys-mmap *gpu-batch-cap*)))
  (when (> (+ *gpu-batch-used* n) *gpu-batch-cap*) (gpu-flush))
  (prog1 (+ *gpu-batch* *gpu-batch-used*) (incf *gpu-batch-used* n)))

(defun %copy-bytes (to from n)
  "N bytes from address FROM to address TO, a word at a time."
  (let ((w (floor n 4)))
    (dotimes (i w) (setf (mem-ref (+ to (* 4 i)) :u32) (mem-ref (+ from (* 4 i)) :u32)))
    (loop for i from (* 4 w) below n do (setf (mem-ref (+ to i) :u8) (mem-ref (+ from i) :u8)))))

(defun %gpu-queue (sub args data nd floats tail nt)
  (let* ((na (* 4 (length args))) (n (+ na nd nt))
         (p (%gpu-batch-room (+ 8 (* 4 (ceiling n 4)))))
         (q (+ p 8 na)))
    (setf (mem-ref p :u32) sub (mem-ref (+ p 4) :u32) n)
    (loop for x in args for i from 0 do (setf (mem-ref (+ p 8 (* 4 i)) :u32) (logand x #xFFFFFFFF)))
    (cond ((zerop nd))
          (floats (dotimes (i (floor nd 4))
                    (setf (mem-ref (+ q (* 4 i)) :u32) (logand (modus-int::%single->bits (aref data i)) #xFFFFFFFF))))
          (t (%copy-bytes q (vector-address data) nd)))          ; nothing allocates while it is copied
    (when tail
      (dotimes (i nt) (setf (mem-ref (+ q nd i) :u8) (aref tail i))))
    ;; a pass's end shows the frame: it goes now
    (if (= sub 12) (gpu-flush) 0)))

(defun gpu-send (sub args &optional data (nbytes 0) tail)
  "Ask the launcher's GPU SUB with the u32 ARGS, then DATA (a vector, NBYTES of it), then TAIL (octets): its reply.
   A command in +GPU-BATCHED+ is queued (its reply 0, or a queued command's failure when it ends a pass)."
  ;; A plain packed single-float vector (#x12) already holds IEEE singles in the CPU's byte order (little-endian on
  ;; every Android ABI), where an octet vector's bytes are: it is written from its own memory too.  Converting lane by
  ;; lane through %SINGLE->BITS was a fifth of an in-app frame (stage's vertex and uniform data), mostly bignum shifts.
  (let* ((floats (and (vectorp data) (not (modus-int::%f32-bare-p data))
                      (let ((et (array-element-type data)))      ; SUBTYPEP each time was a tenth of GPU-SEND
                        (case et (single-float t) ((t) nil)
                          (t (and (not (equal et '(unsigned-byte 8))) (subtypep et 'single-float)))))))
         (nd (if (vectorp data)
                 (min nbytes (if (or floats (modus-int::%f32-bare-p data)) (* 4 (length data)) (length data)))
                 0))
         (nt (if tail (length tail) 0)))
    (if (and *gpu-batching* (logbitp sub +gpu-batched+) (<= (+ nd nt) *gpu-batch-inline*))
        (%gpu-queue sub args data nd floats tail nt)
        (progn (gpu-flush) (%gpu-send-now sub args data nd floats tail nt)))))

(defun gpu-direct (op args &optional data (nbytes 0))
  "kiln-gpu's *DIRECT*: its per-draw call OP with ARGS (and DATA, NBYTES of it) as the GPU request it is, without
   the bridge's call by name (gpu.lisp)."
  (gpu-send (ecase op
              (:write 7) (:pass-end 12) (:pipeline 13) (:buffer 14) (:constants 15) (:draw 16) (:draw-indexed 17)
              (:depth 18) (:cull 19) (:texture 20) (:viewport 24) (:scissor 25))
            args data nbytes)
  0)

(defun %gpu-send-now (sub args data nd floats tail nt)
  (let* ((na (* 4 (length args)))
         (p (modus-jni::%buf (+ na (if floats nd 0) nt))))
    (loop for x in args for i from 0 do (setf (mem-ref (+ p (* 4 i)) :u32) (logand x #xFFFFFFFF)))
    (modus-jni:ui-send 1017 sub (+ na nd nt) 0)
    (cond ((zerop nd) (modus-jni:ui-write-all p na))
          (floats
           (dotimes (i (floor nd 4))
             (setf (mem-ref (+ p na (* 4 i)) :u32)
                   (logand (modus-int::%single->bits (aref data i)) #xFFFFFFFF)))
           (modus-jni:ui-write-all p (+ na nd)))
          (t (modus-jni:ui-write-all p na)
             (modus-jni:ui-write-all (vector-address data) nd)))     ; nothing allocates while it is written (octets or
                                                                     ; packed singles)
    (when tail
      (let ((q (modus-jni::%buf nt)))
        (dotimes (i nt) (setf (mem-ref (+ q i) :u8) (aref tail i)))
        (modus-jni:ui-write-all q nt)))
    (modus-jni:ui-reply)))

(defun gpu-octets (text) (map '(vector (unsigned-byte 8)) #'char-code text))

(defun gpu-new (kind) (new-handle (make-ctl :kind kind)))

(defun gpu-view-new (x y w h)
  (let* ((tv (jnew "android.view.TextureView" "(Landroid/content/Context;)V" +activity+))
         (handle (if (and (plusp w) (plusp h)) (add-view :gpu-view tv x y w h) (add-view :gpu-view tv 0 0 -1 -1)))
         (ctl (gethash handle *ctls*)))
    (when (and (zerop w) (zerop h))                                     ; the whole panel
      (let ((lp (jnew "android.widget.FrameLayout$LayoutParams" "(II)V" -1 -1)))
        (jcall tv "setLayoutParams" "(Landroid/view/ViewGroup$LayoutParams;)V" lp)
        (jfree lp)))
    (flet ((let-go ()
             (when (getf (ctl-data ctl) :surface)
               (gpu-send 1 (list handle 0))
               (jfree (getf (ctl-data ctl) :surface))
               (setf (getf (ctl-data ctl) :surface) nil))))
      (texture-surface tv handle
                       (lambda (s)
                         (setf (getf (ctl-data ctl) :surface) s)
                         (gpu-send 1 (list handle (jref-id s))))
                       #'let-go)
      (push #'let-go (gethash handle *on-remove*)))
    handle))

(defun gpu-made (kind args data n &optional tail (sub 6))
  (let ((h (gpu-new kind)))
    (if (zerop (gpu-send sub (cons h args) data n tail)) h 0)))

(defun gpu-read-into (b off a n)
  (let ((v (token-array a)))
    (if (not (vectorp v))
        0
        (let ((floats (subtypep (array-element-type v) 'single-float)))
          (setf n (min n (if floats (* 4 (length v)) (length v))))
          (let ((p (modus-jni::%buf 12)))
            (setf (mem-ref p :u32) b (mem-ref (+ p 4) :u32) off (mem-ref (+ p 8) :u32) n)
            (gpu-flush)
            (modus-jni:ui-send 1017 8 12 0)
            (modus-jni:ui-write-all p 12))
          (let ((k (modus-jni:ui-reply)))
            (when (plusp k)
              (if floats
                  (let ((p (modus-jni::%buf k)))
                    (modus-jni::%read-all p k)
                    (dotimes (i (floor k 4))
                      (setf (aref v i) (modus-int::%bits->single (mem-ref (+ p (* 4 i)) :u32)))))
                  (modus-jni::%read-all (vector-address v) k)))
            (max k 0))))))

(defswift "gpu_language" () 4)
(defswift "gpu_view_new" (x y w h) (gpu-view-new x y w h))
(defswift "gpu_view_size" (view) (max 0 (gpu-send 2 (list view))))
(defswift "gpu_view_print" (view) (declare (ignore view)) 0)
(defswift "gpu_view_hdr" (view on) (declare (ignore view on)) 0)
(defswift "gpu_headroom" () 1000)
(defswift "gpu_shader_new" (a n) (gpu-made :shader '() (token-array a) n nil 3))
(defswift "gpu_pipeline_new" (s va vn fa fn blend)
  (let ((v (token-array va)) (f (token-array fa)))
    (gpu-made :pipeline (list s vn fn blend) v vn (subseq f 0 fn) 4)))
(defswift "gpu_compute_new" (s fa fn) (gpu-made :pipeline (list s fn) (token-array fa) fn nil 5))
(defswift "gpu_buffer_new" (a n)
  (let ((v (token-array a)))
    (gpu-made :buffer (list (if v (if (subtypep (array-element-type v) 'single-float) (min n (* 4 (length v))) n) n))
              v n)))
(defswift "gpu_storage_new" (a n)
  (let ((v (token-array a)))
    (gpu-made :buffer (list (if v (if (subtypep (array-element-type v) 'single-float) (min n (* 4 (length v))) n) n))
              v n)))
(defswift "gpu_buffer_write" (b off a n) (gpu-send 7 (list b off) (token-array a) n) 0)
(defswift "gpu_buffer_read" (b off a n) (gpu-read-into b off a n))
(defswift "gpu_buffer_free" (b) (gpu-send 9 (list b)) (remhash b *ctls*) 0)
(defswift "gpu_texture_new" (a w h) (gpu-made :texture (list w h) (token-array a) (* 4 w h) nil 10))
;; a view not yet on the screen (its TextureView's surface comes a frame or so after it) has a pass that draws nowhere:
;; a pass that fails means the view is gone, and a frame hook takes that as its cue to stop
(defswift "gpu_pass_begin" (view clear)
  (let ((ok (zerop (gpu-send 11 (list view clear)))))
    (if (or ok (gethash view *ctls*)) view 0)))
(defswift "gpu_pass_end" (pass present) (gpu-send 12 (list pass present)) 0)
(defswift "gpu_set_viewport" (pass x y w h) (declare (ignore pass)) (gpu-send 24 (list x y w h)) 0)
(defswift "gpu_set_scissor" (pass x y w h) (declare (ignore pass)) (gpu-send 25 (list x y w h)) 0)
(defswift "gpu_set_pipeline" (pass p) (declare (ignore pass)) (gpu-send 13 (list p)) 0)
(defswift "gpu_set_buffer" (pass b index stage) (declare (ignore pass stage)) (gpu-send 14 (list b index)) 0)
(defswift "gpu_set_bytes" (pass a n index stage) (declare (ignore pass stage)) (gpu-send 15 (list index) (token-array a) n) 0)
(defswift "gpu_draw" (pass prim start count) (declare (ignore pass)) (gpu-send 16 (list prim start count)) 0)
(defswift "gpu_draw_indexed" (pass prim indices count first base bits)
  (declare (ignore pass base))
  (gpu-send 17 (list prim indices count first bits)) 0)
(defswift "gpu_set_depth" (pass mode) (declare (ignore pass)) (gpu-send 18 (list mode)) 0)
(defswift "gpu_set_cull" (pass mode) (declare (ignore pass)) (gpu-send 19 (list mode)) 0)
(defswift "gpu_set_texture" (pass tex index stage sampler) (declare (ignore pass stage)) (gpu-send 20 (list tex index sampler)) 0)
(defswift "gpu_compute_begin" () (gpu-send 21 '()) 1)
(defswift "gpu_compute_end" (pass) (declare (ignore pass)) (gpu-send 23 '()) 0)
(defswift "gpu_compute_pipeline" (pass p) (declare (ignore pass)) (gpu-send 13 (list p)) 0)
(defswift "gpu_compute_buffer" (pass b index) (declare (ignore pass)) (gpu-send 14 (list b index)) 0)
(defswift "gpu_compute_bytes" (pass a n index) (declare (ignore pass)) (gpu-send 15 (list index) (token-array a) n) 0)
(defswift "gpu_dispatch" (pass x y z) (declare (ignore pass)) (gpu-send 22 (list x y z)) 0)
;;; ---- a headset (xr.lisp's xr_* calls): OpenXR in the launcher (modus-xr.c), on the GPU's thread and context ------------
;;; A Quest's own runtime (or any Android OpenXR runtime) through the Khronos loader in the APK (kiln android --vr;
;;; build-apk.sh's MODUS_ANDROID_VR=1).  An eye is a view as a window's is: a pass on it draws into its image.  A
;;; launcher built without it answers -38, and XR-START says there is no headset.

(defvar *xr-eye-views* nil "The two eye views' handles, while a session is up.")

(defun xr-send-floats (sub i a count)
  "SUB's reply for I: COUNT single-floats after it, into the vector A names.  1, or 0."
  (let ((v (token-array a)) (p (modus-jni::%buf 4)))
    (setf (mem-ref p :u32) i)
    (gpu-flush)
    (modus-jni:ui-send 1017 sub 4 0)
    (modus-jni:ui-write-all p 4)
    (let ((k (modus-jni:ui-reply)))
      (if (/= k (* 4 count))
          0
          (let ((q (modus-jni::%buf k)))
            (modus-jni::%read-all q k)
            (when (vectorp v)
              (dotimes (j (min count (length v)))
                (setf (aref v j) (modus-int::%bits->single (mem-ref (+ q (* 4 j)) :u32)))))
            1)))))

(defswift "xr_start" (a n space)
  (let* ((name (let ((v (token-array a))) (if (and (vectorp v) (plusp n)) (subseq v 0 (min n (length v))) (gpu-octets "kiln"))))
         (views (list (gpu-new :gpu-view) (gpu-new :gpu-view)))
         (r (gpu-send 40 (list (if (eql space 2) 2 1) (first views) (second views)) nil 0 name)))
    (if (eql r 1)
        (progn (setf *xr-eye-views* views) 1)
        (progn (dolist (h views) (remhash h *ctls*)) (if (eql r -38) 0 r)))))
(defswift "xr_frame_begin" () (if *xr-eye-views* (gpu-send 41 '()) -1))
(defswift "xr_frame_end" () (when *xr-eye-views* (gpu-send 42 '())) 0)
(defswift "xr_stop" ()
  (when *xr-eye-views*
    (gpu-send 43 '())
    (dolist (h *xr-eye-views*) (remhash h *ctls*))
    (setf *xr-eye-views* nil))
  0)
(defswift "xr_eye_view" (i) (or (nth i *xr-eye-views*) 0))
(defswift "xr_eye" (i a) (if *xr-eye-views* (xr-send-floats 44 i a 13) 0))
(defswift "xr_hand" (i a) (if *xr-eye-views* (xr-send-floats 45 i a 20) 0))
(defswift "xr_hand_joints" (i a) (if *xr-eye-views* (xr-send-floats 49 i a 208) 0))
(defswift "xr_haptic" (i amplitude ms hz) (if *xr-eye-views* (max 0 (gpu-send 46 (list i amplitude ms hz))) 0))
(defswift "xr_space" () (if *xr-eye-views* (gpu-send 48 '()) 1))
(defswift "xr_session" () (if *xr-eye-views* (gpu-send 48 '(1)) 0))
(defswift "xr_runtime" (a n)
  (if (not *xr-eye-views*)
      0
      (progn
        (gpu-flush)
        (modus-jni:ui-send 1017 47 0 0)
        (let ((k (modus-jni:ui-reply)) (v (token-array a)))
          (if (not (plusp k))
              0
              (let ((q (modus-jni::%buf k)))
                (modus-jni::%read-all q k)
                (when (vectorp v)
                  (dotimes (j (min k n (length v))) (setf (aref v j) (mem-ref (+ q j) :u8))))
                (min k n)))))))

;;; ---- Bluetooth LE (ble_*: ios-native.lisp's BLE-START, chirp's mesh) ---------------------------------------------------
;;; As darwin-ble.lisp is on Apple's: this phone a central (it finds those offering the service, connects, subscribes to
;;; the characteristic and writes to it) and a peripheral (a GATT server offering the service, advertised, whose
;;; characteristic a peer writes to and is notified from), each link a number.  Its events go on as :ble, handle 0:
;;; (:state on) (:link link up max) (:data link bytes) (:log text).  Android's callbacks are abstract classes:
;;; app-dex.py's, whose calls come to listeners here with the device as its address (the server's requests the
;;; launcher has answered already).  A link does one GATT operation at a time, so what is sent waits in the link's
;;; queue for the answer to the last write or notification.  The permissions are Android 12's "nearby devices".

(defun ble-permissions ()
  (if (>= (sdk-int) 31)
      '("android.permission.BLUETOOTH_SCAN" "android.permission.BLUETOOTH_CONNECT" "android.permission.BLUETOOTH_ADVERTISE")
      '("android.permission.ACCESS_FINE_LOCATION")))
(defparameter +cccd+ "00002902-0000-1000-8000-00805f9b34fb" "The client characteristic configuration descriptor.")

(defstruct (ble-link (:conc-name bl-)) kind address gatt characteristic (max 20) (queue '()) (busy nil))

(defstruct (ble-radio (:conc-name ble-))
  service-uuid char-uuid manager adapter scanner advertiser server characteristic
  gatt-cb server-cb scan-cb adv-cb (listeners '())
  (links (make-hash-table)) (next 1)
  (to (make-hash-table :test 'equal))            ; address -> link, this side the central
  (from (make-hash-table :test 'equal))          ; address -> link, this side the peripheral
  (connecting (make-hash-table :test 'equal))    ; address -> (gatt characteristic . early), not yet a link
  (mtu-to (make-hash-table :test 'equal)) (mtu-from (make-hash-table :test 'equal)))

(defvar *ble* nil "The radio, while it is on.")

(defun ble-event (&rest value) (ui-event (list :ble 0 value)))
(defun ble-log (control &rest args) (ble-event :log (apply #'format nil control args)))
(defvar *sdk-int* nil)
(defun sdk-int () (or *sdk-int* (setf *sdk-int* (jget "android.os.Build$VERSION" "SDK_INT" "I"))))

(defun ble-uuid-text (text)
  "TEXT as a whole UUID: a 16- or 32-bit one (\"FFF0\") on the Bluetooth base."
  (if (<= (length text) 8)
      (format nil "~8,'0X-0000-1000-8000-00805F9B34FB" (parse-integer text :radix 16))
      text))

(defun juuid (text) (jcall "java.util.UUID" "fromString" "(Ljava/lang/String;)Ljava/util/UUID;" text))

(defun jbuild (class &rest calls)
  "A new CLASS (a builder), each of CALLS -- (name sig args...) -- made on it, then its build (SIG the last)."
  (let ((b (jnew class "()V")))
    (loop for (name sig . args) in (butlast calls)
          do (jfree (apply #'jcall b name sig args)))
    (prog1 (jcall b "build" (first (last calls))) (jfree b))))

(defun ble-start (service characteristic)
  (when *ble* (ble-stop))
  (let ((r (make-ble-radio :service-uuid (ble-uuid-text service) :char-uuid (ble-uuid-text characteristic))))
    (setf *ble* r)
    (with-permission (first (ble-permissions))
      (lambda (ok)
        (when (eq *ble* r)
          (if (and ok (every #'permitted-p (ble-permissions)))
              (handler-case (ble-open r)
                (error (e) (ble-log "~A" e) (ble-event :state 0)))
              (progn (ble-log "nearby devices: not allowed") (ble-event :state 0)))))
      (rest (ble-permissions)))
    1))

(defun ble-callback (r class fn)
  "A new CLASS (app-dex.py's) whose calls are FN's, (FN radio method args), while R is the radio."
  (let ((cb (jnew class "()V"))
        (id (listener-id (lambda (method args) (when (eq *ble* r) (funcall fn r method args))))))
    (push id (ble-listeners r))
    (jset cb "id" "I" id)
    cb))

(defun ble-open (r)
  (let* ((m (jcall +activity+ "getSystemService" "(Ljava/lang/String;)Ljava/lang/Object;" "bluetooth"))
         (a (and m (jcall m "getAdapter" "()Landroid/bluetooth/BluetoothAdapter;"))))
    (setf (ble-manager r) m (ble-adapter r) a)
    (cond ((not (and a (jcall a "isEnabled" "()Z")))
           (ble-log "Bluetooth is off")
           (ble-event :state 0))
          (t
           (ble-event :state 1)
           (setf (ble-gatt-cb r) (ble-callback r "org.modus_lisp.GattCallback" #'ble-central-call)
                 (ble-scan-cb r) (ble-callback r "org.modus_lisp.ScanCallback" #'ble-central-call)
                 (ble-server-cb r) (ble-callback r "org.modus_lisp.GattServerCallback" #'ble-peripheral-call)
                 (ble-adv-cb r) (ble-callback r "org.modus_lisp.AdvertiseCallback" #'ble-peripheral-call))
           (ble-offer r)
           (ble-scan r)
           (pushnew 'ble-tick cl-user::*kiln-frame-hooks*)))))

;;; the peripheral: the service offered, then advertised

(defun ble-offer (r)
  (let ((server (jcall (ble-manager r) "openGattServer"
                       "(Landroid/content/Context;Landroid/bluetooth/BluetoothGattServerCallback;)Landroid/bluetooth/BluetoothGattServer;"
                       +activity+ (ble-server-cb r))))
    (if (null server)
        (ble-log "no GATT server")
        (let* ((su (juuid (ble-service-uuid r))) (cu (juuid (ble-char-uuid r))) (du (juuid +cccd+))
               (service (jnew "android.bluetooth.BluetoothGattService" "(Ljava/util/UUID;I)V" su 0))   ; primary
               ;; read, write, write without a response, notify; readable and writable
               (ch (jnew "android.bluetooth.BluetoothGattCharacteristic" "(Ljava/util/UUID;II)V" cu (logior 2 4 8 16) (logior 1 16)))
               (cccd (jnew "android.bluetooth.BluetoothGattDescriptor" "(Ljava/util/UUID;I)V" du (logior 1 16))))
          (jset (ble-server-cb r) "server" "Landroid/bluetooth/BluetoothGattServer;" server)
          (jcall ch "addDescriptor" "(Landroid/bluetooth/BluetoothGattDescriptor;)Z" cccd)
          (jcall service "addCharacteristic" "(Landroid/bluetooth/BluetoothGattCharacteristic;)Z" ch)
          (setf (ble-server r) server (ble-characteristic r) ch)
          (jcall server "addService" "(Landroid/bluetooth/BluetoothGattService;)Z" service)
          (jfree su cu du service cccd)))))

(defun ble-advertise (r)
  (let ((adv (jcall (ble-adapter r) "getBluetoothLeAdvertiser" "()Landroid/bluetooth/le/BluetoothLeAdvertiser;")))
    (if (null adv)
        (ble-log "no advertiser")
        (let* ((pu (jcall "android.os.ParcelUuid" "fromString" "(Ljava/lang/String;)Landroid/os/ParcelUuid;" (ble-service-uuid r)))
               (settings (jbuild "android.bluetooth.le.AdvertiseSettings$Builder"
                                 '("setAdvertiseMode" "(I)Landroid/bluetooth/le/AdvertiseSettings$Builder;" 2)  ; low latency
                                 '("setConnectable" "(Z)Landroid/bluetooth/le/AdvertiseSettings$Builder;" t)
                                 '("setTimeout" "(I)Landroid/bluetooth/le/AdvertiseSettings$Builder;" 0)
                                 "()Landroid/bluetooth/le/AdvertiseSettings;"))
               ;; no name: as bitchat advertises, the service only
               (data (jbuild "android.bluetooth.le.AdvertiseData$Builder"
                             (list "addServiceUuid" "(Landroid/os/ParcelUuid;)Landroid/bluetooth/le/AdvertiseData$Builder;" pu)
                             '("setIncludeDeviceName" "(Z)Landroid/bluetooth/le/AdvertiseData$Builder;" :false)
                             "()Landroid/bluetooth/le/AdvertiseData;")))
          (setf (ble-advertiser r) adv)
          (jcall adv "startAdvertising" "(Landroid/bluetooth/le/AdvertiseSettings;Landroid/bluetooth/le/AdvertiseData;Landroid/bluetooth/le/AdvertiseCallback;)V"
                 settings data (ble-adv-cb r))
          (jfree pu settings data)))))

(defun ble-new-link (r link)
  (let ((l (ble-next r)))
    (incf (ble-next r))
    (setf (gethash l (ble-links r)) link)
    (ble-event :link l 1 (bl-max link))
    l))

(defun ble-link-down (r l)
  (let ((k (gethash l (ble-links r))))
    (when k
      (remhash l (ble-links r))
      (ble-event :link l 0 0))))

(defun ble-from-link (r address)
  "ADDRESS's link to this side's service: a write from a central that has not subscribed (yet) makes it too."
  (or (gethash address (ble-from r))
      (setf (gethash address (ble-from r))
            (ble-new-link r (make-ble-link :kind :from :address address
                                           :max (- (gethash address (ble-mtu-from r) 23) 3))))))

(defun ble-peripheral-call (r method args)
  (flet ((is (s) (string= method s))
         (drop (address)
           (let ((l (gethash address (ble-from r))))
             (remhash address (ble-from r))
             (when l (ble-link-down r l)))))
    (cond ((is "onServiceAdded")
           (if (eql (first args) 0) (ble-advertise r) (ble-log "service: ~D" (first args))))
          ((is "onStartSuccess") (ble-log "advertising"))
          ((is "onStartFailure") (ble-log "advertising failed: ~D" (first args)))
          ((is "onMtuChanged")
           (destructuring-bind (address mtu) args
             (setf (gethash address (ble-mtu-from r)) mtu)
             (let ((k (gethash (gethash address (ble-from r)) (ble-links r))))
               (when k (setf (bl-max k) (- mtu 3))))))
          ((is "onConnectionStateChange")
           (destructuring-bind (address status state) args
             (declare (ignore status))
             (when (eql state 0)
               (remhash address (ble-mtu-from r))
               (drop address))))
          ((is "onDescriptorWriteRequest")                      ; the central subscribing, or not
           (destructuring-bind (address bytes) args
             (if (and (vectorp bytes) (plusp (length bytes)) (logtest 3 (aref bytes 0)))
                 (ble-from-link r address)
                 (drop address))))
          ((is "onCharacteristicWriteRequest")
           (destructuring-bind (address bytes) args
             (when (and (vectorp bytes) (plusp (length bytes)))
               (ble-event :data (ble-from-link r address) bytes))))
          ((is "onNotificationSent")
           (let ((l (gethash (first args) (ble-from r)))) (when l (ble-sent r l)))))))

;;; the central: finding those that offer the service, connecting, subscribing

(defun ble-scan (r)
  (let ((scanner (jcall (ble-adapter r) "getBluetoothLeScanner" "()Landroid/bluetooth/le/BluetoothLeScanner;")))
    (if (null scanner)
        (ble-log "no scanner")
        (let* ((pu (jcall "android.os.ParcelUuid" "fromString" "(Ljava/lang/String;)Landroid/os/ParcelUuid;" (ble-service-uuid r)))
               (filter (jbuild "android.bluetooth.le.ScanFilter$Builder"
                               (list "setServiceUuid" "(Landroid/os/ParcelUuid;)Landroid/bluetooth/le/ScanFilter$Builder;" pu)
                               "()Landroid/bluetooth/le/ScanFilter;"))
               (settings (jbuild "android.bluetooth.le.ScanSettings$Builder"
                                 '("setScanMode" "(I)Landroid/bluetooth/le/ScanSettings$Builder;" 2)          ; low latency
                                 "()Landroid/bluetooth/le/ScanSettings;"))
               (filters (jcall "java.util.Collections" "singletonList" "(Ljava/lang/Object;)Ljava/util/List;" filter)))
          (setf (ble-scanner r) scanner)
          (jcall scanner "startScan" "(Ljava/util/List;Landroid/bluetooth/le/ScanSettings;Landroid/bluetooth/le/ScanCallback;)V"
                 filters settings (ble-scan-cb r))
          (jfree pu filter settings filters)))))

(defun ble-forget (r address)
  "ADDRESS's connection as a central, its link (if it came to one) down: closed."
  (let* ((c (gethash address (ble-connecting r)))
         (l (gethash address (ble-to r)))
         (k (and l (gethash l (ble-links r))))
         (gatt (or (car c) (and k (bl-gatt k)))))
    (remhash address (ble-connecting r)) (remhash address (ble-to r)) (remhash address (ble-mtu-to r))
    (when l (ble-link-down r l))
    (when gatt (ignore-errors (jcall gatt "close" "()V")))
    (jfree gatt (cadr c) (and k (bl-characteristic k)))))

(defun ble-central-call (r method args)
  (flet ((is (s) (string= method s)))
    (let* ((address (first args))
           (c (and (stringp address) (gethash address (ble-connecting r))))
           (gatt (car c)))
      (cond
        ((is "onScanResult")
         (unless (or (gethash address (ble-to r)) c)
           (when (< (+ (hash-table-count (ble-to r)) (hash-table-count (ble-connecting r))) 6)
             (ble-log "found ~A rssi ~D" address (second args))
             (let* ((device (jcall (ble-adapter r) "getRemoteDevice" "(Ljava/lang/String;)Landroid/bluetooth/BluetoothDevice;" address))
                    (g (jcall device "connectGatt"
                              "(Landroid/content/Context;ZLandroid/bluetooth/BluetoothGattCallback;I)Landroid/bluetooth/BluetoothGatt;"
                              +activity+ :false (ble-gatt-cb r) 2)))                                  ; TRANSPORT_LE
               (jfree device)
               (when g (setf (gethash address (ble-connecting r)) (list g nil)))))))
        ((is "onScanFailed") (ble-log "scan failed: ~D" (first args)))
        ((is "onConnectionStateChange")
         (destructuring-bind (status state) (rest args)
           (cond ((and (eql state 2) gatt) (jcall gatt "requestMtu" "(I)Z" 517))
                 ((eql state 0)
                  (unless (eql status 0) (ble-log "connection to ~A: ~D" address status))
                  (ble-forget r address)))))
        ((is "onMtuChanged")
         (setf (gethash address (ble-mtu-to r)) (second args))
         (when gatt (jcall gatt "discoverServices" "()Z")))
        ((is "onServicesDiscovered")
         (when gatt
           (let* ((su (juuid (ble-service-uuid r))) (cu (juuid (ble-char-uuid r))) (du (juuid +cccd+))
                  (s (jcall gatt "getService" "(Ljava/util/UUID;)Landroid/bluetooth/BluetoothGattService;" su))
                  (ch (and s (jcall s "getCharacteristic" "(Ljava/util/UUID;)Landroid/bluetooth/BluetoothGattCharacteristic;" cu)))
                  (d (and ch (jcall ch "getDescriptor" "(Ljava/util/UUID;)Landroid/bluetooth/BluetoothGattDescriptor;" du))))
             (cond ((null d)
                    (ble-log "~A: no service to subscribe to" address)
                    (jfree ch)
                    (jcall gatt "disconnect" "()V"))
                   (t
                    (setf (cadr c) ch)
                    (jcall gatt "setCharacteristicNotification" "(Landroid/bluetooth/BluetoothGattCharacteristic;Z)Z" ch t)
                    (if (>= (sdk-int) 33)
                        (jcall gatt "writeDescriptor" "(Landroid/bluetooth/BluetoothGattDescriptor;[B)I" d #(1 0))
                        (progn (jcall d "setValue" "([B)Z" #(1 0))
                               (jcall gatt "writeDescriptor" "(Landroid/bluetooth/BluetoothGattDescriptor;)Z" d)))))
             (jfree su cu du s d))))
        ((is "onDescriptorWrite")                               ; subscribed: the link
         (when (and c (cadr c))
           (remhash address (ble-connecting r))
           (let ((l (ble-new-link r (make-ble-link :kind :to :address address :gatt gatt :characteristic (cadr c)
                                                   :max (- (gethash address (ble-mtu-to r) 23) 3)))))
             (setf (gethash address (ble-to r)) l)
             (dolist (bytes (reverse (cddr c))) (ble-event :data l bytes)))))
        ((is "onCharacteristicChanged")
         ;; a peer may notify as soon as it sees the subscription, before Android says the descriptor is written:
         ;; held until the link is there
         (let ((l (gethash address (ble-to r))) (bytes (second args)))
           (when (vectorp bytes)
             (cond (l (ble-event :data l bytes))
                   ((and c (cadr c)) (push bytes (cddr c)))))))
        ((is "onCharacteristicWrite")
         (let ((l (gethash address (ble-to r)))) (when l (ble-sent r l))))))))

;;; sending: one at a time on each link

(defun ble-write (r k bytes)
  "BYTES on link K: true if the write or the notification went."
  (let ((new (>= (sdk-int) 33)))
    (ecase (bl-kind k)
      (:to
       (let* ((ch (bl-characteristic k))
              (type (if (and (<= (length bytes) (bl-max k)) (logtest 4 (jcall ch "getProperties" "()I"))) 1 2)))
         (if new
             (eql 0 (jcall (bl-gatt k) "writeCharacteristic" "(Landroid/bluetooth/BluetoothGattCharacteristic;[BI)I" ch bytes type))
             (progn (jcall ch "setWriteType" "(I)V" type)
                    (jcall ch "setValue" "([B)Z" bytes)
                    (jcall (bl-gatt k) "writeCharacteristic" "(Landroid/bluetooth/BluetoothGattCharacteristic;)Z" ch)))))
      (:from
       (let ((device (jcall (ble-adapter r) "getRemoteDevice" "(Ljava/lang/String;)Landroid/bluetooth/BluetoothDevice;" (bl-address k)))
             (ch (ble-characteristic r)))
         (prog1 (if new
                    (eql 0 (jcall (ble-server r) "notifyCharacteristicChanged"
                                  "(Landroid/bluetooth/BluetoothDevice;Landroid/bluetooth/BluetoothGattCharacteristic;Z[B)I"
                                  device ch :false bytes))
                    (progn (jcall ch "setValue" "([B)Z" bytes)
                           (jcall (ble-server r) "notifyCharacteristicChanged"
                                  "(Landroid/bluetooth/BluetoothDevice;Landroid/bluetooth/BluetoothGattCharacteristic;Z)Z"
                                  device ch :false)))
           (jfree device)))))))

(defun ble-pump (r l)
  (let ((k (gethash l (ble-links r))))
    (when (and k (bl-queue k) (not (bl-busy k)))
      (when (ble-write r k (first (bl-queue k)))           ; refused (busy): the next frame tries again
        (pop (bl-queue k))
        (setf (bl-busy k) (get-internal-real-time))))))

(defun ble-sent (r l)
  (let ((k (gethash l (ble-links r))))
    (when k (setf (bl-busy k) nil) (ble-pump r l))))

(defun ble-tick ()
  "Each frame: each link's next, and an answer two seconds late taken as lost."
  (let ((r *ble*))
    (if (null r)
        (setf cl-user::*kiln-frame-hooks* (remove 'ble-tick cl-user::*kiln-frame-hooks*))
        (loop for l being the hash-keys of (ble-links r) using (hash-value k)
              do (when (and (bl-busy k) (> (- (get-internal-real-time) (bl-busy k)) (* 2 internal-time-units-per-second)))
                   (setf (bl-busy k) nil))
                 (ble-pump r l)))))

(defun ble-send (link a n)
  (let* ((r *ble*) (k (and r (gethash link (ble-links r)))) (arr (token-array a)))
    (cond ((or (null k) (null arr) (not (plusp n))) 0)
          (t (setf (bl-queue k) (append (bl-queue k) (list (coerce (subseq arr 0 n) '(simple-array (unsigned-byte 8) (*))))))
             (ble-pump r link)
             1))))

(defun ble-stop ()
  (let ((r *ble*))
    (when r
      (setf *ble* nil)
      (ignore-errors (when (ble-scanner r)
                       (jcall (ble-scanner r) "stopScan" "(Landroid/bluetooth/le/ScanCallback;)V" (ble-scan-cb r))))
      (ignore-errors (when (ble-advertiser r)
                       (jcall (ble-advertiser r) "stopAdvertising" "(Landroid/bluetooth/le/AdvertiseCallback;)V" (ble-adv-cb r))))
      (dolist (address (append (loop for a being the hash-keys of (ble-to r) collect a)
                               (loop for a being the hash-keys of (ble-connecting r) collect a)))
        (ble-forget r address))
      (ignore-errors (when (ble-server r) (jcall (ble-server r) "close" "()V")))
      (dolist (l (loop for l being the hash-keys of (ble-links r) collect l)) (ble-link-down r l))
      (dolist (id (ble-listeners r)) (remhash id *listeners*))
      (jfree (ble-manager r) (ble-adapter r) (ble-scanner r) (ble-advertiser r) (ble-server r) (ble-characteristic r)
             (ble-gatt-cb r) (ble-server-cb r) (ble-scan-cb r) (ble-adv-cb r))))
  0)

(defswift "ble_start" (sa sn ca cn) (ble-start (utf8-text sa sn) (utf8-text ca cn)))
(defswift "ble_send" (link a n) (ble-send link a n))
(defswift "ble_stop" () (ble-stop) 1)

;;; ---- what Android does not have ------------------------------------------------------------------------------------------
;;; The watch's link (link.lisp: WatchConnectivity) is Google Play services' Wearable layer here, not the platform's:
;;; no link.  Spatial sound (sound.lisp's spatial_*): Android's Spatializer makes multichannel sound binaural, but
;;; places no sources in a scene -- no renderer, so sound.lisp pans in its own mix, as on Windows without a spatial
;;; format.  A heart rate is a watch's.

(defswift "link_open" () 0)
(defswift "link_state" () 0)
(defswift "link_send" (a n) (declare (ignore a n)) 0)
(defswift "spatial_start" () 0)
(defswift "spatial_sound" (addr n rate) (declare (ignore addr n rate)) 0)
(defswift "spatial_voice" (sound loop) (declare (ignore sound loop)) 0)
(defswift "spatial_place" (voice a) (declare (ignore voice a)) 0)
(defswift "spatial_listener" (a) (declare (ignore a)) 0)
(defswift "spatial_stop" (voice) (declare (ignore voice)) 0)
(defswift "spatial_volume" (v) (declare (ignore v)) 0)
(defswift "spatial_head" (on) (declare (ignore on)) 0)
(defswift "spatial_head_permission" () 3)                                ; :not-needed
(defswift "spatial_head_attitude" (a) (declare (ignore a)) 0)
(defswift "spatial_head_recenter" () 0)
(defswift "heart_start" () 0)
(defswift "heart_state" () 0)
(defswift "heart_rate" () 0)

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
