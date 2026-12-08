;;;; android-services.lisp -- the phone's services behind vessel's calls on Android, as Speech.swift and its kin are
;;;; on an iPhone: what is not a view.  On top of android-host.lisp (its JNI, listeners and DEFSWIFT).
;;;;
;;;; SPEECH (speech.lisp's calls).  The voice is the platform's TextToSpeech, with whatever engine the device has: one
;;;; is made at the first call, and what is said before its engine is up is said when it is (its OnInitListener).  A
;;;; device with no engine says nothing and stays "Ready" (Cuttlefish has none).  Saying to a file is
;;;; synthesizeToFile, its end an utterance's OnUtteranceCompletedListener.  The ear (ear_*) is not here yet: the
;;;; microphone needs a permission asked at run time, so it answers "the microphone did not start".

(in-package #:vessel-android)

;;; ---- the voice -------------------------------------------------------------------------------------------------------

(defvar *tts* nil "The TextToSpeech, once made.")
(defvar *tts-state* nil "NIL until its engine answers: then :OK or :FAILED.")
(defvar *tts-pending* nil "What was said before the engine was up, the latest only.")
(defvar *tts-files* (make-hash-table :test 'equal) "An utterance id -> (handle . state): 0 writing, 1 written, -1 failed.")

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
                                            (format t "~&vessel-android: no speech engine here~%")))))))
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
    (if (eq *tts-state* :failed)
        (setf (cdr entry) -1)
        (let ((f (jnew "java.io.File" "(Ljava/lang/String;)V" path)))
          (unless (eql 0 (jcall (tts) "synthesizeToFile"
                                "(Ljava/lang/CharSequence;Landroid/os/Bundle;Ljava/io/File;Ljava/lang/String;)I"
                                text nil f id))
            (setf (cdr entry) -1))
          (jfree f)))
    h))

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
