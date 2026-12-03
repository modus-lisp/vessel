;;;; speech.lisp -- the phone's voice and ear: the platform's speech (AVSpeechSynthesizer, SFSpeechRecognizer)
;;;; behind glass's voice protocol, so the desk's Speak and Listen apps (glass/voice-apps) run on the phone as they
;;;; run on a desktop over chord and stave.  Where Lisp calls C (darwin-c.lisp, :KILN-C: the phone and the Mac) it is
;;;; made here; elsewhere it is modus's Swift (Speech.swift), through SWIFT-CALL.  Everything the platform hands
;;;; back later -- a permission, the microphone's buffers, a recognizer's results, a written file's buffers -- is
;;;; recorded by a block as it comes and taken each frame, so nothing there waits for Lisp.
;;;;
;;;;   (install-platform-speech)       make the platform's voice and ear glass's *VOICE* and *EAR*, when the
;;;;                                   bridge has them; NIL where it does not (a watch, a desktop)
;;;;   (say-to-file "text" path)       say TEXT into a WAV at PATH, not aloud; a handle for FILE-SAID
;;;;   (hear-file path)                transcribe the audio file at PATH into the ear's transcript
;;;;   (round-trip "text" (lambda (heard) ...))   say TEXT to a file, transcribe it, and call back with what
;;;;                                   was heard -- from the frame hooks, so nothing waits

(defpackage #:kiln-speech
  (:use #:cl)
  (:export #:platform-voice #:platform-ear #:install-platform-speech #:say-to-file #:file-said #:hear-file
           #:ear-busy-p #:round-trip #:normalize))

(in-package #:kiln-speech)

#-kiln-c
(progn
(defun %call (name &rest args) (apply #'kiln-swift:swift-call name args))

(defun %text-call (name &rest args)
  "A call that answers with text: NAME's bytes, decoded."
  (let* ((cap 4096)
         (buf (make-array cap :element-type '(unsigned-byte 8) :initial-element 0))
         (n (apply #'%call name (append args (list (kiln-swift::%addr buf) cap)))))
    (if (or (zerop n) (> n cap)) "" (seal:utf8-decode buf :end n))))

(defun %bytes (text) (kiln-swift::%octets text))

(defun %say (text) (let ((b (%bytes text))) (%call "speech_say" (kiln-swift::%addr b) (length b))))
(defun %hush () (%call "speech_hush"))
(defun %speaking-p () (= (%call "speech_speaking") 1))
(defun %to-file (text path)
  (let ((b (%bytes text)) (p (%bytes path)))
    (%call "speech_to_file" (kiln-swift::%addr b) (length b) (kiln-swift::%addr p) (length p))))
(defun %file-done (handle)
  (let ((r (%call "speech_file_done" handle)))
    (if (>= r (ash 1 63)) (- r (ash 1 64)) r)))       ; the word is unsigned; -1 comes back as 2^64-1
(defun %ear-start () (%call "ear_start"))
(defun %ear-file (path) (let ((p (%bytes path))) (%call "ear_file" (kiln-swift::%addr p) (length p))))
(defun %ear-stop () (%call "ear_stop"))
(defun %ear-clear () (%call "ear_clear"))
(defun %ear-state () (%call "ear_state"))
(defun %ear-text () (%text-call "ear_text"))
(defun %ear-partial () (%text-call "ear_partial"))
(defun %ear-level () (/ (%call "ear_level") 1d6))
(defun %available-p () (ignore-errors (%call "speech_speaking") t))
) ; #-kiln-c

#+kiln-c
(progn
;;; ---- made here, by C ----------------------------------------------------------------------------------------

(defun %main (object selector return &rest args)
  (kiln-c::%call-main (kiln-c:c-symbol "objc_msgSend") return (list* object (kiln-c:objc-sel selector) args)))
(defun %cls (name) (kiln-c:objc-class name))
(defun %ns (text) "An NSString, retained." (kiln-c:objc-retain (kiln-c:with-autorelease-pool () (kiln-c:objc-retain (kiln-c:objc-string text)))))
(defun %lisp-text (ns) (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))

(defmacro with-objects ((&rest bindings) &body body)
  `(let ,bindings (unwind-protect (progn ,@body) (mapc #'kiln-c:objc-release (list ,@(mapcar #'first bindings))))))

(defun %frameworks ()
  (dolist (f '("AVFAudio" "Speech"))
    (kiln-c:c-library (format nil "/System/Library/Frameworks/~a.framework/~a" f f))))

(defun %session (mode)
  "The phone's audio session: play and record, to the speaker -- or Bluetooth headphones when they are on (A2DP) --
   mixed with others.  A Mac has none: its speaker is just there."
  (let ((cls (%cls "AVAudioSession")))
    (unless (zerop cls)
      (let ((session (%main cls "sharedInstance" :pointer)))
        (%main session "setCategory:mode:options:error:" :bool (kiln-c:c-variable "AVAudioSessionCategoryPlayAndRecord")
               (kiln-c:c-variable mode) (logior 1 8 32) 0)
        (%main session "setActive:error:" :bool 1 0)))))

;;; the jobs: things the platform answers later, each a function taken each frame until it says it is done

(defvar *jobs* (make-array 1 :initial-element nil))

(defun %poll-speech ()
  ;; the finished ones taken out of the list as it is NOW: a job may add one (permission given: the recognizer's)
  (let ((finished (remove-if-not (lambda (job) (handler-case (funcall job)
                                                 (serious-condition (e) (format t "~&speech: ~a~%" e) t)))
                                 (svref *jobs* 0))))
    (when finished
      (setf (svref *jobs* 0) (remove-if (lambda (job) (member job finished)) (svref *jobs* 0)))))
  nil)

(defun %job (fn)
  (unless (member '%poll-speech kiln-swift::*pollers*) (kiln-swift:add-poller '%poll-speech))
  (setf (svref *jobs* 0) (append (svref *jobs* 0) (list fn))))

(defun %recorder (entries &rest retain)
  "A block recording each call (its arguments retained where RETAIN says), and a reader for it: (block . reader)."
  (cons (kiln-c:c-block entries :retain retain) (kiln-c:make-ring-reader)))
(defun %recorded (r) (kiln-c:c-ring-take (kiln-c:c-block-ring (car r)) (cdr r)))

;;; the voice

(defvar *synthesizer* (make-array 1 :initial-element 0))

(defun %utterance (text)
  "An utterance (retained) of TEXT, in the US English voice."
  (with-objects ((s (%ns text)) (lang (%ns "en-US")))
    (let ((u (%main (%cls "AVSpeechUtterance") "speechUtteranceWithString:" :retained s)))
      (with-objects ((voice (%main (%cls "AVSpeechSynthesisVoice") "voiceWithLanguage:" :retained lang)))
        (%main u "setVoice:" :void voice))
      u)))

(defun %synthesizer ()
  (%frameworks)
  (when (zerop (svref *synthesizer* 0))
    (setf (svref *synthesizer* 0) (%main (%main (%cls "AVSpeechSynthesizer") "alloc" :pointer) "init" :pointer)))
  (svref *synthesizer* 0))

(defun %say (text)
  (%session "AVAudioSessionModeDefault")
  (with-objects ((u (%utterance text))) (%main (%synthesizer) "speakUtterance:" :void u))
  1)
(defun %hush () (%main (%synthesizer) "stopSpeakingAtBoundary:" :bool 0) 1)
(defun %speaking-p () (%main (%synthesizer) "isSpeaking" :bool))

;; files being written: each write has a synthesizer of its own (one that writes cannot also speak aloud), and its
;; buffers come to a block, which records them; each frame they are written to the file -- an empty one is the end
(defvar *file-states* (make-hash-table) "a file's handle: 0 writing, 1 written, -1 failed")
(defvar *next-file* (make-array 1 :initial-element 1))

(defun %to-file (text path)
  (let* ((h (prog1 (svref *next-file* 0) (incf (svref *next-file* 0))))
         (writer (%main (%main (%cls "AVSpeechSynthesizer") "alloc" :pointer) "init" :pointer))
         (r (%recorder 64 1))                              ; (block buffer), the buffer retained
         (file 0))
    (%synthesizer)
    (setf (gethash h *file-states*) 0)
    (with-objects ((u (%utterance text))) (%main writer "writeUtterance:toBufferCallback:" :void u (car r)))
    (%job (lambda ()
            (dolist (call (%recorded r))
              (let ((buffer (second call)))
                (unwind-protect
                     (cond ((/= 0 (gethash h *file-states*)))           ; failed already: the rest let go
                           ((zerop (kiln-c:objc-send buffer "frameLength" :u32))   ; the end
                            (setf (gethash h *file-states*) (if (zerop file) -1 1)))
                           (t
                            (when (zerop file)
                              (let ((format (kiln-c:objc-send buffer "format" :pointer)))
                                (with-objects ((p (%ns path)))
                                  (with-objects ((url (kiln-c:objc-send (%cls "NSURL") "fileURLWithPath:" :retained p)))
                                    (setf file (kiln-c:objc-send (kiln-c:objc-send (%cls "AVAudioFile") "alloc" :pointer)
                                                                 "initForWriting:settings:commonFormat:interleaved:error:" :pointer
                                                                 url (kiln-c:objc-send format "settings" :pointer)
                                                                 (kiln-c:objc-send format "commonFormat" :u64)
                                                                 (if (kiln-c:objc-send format "isInterleaved" :bool) 1 0) 0))))))
                            (when (or (zerop file) (not (kiln-c:objc-send file "writeFromBuffer:error:" :bool buffer 0)))
                              (format t "~&speech: writing ~a failed~%" path)
                              (setf (gethash h *file-states*) -1))))
                  (kiln-c:objc-release buffer))))
            (when (/= 0 (gethash h *file-states*))                ; done: the file closed, the writer let go
              (kiln-c:objc-release file)
              (kiln-c:objc-release writer)
              t)))
    h))

(defun %file-done (h) (gethash h *file-states* -1))

;;; the ear: 0 idle, 1 asking, 2 listening, 3 denied, 4 failed, 5 transcribing a file

(defstruct ear (state 0) (finished "") (partial "") (level 0d0) recognizer engine request task results tap)
(defvar *ear* (make-ear))

(defun %recognizer (e)
  (or (ear-recognizer e)
      (setf (ear-recognizer e)
            (with-objects ((id (%ns "en-US")))
              (let ((locale (kiln-c:objc-send (%cls "NSLocale") "localeWithLocaleIdentifier:" :pointer id)))
                (%main (%main (%cls "SFSpeechRecognizer") "alloc" :pointer) "initWithLocale:" :pointer locale))))))

(defun %commit (e)
  (let ((p (string-trim " " (ear-partial e))))
    (when (plusp (length p))
      (setf (ear-finished e) (if (zerop (length (ear-finished e))) p (concatenate 'string (ear-finished e) " " p)))))
  (setf (ear-partial e) ""))

(defun %authorize (e then)
  "Ask for speech recognition, then THEN; or the state says it was not allowed."
  (%frameworks)
  (if (zerop (%cls "SFSpeechRecognizer"))
      (setf (ear-state e) 4)                               ; no recognizer here (a TV)
      (let ((r (%recorder 4)))
        (setf (ear-state e) 1)
        (kiln-c:objc-send (%cls "SFSpeechRecognizer") "requestAuthorization:" :void (car r))
        (%job (lambda ()
                (let ((call (first (%recorded r))))
                  (when call
                    (if (= (second call) 3) (funcall then) (setf (ear-state e) 3))   ; authorized
                    t)))))))

(defun %results-job (e)
  "The recognizer's results, as they come: the partial replaced each time, a final one committed."
  (let ((r (ear-results e)))
    (%job (lambda ()
            (dolist (call (%recorded r))
              (destructuring-bind (result err) (subseq call 1 3)
                (when (and (plusp err) (zerop result))
                  (format t "~&speech: the recognizer: ~a~%"
                          (%lisp-text (kiln-c:objc-send err "localizedDescription" :pointer)))
                  (when (member (ear-state e) '(5 2)) (setf (ear-state e) 4)))
                (unless (zerop result)
                  (setf (ear-partial e)
                        (%lisp-text (kiln-c:objc-send (kiln-c:objc-send result "bestTranscription" :pointer) "formattedString" :pointer)))
                  (when (kiln-c:objc-send result "isFinal" :bool) (%commit e)))
                (when (or (plusp err) (and (plusp result) (kiln-c:objc-send result "isFinal" :bool)))
                  (when (= (ear-state e) 5) (setf (ear-state e) 0)))
                (kiln-c:objc-release result) (kiln-c:objc-release err)))
            (not (member (ear-state e) '(2 5)))))))

(defun %listen (e)
  (%authorize e (lambda ()
                  (let ((r (%recorder 4)))
                    (kiln-c:objc-send (%cls "AVAudioApplication") "requestRecordPermissionWithCompletionHandler:" :void (car r))
                    (%job (lambda ()
                            (let ((call (first (%recorded r))))
                              (when call
                                (if (logbitp 0 (second call)) (%start-engine e) (setf (ear-state e) 3))
                                t))))))))

(defun %start-engine (e)
  (%session "AVAudioSessionModeMeasurement")
  (let* ((request (%main (%main (%cls "SFSpeechAudioBufferRecognitionRequest") "alloc" :pointer) "init" :pointer))
         (engine (or (ear-engine e) (setf (ear-engine e) (%main (%main (%cls "AVAudioEngine") "alloc" :pointer) "init" :pointer))))
         (input (%main engine "inputNode" :pointer))
         (format (%main input "outputFormatForBus:" :retained 0))
         (tap (or (ear-tap e) (setf (ear-tap e) (%recorder 256 1)))))
    (%main request "setShouldReportPartialResults:" :void 1)
    (%main request "setRequiresOnDeviceRecognition:" :void 0)
    (setf (ear-request e) request)
    (%recorded tap)                                        ; from now
    (%main input "removeTapOnBus:" :void 0)
    (%main input "installTapOnBus:bufferSize:format:block:" :void 0 1024 format (car tap))
    (kiln-c:objc-release format)
    (%main engine "prepare" :void)
    (if (not (%main engine "startAndReturnError:" :bool 0))
        (progn (format t "~&speech: the microphone does not start~%") (setf (ear-state e) 4))
        (progn
          (setf (ear-state e) 2)
          ;; the microphone's buffers, to the request, each frame; and their level
          (%job (lambda ()
                  (dolist (call (%recorded tap))
                    (let ((buffer (second call)))
                      (unless (zerop (or (ear-request e) 0))
                        (kiln-c:objc-send (ear-request e) "appendAudioPCMBuffer:" :void buffer)
                        (let* ((n (kiln-c:objc-send buffer "frameLength" :u32))
                               (data (kiln-c:objc-send buffer "floatChannelData" :pointer)))
                          (when (and (plusp n) (plusp data))
                            (let ((p (kiln-c:c-ref data 0)) (sum 0d0))
                              (dotimes (i n) (let ((v (kiln-c::%bits-single (kiln-c:c-ref-u32 p (* 4 i))))) (incf sum (* v v))))
                              (setf (ear-level e) (sqrt (/ sum n)))))))
                      (kiln-c:objc-release buffer)))
                  (/= (ear-state e) 2)))
          (setf (ear-results e) (%recorder 64 1 2))         ; (block result error), both retained
          (setf (ear-task e) (%main (%recognizer e) "recognitionTaskWithRequest:resultHandler:" :retained request (car (ear-results e))))
          (%results-job e)))))

(defun %ear-start ()
  (let ((e *ear*)) (unless (member (ear-state e) '(1 2)) (%listen e)) 1))

(defun %ear-stop ()
  (let ((e *ear*))
    (when (and (ear-engine e) (%main (ear-engine e) "isRunning" :bool))
      (%main (ear-engine e) "stop" :void)
      (%main (%main (ear-engine e) "inputNode" :pointer) "removeTapOnBus:" :void 0))
    (when (ear-request e) (%main (ear-request e) "endAudio" :void) (kiln-c:objc-release (ear-request e)))
    (when (ear-task e) (%main (ear-task e) "finish" :void) (kiln-c:objc-release (ear-task e)))
    (setf (ear-request e) nil (ear-task e) nil (ear-level e) 0d0)
    (%commit e)
    (unless (= (ear-state e) 3) (setf (ear-state e) 0))
    1))

(defun %ear-file (path)
  (let ((e *ear*))
    (%authorize e (lambda ()
                    (with-objects ((p (%ns path)))
                      (with-objects ((url (kiln-c:objc-send (%cls "NSURL") "fileURLWithPath:" :retained p)))
                        (let ((request (%main (%main (%cls "SFSpeechURLRecognitionRequest") "alloc" :pointer) "initWithURL:" :pointer url)))
                          (%main request "setShouldReportPartialResults:" :void 0)
                          (%main request "setRequiresOnDeviceRecognition:" :void 0)
                          (setf (ear-state e) 5 (ear-results e) (%recorder 16 1 2))
                          (when (ear-task e) (kiln-c:objc-release (ear-task e)))
                          (setf (ear-task e) (%main (%recognizer e) "recognitionTaskWithRequest:resultHandler:" :retained
                                                    request (car (ear-results e))))
                          (kiln-c:objc-release request)
                          (%results-job e))))))
    1))

(defun %ear-clear () (setf (ear-finished *ear*) "" (ear-partial *ear*) "") 1)
(defun %ear-state () (ear-state *ear*))
(defun %ear-text ()
  (let* ((e *ear*) (p (string-trim " " (ear-partial e))) (f (ear-finished e)))
    (cond ((zerop (length p)) f) ((zerop (length f)) p) (t (concatenate 'string f " " p)))))
(defun %ear-partial () (ear-partial *ear*))
(defun %ear-level () (min 1d0 (ear-level *ear*)))
(defun %available-p () (%frameworks) (plusp (%cls "AVSpeechSynthesizer")))
) ; #+kiln-c

;;; ---- the voice ---------------------------------------------------------------------------------------

(defclass platform-voice () ()
  (:documentation "The platform's voice: AVSpeechSynthesizer, through the speaker."))

(defmethod glass.desk:voice-say ((v platform-voice) text) (%say text))

(defmethod glass.desk:voice-hush ((v platform-voice)) (%hush))

(defmethod glass.desk:voice-state ((v platform-voice))
  (if (%speaking-p) "Speaking..." "Ready"))

(defmethod glass.desk:voice-report ((v platform-voice)) "the phone's own voice")

;;; ---- the ear -----------------------------------------------------------------------------------------

(defclass platform-ear () ()
  (:documentation "The platform's ear: SFSpeechRecognizer on the microphone, or on a file."))

(defmethod glass.desk:ear-start ((e platform-ear)) (%ear-start))
(defmethod glass.desk:ear-stop ((e platform-ear)) (%ear-stop))
(defmethod glass.desk:ear-clear ((e platform-ear)) (%ear-clear))

(defmethod glass.desk:ear-state ((e platform-ear))
  (case (%ear-state)
    (0 "Idle")
    (1 "Asking for permission...")
    (2 (if (plusp (length (%ear-partial))) "Hearing..." "Listening"))
    (3 "Not allowed: Settings, modus, Microphone and Speech Recognition")
    (4 "The microphone did not start")
    (5 "Transcribing a file...")
    (t "?")))

(defmethod glass.desk:ear-report ((e platform-ear)) "the phone's own recognizer")
(defmethod glass.desk:ear-text ((e platform-ear)) (%ear-text))
(defmethod glass.desk:ear-level ((e platform-ear)) (%ear-level))

(defun ear-busy-p ()
  "T while the ear is asking for permission or transcribing a file."
  (member (%ear-state) '(1 5)))

;;; ---- installing them, and files -----------------------------------------------------------------------

(defun install-platform-speech ()
  "Make the platform's voice and ear glass's *VOICE* and *EAR*, when the bridge has them."
  (when (%available-p)
    (setf glass.desk:*voice* (make-instance 'platform-voice)
          glass.desk:*ear* (make-instance 'platform-ear))
    t))

(defun say-to-file (text path)
  "Say TEXT into a WAV at PATH, not aloud.  A handle: FILE-SAID answers 0 writing, 1 written, -1 failed."
  (%to-file text path))

(defun file-said (handle) (%file-done handle))

(defun hear-file (path) (%ear-file path))

(defun normalize (text)
  "TEXT lowercased, with only letters, digits and single spaces: what a recognizer heard, comparable with
   what was said."
  (let ((out (make-string-output-stream)) (space nil))
    (loop for ch across (string-downcase text)
          do (cond ((alphanumericp ch) (when space (write-char #\Space out)) (setf space nil) (write-char ch out))
                   (t (setf space (plusp (file-position out))))))
    (get-output-stream-string out)))

(defun %temp-path (name)
  "NAME in the app's temporary directory ($TMPDIR, or $TEMP on Windows; it may or may not end in a slash)."
  (let ((dir (or (modus-int::%cli-getenv "TMPDIR") (modus-int::%cli-getenv "TEMP") "/tmp")))
    (concatenate 'string (string-right-trim "/\\" dir) "/" name)))

(defun round-trip (text done &key (path (%temp-path "kiln-round-trip.caf")) said)
  "Say TEXT into a file, transcribe the file, and call DONE with what was heard (\"\" if nothing, and :FAILED
   when the recognizer could not run) -- driven from the frame hooks, a step a frame, so the app never waits on
   it.  SAID, when given, is called with T or NIL as soon as the file is written or has failed."
  (glass.desk:ear-clear glass.desk:*ear*)
  (let ((handle (say-to-file text path)) (stage :saying) (hook nil) (frames 0))
    (setf hook
          (lambda ()
            (incf frames)
            (case stage
              (:saying
               (case (file-said handle)
                 (1 (when said (funcall said t)) (hear-file path) (setf stage :hearing frames 0))
                 (-1 (when said (funcall said nil)) (setf stage :done) (funcall done ""))))
              (:hearing
               ;; asking (1) or transcribing (5) still; give it time to start before believing idle
               (when (and (> frames 30) (not (ear-busy-p)))
                 (setf stage :done)
                 (funcall done (if (= (%ear-state) 4) :failed (glass.desk:ear-text glass.desk:*ear*))))))
            (when (eq stage :done)
              (setf cl-user::*kiln-frame-hooks* (remove hook cl-user::*kiln-frame-hooks*)))))
    (push hook cl-user::*kiln-frame-hooks*)
    handle))
