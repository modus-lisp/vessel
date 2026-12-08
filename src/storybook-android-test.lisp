;;;; storybook-android-test.lisp -- the storybook's events on Android, end to end: each check works a real view the
;;;; way a finger would (performClick, setChecked, an item's click) and reads what the story made of it.  The event goes
;;;; the whole way: Java's listener, the launcher's proxy and queue, the type-5 event, JPOLL, the host's UI-EVENT,
;;;; SWIFT-PUMP, the story's handler.  Loaded by storybook-android.lisp when the app has an asset storybook-test
;;;; (storybook-apk.sh IMAGE OUT.apk test); its lines start with "== ".

(defpackage #:storybook-android-test (:use #:cl #:modus-jni))
(in-package #:storybook-android-test)

(defvar *pass* 0)
(defvar *fail* 0)

(defun check (name ok &optional detail)
  (if ok (incf *pass*) (incf *fail*))
  (format t "~&== ~:[FAIL~;ok  ~] ~A~@[ (~A)~]~%" ok name (unless ok detail))
  (finish-output))

(defun story (name)
  (kiln-storybook::%show name)
  (vessel-android:frames 6)
  kiln-storybook::*story*)

(defun view (h) (vessel-android::ctl-view (vessel-android::ctl-of h)))
(defun data (h) (vessel-android::ctl-data (vessel-android::ctl-of h)))
(defun text (h) (kiln-swift:ui-text-value h))
(defun settle () (vessel-android:frames 6))
(defun click (v) (jcall v "performClick" "()Z") (settle))

(defun drag (v points)
  "A finger on V through POINTS, (fx fy) fractions of its size: down at the first, up at the last."
  (let ((w (jcall v "getWidth" "()I")) (hh (jcall v "getHeight" "()I")) (n (length points))
        (down (jcall "android.os.SystemClock" "uptimeMillis" "()J")))
    (loop for (fx fy) in points for i from 0
          do (let ((ev (jcall "android.view.MotionEvent" "obtain" "(JJIFFI)Landroid/view/MotionEvent;"
                              down (jcall "android.os.SystemClock" "uptimeMillis" "()J") (cond ((= i 0) 0) ((= i (1- n)) 1) (t 2)) (float (* fx w)) (float (* fy hh)) 0)))
               (jcall v "dispatchTouchEvent" "(Landroid/view/MotionEvent;)Z" ev)
               (jcall ev "recycle" "()V")
               (jfree ev)
               (vessel-android:frames 1))))
  (settle))

(defmacro checking (name &body body)
  `(handler-case (progn ,@body)
     (error (e) (check ,name nil (princ-to-string e)))))

(checking "button: two taps"
  (destructuring-bind (count button) (story "button")
    (click (view button)) (click (view button))
    (check "button: two taps" (string= (text count) "tapped 2 times") (text count))))

(checking "switch: on"
  (destructuring-bind (state switch) (story "switch")
    (jcall (view switch) "setChecked" "(Z)V" t) (settle)
    (check "switch: on" (string= (text state) "on") (text state))))

(checking "text: typing mirrors"
  (destructuring-bind (field mirror done) (story "text")
    (declare (ignore done))
    (jcall (view field) "setText" "(Ljava/lang/CharSequence;)V" "héllo ✓") (settle)
    (check "text: typing mirrors" (string= (text mirror) "héllo ✓") (text mirror))))

(checking "stepper: + then + then -"
  (destructuring-bind (stepper readout) (story "stepper")
    (let* ((row (view stepper))
           (minus (jcall row "getChildAt" "(I)Landroid/view/View;" 0))
           (plus (jcall row "getChildAt" "(I)Landroid/view/View;" 1)))
      (click plus) (click plus) (click minus)
      (check "stepper: + then + then -" (string= (text readout) "value 51") (text readout)))))

(checking "list: select row 3"
  (destructuring-bind (table selected) (story "list")
    (jcall (view table) "performItemClick" "(Landroid/view/View;IJ)Z" nil 2 2) (settle)
    (check "list: select row 3" (string= (text selected) "selected: row 3") (text selected))))

(checking "tabs: pick three"
  (destructuring-bind (bar readout) (story "tabs")
    (click (third (getf (data bar) :buttons)))
    (check "tabs: pick three" (string= (text readout) "tab: three") (text readout))))

(checking "picker: from code"
  (destructuring-bind (wheel readout choose) (story "picker")
    (click (view choose))
    (check "picker: from code" (and (string= (text readout) "colour: blue")
                                    (= 2 (jcall (view wheel) "getValue" "()I")))
           (text readout))))

(checking "picker: a turn of the wheel"
  (destructuring-bind (wheel readout choose) (story "picker")
    (declare (ignore choose))
    ;; a drag up: the wheel turns on
    (drag (view wheel) '((0.5 0.5) (0.5 0.45) (0.5 0.35) (0.5 0.2) (0.5 0.17) (0.5 0.17)))
    (vessel-android:frames 30)
    (let ((value (jcall (view wheel) "getValue" "()I")))       ; a drag may fling on past the next row
      (check "picker: a turn of the wheel"
             (and (plusp value) (string= (text readout) (format nil "colour: ~A" (nth value '("red" "green" "blue")))))
             (format nil "~A, value ~D" (text readout) value)))))

(checking "segment: pick two"
  (let* ((hs (story "segment"))
         (seg (find-if (lambda (h) (eq (vessel-android::ctl-kind (vessel-android::ctl-of h)) :segmented)) hs))
         (label (find-if (lambda (h) (eq (vessel-android::ctl-kind (vessel-android::ctl-of h)) :label)) hs)))
    (click (second (getf (data seg) :buttons)))
    (check "segment: pick two" (search "two" (text label)) (text label))))

(checking "slider: a drag"
  (let* ((hs (story "slider"))
         (slider (find-if (lambda (h) (eq (vessel-android::ctl-kind (vessel-android::ctl-of h)) :slider)) hs))
         (label (find-if (lambda (h) (eq (vessel-android::ctl-kind (vessel-android::ctl-of h)) :label)) hs))
         (v (view slider)))
    (drag v '((0.05 0.5) (0.5 0.5) (0.75 0.5) (0.75 0.5)))
    (check "slider: a drag" (not (search "50" (text label))) (text label))))

(checking "alert: choose Delete"
  (destructuring-bind (show readout) (story "alert")
    (click (view show))
    (let ((delete (jcall vessel-android::*alert-dialog* "getButton" "(I)Landroid/widget/Button;" -1)))  ; BUTTON_POSITIVE
      (check "alert: shown" (jcall vessel-android::*alert-dialog* "isShowing" "()Z"))
      (click delete)
      (jfree delete))
    (check "alert: choose Delete" (string= (text readout) "chose: Delete") (text readout))))

;;; ---- page 10: the app layer (android-ui-app.lisp) ---------------------------------------------------------------

(defun va (name) (find-symbol name "VESSEL-ANDROID"))
(defun vcall (name &rest args) (apply (va name) args))
(defun ctls-of-kind (kind)
  (loop for h being the hash-keys of (symbol-value (va "*CTLS*")) using (hash-value c)
        when (eq (vessel-android::ctl-kind c) kind) collect (cons h c)))
(defun view-text (v) (or (jstring-of (jcall v "getText" "()Ljava/lang/CharSequence;")) ""))
(defun list-lines (lv)
  (let ((ad (jcall lv "getAdapter" "()Landroid/widget/ListAdapter;")))
    (prog1 (if ad (loop for i below (jcall ad "getCount" "()I")
                        collect (jstring-of (jcall ad "getItem" "(I)Ljava/lang/Object;" i)))
               '())
      (jfree ad))))
(defun row-position (lv text)
  (position-if (lambda (l) (and l (search text l))) (list-lines lv)))
(defun tap-row (lv text)
  (let ((pos (row-position lv text)))
    (when pos (jcall lv "performItemClick" "(Landroid/view/View;IJ)Z" nil pos pos))
    (settle)
    pos))
(defun back-key () (prog1 (vcall "AP-BACK-KEY") (settle)))
(defun top-screen () (let ((nav (first (symbol-value (va "*AP-NAVS*"))))) (and nav (vcall "AP-TOP" nav))))
(defun top-table (s) (vessel-android::ap-tab-list (first (vessel-android::ap-screen-tabs s))))
(defun dialog-button (which) (jcall vessel-android::*alert-dialog* "getButton" "(I)Landroid/widget/Button;" which))

(checking "nalert: OK with its field"
  (destructuring-bind (readout ask) (story "nalert")
    (click (view ask))
    (check "nalert: shown" (jcall vessel-android::*alert-dialog* "isShowing" "()Z"))
    (click (dialog-button -1))                                            ; OK, the positive
    (check "nalert: OK with its field" (string= (text readout) "answer: 0 Ada") (text readout))))

(checking "form: Save, its values"
  (destructuring-bind (readout edit) (story "form")
    (click (view edit))
    (let* ((f (vessel-android::ctl-data (cdr (find-if (lambda (hc) (vessel-android::ap-form-view (vessel-android::ctl-data (cdr hc))))
                                                         (ctls-of-kind :app-form)))))
           (controls (mapcar #'cdr (vessel-android::ap-form-controls f))))
      (check "form: four controls" (= 4 (length controls)))
      (jcall (first controls) "setText" "(Ljava/lang/CharSequence;)V" "modus.dev")
      (jcall (third controls) "setChecked" "(Z)V" nil)
      (jcall (fourth controls) "setSelection" "(I)V" 2)
      ;; Check (the button after the four rows), then Save (the bar's last view)
      (let* ((cover (vessel-android::ap-form-view f))
             (bar (jcall cover "getChildAt" "(I)Landroid/view/View;" 0))
             (col (jcall (jcall cover "getChildAt" "(I)Landroid/view/View;" 1) "getChildAt" "(I)Landroid/view/View;" 0)))
        (check "form: its Check button" (string= (view-text (jcall col "getChildAt" "(I)Landroid/view/View;" 4)) "Check"))
        (click (jcall col "getChildAt" "(I)Landroid/view/View;" 4))
        (click (jcall bar "getChildAt" "(I)Landroid/view/View;" (1- (jcall bar "getChildCount" "()I")))))
      (check "form: Save, its values" (string= (text readout) "form: 1 modus.dev 443 0 2 checked") (text readout)))))

(checking "invoice: shown, Done"
  (destructuring-bind (readout pay) (story "invoice")
    (click (view pay))
    (let ((d (vessel-android::ctl-data (cdr (first (ctls-of-kind :app-invoice))))))
      (check "invoice: its status" (string= (view-text (getf d :status)) "Waiting for the storybook...")
             (view-text (getf d :status)))
      (let* ((bar (jcall (getf d :view) "getChildAt" "(I)Landroid/view/View;" 0))
             (done (jcall bar "getChildAt" "(I)Landroid/view/View;" (1- (jcall bar "getChildCount" "()I")))))
        (click done))
      (check "invoice: Done" (string= (text readout) "invoice: closed") (text readout)))))

(checking "look: the note, Close"
  (destructuring-bind (readout look) (story "look")
    (click (view look))
    (let ((p (vessel-android::ctl-data (cdr (first (ctls-of-kind :app-preview))))))
      (check "look: the note's text" (search "A note from the storybook." (view-text (vessel-android::ap-pane-text p))))
      (vcall "AP-PANE-CLOSED" p t)
      (settle)
      (check "look: Close" (string= (text readout) "previewed: yes") (text readout)))))

(checking "app: the whole app"
  (destructuring-bind (readout open) (story "app")
    (click (view open))
    (let* ((root (top-screen)) (lv (top-table root)))
      (check "app: its sections and rows"
             (and (row-position lv "PLACES") (row-position lv "Inbox") (row-position lv "Archive   120")
                  (row-position lv "folders and a file"))
             (list-lines lv))
      (tap-row lv "Inbox")
      (check "app: row 0 pushes Inbox" (and (string= (text readout) "app: row 0")
                                            (string= (vessel-android::ap-screen-title (top-screen)) "Inbox"))
             (text readout))
      (check "app: Back takes it" (back-key))
      (check "app: popped" (and (string= (text readout) "app: popped") (eq (top-screen) root)) (text readout))
      ;; the chat: a compose bar
      (tap-row lv "Chat")
      (let* ((chat (top-screen))
             (compose (vessel-android::ctl-of (vessel-android::ap-screen-compose chat))))
        (jcall (vessel-android::ctl-view compose) "setText" "(Ljava/lang/CharSequence;)V" "hello there")
        (funcall (getf (vessel-android::ctl-data compose) :send))
        (settle)
        (check "app: the compose bar sends" (string= (text readout) "app: said hello there") (text readout))
        (check "app: the chat's row" (row-position (top-table chat) "hello there") (list-lines (top-table chat))))
      (back-key)
      ;; the browser: a page, a file in the pane, a folder, back out
      (tap-row lv "Browse")
      (let* ((bs (top-screen)) (home (top-table bs)))
        (check "app: the browser's rows" (and (row-position home "docs") (row-position home "notes.txt")) (list-lines home))
        (tap-row home "notes.txt")
        (let ((p (vessel-android::ap-browser-pane (vessel-android::ap-screen-browser bs))))
          (check "app: previewing" (string= (text readout) "app: previewing") (text readout))
          (check "app: the file in the pane" (search "A second line." (view-text (vessel-android::ap-pane-text p)))))
        (back-key)
        (check "app: Back closes the pane" (string= (text readout) "app: shelf closed") (text readout))
        (tap-row home "docs")
        (check "app: a folder's page" (and (string= (text readout) "app: docs") (row-position (top-table bs) "plan.md"))
               (text readout))
        (check "app: the page's path" (search "docs" (vessel-android::ap-screen-title bs)) (vessel-android::ap-screen-title bs))
        (back-key)
        (check "app: up a folder" (string= (text readout) "app: up a folder") (text readout))
        (back-key)
        (check "app: left the browser" (and (string= (text readout) "app: left the browser") (eq (top-screen) root))
               (text readout)))
      ;; the status bar, from a bar menu's "Show Status"
      (let ((nav (first vessel-android::*ap-navs*)))
        (kiln-native:app-status (vessel-android::ap-nav-handle nav) "Working" :progress 0.4 :cancel t)
        (settle)
        (let ((st (vessel-android::ap-nav-status nav)))
          (check "app: the status bar" (and (string= (view-text (second st)) "Working")
                                           (= 400 (jcall (third st) "getProgress" "()I"))
                                           (string= (view-text (fourth st)) "Cancel"))))
        (kiln-native:app-status (vessel-android::ap-nav-handle nav) "")
        ;; close: the root's left bar button
        (click (jcall (vessel-android::ap-screen-left root) "getChildAt" "(I)Landroid/view/View;" 0))
        (check "app: closed" (and (string= (text readout) "app: closed") (null vessel-android::*ap-navs*))
               (text readout))))))

;; answers from elsewhere: the system's resolver, and a document picked in the system's picker
(defun wait-for (kind handle seconds)
  "The value of HANDLE's next KIND event, or :NONE after SECONDS."
  (let ((got :none))
    (kiln-swift:on-event kind handle (lambda (value h) (declare (ignore h)) (setf got value)))
    (loop repeat (* seconds 30) while (eq got :none) do (vessel-android:frames 1))
    got))

(defun online-p ()
  (let* ((cm (jcall +activity+ "getSystemService" "(Ljava/lang/String;)Ljava/lang/Object;" "connectivity"))
         (net (jcall cm "getActiveNetwork" "()Landroid/net/Network;")))
    (prog1 (and net t) (jfree cm) (when net (jfree net)))))

(if (online-p)
    (checking "resolve: a name"
      (let ((v (wait-for :resolved (kiln-native:app-resolve "example.com") 20)))
        (check "resolve: a name" (and (stringp v) (= 3 (count #\. v))) v)))
    (format t "~&== skip resolve: a name (the device has no network)~%"))
(checking "resolve: no such name"
  (let ((v (wait-for :resolved (kiln-native:app-resolve "no-such-host.invalid") 20)))
    (check "resolve: no such name" (equal v "") v)))

;; speech: said to a file -- written where the device has an engine, an answer of -1 (not a wait) where it has none
(checking "speech: to a file"
  (let* ((path (format nil "~A/said.wav" (vessel-android::ap-documents)))
         (h (kiln-speech:say-to-file "modus on Android" path))
         (r 0))
    (loop repeat 600 while (eql r 0) do (vessel-android:frames 1) (setf r (kiln-speech:file-said h)))
    (check (format nil "speech: to a file (~A)" (if (eql r 1) "written" "no engine"))
           (or (and (eql r 1) (probe-file path)) (and (eql r -1) (eq vessel-android::*tts-state* :failed)))
           r)))

;; motion: followed, then the turn since the neutral pose -- a phone lying still has not turned
(checking "motion: followed"
  (check "motion: followed" (kiln-motion:device-motion t))
  (let ((m nil))
    (loop repeat 120 until (setf m (kiln-motion:device-attitude)) do (vessel-android:frames 1))
    (vessel-android:frames 60)
    (setf m (kiln-motion:device-attitude))
    (check "motion: still, so no turn"
           (and m (> (aref m 0) 0.99) (> (aref m 4) 0.99) (> (aref m 8) 0.99))
           (and m (coerce m 'list))))
  (kiln-motion:device-motion nil))

;; now playing: what is said reads back from the session, and its buttons come back as media commands
(checking "now playing"
  (let ((got '()))
    (kiln-media:on-media (lambda (c) (push c got)))
    (kiln-media:now-playing :title "A Song" :artist "Someone" :album "Album" :duration 200 :position 10 :playing t)
    (settle)
    (let* ((session (second vessel-android::*np*))
           (ctl (jcall session "getController" "()Landroid/media/session/MediaController;"))
           (md (jcall ctl "getMetadata" "()Landroid/media/MediaMetadata;"))
           (title (jcall md "getString" "(Ljava/lang/String;)Ljava/lang/String;" "android.media.metadata.TITLE"))
           (st (jcall ctl "getPlaybackState" "()Landroid/media/session/PlaybackState;"))
           (tc (jcall ctl "getTransportControls" "()Landroid/media/session/MediaController$TransportControls;")))
      (check "now playing: the title" (equal title "A Song") title)
      (let ((state (jcall st "getState" "()I")) (at (jcall st "getPosition" "()J")))
        (check "now playing: playing, from 10 s on" (and (eql 3 state) (<= 10000 at 12000)) (list state at)))
      (jcall tc "pause" "()V") (jcall tc "skipToNext" "()V") (jcall tc "seekTo" "(J)V" 5000)
      (loop repeat 90 until (>= (length got) 3) do (vessel-android:frames 1))
      (check "now playing: its buttons" (equal (reverse got) '(:pause :next (:seek 5.0))) (reverse got))
      (jfree ctl md st tc))
    (kiln-media:now-playing-clear)))

;; the microphone and the ear: its permission is the system's dialog, which needs a finger (storybook-test-pick says
;; one will come, and "== permission up" calls it) unless the app has it already
(defun wait-while (seconds test)
  (loop repeat (* seconds 30) while (funcall test) do (vessel-android:frames 1)))

(when (or (vessel-android::permitted-p vessel-android::+record-audio+) (cl-user::asset-text "storybook-test-pick"))
  (checking "mic"
    (kiln-mic:mic-start 16000)
    (when (eq (kiln-mic:mic-state) :asking) (format t "~&== permission up~%") (finish-output))
    (wait-while 60 (lambda () (eq (kiln-mic:mic-state) :asking)))
    (check "mic: allowed and capturing" (eq (kiln-mic:mic-state) :capturing) (kiln-mic:mic-state))
    (let ((total 0) (buf (make-array 4000 :element-type '(signed-byte 16) :initial-element 0)))
      (loop repeat 90 while (< total 8000)
            do (vessel-android:frames 1)
               (incf total (nth-value 1 (kiln-mic:mic-read buf))))
      (check "mic: its samples come" (>= total 8000) (list total (kiln-mic:mic-dropped) (kiln-mic:mic-level))))
    (kiln-mic:mic-stop)
    (check "mic: stopped" (eq (kiln-mic:mic-state) :off) (kiln-mic:mic-state)))
  ;; the ear: words where the device has a recognizer, "did not start" (4) at once where it has none
  (flet ((ear-check (name start)
           (kiln-speech::%ear-clear)
           (funcall start)
           (wait-while 1 (lambda () t))
           (wait-while 30 (lambda () (member (kiln-speech::%ear-state) '(1 2 5))))
           (let ((state (kiln-speech::%ear-state)) (text (kiln-speech::%ear-text)))
             (check (format nil "~A (~A)" name (if (= state 4) "no recognizer" "heard"))
                    (or (and (= state 0) (plusp (length text))) (and (= state 4) (equal text "")))
                    (list state text)))))
    (ear-check "ear: the microphone" #'kiln-speech::%ear-start)
    (let ((path (format nil "~A/said.wav" (vessel-android::ap-documents))))
      (when (probe-file path)
        (ear-check "ear: a file" (lambda () (kiln-speech:hear-file path)))))))

;; where the device is: asked as the microphone is, then a fix (the emulator's GPS has one)
(when (or (vessel-android::permitted-p vessel-android::+coarse-location+) (cl-user::asset-text "storybook-test-pick"))
  (checking "location"
    (let ((answer :none))
      (kiln-location:location-ask (lambda (ok) (setf answer ok)))
      (when (eq answer :none) (format t "~&== permission up~%") (finish-output))
      (wait-while 60 (lambda () (eq answer :none)))
      (check "location: allowed" (and (eq answer t) (eq (kiln-location:location-permission) :allowed))
             (list answer (kiln-location:location-permission))))
    (kiln-location:location-start)
    (wait-while 15 (lambda () (null (kiln-location:location))))
    (multiple-value-bind (lat lon acc) (kiln-location:location)
      (check "location: a fix" (and lat (<= -90 lat 90) (<= -180 lon 180) (plusp acc)) (list lat lon acc)))
    (kiln-location:location-stop)))

;; notifications: asked for, posted, tapped (its intent sent as the shade would), and one for later
(defun active-notification (h)
  "The app's notification for handle H, if it is showing: a StatusBarNotification."
  (let* ((nm (vessel-android::notification-manager))
         (arr (jcall nm "getActiveNotifications" "()[Landroid/service/notification/StatusBarNotification;"))
         (l (jcall "java.util.Arrays" "asList" "([Ljava/lang/Object;)Ljava/util/List;" arr)))
    (prog1 (loop for i below (jcall l "size" "()I")
                 for sbn = (jcall l "get" "(I)Ljava/lang/Object;" i)
                 if (eql (jcall sbn "getId" "()I") (+ 1000 h)) return sbn
                 else do (jfree sbn))
      (jfree nm arr l))))

(when (or (vessel-android::permitted-p vessel-android::+post-notifications+) (cl-user::asset-text "storybook-test-pick"))
  (checking "notify"
    (let ((answer :none))
      (kiln-notify:notify-ask (lambda (ok) (setf answer ok)))
      (when (eq answer :none) (format t "~&== permission up~%") (finish-output))
      (wait-while 60 (lambda () (eq answer :none)))
      (check "notify: allowed" (and (eq answer t) (eq (kiln-notify:notify-permission) :allowed))
             (list answer (kiln-notify:notify-permission))))
    (let* ((tapped nil)
           (h (kiln-notify:notify "From modus" "A test notification" :on-click (lambda () (setf tapped t)))))
      (vessel-android:frames 10)
      (let ((sbn (active-notification h)))
        (check "notify: posted" sbn)
        (when sbn
          (let* ((n (jcall sbn "getNotification" "()Landroid/app/Notification;"))
                 (tap (jget n "contentIntent" "Landroid/app/PendingIntent;")))
            (jcall tap "send" "()V")
            (jfree n tap sbn))
          (wait-while 10 (lambda () (not tapped)))
          (check "notify: its tap comes back" tapped))))
    (let ((h (kiln-notify:notify "Later" "A second on" :after 1)))
      (vessel-android:frames 5)
      (let ((early (active-notification h)))
        (wait-while 4 (lambda () (not (let ((sbn (active-notification h))) (when sbn (jfree sbn) t)))))
        (let ((late (active-notification h)))
          (check "notify: one for later, later" (and (null early) late) (list early late))
          (when late (jfree late)))))))

;; the GPU: OpenGL ES through the launcher -- the storybook's triangle drawn into a view (its pixels read back from
;; the TextureView), and a compute kernel's answer read back
;; a frame of two passes, a viewport and a scissor rectangle, blends, samplers and 32-bit indices, each seen in VIEW's
;; pixels: a whole-view triangle of a colour (constants) or of a texture, 2 x 1, black then white, across the view
(defparameter *fill-shader* "
layout(std430, binding = 0) readonly buffer C { vec4 colour; };
layout(binding = 0) uniform sampler2D tex;
VARYING vec2 uv;
#ifdef VERTEX
void fill_vertex() {
  vec2 p = vec2(float((gl_VertexID & 1) * 4 - 1), float((gl_VertexID >> 1) * 4 - 1));
  uv = p * 0.5 + 0.5;
  gl_Position = vec4(p, 0.5, 1.0);
}
#endif
#ifdef FRAGMENT
layout(location = 0) out vec4 frag;
void fill_fragment() { frag = colour; }
void texture_fragment() { frag = texture(tex, uv); }
#endif
")

(defun view-pixels (view points)
  "VIEW's colours (#xRRGGBB) at POINTS, (fx fy) fractions of its size from its top left."
  (let ((bm (jcall (vessel-android::ctl-view (gethash view vessel-android::*ctls*)) "getBitmap" "()Landroid/graphics/Bitmap;")))
    (when bm
      (prog1 (let ((w (jcall bm "getWidth" "()I")) (h (jcall bm "getHeight" "()I")))
               (loop for (fx fy) in points
                     collect (logand #xFFFFFF (jcall bm "getPixel" "(II)I" (floor (* fx w)) (floor (* fy h))))))
        (jfree bm)))))

(defun gpu-more (view)
  (let* ((shader (kiln-gpu:gpu-shader *fill-shader*))
         (over (and shader (kiln-gpu:gpu-pipeline shader "fill_vertex" "fill_fragment" :blend :none)))
         (add (and shader (kiln-gpu:gpu-pipeline shader "fill_vertex" "fill_fragment" :blend :add)))
         (textured (and shader (kiln-gpu:gpu-pipeline shader "fill_vertex" "texture_fragment" :blend :none)))
         (tex (kiln-gpu:gpu-texture (make-array 8 :element-type '(unsigned-byte 8) :initial-contents '(0 0 0 255 255 255 255 255)) 2 1))
         (indices (kiln-gpu:gpu-indices '(0 1 2) :bits 32)))
    (check "gpu: pipelines with blends, a texture, 32-bit indices"
           (and over add textured tex (= 32 (kiln-gpu:gpu-index-bits indices))))
    (multiple-value-bind (w h) (kiln-gpu:gpu-view-size view)
      (flet ((frame (fn) (dotimes (i 4) (funcall fn) (vessel-android:frames 1)) (vessel-android:frames 4))
             (hex (cs) (mapcar (lambda (c) (format nil "~6,'0X" c)) cs)))
        ;; blue, then a second pass: its left half red (no blend, the alpha ignored), its top right green added
        (frame (lambda ()
                 (kiln-gpu:with-gpu-pass (pass view :clear #x0000FF :present nil))
                 (kiln-gpu:with-gpu-pass (pass view :clear nil)
                   (kiln-gpu:gpu-use pass over)
                   (kiln-gpu:gpu-viewport pass 0 0 (floor w 2) h)
                   (kiln-gpu:gpu-constants pass (kiln-gpu:floats 1.0 0.0 0.0 0.5) 0)
                   (kiln-gpu:gpu-draw pass 3)
                   (kiln-gpu:gpu-use pass add)
                   (kiln-gpu:gpu-viewport pass 0 0 w h)
                   (kiln-gpu:gpu-scissor pass (floor w 2) 0 (- w (floor w 2)) (floor h 2))
                   (kiln-gpu:gpu-constants pass (kiln-gpu:floats 0.0 1.0 0.0 1.0) 0)
                   (kiln-gpu:gpu-draw pass 3))))
        (let ((cs (view-pixels view '((0.25 0.5) (0.75 0.25) (0.75 0.75)))))
          (check "gpu: the first pass kept, a viewport, a scissor rectangle, no blend and an added one"
                 (equal cs '(#xFF0000 #x00FFFF #x0000FF)) (hex cs)))
        ;; the texture across the view, nearest then linear, clamped, drawn by 32-bit indices
        (dolist (filter '(:nearest :linear))
          (frame (lambda ()
                   (kiln-gpu:with-gpu-pass (pass view :clear 0)
                     (kiln-gpu:gpu-use pass textured)
                     (kiln-gpu:gpu-bind-texture pass tex 0 :filter filter :wrap :clamp)
                     (kiln-gpu:gpu-draw-indexed pass indices 3))))
          (let* ((cs (view-pixels view '((0.45 0.5) (0.55 0.5) (0.02 0.5) (0.98 0.5))))
                 (g (mapcar (lambda (c) (ldb (byte 8 8) c)) cs)))
            (check (format nil "gpu: a ~(~A~) sampler, clamped" filter)
                   (and (< (third g) 16) (> (fourth g) 240)
                        (if (eq filter :nearest)
                            (and (< (first g) 16) (> (second g) 240))
                            (and (< 64 (first g) 160) (< 96 (second g) 192))))
                   (hex cs))))))
    (kiln-gpu:gpu-free indices)))

(checking "gpu"
  (check "gpu: GLSL" (eq (kiln-gpu:gpu-language) :glsl) (kiln-gpu:gpu-language))
  (let* ((view (kiln-gpu:gpu-view 24 200 200 200))
         (shader (kiln-gpu:gpu-shader kiln-storybook::*spin-shader-glsl*))
         (pipeline (and shader (kiln-gpu:gpu-pipeline shader "spin_vertex" "spin_fragment")))
         (vertices (kiln-gpu:gpu-buffer (kiln-gpu:floats 0.0 0.8 1.0 0.3 0.3 -0.7 -0.5 0.3 1.0 0.3 0.7 -0.5 0.3 0.4 1.0)))
         (time (kiln-gpu:gpu-buffer (kiln-gpu:floats 0.0)))
         (drawn 0))
    (check "gpu: a pipeline" pipeline)
    (wait-while 5 (lambda () (zerop (kiln-gpu:gpu-view-size view))))
    (check "gpu: the view's size" (plusp (kiln-gpu:gpu-view-size view)) (multiple-value-list (kiln-gpu:gpu-view-size view)))
    (when pipeline
      (wait-while 3 (lambda ()
                      (when (kiln-gpu:with-gpu-pass (pass view :clear #x102030)
                              (kiln-gpu:gpu-use pass pipeline)
                              (kiln-gpu:gpu-bind pass vertices 0)
                              (kiln-gpu:gpu-bind pass time 1)
                              (kiln-gpu:gpu-draw pass 3))
                        (incf drawn))
                      (< drawn 10))))
    (check "gpu: ten frames" (>= drawn 10) drawn)
    (let* ((tv (vessel-android::ctl-view (gethash view vessel-android::*ctls*)))
           (bm (jcall tv "getBitmap" "()Landroid/graphics/Bitmap;")))
      (if (null bm)
          (check "gpu: its pixels" nil "no bitmap")
          (let ((w (jcall bm "getWidth" "()I")) (h (jcall bm "getHeight" "()I")))
            (flet ((px (fx fy) (logand #xFFFFFF (jcall bm "getPixel" "(II)I" (floor (* fx w)) (floor (* fy h))))))
              (check "gpu: the clear colour at a corner" (= (px 0.02 0.02) #x102030) (format nil "~6,'0X" (px 0.02 0.02)))
              (check "gpu: the triangle in the middle" (/= (px 0.5 0.5) #x102030) (format nil "~6,'0X" (px 0.5 0.5))))
            (jfree bm))))
    (gpu-more view)
    (kiln-swift:ui-remove view))
  (let* ((src "layout(local_size_x = 64) in;
layout(std430, binding = 0) buffer Data { float d[]; };
layout(std430, binding = 1) readonly buffer K { float k; };
#ifdef COMPUTE
void twice() { uint i = gl_GlobalInvocationID.x; d[i] = d[i] * 2.0 + k; }
#endif
")
         (shader (kiln-gpu:gpu-shader src))
         (kernel (and shader (kiln-gpu:gpu-compute shader "twice")))
         (in (make-array 128 :element-type 'single-float))
         (out (make-array 128 :element-type 'single-float :initial-element 0.0)))
    (dotimes (i 128) (setf (aref in i) (float i 1.0)))
    (check "gpu: a kernel" kernel)
    (when kernel
      (let ((data (kiln-gpu:gpu-storage in)))
        (kiln-gpu:with-gpu-compute (pass)
          (kiln-gpu:gpu-use pass kernel)
          (kiln-gpu:gpu-bind pass data 0)
          (kiln-gpu:gpu-constants pass (kiln-gpu:floats 0.5) 1)
          (kiln-gpu:gpu-dispatch pass 2))
        (kiln-gpu:gpu-read data out)
        (check "gpu: the kernel's answer" (and (= (aref out 0) 0.5) (= (aref out 127) 254.5)) (list (aref out 0) (aref out 1) (aref out 127)))))))

;; the camera: CAMERA asked for as the microphone is; then frames from the emulator's camera, a preview, a photo and
;; a short recording, each a file that is there
(when (or (vessel-android::permitted-p vessel-android::+camera+) (cl-user::asset-text "storybook-test-pick"))
  (checking "camera"
    (let ((names (kiln-camera:camera-names)))
      (check "camera: its names" (and names (every (lambda (n) (search "Camera" n)) names)) names))
    (let* ((cam (kiln-camera:camera-open 0))
           (asking (not (vessel-android::permitted-p vessel-android::+camera+))))
      (when asking (format t "~&== permission up~%") (finish-output))
      (check "camera: allowed and open" (eql (wait-for :camera cam 60) 1))
      (let* ((preview (kiln-camera:camera-preview cam 10 300 160 120))
             (tv (vessel-android::ctl-view (gethash preview vessel-android::*ctls*)))
             (colours nil))
        ;; the preview's own pixels: the emulator's scene, not one colour
        (wait-while 5 (lambda ()
                        (let ((bm (jcall tv "getBitmap" "()Landroid/graphics/Bitmap;")))
                          (when bm
                            (let ((w (jcall bm "getWidth" "()I")) (h (jcall bm "getHeight" "()I")))
                              (setf colours (remove-duplicates
                                             (loop for i from 1 below 8
                                                   collect (jcall bm "getPixel" "(II)I" (floor (* i w) 8) (floor h 2))))))
                            (jfree bm)))
                        (< (length colours) 3)))
        (check "camera: the preview shows the scene" (>= (length colours) 3) colours))
      (let ((w nil) (h nil) (bytes nil) (frames 0))
        (wait-while 10 (lambda ()
                         (multiple-value-bind (b fw fh) (kiln-camera:camera-frame cam)
                           (when b (incf frames) (setf bytes b w fw h fh)))
                         (< frames 3)))
        (check "camera: frames come" (and (>= frames 3) (plusp w) (plusp h)) (list frames w h))
        (check "camera: a frame has a picture"
               ;; the emulator's scene: white at the left, coloured blocks in the middle
               (and bytes (= 255 (aref bytes 3))
                    (> (length (remove-duplicates (loop for i from 0 below (* w h 4) by (* 4 97)
                                                        collect (logior (aref bytes i) (ash (aref bytes (+ i 1)) 8)
                                                                        (ash (aref bytes (+ i 2)) 16)))))
                       8))
               (and bytes (subseq bytes 0 16))))
      (let* ((dir (jcall +activity+ "getCacheDir" "()Ljava/io/File;"))
             (base (jcall dir "getAbsolutePath" "()Ljava/lang/String;"))
             (photo (format nil "~A/test-photo.jpg" base))
             (movie (format nil "~A/test-movie.mp4" base)))
        (jfree dir)
        (ignore-errors (delete-file photo))
        (ignore-errors (delete-file movie))
        (kiln-camera:camera-photo cam photo)
        (let ((got (wait-for :photo cam 15)))
          (check "camera: a photo" (and (equal got photo)
                                         (with-open-file (in photo :element-type '(unsigned-byte 8))
                                           (and (> (file-length in) 1000) (= (read-byte in) #xFF) (= (read-byte in) #xD8))))
                 got))
        (kiln-camera:camera-record cam movie)
        (check "camera: recording" (equal (wait-for :recording cam 10) movie))
        (wait-while 2 (lambda () t))
        (kiln-camera:camera-stop cam)
        (let ((got (wait-for :recorded cam 10)))
          (check "camera: a recording" (and (equal got movie)
                                             (with-open-file (in movie :element-type '(unsigned-byte 8))
                                               (> (file-length in) 1000)))
                 got))
        (let ((frames 0))
          (wait-while 5 (lambda () (when (kiln-camera:camera-frame cam) (incf frames)) (< frames 2)))
          (check "camera: frames after the recording" (>= frames 2) frames)))
      (kiln-camera:camera-close cam))))

;; a picture, small (app_thumbnail): a PNG made here, its left half clear and its right blue, fit in 64 over red
(checking "thumbnail"
  (let* ((dir (jcall +activity+ "getCacheDir" "()Ljava/io/File;"))
         (path (format nil "~A/test-thumb.png" (jcall dir "getAbsolutePath" "()Ljava/lang/String;")))
         (bm (jcall "android.graphics.Bitmap" "createBitmap" "(IILandroid/graphics/Bitmap$Config;)Landroid/graphics/Bitmap;"
                    128 64 (jget "android.graphics.Bitmap$Config" "ARGB_8888" "Landroid/graphics/Bitmap$Config;")))
         (canvas (jnew "android.graphics.Canvas" "(Landroid/graphics/Bitmap;)V" bm))
         (paint (jnew "android.graphics.Paint" "()V")))
    (jcall paint "setColor" "(I)V" (- #xFF0000FF (expt 2 32)))
    (jcall canvas "drawRect" "(FFFFLandroid/graphics/Paint;)V" 64.0 0.0 128.0 64.0 paint)
    (let ((out (jnew "java.io.FileOutputStream" "(Ljava/lang/String;)V" path)))
      (jcall bm "compress" "(Landroid/graphics/Bitmap$CompressFormat;ILjava/io/OutputStream;)Z"
             (jget "android.graphics.Bitmap$CompressFormat" "PNG" "Landroid/graphics/Bitmap$CompressFormat;") 100 out)
      (jcall out "close" "()V")
      (jfree out))
    (jfree dir bm canvas paint)
    (multiple-value-bind (w h px) (kiln-native:app-thumbnail path 64 :background #xFF0000)
      (check "thumbnail: 64 x 32" (and w (= w 64) (= h 32)) (list w h))
      (check "thumbnail: red over the background on the left, the picture's blue on the right"
             (and px (= (aref px 0) #xFF0000) (= (aref px (1- (* w h))) #x0000FF))
             (and px (list (aref px 0) (aref px (1- (* w h)))))))))

;; Bluetooth LE (a test-pick-ble build): the test script starts a peer at "== ble up" (ble-peer.py: both roles, on
;; the emulator's radio).  This
;; side connects to the peer's service and the peer to this side's -- two links -- each saying hello first; what each
;; side sends on a link, the peer sends back with "echo:" before it.  Then the radio goes off and the links go down.
(defparameter +ble-service+ "4D6F6475-7300-4000-8000-00000000B1E0")
(defparameter +ble-characteristic+ "4D6F6475-7300-4000-8000-00000000B1E1")

(when (cl-user::asset-text "storybook-test-ble")
  (checking "ble"
    (let ((events '()))
      (flet ((saw (test) (find-if (lambda (e) (ignore-errors (funcall test e))) events))
             (bytes (text) (map '(vector (unsigned-byte 8)) #'char-code text))
             (text (v) (map 'string #'code-char v))
             (kind (link) (let ((k (gethash link (vessel-android::ble-links vessel-android::*ble*))))
                            (and k (vessel-android::bl-kind k)))))
        (kiln-swift:on-event :ble 0 (lambda (value h) (declare (ignore h)) (push value events)))
        (let ((asking (not (every #'vessel-android::permitted-p (vessel-android::ble-permissions)))))
          (kiln-native:ble-start +ble-service+ +ble-characteristic+)
          (when asking (format t "~&== permission up~%") (finish-output)))
        (wait-while 60 (lambda () (not (saw (lambda (e) (eq (first e) :state))))))
        (check "ble: on" (saw (lambda (e) (equal e '(:state 1)))) (reverse events))
        (format t "~&== ble up~%") (finish-output)
        (let ((to nil) (from nil))
          ;; both links, each with its hello
          (wait-while 90 (lambda ()
                           (dolist (e events)
                             (when (and (eq (first e) :link) (eql (third e) 1))
                               (case (kind (second e)) (:to (setf to (second e))) (:from (setf from (second e))))))
                           (not (and to from
                                     (saw (lambda (e) (and (eq (first e) :data) (eql (second e) to)
                                                           (string= (text (third e)) "hello from a peripheral"))))
                                     (saw (lambda (e) (and (eq (first e) :data) (eql (second e) from)
                                                           (string= (text (third e)) "hello from a central"))))))))
          (check "ble: this side subscribed to the peer's service, its hello came"
                 (and to (saw (lambda (e) (and (eq (first e) :data) (eql (second e) to)
                                               (string= (text (third e)) "hello from a peripheral")))))
                 (reverse events))
          (check "ble: the peer subscribed to this side's, its hello came"
                 (and from (saw (lambda (e) (and (eq (first e) :data) (eql (second e) from)
                                                 (string= (text (third e)) "hello from a central")))))
                 (reverse events))
          (check "ble: a link's most at a time" (and to (let ((l (saw (lambda (e) (and (eq (first e) :link) (eql (second e) to))))))
                                                          (>= (fourth l) 20)))
                 (saw (lambda (e) (and (eq (first e) :link) (eql (second e) to)))))
          (when (and to from)
            ;; a write and a notification, each a few times, and back
            (dotimes (i 3)
              (kiln-native:ble-send to (bytes (format nil "to ~D" i)))
              (kiln-native:ble-send from (bytes (format nil "from ~D" i))))
            (flet ((echoed (link want) (saw (lambda (e) (and (eq (first e) :data) (eql (second e) link)
                                                             (string= (text (third e)) want))))))
              (wait-while 20 (lambda () (not (and (echoed to "echo:to 2") (echoed from "echo:from 2")))))
              (check "ble: writes to the peer, its answers" (every (lambda (i) (echoed to (format nil "echo:to ~D" i))) '(0 1 2))
                     (reverse events))
              (check "ble: notifications to the peer, its answers"
                     (every (lambda (i) (echoed from (format nil "echo:from ~D" i))) '(0 1 2)) (reverse events))))
          (kiln-native:ble-stop)
          (wait-while 3 (lambda () (not (saw (lambda (e) (equal e (list :link from 0 0)))))))
          (check "ble: off, the links down"
                 (and to from (saw (lambda (e) (equal e (list :link to 0 0)))) (saw (lambda (e) (equal e (list :link from 0 0)))))
                 (reverse events)))))))

;; a game controller: the test script plugs one in (uinput) at "== pad up", holds A and the left stick up and right,
;; then lets go
(when (cl-user::asset-text "storybook-test-pick")
  (checking "pad"
    (format t "~&== pad up~%") (finish-output)
    (wait-while 20 (lambda () (zerop (kiln-pad:pad-count))))
    (check "pad: plugged in" (plusp (kiln-pad:pad-count))
           (and (plusp (kiln-pad:pad-count)) (kiln-pad:pad-name 0)))
    (let ((st nil))
      ;; the button and the stick come as two events: wait for both
      (flet ((held-p () (setf st (kiln-pad:pad-read 0))
               (and st (kiln-pad:pad-button st :a) (> (kiln-pad:pad-axis st :left-x) 0.9)
                    (> (kiln-pad:pad-axis st :left-y) 0.9)))
             (free-p () (setf st (kiln-pad:pad-read 0))
               (and st (not (kiln-pad:pad-button st :a)) (< (abs (kiln-pad:pad-axis st :left-x)) 0.1))))
        (wait-while 10 (lambda () (not (held-p))))
        (check "pad: A held, the stick up and right" (held-p) (and st (coerce st 'list)))
        (wait-while 10 (lambda () (not (free-p))))
        (check "pad: let go" (free-p) (and st (coerce st 'list)))))))

;; the picker needs a finger in another app: storybook-test-pick (an asset) says one will come (the test script's)
(when (cl-user::asset-text "storybook-test-pick")
  (checking "pick: a file"
    (let ((h (kiln-native:app-pick-file)))
      (format t "~&== picker up~%") (finish-output)
      (let ((v (wait-for :picked h 90)))
        (check "pick: a file copied into the Inbox"
               (and (stringp v) (search "/Inbox/" v) (probe-file v)
                    (with-open-file (in v) (string= (read-line in nil "") (cl-user::asset-text "storybook-test-pick"))))
               v)))))

(format t "~&== storybook-android: ~D passed, ~D failed~%" *pass* *fail*)
(finish-output)
