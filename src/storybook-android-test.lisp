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

(format t "~&== storybook-android: ~D passed, ~D failed~%" *pass* *fail*)
(finish-output)
