;;;; android-host.lisp -- the Android host: vessel's native components as Android's own views.
;;;;
;;;; On a Mac or an iPhone vessel's components (ios-swift.lisp: ui-label, ui-switch, ui-list ...) are AppKit's and
;;;; UIKit's, made in Swift; on Windows win-host.lisp answers the same calls with XAML and Win32.  Here the image is the
;;;; child of vessel's Android app (host/android/modus-launcher.c), and this file answers them with android.widget's
;;;; views, called by name through the launcher's JNI bridge (android-jni.lisp): the same handles, frames in points and
;;;; events (:tap, :switch, :slider, :text, :select, :step, :page, :date, :menu, :alert ...), so ios-swift.lisp and the
;;;; apps above it do not change.
;;;;
;;;; THE PANEL.  The app is a NativeActivity: its window's surface is the desk's framebuffer and its input goes to the
;;;; launcher, so a view added to it would never draw.  The views live in a window of their own over it: a panel
;;;; (TYPE_APPLICATION_PANEL), full-screen and see-through, whose root is a FrameLayout.  A touch no view takes falls to
;;;; the root, whose listener hands it to the desk (the launcher's proxy -1), and so do keys (-2): the desk still works
;;;; between the views.  A game controller's buttons and sticks go to the launcher's state of it (-2, -3: pad_*).
;;;;
;;;; POINTS.  A frame is in points, as on iOS; a point is Android's density-independent pixel (DisplayMetrics.density
;;;; pixels) -- or less, where a screen is under 400 dp across (apps are laid out for an iPhone's 400 points) -- and
;;;; text sizes are in points too.  Views are placed by FrameLayout margins in their parent: the panel's
;;;; root, or a panel / scroll view the app added them to.
;;;;
;;;; THE THEME.  Views are made under the DeviceDefault theme -- dark, or light when the app says (app_theme) -- by a
;;;; ContextThemeWrapper over the activity, so they are the framework's Material ones and follow the phone's accent.
;;;;
;;;; THE LOOP.  %KILN-SYS is answered here: the window calls go to the launcher as android.lisp sends them, 1008 waits
;;;; a refresh, and on the way each listener call the launcher queued (a type 5 event) is run, so its event joins
;;;; *UI-EVENTS* for SWIFT-PUMP.  INSTALL-BRIDGE then makes ios-swift.lisp's SWIFT-CALL a call of this file's table.

(defpackage #:vessel-android
  (:use #:cl #:modus-jni)
  (:export #:open-host #:close-panel #:install-bridge #:*density* #:*root* #:host-call #:frames #:screenshot-events))

(in-package #:vessel-android)

(defvar *debug* (let ((v (modus-int::%cli-getenv "VESSEL_DEBUG"))) (and v (plusp (length v)))))

;;; ---- vectors and text (as win-host.lisp: the bridge passes vectors as they are) ---------------------------------------

(defvar *tokens* (make-array 16 :fill-pointer 0 :adjustable t))

(defun token (array) (vector-push-extend array *tokens*) (- (fill-pointer *tokens*)))

(defun token-array (a)
  (cond ((arrayp a) a)
        ((and (integerp a) (minusp a) (<= (- a) (fill-pointer *tokens*))) (aref *tokens* (- -1 a)))
        (t nil)))

(defun utf8-text (a n)
  (let ((arr (token-array a)))
    (if (and arr (plusp n)) (seal:utf8-decode arr :end (min n (length arr))) "")))

(defun term-arg (a n)
  (let ((arr (token-array a)))
    (cond ((not (plusp n)) nil)
          ((and arr (simple-vector-p arr) (= (length arr) 1)) (aref arr 0))
          (t nil))))

(defun text-of (x) (cond ((null x) "") ((stringp x) x) (t (format nil "~A" x))))
(defun term-titles (a n) (let ((v (term-arg a n))) (if (listp v) (mapcar #'text-of v) '())))
(defun row-field (row key) (if (listp row) (text-of (getf row key)) ""))

(defun answer-text (s buf cap)
  "S as UTF-8 into the byte vector BUF names, at most CAP bytes: its length (0 when it does not fit)."
  (let ((b (seal:utf8-encode s)) (arr (token-array buf)))
    (cond ((> (length b) cap) (length b))
          (arr (replace arr b) (length b))
          (t 0))))

;;; ---- the screen ------------------------------------------------------------------------------------------------------

(defvar *density* 2.0 "Pixels a point.")
(defvar *alert-dialog* nil "The AlertDialog shown last (its buttons, for a test).")
(defvar *ctx* nil "The context views are made in: the activity under the theme.")
(defvar *dark* t)
(defvar *root* nil "The panel's FrameLayout.")
(defvar *screen-w* 0)
(defvar *screen-h* 0)
(defvar *status-top* 0 "The status bar's height, in points.")
(defvar *paper* #x16181c)

(defun px (points) (round (* points *density*)))
(defun pt (pixels) (round pixels *density*))

(defun argb (rgb &optional (alpha 255))
  "0xRRGGBB as Java's signed ARGB int."
  (let ((v (logior (ash alpha 24) (logand rgb #xFFFFFF)))) (if (>= v (expt 2 31)) (- v (expt 2 32)) v)))

(defun theme-context (dark)
  (jnew "android.view.ContextThemeWrapper" "(Landroid/content/Context;I)V" +activity+
        (jget "android.R$style" (if dark "Theme_DeviceDefault" "Theme_DeviceDefault_Light") "I")))

(defun view-new (class)
  (jnew class "(Landroid/content/Context;)V" *ctx*))

(defun open-host ()
  "The panel over the desk, and what the views need: the density, the themed context.  Once, before any view."
  (unless *root*
    (let* ((dm (jcall (jcall +activity+ "getResources" "()Landroid/content/res/Resources;")
                      "getDisplayMetrics" "()Landroid/util/DisplayMetrics;")))
      (setf *screen-w* (jget dm "widthPixels" "I")
            *screen-h* (jget dm "heightPixels" "I")
            ;; a dp, unless that leaves the screen narrower than an iPhone's 400 points: apps are laid out for those
            *density* (min (jget dm "density" "F") (/ (min *screen-w* *screen-h*) 400.0)))
      (jfree dm))
    (setf *ctx* (theme-context *dark*))
    (setf *root* (view-new "android.widget.FrameLayout"))
    (jcall *root* "setFocusable" "(Z)V" t)
    (jcall *root* "setFocusableInTouchMode" "(Z)V" t)
    (jcall *root* "setOnTouchListener" "(Landroid/view/View$OnTouchListener;)V"
           (jproxy "android.view.View$OnTouchListener" -1))
    (jcall *root* "setOnKeyListener" "(Landroid/view/View$OnKeyListener;)V"
           (jproxy "android.view.View$OnKeyListener" -2))
    (jcall *root* "setOnGenericMotionListener" "(Landroid/view/View$OnGenericMotionListener;)V"   ; game controllers'
           (jproxy "android.view.View$OnGenericMotionListener" -3))                             ; sticks (1015)
    (let* ((wm (jcall +activity+ "getWindowManager" "()Landroid/view/WindowManager;"))
           (decor (jcall (jcall +activity+ "getWindow" "()Landroid/view/Window;") "getDecorView" "()Landroid/view/View;"))
           (lp (jnew "android.view.WindowManager$LayoutParams" "()V"))
           (token (loop repeat 100
                        for tok = (jcall decor "getWindowToken" "()Landroid/os/IBinder;")
                        when tok return tok
                        do (sleep 0.05))))
      (unless token (error "vessel-android: the activity has no window to put the panel on"))
      (jset lp "type" "I" 1000)                               ; TYPE_APPLICATION_PANEL
      (jset lp "token" "Landroid/os/IBinder;" token)
      (jset lp "format" "I" -3)                               ; PixelFormat.TRANSLUCENT
      (jset lp "width" "I" -1)
      (jset lp "height" "I" -1)
      (jset lp "softInputMode" "I" #x10)                      ; SOFT_INPUT_ADJUST_RESIZE
      (jcall wm "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" *root* lp)
      (let ((res (jcall +activity+ "getResources" "()Landroid/content/res/Resources;")))
        (let ((id (jcall res "getIdentifier" "(Ljava/lang/String;Ljava/lang/String;Ljava/lang/String;)I"
                         "status_bar_height" "dimen" "android")))
          (setf *status-top* (if (plusp id) (pt (jcall res "getDimensionPixelSize" "(I)I" id)) 24)))
        (jfree res))
      (jfree wm decor lp token))
    (jcall *root* "requestFocus" "()Z")
    (when *debug* (format t "~&vessel-android: panel up, ~Dx~D px at ~A~%" *screen-w* *screen-h* *density*)))
  t)

;; A headset app draws nothing in Android views, and the panel window costs it its input: on a Quest 2 the window
;; focus goes to the panel when the app is returned to from the menu, the runtime finds no OpenXR client for that
;; window, and the session stays VISIBLE -- no controllers.  Such an app opens the host (the density, the context) and
;; then takes the panel away.
(defun close-panel ()
  "Take the panel window away, keeping what OPEN-HOST learned (density, context).  For a headset app."
  (when *root*
    (let ((wm (jcall +activity+ "getWindowManager" "()Landroid/view/WindowManager;")))
      (jcall wm "removeView" "(Landroid/view/View;)V" *root*)
      (jfree wm))
    t))

;;; ---- listeners -------------------------------------------------------------------------------------------------------

(defvar *listeners* (make-hash-table) "A proxy's id -> (lambda (method args)).")
(defvar *next-listener* 1)

(defun listener-id (fn)
  "A listener's id, whose calls run FN with the method's name and its arguments: a proxy's (LISTENER), or one the
   launcher calls itself (the picker activity's answer)."
  (let ((id *next-listener*))
    (incf *next-listener*)
    (setf (gethash id *listeners*) fn)
    id))

(defun listener (interface fn &optional ret)
  "A Java INTERFACE whose calls run FN with the method's name and its arguments."
  (jproxy interface (listener-id fn) ret))

(defun run-callback (c)
  (destructuring-bind (id method args) c
    (let ((fn (gethash id *listeners*)))
      (when fn
        (handler-case (funcall fn method args)
          (error (e) (format t "~&vessel-android: listener ~A ~A: ~A~%" id method e)))))
    (apply #'jfree (remove-if-not #'jref-p args))))

(defun drain-callbacks ()
  (loop for c = (jpoll) while c do (run-callback c)))

(defvar *ui-events* '() "Terms for SWIFT-PUMP (ui_events_next), oldest first.")

(defun ui-event (term)
  (when *debug* (format t "~&vessel-android: event ~S~%" term))
  (setf *ui-events* (nconc *ui-events* (list term))))

;;; ---- %KILN-SYS -------------------------------------------------------------------------------------------------------

(defvar *events* '() "The desk's events read from the launcher ahead of 1004 (while 1008 looked for callbacks).")

(defvar *back-hooks* '()
  "Functions asked, newest first, when the phone's Back is pressed: the first true one has taken it (an app's
   navigation going back); when none does, the desk has it, as the key XF86Back.")

(defun back-key-p (e) (and (= (ash e -40) 4) (= (logand e #xFFFFFFFFFF) #x1008FF26)))

(defun launcher-event ()
  "The launcher's next 1004 event, its listener calls run on the way and a Back the app takes gone: a desk event,
   or 0."
  (loop
    (ui-send 1004 0 0 0)
    (let ((e (ui-reply)))
      (cond ((= (ash e -40) 5) (drain-callbacks))
            ((and (back-key-p e) (some (lambda (f) (ignore-errors (funcall f))) *back-hooks*)))
            (t (return e))))))

(defun next-event ()
  (if *events* (pop *events*) (launcher-event)))

(defun pump ()
  "The launcher's events, now: listener calls run, desk events kept for 1004 (the newest 512: when nothing reads
   1004, as in the storybook, they are not kept for ever)."
  (loop for e = (launcher-event) until (zerop e)
        do (setf *events* (nconc *events* (list e)))
           (when (> (length *events*) 512) (pop *events*))))

(defun sys (n a b c d e)
  (case n
    (1001 (case a ((0 1 2) (ui-send 1001 a 0 0) (ui-reply)) (3 0) (t 0)))
    ((1002 1003 1006) (ui-send n a b c) 0)
    (1004 (next-event))
    (1005 (let* ((w (logand b #xFFFF)) (h (floor b 65536)) (stride (if (zerop d) w d)))
            (ui-send 1005 b c (* e w h))
            (if (= stride w)
                (ui-write-all a (* e w h))
                (dotimes (r h) (ui-write-all (+ a (* e r stride)) (* e w))))
            0))
    (1008 (pump) (sleep (/ (min (max a 4) 34) 2000)) (run-frame-hooks) 0)
    (1009 0)
    ((1010 1012 1013 1014 1016) (ui-send n a b c) (ui-reply))
    (1011 (ui-send 1011 b 0 0) (ui-write-all a (* 8 b)) 0)
    (t -38)))

(defun cl-user::%kiln-sys (n a b c &optional (d 0) (e 8))
  (sys n a b c d e))

(defun frames (n)
  "N turns of the app's loop: a refresh, then the frame hooks (1008 runs them)."
  (dotimes (i n)
    (cl-user::%kiln-sys 1008 34 0 0)))

(defun run-frame-hooks ()
  "The frame hooks, once a refresh: an app that calls 1008 itself (hello3d's loop) has them too."
  (dolist (hook cl-user::*kiln-frame-hooks*) (ignore-errors (funcall hook))))

;;; ---- controls --------------------------------------------------------------------------------------------------------

(defstruct ctl kind view (value nil) (data nil) (parent nil) (frame nil))

(defvar *ctls* (make-hash-table))
(defvar *on-remove* (make-hash-table) "A handle -> functions ui_remove of it also runs (its extra views going too).")
(defvar *tab-owner* (make-hash-table) "A tab controller's bar -> the controller: its choice shows that tab.")
(defvar *next-handle* 1)

(defun new-handle (ctl)
  (let ((h *next-handle*)) (incf *next-handle*) (setf (gethash h *ctls*) ctl) h))

(defun ctl-of (h) (or (gethash h *ctls*) (error "vessel-android: no handle ~S" h)))

(defun container-view (ctl)
  "Where a child of CTL goes: its content view (a scroll view's), else its own."
  (or (getf (ctl-data ctl) :content) (ctl-view ctl)))

(defun layout-params (x y w h)
  (let ((lp (jnew "android.widget.FrameLayout$LayoutParams" "(II)V"
                  (if (and (numberp w) (plusp w)) (px w) -2) (if (and (numberp h) (plusp h)) (px h) -2))))
    (jset lp "leftMargin" "I" (px x))
    (jset lp "topMargin" "I" (px y))
    lp))

(defun place (view x y w h &optional (parent *root*))
  "VIEW in PARENT (the panel, if none) at X Y, W by H points (0: as its content needs)."
  (let ((lp (layout-params x y w h)))
    (jcall parent "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" view lp)
    (jfree lp)))

(defun add-view (kind view x y w h &key value data)
  (place view x y w h)
  (new-handle (make-ctl :kind kind :view view :value value :data data :frame (list x y w h))))

(defun set-text-color (view rgb) (jcall view "setTextColor" "(I)V" (argb rgb)))
(defun ink () (if *dark* #xF2F2F7 #x1C1C1E))
(defun ink2 () (if *dark* #x98989F #x6C6C70))

(defun set-text (view text) (jcall view "setText" "(Ljava/lang/CharSequence;)V" text))
(defun text-size (view points) (jcall view "setTextSize" "(IF)V" 0 (float (* points *density*))))   ; COMPLEX_UNIT_PX

(defun compact (button)
  "BUTTON as small as its frame says: no Material minimum height (48 dp) and inset, a smaller padding."
  (jcall button "setMinHeight" "(I)V" 0)
  (jcall button "setMinimumHeight" "(I)V" 0)
  (jcall button "setMinWidth" "(I)V" 0)
  (jcall button "setMinimumWidth" "(I)V" 0)
  (jcall button "setPadding" "(IIII)V" (px 6) 0 (px 6) 0)
  (jcall button "setAllCaps" "(Z)V" nil)
  (jcall button "setMaxLines" "(I)V" 1)
  (text-size button 15)
  ;; a title too long for its frame shrinks to fit (to 9 points), rather than wrapping as Android would
  (jcall button "setAutoSizeTextTypeUniformWithConfiguration" "(IIII)V" (px 9) (px 15) 1 0))

(defun on-click (view fn)
  (jcall view "setOnClickListener" "(Landroid/view/View$OnClickListener;)V"
         (listener "android.view.View$OnClickListener" (lambda (m args) (declare (ignore m args)) (funcall fn)))))

;; extension points, by kind
(defvar *set-text-handlers* (make-hash-table))
(defvar *set-value-handlers* (make-hash-table))
(defvar *text-value-handlers* (make-hash-table))
(defvar *add-handlers* (make-hash-table))

(defmacro defhandler (table kinds args &body body)
  `(let ((fn (lambda ,args ,@body)))
     (dolist (k ',(if (listp kinds) kinds (list kinds))) (setf (gethash k ,table) fn))))

;;; label, button

(defun label-new (text x y w h)
  (let ((v (view-new "android.widget.TextView")))
    (set-text v text)
    (set-text-color v (ink))
    (text-size v 17)
    (add-view :label v x y w h)))

(defun button-new (text x y w h)
  (let* ((v (view-new "android.widget.Button"))
         (handle (add-view :button v x y w h)))
    (set-text v text)
    (compact v)
    (on-click v (lambda () (ui-event (list :tap handle))))
    handle))

;;; switch, slider, stepper, progress, spinner

(defun switch-new (on x y)
  (let* ((v (view-new "android.widget.Switch"))
         (handle (add-view :switch v x y 0 0 :value (if (and on (/= on 0)) 1 0))))
    (jcall v "setChecked" "(Z)V" (= (ctl-value (ctl-of handle)) 1))
    (jcall v "setOnCheckedChangeListener" "(Landroid/widget/CompoundButton$OnCheckedChangeListener;)V"
           (listener "android.widget.CompoundButton$OnCheckedChangeListener"
                     (lambda (m args)
                       (declare (ignore m))
                       (let ((on (if (second args) 1 0)))
                         (unless (eql on (ctl-value (ctl-of handle)))
                           (setf (ctl-value (ctl-of handle)) on)
                           (ui-event (list :switch handle on)))))))
    handle))

(defhandler *set-value-handlers* :switch (h v)
  (let ((on (if (and v (/= v 0)) 1 0)))
    (setf (ctl-value (ctl-of h)) on)
    (jcall (ctl-view (ctl-of h)) "setChecked" "(Z)V" (= on 1))))

(defun seek-listener (handle kind)
  (listener "android.widget.SeekBar$OnSeekBarChangeListener"
            (lambda (m args)
              (when (and (string= m "onProgressChanged") (third args))
                (setf (ctl-value (ctl-of handle)) (second args))
                (ui-event (list kind handle (second args)))))))

(defun slider-new (value x y w h)
  (let* ((v (view-new "android.widget.SeekBar"))
         (handle (add-view :slider v x y w h :value value)))
    (jcall v "setMax" "(I)V" 100)
    (jcall v "setProgress" "(I)V" value)
    (jcall v "setOnSeekBarChangeListener" "(Landroid/widget/SeekBar$OnSeekBarChangeListener;)V"
           (seek-listener handle :slider))
    handle))

(defhandler *set-value-handlers* (:slider :progress) (h v)
  (setf (ctl-value (ctl-of h)) v)
  (jcall (ctl-view (ctl-of h)) "setProgress" "(I)V" v))

(defun progress-new (percent x y w h)
  (let ((v (jnew "android.widget.ProgressBar" "(Landroid/content/Context;Landroid/util/AttributeSet;I)V" *ctx* nil
                 (jget "android.R$attr" "progressBarStyleHorizontal" "I"))))
    (jcall v "setMax" "(I)V" 100)
    (jcall v "setProgress" "(I)V" percent)
    (add-view :progress v x y w h :value percent)))

(defun spinner-new (x y w h)
  (let ((v (view-new "android.widget.ProgressBar")))
    (jcall v "setIndeterminate" "(Z)V" t)
    (add-view :spinner v x y w h :value 1)))

(defhandler *set-value-handlers* :spinner (h v)
  (jcall (ctl-view (ctl-of h)) "setVisibility" "(I)V" (if (and v (/= v 0)) 0 4)))

(defun stepper-new (value x y)
  "iOS's stepper, as Android has none: a pill of − and + buttons, 0 to 100."
  (let* ((row (view-new "android.widget.LinearLayout"))
         (minus (view-new "android.widget.Button"))
         (plus (view-new "android.widget.Button"))
         (handle (add-view :stepper row x y 0 0 :value value)))
    (set-text minus (string (code-char #x2212)))
    (set-text plus "+")
    (dolist (b (list minus plus))
      (compact b)
      (text-size b 20)
      (jcall b "setAutoSizeTextTypeWithDefaults" "(I)V" 0)
      (jcall row "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" b
             (jnew "android.widget.LinearLayout$LayoutParams" "(II)V" (px 47) (px 32))))
    (flet ((step (d)
             (let* ((ctl (ctl-of handle)) (v (max 0 (min 100 (+ (ctl-value ctl) d)))))
               (unless (= v (ctl-value ctl))
                 (setf (ctl-value ctl) v)
                 (ui-event (list :step handle v))))))
      (on-click minus (lambda () (step -1)))
      (on-click plus (lambda () (step 1))))
    handle))

(defhandler *set-value-handlers* :stepper (h v) (setf (ctl-value (ctl-of h)) v))

;;; text: field, view, search bar

(defun watch-text (view handle)
  (jcall view "addTextChangedListener" "(Landroid/text/TextWatcher;)V"
         (listener "android.text.TextWatcher"
                   (lambda (m args)
                     (declare (ignore args))
                     (when (string= m "afterTextChanged") (ui-event (list :text handle)))))))

(defun field-new (kind placeholder x y w h &key multi)
  (let* ((v (view-new "android.widget.EditText"))
         (handle (add-view kind v x y w h)))
    (jcall v "setHint" "(Ljava/lang/CharSequence;)V" placeholder)
    (text-size v 17)
    (jcall v "setMinHeight" "(I)V" 0)
    (jcall v "setMinimumHeight" "(I)V" 0)
    (jcall v "setPadding" "(IIII)V" (px 6) (px 2) (px 6) (px 2))
    (if multi
        (progn (jcall v "setGravity" "(I)V" #x33)          ; TOP | LEFT
               (jcall v "setInputType" "(I)V" #x20001))    ; TEXT | MULTI_LINE
        (progn (jcall v "setSingleLine" "(Z)V" t)
               (jcall v "setImeOptions" "(I)V" 6)          ; IME_ACTION_DONE
               (jcall v "setOnEditorActionListener" "(Landroid/widget/TextView$OnEditorActionListener;)V"
                      (listener "android.widget.TextView$OnEditorActionListener"
                                (lambda (m args) (declare (ignore m args)) (ui-event (list :return handle)))))))
    (watch-text v handle)
    handle))

(defun text-view-new (text x y w h)
  (let ((handle (field-new :textview "" x y w h :multi t)))
    (set-text (ctl-view (ctl-of handle)) text)
    handle))

(defun search-new (placeholder x y w h)
  (let* ((v (view-new "android.widget.SearchView"))
         (handle (add-view :search v x y w h)))
    (jcall v "setQueryHint" "(Ljava/lang/CharSequence;)V" placeholder)
    (jcall v "setIconifiedByDefault" "(Z)V" nil)
    (jcall v "setOnQueryTextListener" "(Landroid/widget/SearchView$OnQueryTextListener;)V"
           (listener "android.widget.SearchView$OnQueryTextListener"
                     (lambda (m args)
                       (declare (ignore args))
                       (cond ((string= m "onQueryTextChange") (ui-event (list :text handle)))
                             ((string= m "onQueryTextSubmit") (ui-event (list :return handle)))))))
    handle))

(defhandler *text-value-handlers* :search (h) (jstring-of (jcall (ctl-view (ctl-of h)) "getQuery" "()Ljava/lang/CharSequence;")))
(defhandler *set-text-handlers* :search (h text)
  (jcall (ctl-view (ctl-of h)) "setQuery" "(Ljava/lang/CharSequence;Z)V" text nil))

;;; choices: segmented, toolbar, tab bar, picker, menu button, list, grid

(defun choice-row (kind titles x y w h &key (style :segmented))
  "A row of buttons, one per title, sharing the width: a segmented control (one lit), a toolbar or a tab bar."
  (let* ((row (view-new "android.widget.LinearLayout"))
         (handle (add-view kind row x y w h :value (if (eq style :toolbar) nil 0)))
         (buttons '()))
    (jcall row "setGravity" "(I)V" 16)
    (when (eq style :tabs) (jcall row "setBackgroundColor" "(I)V" (argb (if *dark* #x1C1C1E #xF2F2F7))))
    (loop for title in titles for i from 0
          do (let ((b (if (eq style :segmented)
                          (view-new "android.widget.ToggleButton")
                          (jnew "android.widget.Button" "(Landroid/content/Context;Landroid/util/AttributeSet;I)V"
                                *ctx* nil (jget "android.R$attr" "borderlessButtonStyle" "I"))))
                   (index i))
               (if (eq style :segmented)
                   (progn (jcall b "setTextOn" "(Ljava/lang/CharSequence;)V" title)
                          (jcall b "setTextOff" "(Ljava/lang/CharSequence;)V" title)
                          (jcall b "setChecked" "(Z)V" (= i 0)))
                   (set-text b title))
               (compact b)
               (jcall row "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" b
                      (jnew "android.widget.LinearLayout$LayoutParams" "(IIF)V" 0 -1 1.0))
               (push b buttons)
               (on-click b (lambda ()
                             (unless (eq style :toolbar) (choice-light handle index))
                             (let ((owner (gethash handle *tab-owner*)))   ; a tab controller's bar
                               (when owner (funcall 'tab-show owner index))
                               (ui-event (list :select (or owner handle) index)))))))
    (setf (ctl-data (ctl-of handle)) (list :buttons (nreverse buttons) :style style))
    (when (eq style :tabs) (choice-light handle 0))
    handle))

(defun choice-light (h index)
  (let* ((ctl (ctl-of h)) (style (getf (ctl-data ctl) :style)))
    (setf (ctl-value ctl) index)
    (loop for b in (getf (ctl-data ctl) :buttons) for i from 0
          do (if (eq style :segmented)
                 (jcall b "setChecked" "(Z)V" (= i index))
                 (set-text-color b (if (= i index) (if *dark* #x0A84FF #x007AFF) (ink2)))))))

(defhandler *set-value-handlers* (:segmented :tabs) (h v) (choice-light h v))

(defun picker-new (titles x y w h)
  (let* ((v (view-new "android.widget.NumberPicker"))
         (handle (add-view :picker v x y w h :value 0)))
    (when titles
      (jcall v "setMinValue" "(I)V" 0)
      (jcall v "setMaxValue" "(I)V" (1- (length titles)))
      (jcall v "setDisplayedValues" "([Ljava/lang/String;)V" (coerce titles 'vector))
      (jcall v "setWrapSelectorWheel" "(Z)V" nil))
    (jcall v "setOnValueChangedListener" "(Landroid/widget/NumberPicker$OnValueChangeListener;)V"
           (listener "android.widget.NumberPicker$OnValueChangeListener"
                     (lambda (m args)
                       (declare (ignore m))
                       (setf (ctl-value (ctl-of handle)) (third args))
                       (ui-event (list :select handle (third args))))))
    handle))

(defhandler *set-value-handlers* :picker (h v)
  (setf (ctl-value (ctl-of h)) v)
  (jcall (ctl-view (ctl-of h)) "setValue" "(I)V" v))

(defun menu-button-new (title items x y w h)
  (let* ((v (view-new "android.widget.Button"))
         (handle (add-view :menu-button v x y w h :data items)))
    (set-text v title)
    (compact v)
    (on-click v (lambda ()
                  (let* ((pm (jnew "android.widget.PopupMenu" "(Landroid/content/Context;Landroid/view/View;)V" *ctx* v))
                         (menu (jcall pm "getMenu" "()Landroid/view/Menu;")))
                    (loop for item in (ctl-data (ctl-of handle)) for i from 0
                          do (jcall menu "add" "(IIILjava/lang/CharSequence;)Landroid/view/MenuItem;" 0 i i item))
                    (jcall pm "setOnMenuItemClickListener" "(Landroid/widget/PopupMenu$OnMenuItemClickListener;)V"
                           (listener "android.widget.PopupMenu$OnMenuItemClickListener"
                                     (lambda (m args)
                                       (declare (ignore m))
                                       (ui-event (list :menu handle (jcall (first args) "getItemId" "()I"))))
                                     t))
                    (jcall pm "show" "()V"))))
    handle))

(defun string-adapter (strings &optional (layout "simple_list_item_1"))
  (jnew "android.widget.ArrayAdapter" "(Landroid/content/Context;I[Ljava/lang/Object;)V" *ctx*
        (jget "android.R$layout" layout "I") (coerce strings 'vector)))

(defun row-text (row)
  (let ((title (row-field row :title)) (sub (row-field row :subtitle)))
    (if (plusp (length sub)) (format nil "~A~%~A" title sub) title)))

(defun list-new (x y w h)
  (let* ((v (view-new "android.widget.ListView"))
         (handle (add-view :list v x y w h :data (list :rows '()))))
    (jcall v "setOnItemClickListener" "(Landroid/widget/AdapterView$OnItemClickListener;)V"
           (listener "android.widget.AdapterView$OnItemClickListener"
                     (lambda (m args)
                       (declare (ignore m))
                       (let ((row (third args)) (d (ctl-data (ctl-of handle))))
                         (if (getf d :editing)                 ; editing: a tap deletes the row
                             (progn (setf (getf d :rows) (append (subseq (getf d :rows) 0 row) (nthcdr (1+ row) (getf d :rows))))
                                    (setf (ctl-data (ctl-of handle)) d)
                                    (funcall 'list-show handle)
                                    (ui-event (list :delete handle row)))
                             (ui-event (list :select handle row)))))))
    handle))

(defun list-set-rows (h rows)
  (let ((ctl (ctl-of h)))
    (setf (getf (ctl-data ctl) :rows) rows)
    (if (fboundp 'list-show)
        (funcall 'list-show h)
        (let ((ad (string-adapter (mapcar #'row-text rows))))
          (jcall (ctl-view ctl) "setAdapter" "(Landroid/widget/ListAdapter;)V" ad)
          (jfree ad)))))

(defun grid-new (titles x y w h)
  (let* ((v (view-new "android.widget.GridView"))
         (handle (add-view :grid v x y w h)))
    (jcall v "setNumColumns" "(I)V" 3)
    (jcall v "setAdapter" "(Landroid/widget/ListAdapter;)V" (string-adapter titles))
    (jcall v "setOnItemClickListener" "(Landroid/widget/AdapterView$OnItemClickListener;)V"
           (listener "android.widget.AdapterView$OnItemClickListener"
                     (lambda (m args) (declare (ignore m)) (ui-event (list :select handle (third args))))))
    handle))

;;; containers: panel, scroll, stack, blur

(defun rounded (rgb radius &optional (alpha 255))
  (let ((g (jnew "android.graphics.drawable.GradientDrawable" "()V")))
    (jcall g "setColor" "(I)V" (argb rgb alpha))
    (jcall g "setCornerRadius" "(F)V" (float (px radius)))
    g))

(defun panel-new (x y w h rgb)
  (let ((v (view-new "android.widget.FrameLayout")))
    (jcall v "setBackgroundColor" "(I)V" (argb rgb))
    (jcall v "setClickable" "(Z)V" t)                      ; a touch on it is its own, not the desk's
    (if (zerop w)                                         ; w 0: the whole screen
        (progn (place v 0 0 0 0) (jcall v "setLayoutParams" "(Landroid/view/ViewGroup$LayoutParams;)V"
                                        (jnew "android.widget.FrameLayout$LayoutParams" "(II)V" -1 -1))
               (new-handle (make-ctl :kind :panel :view v :frame (list 0 0 0 0))))
        (add-view :panel v x y w h))))

(defun blur-new (x y w h)
  (let ((v (view-new "android.widget.FrameLayout")))
    (jcall v "setBackground" "(Landroid/graphics/drawable/Drawable;)V" (rounded (if *dark* #x2C2C2E #xF2F2F7) 12 217))
    (jcall v "setClickable" "(Z)V" t)
    (add-view :panel v x y w h)))

(defun scroll-new (x y w h)
  "A scroll view: its children (UI-ADD) in a column, 8 points apart, as on Windows."
  (let ((v (view-new "android.widget.ScrollView"))
        (content (view-new "android.widget.LinearLayout")))
    (jcall content "setOrientation" "(I)V" 1)
    (jcall v "addView" "(Landroid/view/View;)V" content)
    (add-view :scroll v x y w h :data (list :content content :spacing 8))))

(defun stack-new (horizontal spacing x y w h)
  (let ((v (view-new "android.widget.LinearLayout")))
    (jcall v "setOrientation" "(I)V" (if (zerop horizontal) 1 0))
    (add-view :stack v x y w h :data (list :spacing spacing :horizontal (/= horizontal 0)))))

(defhandler *add-handlers* (:stack :scroll) (parent child)
  (let* ((p (ctl-of parent)) (c (ctl-of child)) (sp (px (getf (ctl-data p) :spacing)))
         (box (container-view p))
         (horizontal (getf (ctl-data p) :horizontal))
         (f (ctl-frame c))
         (lp (jnew "android.widget.LinearLayout$LayoutParams" "(II)V"
                   (if (and f (plusp (third f))) (px (third f)) -2) (if (and f (plusp (fourth f))) (px (fourth f)) -2)))
         (count (jcall box "getChildCount" "()I")))
    (when (plusp count) (jset lp (if horizontal "leftMargin" "topMargin") "I" sp))
    (detach (ctl-view c))
    (jcall box "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" (ctl-view c) lp)
    (jfree lp)
    (setf (ctl-parent c) parent)))

;;; images: SF Symbol names as text glyphs

(defparameter *glyphs*
  '(("star.fill" . #x2605) ("star" . #x2606) ("heart" . #x2661) ("heart.fill" . #x2665) ("gear" . #x2699)
    ("gearshape" . #x2699) ("house" . #x2302) ("house.fill" . #x2302) ("magnifyingglass" . #x2315)
    ("checkmark" . #x2713) ("xmark" . #x2715) ("plus" . #x2B) ("trash" . #x1F5D1) ("play.fill" . #x25B6)
    ("pause.fill" . #x23F8) ("envelope" . #x2709) ("camera" . #x1F4F7) ("mic" . #x1F3A4) ("lock" . #x1F512)
    ("info" . #x2139) ("person" . #x1F464) ("person.fill" . #x1F464) ("bell" . #x1F514) ("cloud" . #x2601)
    ("sun.max" . #x2600) ("moon" . #x263E) ("bolt" . #x26A1) ("flag" . #x2691) ("folder" . #x1F4C1)
    ("doc" . #x1F4C4) ("square.and.arrow.up" . #x21EA) ("chevron.right" . #x203A) ("chevron.left" . #x2039)))

(defun glyph-text (name)
  (let ((g (cdr (assoc name *glyphs* :test #'string=)))) (if g (string (code-char g)) name)))

(defun image-new (name x y w h)
  (let ((v (view-new "android.widget.TextView")))
    (set-text v (glyph-text name))
    (set-text-color v (ink))
    (jcall v "setGravity" "(I)V" 17)
    (text-size v (max 12 (* 0.7 (min (if (plusp w) w 30) (if (plusp h) h 30)))))
    (add-view :image v x y w h)))

;;; alerts

(defun alert-present (h)
  (destructuring-bind (title message actions sheet) (ctl-data (ctl-of h))
    (let ((b (jnew "android.app.AlertDialog$Builder" "(Landroid/content/Context;)V" *ctx*))
          (actions (or actions '("OK"))))
      (jfree (jcall b "setTitle" "(Ljava/lang/CharSequence;)Landroid/app/AlertDialog$Builder;" title))
      (flet ((answer (index) (ui-event (list :alert h index)))
             (chain (&rest call) (jfree (apply #'jcall b call))))   ; a setter answers the builder: a new handle
        (if (or sheet (> (length actions) 3))
            (progn
              (when (plusp (length message))
                (chain "setTitle" "(Ljava/lang/CharSequence;)Landroid/app/AlertDialog$Builder;"
                       (if (plusp (length title)) (format nil "~A~%~A" title message) message)))
              (chain "setItems" "([Ljava/lang/CharSequence;Landroid/content/DialogInterface$OnClickListener;)Landroid/app/AlertDialog$Builder;"
                     (coerce actions 'vector)
                     (listener "android.content.DialogInterface$OnClickListener"
                               (lambda (m args) (declare (ignore m)) (answer (second args))))))
            (progn
              (chain "setMessage" "(Ljava/lang/CharSequence;)Landroid/app/AlertDialog$Builder;" message)
              ;; the first button is the dismissing one on iOS (OK or Cancel); Android puts positive at the right
              (loop for title in actions for i from 0
                    for setter in (if (= (length actions) 1)
                                      '("setPositiveButton")
                                      (if (= (length actions) 2)
                                          '("setNegativeButton" "setPositiveButton")
                                          '("setNegativeButton" "setNeutralButton" "setPositiveButton")))
                    do (let ((index i))
                         (chain setter "(Ljava/lang/CharSequence;Landroid/content/DialogInterface$OnClickListener;)Landroid/app/AlertDialog$Builder;"
                                title (listener "android.content.DialogInterface$OnClickListener"
                                                (lambda (m args) (declare (ignore m args)) (answer index))))))))
        (chain "setCancelable" "(Z)Landroid/app/AlertDialog$Builder;" nil))
      (jfree *alert-dialog*)
      (setf *alert-dialog* (jcall b "show" "()Landroid/app/AlertDialog;"))
      (jfree b)))
  0)

;;; generic

(defun detach (view)
  (let ((parent (jcall view "getParent" "()Landroid/view/ViewParent;")))
    (when parent
      (jcall parent "removeView" "(Landroid/view/View;)V" view)
      (jfree parent))))

(defun set-frame (h x y w hh)
  (let* ((ctl (ctl-of h)) (v (ctl-view ctl)))
    (setf (ctl-frame ctl) (list x y w hh))
    (unless (and (ctl-parent ctl) (member (ctl-kind (ctl-of (ctl-parent ctl))) '(:stack :scroll)))
      (let ((lp (layout-params x y w hh)))
        (jcall v "setLayoutParams" "(Landroid/view/ViewGroup$LayoutParams;)V" lp)
        (jfree lp)))))

(defun add-child (parent child)
  (let* ((p (ctl-of parent)) (c (ctl-of child)) (f (gethash (ctl-kind p) *add-handlers*)))
    (if f
        (funcall f parent child)
        (let ((fr (or (ctl-frame c) '(0 0 0 0))))
          (detach (ctl-view c))
          (apply #'place (ctl-view c) (append fr (list (container-view p))))
          (setf (ctl-parent c) parent)))))

(defun remove-ctl (h)
  (let ((ctl (gethash h *ctls*)))
    (when ctl
      (dolist (f (gethash h *on-remove*)) (ignore-errors (funcall f)))
      (remhash h *on-remove*)
      (when (ctl-view ctl) (detach (ctl-view ctl)) (jfree (ctl-view ctl)))
      (remhash h *ctls*))))

(defun set-value (h v)
  (let* ((ctl (ctl-of h)) (f (gethash (ctl-kind ctl) *set-value-handlers*)))
    (if f (funcall f h v) (setf (ctl-value ctl) v))))

(defun ctl-set-text (h text)
  (let* ((ctl (ctl-of h)) (f (gethash (ctl-kind ctl) *set-text-handlers*)))
    (cond (f (funcall f h text))
          ((member (ctl-kind ctl) '(:label :button :field :textview :image)) (set-text (ctl-view ctl) text)))))

(defun text-value (h)
  (let* ((ctl (ctl-of h)) (f (gethash (ctl-kind ctl) *text-value-handlers*)))
    (cond (f (funcall f h))
          ((member (ctl-kind ctl) '(:label :button :field :textview))
           (or (jstring-of (jcall (ctl-view ctl) "getText" "()Ljava/lang/CharSequence;")) ""))
          (t ""))))

(defun resign ()
  (let* ((imm (jcall +activity+ "getSystemService" "(Ljava/lang/String;)Ljava/lang/Object;" "input_method"))
         (tok (jcall *root* "getWindowToken" "()Landroid/os/IBinder;")))
    (jcall imm "hideSoftInputFromWindow" "(Landroid/os/IBinder;I)Z" tok 0)
    (jcall *root* "requestFocus" "()Z")
    (jfree imm tok)))

;;; ---- SWIFT-CALL, answered --------------------------------------------------------------------------------------------

(defvar *swift* (make-hash-table :test 'equal))

(defmacro defswift (name args &body body)
  `(setf (gethash ,name *swift*)
         (lambda (,@(when args `(&optional ,@(loop for a in args collect `(,a 0)))) &rest more)
           (declare (ignore more) ,@(when args `((ignorable ,@args))))
           ,@body)))

(defswift "ui_label_new" (a n x y w h) (label-new (utf8-text a n) x y w h))
(defswift "ui_button_new" (a n x y w h) (button-new (utf8-text a n) x y w h))
(defswift "ui_symbol_button_new" (a n x y w h) (button-new (glyph-text (utf8-text a n)) x y w h))
(defswift "ui_symbol_button_set" (h on) 0)
(defswift "ui_switch_new" (on x y) (switch-new on x y))
(defswift "ui_slider_new" (v x y w h) (slider-new v x y w h))
(defswift "ui_progress_new" (v x y w h) (progress-new v x y w h))
(defswift "ui_spinner_new" (x y w h) (spinner-new x y w h))
(defswift "ui_stepper_new" (v x y) (stepper-new v x y))
(defswift "ui_text_field_new" (a n x y w h) (field-new :field (utf8-text a n) x y w h))
(defswift "ui_text_view_new" (a n x y w h) (text-view-new (utf8-text a n) x y w h))
(defswift "ui_search_bar_new" (a n x y w h) (search-new (utf8-text a n) x y w h))
(defswift "ui_segmented_new" (a n x y w h) (choice-row :segmented (term-titles a n) x y w h :style :segmented))
(defswift "ui_toolbar_new" (a n x y w h) (choice-row :toolbar (term-titles a n) x y w h :style :toolbar))
(defswift "ui_tab_bar_new" (a n x y w h) (choice-row :tabs (term-titles a n) x y w h :style :tabs))
(defswift "ui_picker_new" (a n x y w h) (picker-new (term-titles a n) x y w h))
(defswift "ui_menu_button_new" (a n x y w h) (menu-button-new "options" (term-titles a n) x y w h))
(defswift "ui_list_new" (x y w h) (list-new x y w h))
(defswift "ui_list_set_data" (h a n) (list-set-rows h (let ((v (term-arg a n))) (if (listp v) v '()))) 0)
(defswift "ui_grid_new" (a n x y w h) (grid-new (term-titles a n) x y w h))
(defswift "ui_collection_new" (a n x y w h)        ; rows: plists, a tile each (:title, in :section order)
  (grid-new (mapcar (lambda (r) (if (listp r) (row-field r :title) (text-of r))) (let ((v (term-arg a n))) (if (listp v) v '())))
            x y w h))
(defswift "ui_panel_new" (x y w h rgb) (panel-new x y w h rgb))
(defswift "ui_blur_new" (x y w h) (blur-new x y w h))
(defswift "ui_scroll_new" (x y w h) (scroll-new x y w h))
(defswift "ui_stack_new" (horizontal spacing x y w h) (stack-new horizontal spacing x y w h))
(defswift "ui_image_new" (a n x y w h) (image-new (utf8-text a n) x y w h))
(defswift "ui_add" (parent child) (add-child parent child) 0)
(defswift "ui_set_frame" (h x y w hh) (set-frame h x y w hh) 0)
(defswift "ui_set_text" (h a n) (ctl-set-text h (utf8-text a n)) 0)
(defswift "ui_set_value" (h v) (set-value h v) 0)
(defswift "ui_text_value" (h buf cap) (answer-text (text-value h) buf cap))
(defswift "ui_remove" (h) (remove-ctl h) 0)
(defswift "ui_send_tap" (h) (ui-event (list :tap h)) 0)
(defswift "ui_resign" () (resign) 0)
(defswift "ui_screen_width" () (pt *screen-w*))
(defswift "ui_screen_height" () (pt *screen-h*))
(defswift "ui_safe_area_top" () *status-top*)
(defswift "ui_alert_new" (ta tn ma mn sheet)
  (new-handle (make-ctl :kind :alert :data (list (utf8-text ta tn) (utf8-text ma mn) '() (/= sheet 0)))))
(defswift "ui_alert_action" (h a n)
  (let ((d (ctl-data (ctl-of h)))) (setf (third d) (append (third d) (list (utf8-text a n))))) 0)
(defswift "ui_alert_present" (h) (alert-present h))
(defswift "ui_events_next" (buf cap) 0)
(defswift "app_theme" (dark)
  (setf *dark* (/= dark 0) *ctx* (theme-context *dark*)) 0)
(defswift "window_title" (a n) 0)
;; not on Android yet: now playing (a MediaSession), speech -- each answers that nothing is happening
(dolist (name '("np_enable" "np_text" "np_artwork" "np_artwork_data" "np_times" "np_clear" "speech_speaking"))
  (setf (gethash name *swift*) (lambda (&rest args) (declare (ignore args)) 0)))

(defvar *missing* (make-hash-table :test 'equal))

(defvar *swift-by-name-object* (make-hash-table :test 'eq)
  "*SWIFT*'s functions by the name string's own object.  A caller names its function with a literal, the same string
   every time, so an EQ lookup finds it without hashing the name's characters (the EQUAL lookup, the argument list
   copied to turn NILs into 0 and a HANDLER-CASE were most of a GPU call's cost on a Quest).")

(defun %host-fn (name)
  (or (gethash name *swift-by-name-object*)
      (let ((fn (gethash name *swift*)))
        (when fn (setf (gethash name *swift-by-name-object*) fn))
        fn)))

(defun %host-call-failed (name args e)
  (error "~A: ~A (~A)" name e (let ((*print-length* 4) (*print-level* 2)) (format nil "~{~S~^ ~}" args))))

(defun host-call (name &rest args)
  "SWIFT-CALL on Android: the host's NAME with ARGS, directly (INSTALL-BRIDGE)."
  (let ((fn (%host-fn name)))
    (unwind-protect
         (if (null fn)
             (progn (unless (gethash name *missing*)
                      (setf (gethash name *missing*) t)
                      (format t "~&vessel-android: no ~A here~%" name))
                    (error "swift-call: no Swift function named ~A" name))
             (let ((r (handler-bind ((error (lambda (e) (%host-call-failed name args e))))
                        (apply fn (if (member nil args) (substitute 0 nil args) args)))))
               (if (integerp r) r 0)))
      (setf (fill-pointer *tokens*) 0))))

(defun install-bridge ()
  "After ios-swift.lisp: its calls go straight to this host, a vector passed as a token for itself, a term as itself,
   and an event is this host's own term."
  (setf (fdefinition (find-symbol "SWIFT-CALL" "KILN-SWIFT")) #'host-call
        (fdefinition (find-symbol "%ADDR" "KILN-SWIFT")) #'token
        (fdefinition (find-symbol "%TERM-OCTETS" "KILN-SWIFT")) (lambda (term) (vector term))
        (fdefinition (find-symbol "%NEXT-EVENT" "KILN-SWIFT")) (lambda () (pop *ui-events*))))
