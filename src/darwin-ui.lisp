;;;; darwin-ui.lisp -- the phone's native components made from Lisp: UIKit views by objc_msgSend (darwin-c.lisp), in
;;;; place of modus's host/ios/swift/ModusSwift.swift, a component at a time.  The calls keep their names
;;;; ("ui_label_new" ...): kiln-swift's SWIFT-CALL looks here first, and what is not here yet goes to Swift as before
;;;; -- as win-host.lisp answers the same names on Windows.  Load it after ios-swift.lisp and darwin-c.lisp.
;;;;
;;;; HANDLES.  A view made here is named by a handle from 1,000,000 up, so it is never one of Swift's (which count from
;;;; 1).  The generic calls -- ui_add, ui_set_text, ui_set_value, ui_text_value, ui_set_frame, ui_remove, ui_send_tap,
;;;; ui_label_style, ui_view_border -- answer for a handle of either kind: one of these here, one of Swift's there.
;;;; A view of each kind put into the other is reached through ui_view_pointer, Swift's; and each view made here is
;;;; known to Swift's side too (ui_adopt_pointer), so the calls still there (a gesture, an animation) find it.
;;;;
;;;; EVENTS.  A control's action goes to one object of a class made here, whose methods the host records (modus's
;;;; MODUS_RECORD_METHOD), one selector per kind; each frame (kiln-swift's pump) they are read and given to the
;;;; handlers ON-EVENT keeps, as the Swift side's events are: (:tap h), (:switch h 1|0), (:slider h value),
;;;; (:select h index), (:step h value), (:text h).
;;;;
;;;; Only where UIKit is (the phone; the Mac's components are AppKit's, still Swift's), and only under :KILN-C.

(defpackage #:kiln-ui
  (:use #:cl)
  (:export #:install))

(in-package #:kiln-ui)

#+kiln-c
(progn
(defconstant +first-handle+ 1000000)

(defvar *calls* (make-hash-table :test 'equal) "a call's name -> its function here")
(defvar *views* (make-hash-table) "handle -> (view kind extra): the UIView (retained) and what it is")
(defvar *handles* (make-hash-table) "a view's address -> its handle (for the events)")
(defvar *next* (make-array 1 :initial-element +first-handle+))
(defvar *target* (make-array 1 :initial-element 0) "the object every control's action goes to")
(defvar *reader* (kiln-c:make-ring-reader))
(defvar *swift-call* nil "kiln-swift's own SWIFT-CALL: where a call not answered here goes")

(defmacro defui (name args &body body)
  "NAME's function here: ARGS as SWIFT-CALL passes them (missing ones 0)."
  `(setf (gethash ,name *calls*)
         (lambda (&optional ,@(loop for a in args collect `(,a 0)) &rest more)
           (declare (ignore more) (ignorable ,@args))
           ,@body)))

(defun %uikit-p ()
  "Components from here: where UIKit is (the phone), unless KILN_SWIFT_UI=1 asks for Swift's (a comparison, or a way
   round one of these that misbehaves)."
  (and (plusp (kiln-c:objc-class "UIApplication"))
       (not (equal (modus-int::%cli-getenv "KILN_SWIFT_UI") "1"))))
(defun %tv-p ()
  (= 2 (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "UIDevice") "currentDevice" :pointer)
                         "userInterfaceIdiom" :s64)))          ; UIUserInterfaceIdiomTV

(defun %text (bytes n)
  "The UTF-8 text in BYTES (an octet vector, as SWIFT-CALL is given), N long."
  (if (and (vectorp bytes) (plusp n)) (seal:utf8-decode bytes :end (min n (length bytes))) ""))

(defun %term (bytes n)
  "The term encoded in BYTES, N long (a list of titles, say) -- decoded from C memory, which no collection moves."
  (when (and (vectorp bytes) (plusp n))
    (let ((p (kiln-c:c-alloc n)))
      (unwind-protect
           (progn (kiln-c:c-copy-in bytes p :end n)
                  (setf (cl-user::mem-ref (cl-user::decode-ptr-addr) :u64) p)
                  (ignore-errors (cl-user::term-decode-step)))
        (kiln-c:c-free p)))))

;;; ---- UIKit, on the main thread ------------------------------------------------------------------------------------

(defmacro main (object selector return &rest args) `(kiln-c:objc-send-main ,object ,selector ,return ,@args))

(defun %new (class &optional (init "init") &rest args)
  "[[CLASS alloc] INIT args...], made on the main thread (+1)."
  (let ((o (main (kiln-c:objc-class class) "alloc" :pointer)))
    (kiln-c::%call-main (kiln-c:c-symbol "objc_msgSend") :pointer (list* o (kiln-c:objc-sel init) args))))

(defun %frame (v x y w h) (main v "setFrame:" :void (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)))

(defun %color (rgb &optional (alpha 1d0))
  "A UIColor of 0xRRGGBB (retained)."
  (main (kiln-c:objc-class "UIColor") "colorWithRed:green:blue:alpha:" :retained
        (/ (ldb (byte 8 16) rgb) 255d0) (/ (ldb (byte 8 8) rgb) 255d0) (/ (ldb (byte 8 0) rgb) 255d0) alpha))

(defun %white () (%color #xffffff))

(defun %string (text)
  "An NSString of TEXT, retained (made off the main thread, where nothing would let it go)."
  (kiln-c:objc-retain (kiln-c:with-autorelease-pool () (kiln-c:objc-retain (kiln-c:objc-string text)))))

(defmacro with-objects ((&rest bindings) &body body)
  "BODY with retained objects bound, released after."
  `(let ,bindings (unwind-protect (progn ,@body) (mapc #'kiln-c:objc-release (list ,@(mapcar #'first bindings))))))

(defun %adopt (view kind &optional extra)
  "VIEW (retained) into the app's root view: its handle."
  (let ((h (svref *next* 0)) (root (kiln-c:ui-root-view)))
    (setf (svref *next* 0) (1+ h)
          (gethash h *views*) (list view kind extra)
          (gethash view *handles*) h)
    (unless (zerop root) (main root "addSubview:" :void view))
    ;; known to Swift's side too, while it answers the calls not here yet (a gesture on this view, say)
    (funcall *swift-call* "ui_adopt_pointer" h view)
    h))

(defun %view (h) (first (gethash h *views*)))
(defun %kind (h) (second (gethash h *views*)))
(defvar *alerts* (make-hash-table) "an alert's handle: its UIAlertController (retained)")
(defvar *alert-actions* (make-hash-table) "a UIAlertAction: (alert-handle . index)")
(defvar *alert-block* (make-array 1 :initial-element 0) "every alert button's handler, recording which was tapped")
(defvar *alert-reader* (kiln-c:make-ring-reader))

(defvar *bar-items* (make-hash-table) "a toolbar's UIBarButtonItem: (toolbar-handle . index)")
(defvar *gestures* (make-hash-table)
  "a recognizer of ours: (kind handle extra active last-x) -- kind :longpress :pan :edge :tap :swipe")

(defun %mint ()
  "A new handle, for something that is not a view (an alert)."
  (let ((h (svref *next* 0))) (setf (svref *next* 0) (1+ h)) h))

(defun %mine-p (h) (and (integerp h) (>= h +first-handle+)))

(defun %target ()
  (when (zerop (svref *target* 0))
    (let ((cls (kiln-c:objc-define-recorder-class
                "ModusUITarget" nil
                (append (mapcar (lambda (s) (cons s "v@:@")) '("tap:" "switch:" "slider:" "select:" "step:" "text:"
                                                                "page:" "date:" "textViewDidChange:" "item:"
                                                                "gesture:"))
                        '(("tabBar:didSelectItem:" . "v@:@@") ("searchBar:textDidChange:" . "v@:@@"))))))
      (setf (svref *target* 0) (kiln-c:objc-recorder cls 256))
      (kiln-swift:add-poller '%poll)))
  (svref *target* 0))

(defun %on (control selector events)
  "CONTROL's EVENTS (UIControlEvents) to our target's SELECTOR."
  (main control "addTarget:action:forControlEvents:" :void (%target) (kiln-c:objc-sel selector) events))

(defconstant +touch-up-inside+ 64)
(defconstant +value-changed+ 4096)
(defconstant +editing-changed+ 131072)

(defun %poll ()
  "The controls' actions since the last frame, as the Swift side's events."
  (let ((fired '()))
  (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (svref *target* 0)) *reader*))
    (let* ((sender (third call)) (h (gethash sender *handles*))
           (name (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call)))))
      (when h
        (flet ((deliver (kind &optional value) (kiln-swift::%deliver kind h value)))
          (cond ((string= name "tap:") (deliver :tap))
                ((string= name "switch:") (deliver :switch (if (kiln-c:objc-send sender "isOn" :bool) 1 0)))
                ((string= name "slider:") (deliver :slider (float (kiln-c:objc-send sender "value" :float) 1d0)))
                ((string= name "select:") (deliver :select (kiln-c:objc-send sender "selectedSegmentIndex" :s64)))
                ((string= name "step:") (deliver :step (kiln-c:objc-send sender "value" :double)))
                ((or (string= name "text:") (string= name "textViewDidChange:") (string= name "searchBar:textDidChange:"))
                 (deliver :text))
                ((string= name "page:") (deliver :page (kiln-c:objc-send sender "currentPage" :s64)))
                ((string= name "date:")
                 (let ((date (kiln-c:objc-send sender "date" :pointer)))
                   (deliver :date (kiln-c:objc-send date "timeIntervalSince1970" :double))))
                ((string= name "tabBar:didSelectItem:") (deliver :select (kiln-c:objc-send (fourth call) "tag" :s64))))))
      (let ((item (gethash sender *bar-items*)))                    ; a toolbar's button: (:select toolbar index)
        (when (and item (string= name "item:")) (kiln-swift::%deliver :select (car item) (cdr item))))
      (when (and (gethash sender *gestures*) (string= name "gesture:")) (pushnew sender fired))
      (kiln-c:objc-release-recorded call)))
  ;; each recognizer that fired since the last frame, once, by the state it is in now
  (dolist (r (nreverse fired)) (%gesture r)))
  (%poll-sources)
  ;; an alert's buttons: one block for all of them, x1 the UIAlertAction tapped
  (unless (zerop (svref *alert-block* 0))
    (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring (svref *alert-block* 0)) *alert-reader*))
      (let ((where (gethash (second call) *alert-actions*)))
        (when where (kiln-swift::%deliver :alert (car where) (cdr where))))))
  nil)

;;; ---- the components -----------------------------------------------------------------------------------------------

(defui "ui_label_new" (p n x y w h)
  (let ((v (%new "UILabel" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (with-objects ((s (%string (%text p n))) (white (%white)))
      (main v "setText:" :void s)
      (with-objects ((font (main (kiln-c:objc-class "UIFont") "systemFontOfSize:" :retained 18d0)))
        (main v "setFont:" :void font))
      (main v "setTextColor:" :void white)
      (main v "setNumberOfLines:" :void 0))
    (%adopt v :label)))

(defui "ui_button_new" (p n x y w h)
  (let ((v (main (kiln-c:objc-class "UIButton") "buttonWithType:" :retained 1)))      ; system
    (%frame v x y w h)
    (with-objects ((s (%string (%text p n)))) (main v "setTitle:forState:" :void s 0))
    (%on v "tap:" +touch-up-inside+)
    (%adopt v :button)))

(defun %at (v x y)
  "V at X, Y in its own size."
  (main v "sizeToFit" :void)
  (multiple-value-bind (fx fy w h) (main v "frame" :doubles)
    (declare (ignore fx fy))
    (%frame v x y w h)))

(defui "ui_switch_new" (on x y)
  (if (%tv-p) 0
      (let ((v (%new "UISwitch")))
        (%at v x y)
        (main v "setOn:" :void (if (zerop on) 0 1))
        (%on v "switch:" +value-changed+)
        (%adopt v :switch))))

(defui "ui_slider_new" (value x y w h)
  (if (%tv-p) 0
      (let ((v (%new "UISlider" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
        (main v "setMinimumValue:" :void 0.0)
        (main v "setMaximumValue:" :void 100.0)
        (main v "setValue:" :void (float value 1.0))
        (%on v "slider:" +value-changed+)
        (%adopt v :slider))))

(defui "ui_text_field_new" (p n x y w h)
  (let ((v (%new "UITextField" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (main v "setBorderStyle:" :void 3)                                       ; rounded
    (with-objects ((s (%string (%text p n))) (white (%white)))
      (main v "setPlaceholder:" :void s)
      (main v "setTextColor:" :void white))
    (%on v "text:" +editing-changed+)
    (%adopt v :text-field)))

(defui "ui_segmented_new" (p n x y w h)
  (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
         (items (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
    (dolist (title titles) (with-objects ((s (%string title))) (main items "addObject:" :void s)))
    (let ((v (%new "UISegmentedControl" "initWithItems:" items)))
      (kiln-c:objc-release items)
      (%frame v x y w h)
      (when titles (main v "setSelectedSegmentIndex:" :void 0))
      (%on v "select:" +value-changed+)
      (%adopt v :segmented))))

(defui "ui_progress_new" (percent x y w h)
  (let ((v (%new "UIProgressView" "initWithProgressViewStyle:" 0)))
    (%frame v x y w h)
    (with-objects ((white (%white))
                   (track (main (kiln-c:objc-class "UIColor") "colorWithWhite:alpha:" :retained 0.3d0 1d0)))
      (main v "setProgressTintColor:" :void white)
      (main v "setTrackTintColor:" :void track))
    (main v "setProgress:" :void (/ (min percent 100) 100.0))
    (%adopt v :progress)))

(defui "ui_spinner_new" (x y w h)
  (let ((v (%new "UIActivityIndicatorView" "initWithActivityIndicatorStyle:" 100)))   ; medium
    (%frame v x y w h)
    (with-objects ((white (%white))) (main v "setColor:" :void white))
    (main v "startAnimating" :void)
    (%adopt v :spinner)))

(defui "ui_stepper_new" (value x y)
  (if (%tv-p) 0
      (let ((v (%new "UIStepper")))
        (main v "setMinimumValue:" :void 0d0)
        (main v "setMaximumValue:" :void 100d0)
        (main v "setStepValue:" :void 1d0)
        (main v "setValue:" :void (float value 1d0))
        (%at v x y)
        (%on v "step:" +value-changed+)
        (%adopt v :stepper))))

(defui "ui_panel_new" (x y w h rgb)
  (let ((v (if (zerop w)
               (multiple-value-bind (bx by bw bh) (main (kiln-c:ui-root-view) "bounds" :doubles)
                 (declare (ignore bx by))
                 (%new "UIView" "initWithFrame:" (float x 1d0) (float y 1d0) bw bh))
               (%new "UIView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)))))
    (with-objects ((c (%color rgb))) (main v "setBackgroundColor:" :void c))
    (%adopt v :panel)))

(defui "ui_stack_new" (axis spacing x y w h)
  (let ((v (%new "UIStackView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (main v "setAxis:" :void (if (= axis 1) 0 1))           ; UILayoutConstraintAxis: 0 horizontal, 1 vertical
    (main v "setSpacing:" :void (float spacing 1d0))
    (%adopt v :stack)))

(defui "ui_scroll_new" (x y w h)
  ;; a scroll view whose children stack vertically in its content: a stack held to the content layout guide,
  ;; 12 points in, as wide as the frame less 24
  (let ((scroll (%new "UIScrollView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)))
        (content (%new "UIStackView")))
    (main content "setAxis:" :void 1)
    (main content "setSpacing:" :void 12d0)
    (main content "setTranslatesAutoresizingMaskIntoConstraints:" :void 0)
    (main scroll "addSubview:" :void content)
    (let ((guide (main scroll "contentLayoutGuide" :pointer)) (frame (main scroll "frameLayoutGuide" :pointer))
          (constraints (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
      ;; every answer RETAINED where given: an anchor or a constraint is autoreleased, gone with the main queue's block
      (flet ((tie (mine theirs of constant)
               (with-objects ((a (main content mine :retained)) (b (main of theirs :retained)))
                 (with-objects ((c (main a "constraintEqualToAnchor:constant:" :retained b (float constant 1d0))))
                   (main constraints "addObject:" :void c)))))
        (tie "topAnchor" "topAnchor" guide 12)
        (tie "bottomAnchor" "bottomAnchor" guide -12)
        (tie "leadingAnchor" "leadingAnchor" guide 12)
        (tie "trailingAnchor" "trailingAnchor" guide -12)
        (tie "widthAnchor" "widthAnchor" frame -24))
      (main (kiln-c:objc-class "NSLayoutConstraint") "activateConstraints:" :void constraints)
      (kiln-c:objc-release constraints))
    (%adopt scroll :scroll content)))

(defui "ui_image_new" (p n x y w h)
  (let ((v (%new "UIImageView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (with-objects ((name (%string (%text p n))) (white (%white)))
      (with-objects ((image (main (kiln-c:objc-class "UIImage") "systemImageNamed:" :retained name)))
        (main v "setImage:" :void image))
      (main v "setTintColor:" :void white))
    (main v "setContentMode:" :void 1)                                       ; aspect fit
    (%adopt v :image)))

;;; ---- the calls on any view: here for a view of these, Swift's for one of Swift's ------------------------------

(defun %gpu-view (h)
  "H's UIView when H is a GPU view (gpu.lisp's, a Lisp object -- a UI handle all the same: UI-REMOVE takes it), else
   NIL."
  (let ((type (find-symbol "GVIEW" "KILN-GPU")))
    (and type (typep h type) (funcall (find-symbol "GVIEW-VIEW" "KILN-GPU") h))))

(defun %swift-view (h)
  (cond ((%mine-p h) (%view h))
        ((%gpu-view h))
        (t (funcall *swift-call* "ui_view_pointer" h))))

(defui "ui_add" (parent child)
  ;; a parent of Swift's: Swift's own adding, which knows its kinds (a blur's content view, a scroll's stack) and
  ;; knows a child of ours (ui_adopt_pointer)
  (if (and (not (%mine-p parent)) (not (%gpu-view child)))
      (funcall *swift-call* "ui_add" parent child)
      (let ((p (%swift-view parent)) (c (%swift-view child)))
        (unless (or (zerop p) (zerop c))
          (case (and (%mine-p parent) (%kind parent))
            (:scroll (main (third (gethash parent *views*)) "addArrangedSubview:" :void c))
            (:stack (main p "addArrangedSubview:" :void c))
            (:blur (main (main p "contentView" :pointer) "addSubview:" :void c))
            (t (main p "addSubview:" :void c))))
        0)))

(defui "ui_set_text" (h p n)
  (if (not (%mine-p h))
      (funcall *swift-call* "ui_set_text" h p n)
      (let ((v (%view h)))
        (with-objects ((s (%string (%text p n))))
          (case (%kind h)
            (:button (main v "setTitle:forState:" :void s 0))
            ((:label :text-field :text-view :search) (main v "setText:" :void s))))
        0)))

(defui "ui_set_value" (h value)
  (if (not (%mine-p h))
      (funcall *swift-call* "ui_set_value" h value)
      (let ((v (%view h)))
        (case (%kind h)
          (:progress (main v "setProgress:" :void (/ (min value 100) 100.0)))
          (:spinner (main v (if (zerop value) "stopAnimating" "startAnimating") :void))
          (:switch (main v "setOn:" :void (if (zerop value) 0 1)))
          (:slider (main v "setValue:" :void (float value 1.0)))
          (:stepper (main v "setValue:" :void (float value 1d0)))
          (:page (main v "setCurrentPage:" :void value))
          (:picker (main v "selectRow:inComponent:animated:" :void value 0 0))
          (:date (with-objects ((date (main (kiln-c:objc-class "NSDate") "dateWithTimeIntervalSince1970:" :retained
                                            (float value 1d0))))
                   (main v "setDate:" :void date))))
        0)))

(defui "ui_text_value" (h buf cap)
  (if (not (%mine-p h))
      (funcall *swift-call* "ui_text_value" h buf cap)
      (let* ((s (if (member (%kind h) '(:label :text-field :text-view :search))
                    (let ((ns (main (%view h) "text" :retained)))
                      (prog1 (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer)))
                        (kiln-c:objc-release ns)))
                    ""))
             (bytes (seal:utf8-encode s)))
        (when (and (vectorp buf) (<= (length bytes) cap)) (replace buf bytes))
        (length bytes))))

(defui "ui_set_frame" (h x y w hh)
  (let ((v (or (and (%mine-p h) (%view h)) (%gpu-view h))))
    (if v (progn (%frame v x y w hh) 0) (funcall *swift-call* "ui_set_frame" h x y w hh))))

(defun %dark (v) (main v "setOverrideUserInterfaceStyle:" :void 2))          ; UIUserInterfaceStyleDark

(defun %gray (white) (main (kiln-c:objc-class "UIColor") "colorWithWhite:alpha:" :retained (float white 1d0) 1d0))

(defui "ui_text_view_new" (p n x y w h)
  (let ((v (%new "UITextView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (with-objects ((s (%string (%text p n))) (white (%white)) (back (%gray 0.12))
                   (font (main (kiln-c:objc-class "UIFont") "systemFontOfSize:" :retained 18d0)))
      (main v "setText:" :void s)
      (main v "setFont:" :void font)
      (main v "setTextColor:" :void white)
      (main v "setBackgroundColor:" :void back))
    (main (main v "layer" :pointer) "setCornerRadius:" :void 8d0)
    (main v "setDelegate:" :void (%target))                                   ; textViewDidChange: -> :text
    (%adopt v :text-view)))

(defui "ui_page_new" (pages current x y)
  (let ((v (%new "UIPageControl")))
    (main v "setNumberOfPages:" :void pages)
    (main v "setCurrentPage:" :void current)
    (with-objects ((dim (%gray 0.35)) (white (%white)))
      (main v "setPageIndicatorTintColor:" :void dim)
      (main v "setCurrentPageIndicatorTintColor:" :void white))
    (%frame v x y 0 0)
    (main v "sizeToFit" :void)
    (%on v "page:" +value-changed+)
    (%adopt v :page)))

(defui "ui_date_new" (seconds x y)
  (if (%tv-p)
      0                                                                       ; a TV has none: no view, nothing shown
      (let ((v (%new "UIDatePicker")))
        (main v "setDatePickerMode:" :void 1)                                  ; date
        (main v "setPreferredDatePickerStyle:" :void 1)                        ; compact
        (%dark v)
        (with-objects ((date (main (kiln-c:objc-class "NSDate") "dateWithTimeIntervalSince1970:" :retained
                                   (float seconds 1d0))))
          (main v "setDate:" :void date))
        (%frame v x y 0 0)
        (main v "sizeToFit" :void)
        (%on v "date:" +value-changed+)
        (%adopt v :date))))

(defui "ui_tab_bar_new" (p n x y w h)
  (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
         (v (%new "UITabBar" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)))
         (items (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
    (loop for title in titles for i from 0
          do (with-objects ((s (%string title)))
               (with-objects ((item (%new "UITabBarItem" "initWithTitle:image:tag:" s 0 i)))
                 (main items "addObject:" :void item))))
    (main v "setItems:" :void items)
    (kiln-c:objc-release items)
    (when titles
      (with-objects ((all (main v "items" :retained)))
        (main v "setSelectedItem:" :void (main all "firstObject" :pointer))))
    (with-objects ((white (%white)) (back (%gray 0.12)) (light (%gray (/ 2d0 3))))   ; lightGray is white 2/3
      (main v "setTintColor:" :void white)
      (main v "setBarTintColor:" :void back)
      (main v "setUnselectedItemTintColor:" :void light))
    (main v "setDelegate:" :void (%target))                                   ; tabBar:didSelectItem: -> :select
    (%adopt v :tab-bar)))

(defui "ui_search_bar_new" (p n x y w h)
  (if (%tv-p)
      0
      (let ((v (%new "UISearchBar" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
        (with-objects ((s (%string (%text p n))) (white (%white)))
          (main v "setPlaceholder:" :void s)
          (main v "setTintColor:" :void white)
          (main (main v "searchTextField" :pointer) "setTextColor:" :void white))
        (main v "setSearchBarStyle:" :void 2)                                   ; minimal
        (main v "setDelegate:" :void (%target))                                 ; searchBar:textDidChange: -> :text
        (%adopt v :search))))

;;; Alerts: a UIAlertController, not a view -- its handle only here (*ALERTS*); each button's handler one shared block
;;; that records the UIAlertAction tapped, read by %POLL into (:alert alert-handle index).

(defui "ui_alert_new" (tp tn mp mn sheet)
  (with-objects ((title (%string (%text tp tn))) (message (%string (%text mp mn))))
    (let ((alert (main (kiln-c:objc-class "UIAlertController") "alertControllerWithTitle:message:preferredStyle:"
                       :retained title message (if (zerop sheet) 1 0)))   ; UIAlertControllerStyleAlert 1, ActionSheet 0
          (h (%mint)))
      (setf (gethash h *alerts*) alert)
      h)))

(defun %alert-block ()
  (when (zerop (svref *alert-block* 0))
    (setf (svref *alert-block* 0) (kiln-c:c-block 64))
    (%target))                                                                 ; and %POLL running, which reads it
  (svref *alert-block* 0))

(defui "ui_alert_action" (h p n)
  (let ((alert (gethash h *alerts*)))
    (if (null alert)
        (funcall *swift-call* "ui_alert_action" h p n)
        (with-objects ((title (%string (%text p n))) (actions (main alert "actions" :retained)))
          (let ((index (main actions "count" :u64))
                (action (main (kiln-c:objc-class "UIAlertAction") "actionWithTitle:style:handler:" :retained
                              title 0 (%alert-block))))                       ; UIAlertActionStyleDefault
            (setf (gethash action *alert-actions*) (cons h index))
            (main alert "addAction:" :void action)
            (kiln-c:objc-release action)                                       ; the alert holds it; the key stays valid
            0)))))

(defui "ui_alert_present" (h)
  (let ((alert (gethash h *alerts*)) (root (kiln-c:ui-root-view)))
    (cond ((null alert) (funcall *swift-call* "ui_alert_present" h))
          ((zerop root) 0)
          (t (with-objects ((window (main root "window" :retained)))
               (let ((controller (if (zerop window) 0 (main window "rootViewController" :pointer))))
                 (if (zerop controller)
                     0
                     (let ((popover (main alert "popoverPresentationController" :pointer)))
                       ;; an action sheet on an iPad is a popover: anchored mid-screen, without an arrow
                       (unless (zerop popover)
                         (multiple-value-bind (bx by bw bh) (main root "bounds" :doubles)       ; a CGRect: d0..d3
                           (main popover "setSourceView:" :void root)
                           (main popover "setSourceRect:" :void (+ bx (/ bw 2)) (+ by (/ bh 2)) 1d0 1d0)
                           (main popover "setPermittedArrowDirections:" :void 0)))
                       (main controller "presentViewController:animated:completion:" :void alert 1 0)
                       1))))))))

;;; Data sources: UIKit asks them as it draws (a picker's rows, a row's title), on the main thread, at once -- the
;;; image is not there to be asked.  So each is an object of its own whose answers are put in ahead (modus's
;;; MODUS_ANSWER_METHOD, KILN-C:OBJC-RECORDER-ANSWER) and whose other methods record, read each frame by %POLL.

(defvar *sources* (make-array 1 :initial-element nil)
  "the data sources made here: (object reader handle . strings-array) each -- a cell, set where they are made")

(defun %source-class ()
  (kiln-c:objc-define-recorder-class
   "ModusUISource" nil
   '(("numberOfComponentsInPickerView:" "q@:@" :answer)
     ("pickerView:numberOfRowsInComponent:" "q@:@q" :answer)
     ("pickerView:titleForRow:forComponent:" "@@:@qq" :answer)
     ("pickerView:didSelectRow:inComponent:" . "v@:@qq"))))

(defun %strings (titles)
  "TITLES as NSStrings (retained) in a C array: (values array count)."
  (let ((a (kiln-c:c-alloc (* 8 (max 1 (length titles))))))
    (loop for title in titles for i from 0 do (kiln-c:c-set a (* 8 i) (%string title)))
    (values a (length titles))))

(defun %poll-sources ()
  (dolist (src (svref *sources* 0))
    (destructuring-bind (o reader h . nil) src
      (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring o) reader))
        (kiln-swift::%deliver :select h (fourth call))                    ; didSelectRow: x3 the row
        (kiln-c:objc-release-recorded call)))))

(defui "ui_picker_new" (p n x y w h)
  (if (%tv-p)
      0                                                                   ; a TV has no wheel
      (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
             (o (kiln-c:objc-recorder (%source-class) 32 :answers 3)))
        (multiple-value-bind (array count) (%strings titles)
          (kiln-c:objc-recorder-answer o "numberOfComponentsInPickerView:" 1)
          (kiln-c:objc-recorder-answer o "pickerView:numberOfRowsInComponent:" count)
          (kiln-c:objc-recorder-answer o "pickerView:titleForRow:forComponent:" array :index-arg 3 :count count)
          (let ((v (%new "UIPickerView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
            (%dark v)
            (main v "setDataSource:" :void o)                             ; both weak: O kept in *SOURCES*
            (main v "setDelegate:" :void o)
            (let ((handle (%adopt v :picker)))
              (%target)                                                    ; %POLL running, which reads the sources
              (push (list* o (kiln-c:make-ring-reader) handle array) (svref *sources* 0))
              handle))))))

;;; Batch 3: symbol buttons, toolbar, blur; and gestures on any view, Lisp's or Swift's.

(defui "ui_symbol_button_new" (p n x y w h)
  (with-objects ((name (%string (%text p n))))
    (with-objects ((image (main (kiln-c:objc-class "UIImage") "systemImageNamed:" :retained name))
                   (c (main (kiln-c:objc-class "UIButtonConfiguration") "grayButtonConfiguration" :retained)))
      (main c "setImage:" :void image)
      (let ((v (main (kiln-c:objc-class "UIButton") "buttonWithConfiguration:primaryAction:" :retained c 0)))
        (%frame v x y w h)
        (%on v "tap:" +touch-up-inside+)
        (%adopt v :symbol-button)))))

(defui "ui_symbol_button_set" (h on)
  (if (not (%mine-p h))
      (funcall *swift-call* "ui_symbol_button_set" h on)
      (let ((v (%view h)))
        (if (not (eq (%kind h) :symbol-button))
            0
            (let ((image (main (main v "configuration" :pointer) "image" :pointer)))   ; the button holds both
              (with-objects ((c (main (kiln-c:objc-class "UIButtonConfiguration")
                                      (if (zerop on) "grayButtonConfiguration" "filledButtonConfiguration") :retained)))
                (main c "setImage:" :void image)
                (main v "setConfiguration:" :void c))
              1)))))

(defui "ui_toolbar_new" (p n x y w h)
  (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
         (v (%new "UIToolbar" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)))
         (handle (progn (with-objects ((white (%white)) (back (%gray 0.12)))
                          (main v "setTintColor:" :void white)
                          (main v "setBarTintColor:" :void back))
                        (%adopt v :toolbar)))
         (items (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
    (loop for title in titles for i from 0
          do (when (plusp i)
               (with-objects ((space (%new "UIBarButtonItem" "initWithBarButtonSystemItem:target:action:" 5 0 0)))
                 (main items "addObject:" :void space)))                        ; flexible space between
             (with-objects ((s (%string title)))
               (let ((item (%new "UIBarButtonItem" "initWithTitle:style:target:action:" s 0 (%target)
                                 (kiln-c:objc-sel "item:"))))
                 (setf (gethash item *bar-items*) (cons handle i))              ; the toolbar keeps the item
                 (main items "addObject:" :void item)
                 (kiln-c:objc-release item))))
    (main v "setItems:" :void items)
    (kiln-c:objc-release items)
    handle))

(defui "ui_blur_new" (x y w h)
  (with-objects ((effect (main (kiln-c:objc-class "UIBlurEffect") "effectWithStyle:" :retained 17)))  ; thin, dark
    (let ((v (%new "UIVisualEffectView" "initWithEffect:" effect)))
      (%frame v x y w h)
      (%adopt v :blur))))

(defun %recognize (h kind class selector-args &optional extra (view (%swift-view h)))
  "A recognizer of CLASS on VIEW (H's), its action our target's gesture:; known by *GESTURES*."
  (if (or (null view) (zerop view))
      0
      (let ((r (apply #'%new class "initWithTarget:action:" (%target) (kiln-c:objc-sel "gesture:") selector-args)))
        (setf (gethash r *gestures*) (list kind h extra nil 0d0))
        (main view "setUserInteractionEnabled:" :void 1)
        (main view "addGestureRecognizer:" :void r)
        r)))

(defun %gesture (r)
  "R fired since the last frame: deliver what its kind delivers, by the state it is in now (Swift read it as each
   action came; here the actions are recorded, read a frame later)."
  (let* ((g (gethash r *gestures*)) (h (second g))
         (state (kiln-c:objc-send r "state" :s64))                     ; 0 possible, 1 began, 2 changed, 3 ended
         (moving (member state '(1 2))))
    (flet ((deliver (kind &optional value) (kiln-swift::%deliver kind h value)))
      (ecase (first g)
        (:longpress (cond ((and moving (not (fourth g))) (setf (fourth g) t) (deliver :longpress))
                          ((not moving)
                           (unless (fourth g) (when (= state 3) (deliver :longpress)))   ; began and ended in a frame
                           (setf (fourth g) nil))))
        (:pan (let ((x (kiln-c:objc-send r "translationInView:" :doubles (kiln-c:objc-send r "view" :pointer))))
                (if moving
                    (setf (fourth g) t (fifth g) x)
                    (progn (deliver :pan (if (zerop x) (fifth g) x))     ; reset to 0 after it ended: the last seen
                           (setf (fourth g) nil (fifth g) 0d0)))))
        (:edge (unless moving (deliver :edge)))
        (:tap (deliver :tap))
        (:swipe (deliver :swipe (third g)))))))

(defui "ui_long_press_on" (h ms)
  (let ((r (%recognize h :longpress "UILongPressGestureRecognizer" '())))
    (if (eql r 0) 0 (progn (main r "setMinimumPressDuration:" :void (/ ms 1000d0)) (kiln-c:objc-release r) 1))))

(defui "ui_tap_on" (h)
  (let ((r (%recognize h :tap "UITapGestureRecognizer" '())))
    (if (eql r 0) 0 (progn (kiln-c:objc-release r) 1))))

(defui "ui_pan_on" (h)
  (let ((r (%recognize h :pan "UIPanGestureRecognizer" '())))
    (if (eql r 0) 0 (progn (kiln-c:objc-release r) 1))))

(defui "ui_swipe_on" (h dir)
  (let ((r (%recognize h :swipe "UISwipeGestureRecognizer" '() dir)))
    (if (eql r 0)
        0
        (progn (main r "setDirection:" :void (case dir (0 2) (1 1) (2 4) (t 8)))   ; left right up down
               (kiln-c:objc-release r)
               1))))

(defvar *edges* (make-hash-table) "a handle's screen-edge recognizer, on the root view")

(defui "ui_edge_pan_on" (h)
  (let ((root (kiln-c:ui-root-view)))
    (if (zerop root)
        0
        (let ((old (gethash h *edges*)))
          (when old (main root "removeGestureRecognizer:" :void old) (remhash old *gestures*) (kiln-c:objc-release old))
          (let ((r (%recognize h :edge "UIScreenEdgePanGestureRecognizer" '() nil root)))
            (main r "setEdges:" :void 2)                                      ; UIRectEdgeLeft
            (setf (gethash h *edges*) r)                                      ; kept (+1), to take off again
            1)))))

(defui "ui_remove" (h)
  (cond
    ((%gpu-view h)                                  ; a GPU view: off the screen, its layer and depth let go
     (funcall (find-symbol "%D-REMOVE" "KILN-GPU") h)
     0)
    ((not (%mine-p h))
      (funcall *swift-call* "ui_remove" h))
    (t
      (let ((v (%view h)))
        (when v
          (main v "removeFromSuperview" :void)
          (remhash v *handles*) (remhash h *views*)
          (funcall *swift-call* "ui_remove" h)                ; Swift's side forgets it too
          (kiln-c:objc-release v))
        0))))

(defui "ui_send_tap" (h)
  (if (%mine-p h) (progn (main (%view h) "sendActionsForControlEvents:" :void +touch-up-inside+) 0)
      (funcall *swift-call* "ui_send_tap" h)))

(defui "ui_label_style" (h size rgb weight align)
  (if (not (and (%mine-p h) (eq (%kind h) :label) (< weight 10)))      ; pixel text (weight 10 up): Swift's still
      (if (%mine-p h) 0 (funcall *swift-call* "ui_label_style" h size rgb weight align))
      (let ((v (%view h)) (s (float (max size 1) 1d0)))
        (with-objects ((font (if (= weight 4)
                                 (main (kiln-c:objc-class "UIFont") "monospacedDigitSystemFontOfSize:weight:" :retained s 0.4d0)
                                 (main (kiln-c:objc-class "UIFont") "systemFontOfSize:weight:" :retained s
                                       (svref #(0d0 0.3d0 0.4d0 0.56d0 0.4d0) (min weight 4))))))   ; regular semibold bold heavy
          (main v "setFont:" :void font))
        (with-objects ((c (%color rgb))) (main v "setTextColor:" :void c))
        (main v "setTextAlignment:" :void (case align (1 1) (2 2) (t 0)))           ; left center right
        1)))

(defui "ui_view_border" (h width rgb radius)
  (if (not (%mine-p h))
      (funcall *swift-call* "ui_view_border" h width rgb radius)
      (let ((layer (main (%view h) "layer" :pointer)))
        (main layer "setBorderWidth:" :void (float width 1d0))
        (with-objects ((c (%color rgb))) (main layer "setBorderColor:" :void (main c "CGColor" :pointer)))
        (main layer "setCornerRadius:" :void (float radius 1d0))
        1)))
)   ; #+kiln-c

(defun install ()
  "SWIFT-CALL looks here first, where UIKit is (the phone): a name answered here runs here, any other goes to Swift.
   Called once, after ios-swift.lisp is loaded."
  #+kiln-c
  (let* ((sym (find-symbol "SWIFT-CALL" "KILN-SWIFT")) (swift (fdefinition sym)))
    (unless *swift-call*
      (setf *swift-call* swift
            (fdefinition sym)
            (lambda (name &rest args)
              (let ((fn (and (%uikit-p) (gethash name *calls*))))
                (if fn (apply fn args) (apply *swift-call* name args))))))
    t))

(install)
