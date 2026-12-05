;;;; darwin-ui.lisp -- the native components (UIKit: a phone, a tablet, a TV, and a watch's private UIKit) made from
;;;; Lisp: views by objc_msgSend (darwin-c.lisp), in place of the Swift components there were.
;;;; The calls keep their names ("ui_label_new" ...): kiln-swift's SWIFT-CALL looks here first -- as win-host.lisp
;;;; answers the same names on Windows.  Load it after ios-swift.lisp and darwin-c.lisp.
;;;;
;;;; HANDLES.  A view made here is named by a handle from 1,000,000 up, so it is never one of Swift's (which count from
;;;; 1: the views the other Swift files still make, a camera's preview).  The calls on any view -- ui_add,
;;;; ui_set_frame, ui_remove, and the rest -- take a handle of either kind: Swift's view is reached through
;;;; ui_view_pointer, and ui_forget lets Swift's table go of one taken off the screen.
;;;;
;;;; DATA SOURCES.  UIKit asks a picker, a table, a page controller as it draws, at once, on the main thread; the image
;;;; is not there to be asked.  So their sources answer from tables put in ahead (modus's MODUS_ANSWER_METHOD: a word,
;;;; a word by index, by index path, or by key), and record the rest.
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
  "Components from here: where UIKit is (a phone, a tablet, a TV, a watch)."
  (plusp (kiln-c:objc-class "UIApplication")))
(defun %idiom ()
  (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "UIDevice") "currentDevice" :pointer) "userInterfaceIdiom" :s64))
(defun %tv-p () (= 2 (%idiom)))                                ; UIUserInterfaceIdiomTV
(defun %watch-p () (= 4 (%idiom)))                             ; watchOS's own UIKit: no UISwitch, no UIDatePicker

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
    ;; through %OBJC-SEND, which on a watch makes the CGFloats of initWithFrame: and the like single floats: passed
    ;; as doubles their low halves -- zero for every whole number -- are what the method reads, and the view is 0 x 0
    (kiln-c::%objc-send o (kiln-c:objc-sel init) :pointer args t)))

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

(defun %register (view kind &optional extra)
  "VIEW (retained) given a handle, not put anywhere (a zoom's content, inside its scroll view): the handle."
  (let ((h (svref *next* 0)))
    (setf (svref *next* 0) (1+ h)
          (gethash h *views*) (list view kind extra)
          (gethash view *handles*) h)
    h))

(defun %adopt (view kind &optional extra)
  "VIEW (retained) into the app's root view: its handle."
  (let ((h (%register view kind extra)) (root (kiln-c:ui-root-view)))
    (unless (zerop root) (main root "addSubview:" :void view))
    h))

(defun %view (h) (first (gethash h *views*)))
(defun %kind (h) (second (gethash h *views*)))
(defvar *alerts* (make-hash-table) "an alert's handle: its UIAlertController (retained)")
(defvar *alert-actions* (make-hash-table) "a UIAlertAction: (alert-handle . index)")
(defvar *alert-block* (make-array 1 :initial-element 0) "every alert button's handler, recording which was tapped")
(defvar *alert-reader* (kiln-c:make-ring-reader))
(defvar *watch-alert-reader* (kiln-c:make-ring-reader) "the target's ring again, for a watch alert's buttons")
(defvar *watch-alert-buttons* (make-hash-table) "a watch alert's button: (alert-handle . index)")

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
                                                                "gesture:" "refresh:" "tile:" "color:" "key:"
                                                                "watchMinus:" "watchPlus:" "watchAlert:" "watchClose:"
                                                                "watchText:" "watchBack:"))
                        '(("tabBar:didSelectItem:" . "v@:@@") ("searchBar:textDidChange:" . "v@:@@")
                          ("animationDidStop:finished:" . "v@:@c"))))))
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
                ((or (string= name "watchMinus:") (string= name "watchPlus:"))
                 (deliver :step (float (%watch-step h (if (string= name "watchPlus:") 1 -1)) 1d0)))
                ((string= name "watchText:") (%watch-quickboard h))   ; a watch's text field tapped
                ((string= name "watchBack:")                      ; a watch's pushed page's Back (ui_nav_push_view)
                 (main (gethash h *controllers*) "popViewControllerAnimated:" :pointer 1)
                 (setf (gethash h *contents*) (butlast (gethash h *contents*)))
                 (deliver :pop))
                ((string= name "watchClose:")                    ; a watch's presented screen closed
                 (main (gethash h *controllers*) "dismissViewControllerAnimated:completion:" :void 1 0)
                 (deliver :dismiss))
                ((string= name "slider:") (deliver :slider (float (kiln-c:objc-send sender "value" :float) 1d0)))
                ((string= name "select:") (deliver :select (kiln-c:objc-send sender "selectedSegmentIndex" :s64)))
                ((string= name "step:") (deliver :step (kiln-c:objc-send sender "value" :double)))
                ((or (string= name "text:") (string= name "textViewDidChange:") (string= name "searchBar:textDidChange:"))
                 (deliver :text))
                ((string= name "refresh:") (deliver :refresh))
                ((string= name "color:") (deliver :color (%rgb-of (kiln-c:objc-send sender "selectedColor" :pointer))))
                ((string= name "page:") (deliver :page (kiln-c:objc-send sender "currentPage" :s64)))
                ((string= name "date:")
                 (let ((date (kiln-c:objc-send sender "date" :pointer)))
                   (deliver :date (kiln-c:objc-send date "timeIntervalSince1970" :double))))
                ((string= name "tabBar:didSelectItem:") (deliver :select (kiln-c:objc-send (fourth call) "tag" :s64))))))
      (when (string= name "animationDidStop:finished:")                ; a fade's end: its handle in the animation
        (with-objects ((key (%string "modusHandle")))
          (let ((number (kiln-c:objc-send sender "valueForKey:" :pointer key)))
            (unless (zerop number) (kiln-swift::%deliver :fade (kiln-c:objc-send number "integerValue" :s64) nil)))))
      (let ((key (gethash sender *input-keys*)))                     ; an input view's key: its title into the field
        (when (and key (string= name "key:"))
          (with-objects ((s (%string (cdr key)))) (main (car key) "insertText:" :void s))))
      (let ((tile (gethash sender *tiles*)))                         ; a grid's tile: (:select grid index)
        (when (and tile (string= name "tile:")) (kiln-swift::%deliver :select (car tile) (cdr tile))))
      (let ((item (gethash sender *bar-items*)))                    ; a toolbar's button: (:select toolbar index)
        (when (and item (string= name "item:")) (kiln-swift::%deliver :select (car item) (cdr item))))
      (when (and (gethash sender *gestures*) (string= name "gesture:")) (pushnew sender fired))
      (kiln-c:objc-release-recorded call)))
  ;; each recognizer that fired since the last frame, once, by the state it is in now
  (dolist (r (nreverse fired)) (%gesture r)))
  (%poll-sources)
  (%poll-menus)
  (%poll-shares)
  ;; an alert's buttons: one block for all of them, x1 the UIAlertAction tapped
  (unless (zerop (svref *alert-block* 0))
    (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring (svref *alert-block* 0)) *alert-reader*))
      (let ((where (gethash (second call) *alert-actions*)))
        (when where (kiln-swift::%deliver :alert (car where) (cdr where))))))
  ;; a watch's alert (%WATCH-ALERT): its buttons, keyed by the button
  (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (svref *target* 0)) *watch-alert-reader*))
    (when (string= (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call))) "watchAlert:")
      (let ((where (gethash (third call) *watch-alert-buttons*)))
        (when where
          (%watch-alert-close (car where))
          (kiln-swift::%deliver :alert (car where) (cdr where))))))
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

;; A WATCH'S SWITCH: PepperUICore's PUICSwitch, a UISwitch (SwiftUI's Toggle there), 36 x 22; watchOS's UIKit
;; has no look for a plain UISwitch ("Nil UISwitch visual element")
(defui "ui_switch_new" (on x y)
  (cond ((%tv-p) 0)
        (t
      (let ((v (%new (if (%watch-p) "PUICSwitch" "UISwitch"))))
        (%at v x y)
        (main v "setOn:" :void (if (zerop on) 0 1))
        (%on v "switch:" +value-changed+)
        (%adopt v :switch)))))

(defui "ui_slider_new" (value x y w h)
  (cond ((%tv-p) 0)
        ((%watch-p) (%watch-slider value x y w h))
        (t (let ((v (%new "UISlider" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
        (main v "setMinimumValue:" :void 0.0)
        (main v "setMaximumValue:" :void 100.0)
        (main v "setValue:" :void (float value 1.0))
        (%on v "slider:" +value-changed+)
        (%adopt v :slider)))))

(defui "ui_text_field_new" (p n x y w h)
  (let ((v (%new "UITextField" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (main v "setBorderStyle:" :void 3)                                       ; rounded
    (with-objects ((s (%string (%text p n))) (white (%white)))
      (main v "setPlaceholder:" :void s)
      (main v "setTextColor:" :void white))
    (%on v "text:" +editing-changed+)
    (let ((handle (%adopt v :text-field)))
      (when (%watch-p)                ; a watch edits no text in place: a tap opens its quickboard (%WATCH-QUICKBOARD)
        (let ((b (%new "UIButton" "initWithFrame:" 0d0 0d0 (float w 1d0) (float h 1d0))))
          (main b "setAutoresizingMask:" :void 18)                              ; flexible width and height
          (main v "addSubview:" :void b)
          (%on b "watchText:" +touch-up-inside+)
          (setf (gethash b *handles*) handle)))
      handle)))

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

;; THE WATCH'S GAUGE (SwiftUI's accessoryCircular, which only Swift can make): an open ring, its arc filled to the value
;; (0 to 100), the value in its middle and its name in the ring's gap below
(defun %gauge-label (frame-args size bold)
  (let ((l (apply #'%new "UILabel" "initWithFrame:" frame-args)))
    (with-objects ((white (%white))
                   (font (main (kiln-c:objc-class "UIFont") (if bold "boldSystemFontOfSize:" "systemFontOfSize:")
                               :retained size)))
      (main l "setTextColor:" :void white)
      (main l "setFont:" :void font))
    (main l "setTextAlignment:" :void 1)                              ; centred
    l))

(defui "ui_gauge_new" (value x y w h)
  (let* ((w (float w 1d0)) (h (float h 1d0))
         (v (%new "UIView" "initWithFrame:" (float x 1d0) (float y 1d0) w h))
         (r (- (/ (min w h) 2) 4d0))
         (track (main (kiln-c:objc-class "CAShapeLayer") "layer" :retained))
         (arc (main (kiln-c:objc-class "CAShapeLayer") "layer" :retained))
         (number (%gauge-label (list 0d0 (- (/ h 2) 10d0) w 20d0) 16d0 t))
         (name (%gauge-label (list 0d0 (- h 14d0) w 12d0) 9d0 nil)))
    ;; from 135 degrees round to 405: the gap at the bottom, as the watch's own gauges have it
    (with-objects ((path (main (kiln-c:objc-class "UIBezierPath") "bezierPathWithArcCenter:radius:startAngle:endAngle:clockwise:"
                               :retained (/ w 2) (/ h 2) r (* 0.75d0 pi) (* 2.25d0 pi) 1))
                   (clear (main (kiln-c:objc-class "UIColor") "clearColor" :retained))
                   (gray (main (kiln-c:objc-class "UIColor") "colorWithWhite:alpha:" :retained 1d0 0.25d0))
                   (green (main (kiln-c:objc-class "UIColor") "systemGreenColor" :retained)))
      (dolist (l (list track arc))
        (main l "setPath:" :void (main path "CGPath" :pointer))
        (main l "setFillColor:" :void (main clear "CGColor" :pointer))
        (main l "setLineWidth:" :void 5d0)
        (main l "setLineCap:" :void (kiln-c:c-variable "kCALineCapRound"))
        (main (main v "layer" :pointer) "addSublayer:" :void l))
      (main track "setStrokeColor:" :void (main gray "CGColor" :pointer))
      (main arc "setStrokeColor:" :void (main green "CGColor" :pointer)))
    (main v "addSubview:" :void number)
    (main v "addSubview:" :void name)
    (let ((h (%adopt v :gauge (list arc number name))))
      (%gauge-set h value)
      (kiln-c:objc-release track)
      h)))

(defun %gauge-set (h value)
  (destructuring-bind (arc number name) (third (gethash h *views*))
    (declare (ignore name))
    (let ((value (max 0 (min value 100))))
      (main arc "setStrokeEnd:" :void (/ value 100d0))
      (with-objects ((s (%string (princ-to-string value)))) (main number "setText:" :void s)))))

;; THE WATCH'S DIGITAL CROWN (SwiftUI's digitalCrownRotation): a scroll view with room for 101 steps, which the crown
;; scrolls (%CROWN-EVENT: the root controller's wheel events, sent on); read a frame at a time, its offset is a value
;; from 0 to 100, shown after the label (which stays where it is) and sent as a :crown event when it changes
(defparameter *crown-step* 8d0 "points of the crown's scroll a step of its value takes")
(defvar *crowns* (make-hash-table) "a crown's handle: (label text last-value)")
(defvar *watch-pollers* (make-array 2 :initial-element nil) "whether the crowns' (0) and the pages' (1) poller runs")

(defun %start-poller (i fn)
  (unless (svref *watch-pollers* i)
    (setf (svref *watch-pollers* i) t)
    (kiln-swift:add-poller fn)))

(defun %crown-show (h value)
  (destructuring-bind (label text last) (gethash h *crowns*)
    (declare (ignore last))
    (with-objects ((s (%string (format nil "~a ~d" text value)))) (main label "setText:" :void s))
    (setf (third (gethash h *crowns*)) value)))

;; the views that take the crown (a crown's, a slider), by handle, the latest first: the first still in a window is
;; sent each of the crown's wheel events (KILN-HOST::*CROWN-HANDLER*), to its own PepperUICore handler -- a PUICSlider's
;; steps its value, a UIScrollView's scrolls it
(defvar *crown-takers* (make-array 1 :initial-element nil) "handles of the views that take the crown, latest first")
(defvar *crown-log* nil "T: each crown event said on stdout (a watch's Documents/modus.log)")

(defun %take-crown (h)
  (push h (svref *crown-takers* 0))
  (setf (svref kiln-host::*crown-handler* 0) '%crown-event))

(defun %crown-target ()
  (setf (svref *crown-takers* 0) (remove-if-not #'%view (svref *crown-takers* 0)))      ; removed ones forgotten
  (dolist (h (svref *crown-takers* 0))
    (let ((v (%view h)))
      (unless (zerop (main v "window" :pointer)) (return (values v h))))))

(defvar *crown-sending* (make-array 1 :initial-element nil)
  "while an event is sent on to a view: :SENT, or :BACK once it came back -- the view's handler declined it, and gave it
   to its next responder, and so up the chain to the controller again")

(defvar *crown-ticker* (make-array 1 :initial-element nil)
  "what clicks: (:device . WKInterfaceDevice) a watch's, (:generator . UISelectionFeedbackGenerator) elsewhere, or :none")

(defun %crown-tick ()
  "The crown's detent felt: the click a step of a crown-turned value gives (SwiftUI's crown and slider give one).
   WatchKit's playHaptic: on a watch -- a UISelectionFeedbackGenerator there clicked only once something else (a
   PUICSlider) had started the haptics -- else UIKit's generator, prepared."
  (let ((cell *crown-ticker*))
    (unless (svref cell 0)
      (kiln-c:c-library "/System/Library/Frameworks/WatchKit.framework/WatchKit")
      (setf (svref cell 0)
            (cond ((plusp (kiln-c:objc-class "WKInterfaceDevice"))
                   (cons :device (main (kiln-c:objc-class "WKInterfaceDevice") "currentDevice" :retained)))
                  ((plusp (kiln-c:objc-class "UISelectionFeedbackGenerator"))
                   (let ((g (%new "UISelectionFeedbackGenerator"))) (main g "prepare" :void) (cons :generator g)))
                  (t :none))))
    (let ((ticker (svref cell 0)))
      (when (consp ticker)
        (if (eq (car ticker) :device)
            (main (cdr ticker) "playHaptic:" :void 8)                      ; WKHapticTypeClick
            (progn (main (cdr ticker) "selectionChanged" :void) (main (cdr ticker) "prepare" :void)))))))

(defun %crown-turn (h v velocity)
  "A wheel event's turn (VELOCITY: -2 or 2 a detent, as a watch's crown sends them) done in Lisp, for a view whose own
   handler declines it: a crown's scroll view scrolled, a slider stepped."
  (case (%kind h)
    (:crown (multiple-value-bind (ox oy) (main v "contentOffset" :doubles)
              (multiple-value-bind (cw ch) (main v "contentSize" :doubles)
                (declare (ignore cw))
                (multiple-value-bind (bx by bw bh) (main v "bounds" :doubles)
                  (declare (ignore bx by bw))
                  (main v "setContentOffset:" :void ox
                        (max 0d0 (min (- ch bh) (- oy (* velocity (/ *crown-step* 2))))))))))
    (:slider (let ((value (main v "value" :double)))
               (main v "setValue:" :void (float (max 0d0 (min 100d0 (- value (* velocity 5)))) 1.0))
               (unless (= value (main v "value" :double))
                 (%crown-tick)
                 (kiln-swift::%deliver :slider h (main v "value" :double)))))))

(defun %crown-event (event)
  (let ((cell *crown-sending*))
    (if (svref cell 0)
        (setf (svref cell 0) :back)                     ; back up the responder chain: declined, done below
        (multiple-value-bind (v h) (%crown-target)
          (when *crown-log*
            (format t "~&crown event ~a velocity ~a~%" (and v (kiln-c:c-string (kiln-c:c-call "object_getClassName" :pointer v)))
                    (main event "_wheelVelocity" :double))
            (finish-output))
          (when v
            (setf (svref cell 0) :sent)
            (unwind-protect (main v "_wheelChangedWithEvent:" :void event)
              (let ((back (eq (svref cell 0) :back)))
                (setf (svref cell 0) nil)
                (when (and back h) (%crown-turn h v (main event "_wheelVelocity" :double))))))))))

(defun %crown-poll ()
  (maphash (lambda (h c)
             (let ((v (%view h)))
               (if (null v)
                   (remhash h *crowns*)                             ; removed (ui-remove): forgotten
                 (multiple-value-bind (ox oy) (main v "contentOffset" :doubles)
                   (declare (ignore ox))
                   (multiple-value-bind (bx by bw bh) (main v "bounds" :doubles)
                     (declare (ignore bx by))
                     (%frame (first c) 0 oy bw bh))                  ; the label stays in view
                   (let ((value (max 0 (min 100 (round oy *crown-step*)))))
                     (unless (eql value (third c))
                       (when (third c) (%crown-tick))                 ; a step turned (not the first showing)
                       (%crown-show h value)
                       (kiln-swift::%deliver :crown h (float value 1d0))))))))
           *crowns*))

(defui "ui_crown_new" (p n x y w h)
  (let* ((w (float w 1d0)) (h (float h 1d0))
         (v (%new "UIScrollView" "initWithFrame:" (float x 1d0) (float y 1d0) w h))
         (label (%gauge-label (list 0d0 0d0 w h) 14d0 nil)))
    (main v "setContentSize:" :void w (+ h (* 100 *crown-step*)))
    (main v "setShowsVerticalScrollIndicator:" :void 0)
    (main v "addSubview:" :void label)
    (when (kiln-c:objc-send v "respondsToSelector:" :bool (kiln-c:objc-sel "puic_crownInputSequencer"))
      (main v "puic_crownInputSequencer" :pointer))                  ; made now: its wheel events turn it (%CROWN-EVENT)
    (let ((handle (%adopt v :crown)))
      (setf (gethash handle *crowns*) (list label (%text p n) nil))
      (%crown-show handle 0)
      (%start-poller 0 '%crown-poll)
      (%take-crown handle)
      handle)))

;; A WATCH'S SLIDER: PepperUICore's PUICSlider, a UISlider, which is SwiftUI's Slider there: a "-" and a "+" at its
;; ends, the bar in steps between them, and the crown turns it while it is first responder.  Ten steps of 0 to 100,
;; each a :slider event, as the phone's.
(defun %watch-slider (value x y w h)
  (let ((v (%new "PUICSlider" "initWithSliderStyle:" 0)))
    (%frame v x y w h)
    (main v "setMinimumValue:" :void 0.0)
    (main v "setMaximumValue:" :void 100.0)
    (main v "setNumberOfSteps:" :void 10)
    (main v "setValue:" :void (float value 1.0))
    (%on v "slider:" +value-changed+)
    (let ((handle (%adopt v :slider)))
      (%take-crown handle)
      handle)))

;; A WATCH'S TEXT: there is no keyboard in a watch's view; a tap on a field presents the system's quickboard
;; (PepperUICore's PUICQuickboardController: dictation, scribble, the keyboard where there is one), the field's text
;; its initial text, and what it gives back is the field's text, delivered as a :text event, as typing would be.
(defvar *quickboards* (make-hash-table) "a text field's handle: its quickboard controller on show")

(defun %quickboard-class ()
  (kiln-c:objc-define-recorder-class
   "ModusQuickboardDelegate" nil
   '(("quickboardController:textInputValueDidChange:" . "v@:@@")
     ("quickboardControllerTextInputValueCancelled:" . "v@:@"))))

(defun %quickboard-done (h)
  (let ((qc (gethash h *quickboards*)))
    (when qc (remhash h *quickboards*) (kiln-c:objc-release qc))))

(defun %watch-quickboard (h)
  (let ((field (%view h)) (presenter (%presenter)))
    (unless (or (null field) (zerop presenter) (gethash h *quickboards*))
      (let ((qc (%new "PUICQuickboardController"))
            (o (kiln-c:objc-recorder (%quickboard-class) 8)))
        (with-objects ((context (%new "PUICTextInputContext"))
                       (text (main field "text" :retained))
                       (placeholder (main field "placeholder" :retained)))
          (unless (zerop placeholder) (main context "setPlaceholder:" :void placeholder))
          (unless (zerop text) (main context "setInitialText:" :void text))
          (main qc "setTextInputContext:" :void context))
        (main qc "setDelegate:" :void o)                                  ; weak: O kept in *SOURCES*
        (push (list o (kiln-c:make-ring-reader) h) (svref *sources* 0))
        (%target)                                                          ; %POLL running, which reads the sources
        (setf (gethash h *quickboards*) qc)
        (main qc "presentFromViewController:completion:" :void presenter 0)))))

;; A WATCH'S STEPPER, as SwiftUI draws it there: a "-" at one end and a "+" at the other.  It steps by 1, from 0 to
;; 100; each tap is the :step event the phone's would send.  (UIKit's UIStepper is laid out for a phone.)
(defun %watch-button (title frame-args autoresize)
  (let ((b (apply #'%new "UIButton" "initWithFrame:" frame-args)))
    (with-objects ((s (%string title))
                   (font (main (kiln-c:objc-class "UIFont") "boldSystemFontOfSize:" :retained 20d0)))
      (main b "setTitle:forState:" :void s 0)
      (main (main b "titleLabel" :pointer) "setFont:" :void font))
    (main b "setAutoresizingMask:" :void autoresize)
    b))

(defun %watch-steps (kind value x y w h)
  (let* ((w (float w 1d0)) (h (float h 1d0))
         (v (%new "UIView" "initWithFrame:" (float x 1d0) (float y 1d0) w h))
         (minus (%watch-button "-" (list 0d0 0d0 36d0 h) 16))                 ; flexible height
         (plus (%watch-button "+" (list (- w 36d0) 0d0 36d0 h) (logior 1 16)))) ; and flexible left margin
    (main v "addSubview:" :void minus)
    (main v "addSubview:" :void plus)
    (%on minus "watchMinus:" +touch-up-inside+)
    (%on plus "watchPlus:" +touch-up-inside+)
    (let ((handle (%adopt v kind (list (vector value)))))
      (setf (gethash minus *handles*) handle (gethash plus *handles*) handle)   ; their taps are the control's
      handle)))

(defun %watch-step (h direction)
  "H's value moved a step in DIRECTION (1 or -1), within 0 to 100: the new value."
  (let ((state (first (third (gethash h *views*)))))
    (setf (svref state 0) (max 0 (min 100 (+ (svref state 0) direction))))))

;; A WATCH'S ALERT: watchOS's UIKit asserts in UIAlertController's presentation, so an alert there is a screen of our
;; own over the app -- its title, its message, a button for each action -- and a tap answers (:alert h index) as the
;; phone's does, closing it
(defun %watch-alert-present (h)
  (destructuring-bind (title message actions &optional shown) (cdr (gethash h *alerts*))
    (declare (ignore shown))
    (let ((root (kiln-c:ui-root-view)))
      (unless (zerop root)
        (multiple-value-bind (bx by bw bh) (main root "bounds" :doubles)
          (let ((o (%new "UIView" "initWithFrame:" bx by bw bh)) (y 30d0))
            (with-objects ((black (main (kiln-c:objc-class "UIColor") "blackColor" :retained)))
              (main o "setBackgroundColor:" :void black))
            (flet ((label (text size bold)
                     (let ((l (%gauge-label (list 8d0 y (- bw 16d0) (+ size 8d0)) size bold)))
                       (main l "setNumberOfLines:" :void 0)
                       (with-objects ((s (%string text))) (main l "setText:" :void s))
                       (main l "sizeToFit" :void)
                       (multiple-value-bind (lx ly lw lh) (main l "frame" :doubles)
                         (declare (ignore lx lw))
                         (%frame l 8 ly (- bw 16d0) lh)
                         (setf y (+ ly lh 6d0)))
                       (main o "addSubview:" :void l)
                       (kiln-c:objc-release l))))
              (label title 16d0 t)
              (when (plusp (length message)) (label message 13d0 nil)))
            (loop for a in actions for i from 0
                  do (let ((b (%watch-button a (list 8d0 (+ y 4d0) (- bw 16d0) 36d0) 0)))
                       (with-objects ((gray (main (kiln-c:objc-class "UIColor") "colorWithWhite:alpha:" :retained 1d0 0.2d0))
                                      (font (main (kiln-c:objc-class "UIFont") "systemFontOfSize:" :retained 15d0)))
                         (main b "setBackgroundColor:" :void gray)
                         (main (main b "titleLabel" :pointer) "setFont:" :void font))
                       (main (main b "layer" :pointer) "setCornerRadius:" :void 10d0)
                       (%on b "watchAlert:" +touch-up-inside+)
                       (setf (gethash b *watch-alert-buttons*) (cons h i))
                       (main o "addSubview:" :void b)
                       (setf y (+ y 44d0))))
            (main root "addSubview:" :void o)
            (setf (gethash h *alerts*) (list :watch title message actions o))
            1))))))

(defun %watch-alert-close (h)
  (let ((overlay (fifth (gethash h *alerts*))))
    (when overlay
      (main overlay "removeFromSuperview" :void)
      (kiln-c:objc-release overlay)
      (setf (fifth (gethash h *alerts*)) nil))))

(defui "ui_spinner_new" (x y w h)
  (let ((v (%new "UIActivityIndicatorView" "initWithActivityIndicatorStyle:" 100)))   ; medium
    (%frame v x y w h)
    (with-objects ((white (%white))) (main v "setColor:" :void white))
    (main v "startAnimating" :void)
    (%adopt v :spinner)))

(defui "ui_stepper_new" (value x y)
  (cond ((%tv-p) 0)
        ((%watch-p) (%watch-steps :watch-stepper value x y 120 40))
        (t (let ((v (%new "UIStepper")))
        (main v "setMinimumValue:" :void 0d0)
        (main v "setMaximumValue:" :void 100d0)
        (main v "setStepValue:" :void 1d0)
        (main v "setValue:" :void (float value 1d0))
        (%at v x y)
        (%on v "step:" +value-changed+)
        (%adopt v :stepper)))))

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

(defun %swift (name &rest args)
  "Swift's NAME, for a handle Swift made (a camera's preview) -- 0 where Swift has no such call any more."
  (handler-case (apply *swift-call* name args) (error () 0)))

(defun %swift-view (h)
  (cond ((%mine-p h) (%view h))
        ((%gpu-view h))
        (t (%swift "ui_view_pointer" h))))

(defui "ui_add" (parent child)
  ;; a parent of Swift's: Swift's own adding, which knows its kinds (a blur's content view, a scroll's stack) and
  ;; knows a child of ours (ui_adopt_pointer)
  (progn
      (let ((p (%swift-view parent)) (c (%swift-view child)))
        (unless (or (zerop p) (zerop c))
          (case (and (%mine-p parent) (%kind parent))
            (:scroll (main (third (gethash parent *views*)) "addArrangedSubview:" :void c))
            ;; laid out now, with UIView's animations off: else the child, made where it was first put, slides into its
            ;; place in the row (on a watch, inside some animation the system is running as the story is shown)
            (:stack (let ((uiview (kiln-c:objc-class "UIView")))
                      (main uiview "setAnimationsEnabled:" :void 0)
                      (unwind-protect (progn (main p "addArrangedSubview:" :void c) (main p "layoutIfNeeded" :void))
                        (main uiview "setAnimationsEnabled:" :void 1))))
            (:blur (main (main p "contentView" :pointer) "addSubview:" :void c))
            (t (main p "addSubview:" :void c))))
        0)))

(defui "ui_set_text" (h p n)
  (if (not (%mine-p h))
      (%swift "ui_set_text" h p n)
      (let ((v (%view h)))
        (with-objects ((s (%string (%text p n))))
          (case (%kind h)
            (:button (main v "setTitle:forState:" :void s 0))
            (:gauge (main (third (third (gethash h *views*))) "setText:" :void s))     ; its name
            ((:label :text-field :text-view :search) (main v "setText:" :void s))))
        0)))

(defui "ui_set_value" (h value)
  (if (not (%mine-p h))
      (%swift "ui_set_value" h value)
      (let ((v (%view h)))
        (case (%kind h)
          (:progress (main v "setProgress:" :void (/ (min value 100) 100.0)))
          (:gauge (%gauge-set h value))
          (:watch-stepper (setf (svref (first (third (gethash h *views*))) 0) (max 0 (min 100 (round value)))))
          (:spinner (main v (if (zerop value) "stopAnimating" "startAnimating") :void))
          (:switch (main v "setOn:" :void (if (zerop value) 0 1)))
          (:slider (main v "setValue:" :void (float value 1.0)))
          (:stepper (main v "setValue:" :void (float value 1d0)))
          (:page (main v "setCurrentPage:" :void value))
          (:picker (main v "selectRow:inComponent:animated:" :void value 0 0))
          (:color-well (with-objects ((c (%color value))) (main v "setSelectedColor:" :void c)))
          (:list (let ((control (main v "refreshControl" :pointer)))
                   (unless (zerop control)
                     (main control (if (zerop value) "endRefreshing" "beginRefreshing") :void))))
          (:date (with-objects ((date (main (kiln-c:objc-class "NSDate") "dateWithTimeIntervalSince1970:" :retained
                                            (float value 1d0))))
                   (main v "setDate:" :void date))))
        0)))

(defui "ui_text_value" (h buf cap)
  (if (not (%mine-p h))
      (%swift "ui_text_value" h buf cap)
      (let* ((s (if (member (%kind h) '(:label :text-field :text-view :search))
                    (let ((ns (main (%view h) "text" :retained)))
                      (prog1 (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer)))
                        (kiln-c:objc-release ns)))
                    ""))
             (bytes (seal:utf8-encode s)))
        (when (and (vectorp buf) (<= (length bytes) cap)) (replace buf bytes))
        (length bytes))))

(defui "ui_set_frame" (h x y w hh)
  (let ((v (%swift-view h)))                          ; Lisp's, a GPU view, or Swift's (a camera's preview)
    (unless (or (null v) (zerop v))
      (if (and (%mine-p h) (eq (%kind h) :switch) (%watch-p))
          (%frame v x y 36 22)                          ; its own size, as a phone's UISwitch keeps whatever it is given
          (%frame v x y w hh)))
    0))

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

;; A WATCH'S DATE: watchOS's UIKit cannot make a UIDatePicker ("Unable to resolve UIDatePickerStyleAutomatic"), so the
;; date is shown, as a button's title (YYYY-MM-DD, UTC); choosing another is not there yet
(defun %watch-date (seconds x y)
  (multiple-value-bind (s mi hr d mo yr) (decode-universal-time (+ seconds 2208988800) 0)
    (declare (ignore s mi hr))
    (let ((v (%new "UIButton" "initWithFrame:" (float x 1d0) (float y 1d0) 120d0 30d0)))
      (with-objects ((title (%string (format nil "~4,'0d-~2,'0d-~2,'0d" yr mo d)))) (main v "setTitle:forState:" :void title 0))
      (%adopt v :watch-date))))

(defui "ui_date_new" (seconds x y)
  (if (or (%tv-p) (%watch-p))
      (if (%tv-p) 0 (%watch-date seconds x y))                              ; a TV has none: no view, nothing shown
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
                 ;; no image: the title up into the middle, where an image and its title would sit -- else it is at
                 ;; the bottom of the bar (iOS 26's glass one most of all) under an empty space for an image
                 (main item "setTitlePositionAdjustment:" :void 0d0 -10d0)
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
  (if (%watch-p)                                                ; a screen of our own (%WATCH-ALERT-PRESENT)
      (let ((h (%mint)))
        (setf (gethash h *alerts*) (list :watch (%text tp tn) (%text mp mn) '() nil))
        h)
      (with-objects ((title (%string (%text tp tn))) (message (%string (%text mp mn))))
        (let ((alert (main (kiln-c:objc-class "UIAlertController") "alertControllerWithTitle:message:preferredStyle:"
                           :retained title message (if (zerop sheet) 1 0)))   ; UIAlertControllerStyleAlert 1, ActionSheet 0
              (h (%mint)))
          (setf (gethash h *alerts*) alert)
          h))))

(defun %alert-block ()
  (when (zerop (svref *alert-block* 0))
    (setf (svref *alert-block* 0) (kiln-c:c-block 64))
    (%target))                                                                 ; and %POLL running, which reads it
  (svref *alert-block* 0))

(defui "ui_alert_action" (h p n)
  (let ((alert (gethash h *alerts*)))
    (cond
      ((and (consp alert) (eq (first alert) :watch))
       (setf (fourth alert) (append (fourth alert) (list (%text p n))))
       0)
      ((null alert)
        (%swift "ui_alert_action" h p n))
      (t
        (with-objects ((title (%string (%text p n))) (actions (main alert "actions" :retained)))
          (let ((index (main actions "count" :u64))
                (action (main (kiln-c:objc-class "UIAlertAction") "actionWithTitle:style:handler:" :retained
                              title 0 (%alert-block))))                       ; UIAlertActionStyleDefault
            (setf (gethash action *alert-actions*) (cons h index))
            (main alert "addAction:" :void action)
            (kiln-c:objc-release action)                                       ; the alert holds it; the key stays valid
            0))))))

(defui "ui_alert_present" (h)
  (let ((alert (gethash h *alerts*)) (root (kiln-c:ui-root-view)))
    (cond ((null alert) (%swift "ui_alert_present" h))
          ((and (consp alert) (eq (first alert) :watch)) (%watch-alert-present h))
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
     ("pickerView:didSelectRow:inComponent:" . "v@:@qq")
     ("numberOfSectionsInTableView:" "q@:@" :answer)
     ("tableView:numberOfRowsInSection:" "q@:@q" :answer)
     ("tableView:titleForHeaderInSection:" "@@:@q" :answer)
     ("tableView:cellForRowAtIndexPath:" "@@:@@" :answer)
     ("tableView:trailingSwipeActionsConfigurationForRowAtIndexPath:" "@@:@@" :answer)
     ("tableView:didSelectRowAtIndexPath:" . "v@:@@")
     ("tableView:commitEditingStyle:forRowAtIndexPath:" . "v@:@q@")
     ("contextMenuInteraction:configurationForMenuAtLocation:" "@@:@{CGPoint=dd}" :answer)
     ("editMenuInteraction:menuForConfiguration:suggestedActions:" "@@:@@@" :answer)
     ("viewForZoomingInScrollView:" "@@:@" :answer)
     ("scrollViewDidEndZooming:withView:atScale:" . "v@:@@d")
     ("scrollViewDidEndDecelerating:" . "v@:@")
     ("dateSelection:didSelectDate:" . "v@:@@")
     ("keyboardShow:" . "v@:@")
     ("keyboardHide:" . "v@:@")
     ("presentationControllerDidDismiss:" . "v@:@")
     ("navigationBar:didPopItem:" . "v@:@@")
     ("tabBarController:didSelectViewController:" . "v@:@@")
     ("pageViewController:viewControllerBeforeViewController:" "@@:@@" :answer)
     ("pageViewController:viewControllerAfterViewController:" "@@:@@" :answer)
     ("pageViewController:didFinishAnimating:previousViewControllers:transitionCompleted:" . "v@:@B@B")
     ("colorPickerViewController:didSelectColor:continuously:" . "v@:@@B")
     ("fontPickerViewControllerDidPickFont:" . "v@:@"))))

(defun %strings (titles)
  "TITLES as NSStrings (retained) in a C array: (values array count)."
  (let ((a (kiln-c:c-alloc (* 8 (max 1 (length titles))))))
    (loop for title in titles for i from 0 do (kiln-c:c-set a (* 8 i) (%string title)))
    (values a (length titles))))

(defvar *source-handlers* (make-hash-table :test 'equal)
  "a recorded selector not handled below: (lambda (handle call)), set by the files that make other sources")

(defun %poll-sources ()
  (dolist (src (svref *sources* 0))
    (destructuring-bind (o reader h . nil) src
      (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring o) reader))
        (let ((name (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call)))))
          (cond ((gethash name *source-handlers*)                         ; another file's, first: it may take a selector
                 (funcall (gethash name *source-handlers*) h call))          ; below for its own sources (a form's rows)
                ((string= name "pickerView:didSelectRow:inComponent:")
                 (kiln-swift::%deliver :select h (fourth call)))            ; x3 the row
                ((string= name "tableView:didSelectRowAtIndexPath:")
                 (%list-selected h (third call) (fourth call)))
                ((string= name "tableView:commitEditingStyle:forRowAtIndexPath:")
                 (when (= (fourth call) 1) (%list-delete h (fifth call))))    ; UITableViewCellEditingStyleDelete
                ((and (string= name "scrollViewDidEndZooming:withView:atScale:") (eq (%kind h) :zoom))   ; scale read
                 (kiln-swift::%deliver :zoom h (round (* 100 (kiln-c:objc-send (third call) "zoomScale" :double)))))
                ((and (string= name "scrollViewDidEndDecelerating:") (eq (%kind h) :paging))   ; a list scrolls too
                 (let ((width (third (multiple-value-list (kiln-c:objc-send (third call) "bounds" :doubles)))))
                   (when (plusp width)
                     (kiln-swift::%deliver :page h (round (kiln-c:objc-send (third call) "contentOffset" :doubles) width)))))
                ((string= name "dateSelection:didSelectDate:")
                 (unless (zerop (fourth call))
                   (let ((date (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSCalendar") "currentCalendar" :pointer)
                                                 "dateFromComponents:" :pointer (fourth call))))
                     (unless (zerop date)
                       (kiln-swift::%deliver :date h (kiln-c:objc-send date "timeIntervalSince1970" :double))))))
                ((string= name "presentationControllerDidDismiss:") (kiln-swift::%deliver :dismiss h nil))
                ((string= name "navigationBar:didPopItem:") (kiln-swift::%deliver :pop h nil))
                ((string= name "tabBarController:didSelectViewController:")
                 (kiln-swift::%deliver :select h (kiln-c:objc-send (third call) "selectedIndex" :s64)))
                ((string= name "pageViewController:didFinishAnimating:previousViewControllers:transitionCompleted:")
                 (unless (zerop (logand (sixth call) 1))                       ; transitionCompleted
                   (let* ((shown (kiln-c:objc-send (kiln-c:objc-send (third call) "viewControllers" :pointer) "firstObject" :pointer))
                          (i (position shown (gethash h *pages*))))
                     (when i (kiln-swift::%deliver :page h i)))))
                ((string= name "colorPickerViewController:didSelectColor:continuously:")
                 (kiln-swift::%deliver :color h (%rgb-of (fourth call))))
                ((string= name "fontPickerViewControllerDidPickFont:")
                 (kiln-swift::%deliver :font h nil)
                 (main (third call) "dismissViewControllerAnimated:completion:" :void 1 0))
                ((string= name "keyboardShow:") (%keyboard h (third call) t))         ; x2 the notification
                ((string= name "keyboardHide:") (%keyboard h (third call) nil))))
        (kiln-c:objc-release-recorded call))))
  (%poll-row-actions))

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

;; a watch's quickboard (%WATCH-QUICKBOARD) answering: its text the field's
(setf (gethash "quickboardController:textInputValueDidChange:" *source-handlers*)
      (lambda (h call)
        (let ((text (fourth call)) (field (%view h)))                     ; an NSString, or an NSAttributedString
          (when (and field (not (zerop text)))
            (let ((s (if (kiln-c:objc-send text "isKindOfClass:" :bool (kiln-c:objc-class "NSAttributedString"))
                         (kiln-c:objc-send text "string" :pointer)
                         text)))
              (main field "setText:" :void s)
              (kiln-swift::%deliver :text h nil))))
        (%quickboard-done h))
      (gethash "quickboardControllerTextInputValueCancelled:" *source-handlers*)
      (lambda (h call) (declare (ignore call)) (%quickboard-done h)))

;;; Lists: a UITableView whose source answers from cells made ahead, one per row (a table takes a cell it did not
;;; dequeue), found by index path (C-SECTIONS); runs of rows with the same :SECTION are its sections, titled by it.
;;; A row keeps its place in all the rows: (:select list index), (:delete list index), as Swift's.

(defstruct (lstate (:constructor %make-lstate)) source (rows '()) (groups '()) (mem '()) (objects '())
  (config 0) (actions '()))

(defvar *lists* (make-hash-table) "a list's handle: its LSTATE")

(defun %rows-of (term)
  "ROWS as Swift read them: (index title subtitle section) each, from a list of plists."
  (loop for item in (if (listp term) term '()) for index from 0
        collect (let ((title "") (subtitle nil) (section nil))
                  (loop for (k v) on (if (listp item) item '()) by #'cddr
                        when (and (symbolp k) (stringp v))
                          do (let ((key (symbol-name k)))
                               (cond ((string= key "TITLE") (setf title v))
                                     ((string= key "SUBTITLE") (setf subtitle v))
                                     ((string= key "SECTION") (setf section v)))))
                  (list index title subtitle section))))

(defun %groups-of (rows)
  "Runs of ROWS with the same section: (section . rows) each, in order."
  (let ((groups '()))
    (dolist (row rows (nreverse (mapcar (lambda (g) (cons (car g) (reverse (cdr g)))) groups)))
      (if (and groups (equal (car (first groups)) (fourth row)))
          (push row (cdr (first groups)))
          (push (list (fourth row) row) groups)))))

(defun %cell (row)
  (let ((c (%new "UITableViewCell" "initWithStyle:reuseIdentifier:" 3 0)))   ; subtitle
    (with-objects ((white (%white)) (light (%gray (/ 2d0 3))) (clear (main (kiln-c:objc-class "UIColor") "clearColor" :retained))
                   (title (%string (second row))))
      (let ((label (main c "textLabel" :pointer)))
        (main label "setText:" :void title)
        (main label "setTextColor:" :void white))
      (when (third row)
        (with-objects ((sub (%string (third row))))
          (let ((detail (main c "detailTextLabel" :pointer)))
            (main detail "setText:" :void sub)
            (main detail "setTextColor:" :void light))))
      (main c "setBackgroundColor:" :void clear))
    c))

(defun %list-load (h rows)
  "The list H shows ROWS: cells, headers and counts made, the source's answers put in -- with the table not asking
   while they change (its data source off, then back and reloaded) -- and the old ones let go."
  (let* ((l (gethash h *lists*)) (o (lstate-source l)) (table (%view h))
         (groups (%groups-of rows)) (n (length groups))
         (cells (mapcar (lambda (g) (mapcar #'%cell (cdr g))) groups))
         (headers (mapcar (lambda (g) (if (car g) (%string (car g)) 0)) groups))
         (counts (kiln-c:c-alloc (* 8 (max 1 n)))) (titles (kiln-c:c-alloc (* 8 (max 1 n))))
         (old-mem (lstate-mem l)) (old-objects (lstate-objects l)))
    (loop for g in groups for i from 0
          do (kiln-c:c-set counts (* 8 i) (length (cdr g))))
    (loop for header in headers for i from 0 do (kiln-c:c-set titles (* 8 i) header))
    (multiple-value-bind (place total) (kiln-c:c-sections cells)
      (main table "setDataSource:" :void 0)
      (kiln-c:objc-recorder-answer o "numberOfSectionsInTableView:" n)
      (kiln-c:objc-recorder-answer o "tableView:numberOfRowsInSection:" counts :index-arg 3 :count n)
      (kiln-c:objc-recorder-answer o "tableView:titleForHeaderInSection:" titles :index-arg 3 :count n)
      (kiln-c:objc-recorder-answer o "tableView:cellForRowAtIndexPath:" place :index-path-arg 3 :count total)
      (main table "setDataSource:" :void o)
      (main table "reloadData" :void)
      (setf (lstate-rows l) rows (lstate-groups l) groups
            (lstate-mem l) (list counts titles place)
            (lstate-objects l) (append (reduce #'append cells) (remove 0 headers))))
    (mapc #'kiln-c:c-free old-mem)
    (mapc #'kiln-c:objc-release old-objects)))

(defun %row-at (h ip)
  "The row (index title subtitle section) at the index path IP of the list H."
  (let* ((l (gethash h *lists*))
         (section (kiln-c:objc-send ip "indexAtPosition:" :u64 0)) (row (kiln-c:objc-send ip "indexAtPosition:" :u64 1))
         (group (and l (nth section (lstate-groups l)))))
    (and group (nth row (cdr group)))))

(defun %list-selected (h table ip)
  (let ((row (%row-at h ip)))
    (main table "deselectRowAtIndexPath:animated:" :void ip 1)
    (when row (kiln-swift::%deliver :select h (first row)))))

(defun %list-delete (h ip)
  (let ((row (%row-at h ip)) (l (gethash h *lists*)))
    (when (and row l)
      (%list-load h (remove row (lstate-rows l)))
      (kiln-swift::%deliver :delete h (first row)))))

(defui "ui_list_new" (x y w h)
  (let ((o (kiln-c:objc-recorder (%source-class) 64 :answers 6))
        (v (%new "UITableView" "initWithFrame:style:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0) 0)))
    (with-objects ((clear (main (kiln-c:objc-class "UIColor") "clearColor" :retained)))
      (main v "setBackgroundColor:" :void clear))
    (kiln-c:objc-recorder-answer o "numberOfSectionsInTableView:" 0)
    (main v "setDataSource:" :void o)                                    ; both weak: O kept in *SOURCES*
    (main v "setDelegate:" :void o)
    (let ((handle (%adopt v :list)))
      (%target)
      (setf (gethash handle *lists*) (%make-lstate :source o))
      (push (list o (kiln-c:make-ring-reader) handle) (svref *sources* 0))
      handle)))

(defui "ui_list_set_data" (h p n)
  (if (not (gethash h *lists*))
      (%swift "ui_list_set_data" h p n)
      (progn (%list-load h (%rows-of (%term p n))) 0)))

(defui "ui_list_editing" (h on)
  (if (not (gethash h *lists*))
      (%swift "ui_list_editing" h on)
      (progn (main (%view h) "setEditing:animated:" :void (if (zerop on) 0 1) 0) 0)))

;;; A row's swipe actions: one configuration for all the rows, its actions' handler one block per list, recording the
;;; action tapped and the completion handler UIKit gives it (copied), called once read.

(defvar *row-actions* (make-hash-table) "a UIContextualAction: (list-handle . index)")
(defvar *row-blocks* (make-array 1 :initial-element nil) "each list's actions block, a cell")
(defvar *row-reader* (make-hash-table) "a block: its ring reader")

(defun %poll-row-actions ()
  (dolist (b (svref *row-blocks* 0))
    (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring b) (gethash b *row-reader*)))
      (let ((where (gethash (second call) *row-actions*)) (done (fourth call)))
        (when where (kiln-swift::%deliver :rowaction (car where) (cdr where)))
        (unless (zerop done)                                                ; done(YES), on the main thread
          (kiln-c::%call-main (kiln-c:c-block-invoke done) :void (list done 1))
          (kiln-c:c-block-release done))))))

(defui "ui_list_actions" (h p n)
  (let ((l (gethash h *lists*)))
    (cond ((not l) (%swift "ui_list_actions" h p n))
          ((%tv-p) 1)                                                      ; a TV's lists have no swipe actions
          (t (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
                    (b (kiln-c:c-block 32 :blocks '(3)))                    ; x3 the completion handler
                    (actions (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
               (setf (gethash b *row-reader*) (kiln-c:make-ring-reader))
               (push b (svref *row-blocks* 0))
               (loop for title in titles for i from 0
                     do (with-objects ((s (%string title)))
                          (let ((a (main (kiln-c:objc-class "UIContextualAction") "contextualActionWithStyle:title:handler:"
                                         :retained 0 s b)))
                            (setf (gethash a *row-actions*) (cons h i))
                            (main actions "addObject:" :void a)
                            (kiln-c:objc-release a))))                     ; the configuration keeps it
               (let ((config (main (kiln-c:objc-class "UISwipeActionsConfiguration") "configurationWithActions:"
                                   :retained actions)))
                 (kiln-c:objc-release actions)
                 (kiln-c:objc-recorder-answer (lstate-source l)
                                              "tableView:trailingSwipeActionsConfigurationForRowAtIndexPath:"
                                              (if titles config 0))
                 (kiln-c:objc-release (lstate-config l))
                 (setf (lstate-config l) config))
               1)))))

(defui "ui_refresh_on" (h)
  (if (not (gethash h *lists*))
      (%swift "ui_refresh_on" h)
      (let ((control (%new "UIRefreshControl")))
        (with-objects ((white (%white))) (main control "setTintColor:" :void white))
        (%on control "refresh:" +value-changed+)
        (setf (gethash control *handles*) h)                                ; its action names the list
        (main (%view h) "setRefreshControl:" :void control)
        (kiln-c:objc-release control)
        1)))

(defui "ui_send_refresh" (h)
  (if (not (gethash h *lists*))
      (%swift "ui_send_refresh" h)
      (let ((control (main (%view h) "refreshControl" :pointer)))
        (unless (zerop control) (main control "sendActionsForControlEvents:" :void +value-changed+))
        0)))

;;; Grids and collections: a UICollectionView takes only cells it dequeued itself, which cannot be made ahead -- so
;;; these are laid out here instead, a scroll view of tiles (buttons: a tap is a target action) at the places Swift's
;;; layouts put them.  A grid: 100 x 60 tiles, 8 apart at least, the slack shared between columns (a flow layout).  A
;;; collection: per section a 28-point header, then three columns of 60-point tiles, inset 4 8 16 8 (Swift's
;;; compositional layout).

(defvar *tiles* (make-hash-table) "a tile: (grid-handle . index)")

(defun %tile (parent title x y w h owner index)
  (let ((b (main (kiln-c:objc-class "UIButton") "buttonWithType:" :retained 0)))    ; custom
    (%frame b x y w h)
    (with-objects ((s (%string title)) (white (%white)) (back (%gray 0.2)))
      (main b "setTitle:forState:" :void s 0)
      (main b "setTitleColor:forState:" :void white 0)
      (main b "setBackgroundColor:" :void back))
    (%on b "tile:" +touch-up-inside+)
    (setf (gethash b *tiles*) (cons owner index))
    (main parent "addSubview:" :void b)
    (kiln-c:objc-release b)))                                              ; the scroll view keeps it

(defun %scroller (x y w h)
  (let ((v (%new "UIScrollView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (main v "setAlwaysBounceVertical:" :void 1)
    v))

(defui "ui_grid_new" (p n x y w h)
  (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
         (v (%scroller x y w h)) (handle (%adopt v :grid))
         (columns (max 1 (floor (+ w 8) 108)))
         (gap (if (> columns 1) (/ (- w (* 100 columns)) (1- columns)) 0)))
    (loop for title in titles for i from 0
          do (multiple-value-bind (row column) (floor i columns)
               (%tile v title (* column (+ 100 gap)) (* row 68) 100 60 handle i)))
    (main v "setContentSize:" :void (float w 1d0) (float (max 0 (- (* 68 (ceiling (length titles) columns)) 8)) 1d0))
    handle))

(defui "ui_collection_new" (p n x y w h)
  (let* ((v (%scroller x y w h)) (handle (%adopt v :collection))
         (tile-w (/ (- w 16 16) 3d0)) (top 0d0))
    (dolist (group (%groups-of (%rows-of (%term p n))))
      (let ((header (%new "UILabel" "initWithFrame:" 8d0 top (- w 16d0) 28d0)))
        (with-objects ((s (%string (or (car group) ""))) (light (%gray (/ 2d0 3)))
                       (font (main (kiln-c:objc-class "UIFont") "boldSystemFontOfSize:" :retained 14d0)))
          (main header "setText:" :void s)
          (main header "setTextColor:" :void light)
          (main header "setFont:" :void font))
        (main v "addSubview:" :void header)
        (kiln-c:objc-release header))
      (incf top 32d0)                                                      ; the header, then the top inset
      (loop for row in (cdr group) for i from 0
            do (multiple-value-bind (r c) (floor i 3)
                 (%tile v (second row) (+ 8 (* c (+ tile-w 8))) (+ top (* r 68)) tile-w 60 handle (first row))))
      (incf top (+ (- (* 68 (ceiling (length (cdr group)) 3)) 8) 16)))   ; the rows, then the bottom inset
    (main v "setContentSize:" :void (float w 1d0) top)
    handle))

;;; Batch 4: the device's own (haptics, announcements, the screen's size), labels styled, a shape, a colour well, a
;;; menu button.

(defun %rgb-of (color)
  "COLOR (a UIColor) as 0xRRGGBB."
  (if (zerop color)
      0
      (let ((out (kiln-c:c-alloc 32)))
        (unwind-protect
             (progn (let ((w (kiln-c:c-word)))                                 ; CGFloats: 8 bytes, or a watch's 4
                      (kiln-c:objc-send color "getRed:green:blue:alpha:" :bool out (+ out w) (+ out (* 2 w)) (+ out (* 3 w))))
                    (flet ((byte-at (i) (max 0 (min 255 (floor (* 255 (kiln-c:c-ref-cgfloat out i)))))))
                      (logior (ash (byte-at 0) 16) (ash (byte-at 1) 8) (byte-at 2))))
          (kiln-c:c-free out)))))

(defui "ui_haptic" (style)
  (unless (%tv-p)                                                         ; a TV has none
    (let ((g (%new "UIImpactFeedbackGenerator" "initWithStyle:" (case style (0 0) (1 1) (t 2)))))   ; light medium heavy
      (main g "impactOccurred" :void)
      (kiln-c:objc-release g)))
  0)

(defui "ui_announce" (p n)
  (with-objects ((s (%string (%text p n))))
    (kiln-c:c-call-main "UIAccessibilityPostNotification" :void              ; the notification a uint32_t
                        (ldb (byte 32 0) (kiln-c:c-ref-ptr (kiln-c:c-symbol "UIAccessibilityAnnouncementNotification"))) s))
  0)

(defui "ui_set_accessibility" (h p n)
  (let ((v (%swift-view h)))
    (unless (or (null v) (zerop v))
      (with-objects ((s (%string (%text p n)))) (main v "setAccessibilityLabel:" :void s)))
    0))

(defun %root-bounds ()
  (let ((root (kiln-c:ui-root-view)))
    (if (zerop root) (values 0d0 0d0 0d0 0d0) (main root "bounds" :doubles))))

(defui "ui_screen_width" () (multiple-value-bind (x y w) (%root-bounds) (declare (ignore x y)) (floor w)))
(defui "ui_screen_height" () (multiple-value-bind (x y w h) (%root-bounds) (declare (ignore x y w)) (floor h)))
(defui "ui_safe_area_top" ()
  (let ((root (kiln-c:ui-root-view)))
    (if (zerop root) 0 (floor (main root "safeAreaInsets" :doubles)))))   ; UIEdgeInsets: top first

(defui "ui_attributed_label_new" (p n x y w h)
  (let ((v (%new "UILabel" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (with-objects ((s (%string (%text p n)))
                   (teal (main (kiln-c:objc-class "UIColor") "systemTealColor" :retained))
                   (one (main (kiln-c:objc-class "NSNumber") "numberWithInteger:" :retained 1))   ; underlined, single
                   (attrs (main (kiln-c:objc-class "NSMutableDictionary") "dictionary" :retained)))
      (main attrs "setObject:forKey:" :void one (kiln-c:c-variable "NSUnderlineStyleAttributeName"))
      (main attrs "setObject:forKey:" :void teal (kiln-c:c-variable "NSForegroundColorAttributeName"))
      (with-objects ((styled (%new "NSMutableAttributedString" "initWithString:" s)))
        (main styled "addAttributes:range:" :void attrs 0 (main s "length" :u64))   ; an NSRange: two words
        (main v "setAttributedText:" :void styled)))
    (main v "setNumberOfLines:" :void 0)
    (%adopt v :label)))

(defui "ui_dynamic_label_new" (p n x y w h)
  (let ((v (%new "UILabel" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (with-objects ((s (%string (%text p n))) (white (%white))
                   (font (main (kiln-c:objc-class "UIFont") "preferredFontForTextStyle:" :retained
                               (kiln-c:c-variable "UIFontTextStyleTitle1"))))
      (main v "setText:" :void s)
      (main v "setFont:" :void font)
      (main v "setTextColor:" :void white))
    (main v "setAdjustsFontForContentSizeCategory:" :void 1)
    (%adopt v :label)))

(defui "ui_unavailable_new" (p n x y w h)
  (with-objects ((config (main (kiln-c:objc-class "UIContentUnavailableConfiguration") "emptyConfiguration" :retained))
                 (s (%string (%text p n))) (more (%string "Nothing here yet."))
                 (tray (with-objects ((name (%string "tray")))
                         (main (kiln-c:objc-class "UIImage") "systemImageNamed:" :retained name))))
    (main config "setImage:" :void tray)
    (main config "setText:" :void s)
    (main config "setSecondaryText:" :void more)
    (let ((v (%new "UIContentUnavailableView" "initWithConfiguration:" config)))
      (%frame v x y w h)
      (%dark v)
      (%adopt v :unavailable))))

(defui "ui_shape_new" (kind x y w h rgb)
  (let ((v (%new "UIView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)))
        (shape (main (kiln-c:objc-class "CAShapeLayer") "layer" :retained))
        (path (if (zerop kind)
                  (main (kiln-c:objc-class "UIBezierPath") "bezierPathWithOvalInRect:" :retained
                        0d0 0d0 (float w 1d0) (float h 1d0))
                  (main (kiln-c:objc-class "UIBezierPath") "bezierPathWithRoundedRect:cornerRadius:" :retained
                        0d0 0d0 (float w 1d0) (float h 1d0) 16d0))))
    (with-objects ((fill (%color rgb)) (clear (main (kiln-c:objc-class "UIColor") "clearColor" :retained)))
      (main v "setBackgroundColor:" :void clear)
      (main shape "setPath:" :void (main path "CGPath" :pointer))
      (main shape "setFillColor:" :void (main fill "CGColor" :pointer)))
    (main (main v "layer" :pointer) "addSublayer:" :void shape)
    (kiln-c:objc-release path) (kiln-c:objc-release shape)
    (%adopt v :shape)))

(defui "ui_color_well_new" (rgb x y w h)
  (if (%tv-p)
      0
      (let ((v (%new "UIColorWell" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
        (with-objects ((c (%color rgb))) (main v "setSelectedColor:" :void c))
        (%on v "color:" +value-changed+)
        (%adopt v :color-well))))

;;; A menu button's choices: UIActions whose handler is one block for all menus, recording the action chosen.
(defvar *menu-actions* (make-hash-table :test 'equal)
  "a menu's UIAction, by its identifier (\"modus.N\": a menu copies its children, so not the object): (event handle . index)")
(defvar *menu-next* (make-array 1 :initial-element 0))
(defvar *menu-block* (make-array 1 :initial-element 0))
(defvar *menu-reader* (kiln-c:make-ring-reader))

(defun %menu-block ()
  (when (zerop (svref *menu-block* 0))
    (setf (svref *menu-block* 0) (kiln-c:c-block 64))
    (%target))
  (svref *menu-block* 0))

(defun %poll-menus ()
  (unless (zerop (svref *menu-block* 0))
    (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring (svref *menu-block* 0)) *menu-reader*))
      (let* ((id (kiln-c:objc-send (second call) "identifier" :pointer))
             (where (and (plusp id) (gethash (kiln-c:c-string (kiln-c:objc-send id "UTF8String" :pointer)) *menu-actions*))))
        (cond ((functionp (first where)) (funcall (first where)))           ; a step of ours, not an event
              (where (kiln-swift::%deliver (first where) (second where) (cddr where))))))))

(defun %action (title event owner index)
  "A UIAction (retained) titled TITLE: choosing it is an (EVENT OWNER INDEX) event (INDEX NIL: (EVENT OWNER)); or,
   EVENT a function, calls it."
  (let ((id (format nil "modus.~d" (incf (svref *menu-next* 0)))))
    (setf (gethash id *menu-actions*) (list* event owner index))
    (with-objects ((s (%string title)) (ids (%string id)))
      (main (kiln-c:objc-class "UIAction") "actionWithTitle:image:identifier:handler:" :retained s 0 ids (%menu-block)))))

(defun %menu (titles owner &optional (event :menu))
  "A UIMenu (retained) of TITLES, a choice an (EVENT OWNER index) event."
  (let ((children (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
    (loop for title in titles for i from 0
          do (let ((id (format nil "modus.~d" (incf (svref *menu-next* 0)))))
               (with-objects ((s (%string title)) (ids (%string id)))
               (let ((a (main (kiln-c:objc-class "UIAction") "actionWithTitle:image:identifier:handler:" :retained
                              s 0 ids (%menu-block))))
                 (setf (gethash id *menu-actions*) (list* event owner i))
                 (main children "addObject:" :void a)
                 (kiln-c:objc-release a)))))
    (with-objects ((empty (%string "")))
      (prog1 (main (kiln-c:objc-class "UIMenu") "menuWithTitle:children:" :retained empty children)
        (kiln-c:objc-release children)))))

(defui "ui_menu_button_new" (p n x y w h)
  (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
         (v (main (kiln-c:objc-class "UIButton") "buttonWithType:" :retained 1)))
    (%frame v x y w h)
    (with-objects ((s (%string "options"))) (main v "setTitle:forState:" :void s 0))
    (main v "setShowsMenuAsPrimaryAction:" :void 1)
    (let ((handle (%adopt v :menu-button)))
      (with-objects ((menu (%menu titles handle))) (main v "setMenu:" :void menu))
      handle)))

;;; Batch 5: menus on a view, animations, motion.

(defvar *view-sources* (make-hash-table) "a view's menu source, kept with what it answers")

(defun %menu-source (h answers)
  "A source object for the view H (kept: an interaction's delegate is weak), with room for ANSWERS answers."
  (let ((o (kiln-c:objc-recorder (%source-class) 4 :answers answers)))
    (push o (gethash h *view-sources*))
    o))

(defui "ui_context_menu_on" (h p n)
  (let ((v (%swift-view h)))
    (if (or (null v) (zerop v))
        0
        (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
               (menu (%menu titles h :context))
               (o (%menu-source h 1))
               (config (main (kiln-c:objc-class "UIContextMenuConfiguration")
                             "configurationWithIdentifier:previewProvider:actionProvider:" :retained
                             0 0 (kiln-c:c-constant-block menu))))           ; the menu, each time it is asked
          (push menu (gethash h *view-sources*)) (push config (gethash h *view-sources*))
          (kiln-c:objc-recorder-answer o "contextMenuInteraction:configurationForMenuAtLocation:" config)
          (main v "setUserInteractionEnabled:" :void 1)
          (with-objects ((i (%new "UIContextMenuInteraction" "initWithDelegate:" o)))
            (main v "addInteraction:" :void i))
          1))))

(defui "ui_edit_menu_on" (h p n)
  (let ((v (%swift-view h)))
    (if (or (null v) (zerop v) (%tv-p))
        0
        (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
               (menu (%menu titles h :edit))
               (o (%menu-source h 1))
               (interaction (%new "UIEditMenuInteraction" "initWithDelegate:" o)))
          (push menu (gethash h *view-sources*)) (push interaction (gethash h *view-sources*))
          (kiln-c:objc-recorder-answer o "editMenuInteraction:menuForConfiguration:suggestedActions:" menu)
          (main v "addInteraction:" :void interaction)
          ;; a long press presents it, where the finger is (%GESTURE, :edit-menu)
          (let ((r (%recognize h :edit-menu "UILongPressGestureRecognizer" '() interaction v)))
            (unless (eql r 0) (kiln-c:objc-release r)))
          1))))

(defun %number (x) (main (kiln-c:objc-class "NSNumber") "numberWithDouble:" :retained (float x 1d0)))

(defui "ui_fade_to" (h percent ms)
  (let ((v (%swift-view h)))
    (if (or (null v) (zerop v))
        0
        (let ((to (/ (min percent 100) 100d0))
              (anim (main (kiln-c:objc-class "CABasicAnimation") "animationWithKeyPath:" :retained
                          (kiln-c:objc-string "opacity"))))
          (with-objects ((from (%number (main v "alpha" :double))) (target (%number to))
                         (key (%string "modusHandle")) (handle (main (kiln-c:objc-class "NSNumber") "numberWithInteger:" :retained h))
                         (name (%string "modus-fade")))
            (main anim "setFromValue:" :void from)
            (main anim "setToValue:" :void target)
            (main anim "setDuration:" :void (/ ms 1000d0))
            (main anim "setValue:forKey:" :void handle key)                  ; kept through CA's copy
            (main anim "setDelegate:" :void (%target))                      ; animationDidStop:finished: -> :fade
            (main v "setAlpha:" :void to)                                    ; the value it ends at
            (main (main v "layer" :pointer) "addAnimation:forKey:" :void anim name))
          (kiln-c:objc-release anim)
          0))))

(defui "ui_animate_to" (h x y w hh ms)
  (let ((v (%swift-view h)))
    (if (or (null v) (zerop v))
        0
        (let ((layer (main v "layer" :pointer)))
          (multiple-value-bind (cx cy) (main layer "position" :doubles)
            (multiple-value-bind (bx by bw bh) (main layer "bounds" :doubles)
              (%frame v x y w hh)                                            ; where it ends; then from where it was
              (flet ((from (path value)
                       (let ((anim (main (kiln-c:objc-class "CABasicAnimation") "animationWithKeyPath:" :retained
                                         (kiln-c:objc-string path))))
                         (main anim "setFromValue:" :void value)
                         (main anim "setDuration:" :void (/ ms 1000d0))
                         (main layer "addAnimation:forKey:" :void anim (kiln-c:objc-string (format nil "modus-~a" path)))
                         (kiln-c:objc-release anim))))
                (with-objects ((p (main (kiln-c:objc-class "NSValue") "valueWithCGPoint:" :retained cx cy))
                               (b (main (kiln-c:objc-class "NSValue") "valueWithCGRect:" :retained bx by bw bh)))
                  (from "position" p)
                  (from "bounds" b)))))
          0))))

(defui "ui_parallax_on" (h amount)
  (let ((v (%swift-view h)))
    (if (or (null v) (zerop v))
        0
        (progn
          (loop for (path type) in '(("center.x" 0) ("center.y" 1))           ; tilt along horizontal, vertical
                do (with-objects ((k (%string path)) (lo (main (kiln-c:objc-class "NSNumber") "numberWithInteger:" :retained (- amount)))
                                  (hi (main (kiln-c:objc-class "NSNumber") "numberWithInteger:" :retained amount)))
                     (with-objects ((e (%new "UIInterpolatingMotionEffect" "initWithKeyPath:type:" k type)))
                       (main e "setMinimumRelativeValue:" :void lo)
                       (main e "setMaximumRelativeValue:" :void hi)
                       (main v "addMotionEffect:" :void e))))
          1))))

(defvar *animators* (make-hash-table) "a view's UIDynamicAnimator, kept while it runs")

(defui "ui_gravity_drop" (h)
  (let* ((v (%swift-view h)) (container (if (or (null v) (zerop v)) 0 (main v "superview" :pointer))))
    (if (zerop container)
        0
        (let ((animator (%new "UIDynamicAnimator" "initWithReferenceView:" container)))
          (with-objects ((items (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained v)))
            (with-objects ((g (%new "UIGravityBehavior" "initWithItems:" items))
                           (c (%new "UICollisionBehavior" "initWithItems:" items)))
              (main c "setTranslatesReferenceBoundsIntoBoundary:" :void 1)
              (main animator "addBehavior:" :void g)
              (main animator "addBehavior:" :void c)))
          (let ((old (gethash h *animators*))) (when old (kiln-c:objc-release old)))
          (setf (gethash h *animators*) animator)
          1))))

;;; Batch 6: zoom, paging, drawn images, the keyboard, the calendar, and the rest.

(defun %source-for (h answers &optional (class (%source-class)))
  "A source object (of CLASS) for the handle H, read each frame by %POLL-SOURCES (its recorded calls under H)."
  (let ((o (kiln-c:objc-recorder class 16 :answers answers)))
    (%target)
    (push (list o (kiln-c:make-ring-reader) h) (svref *sources* 0))
    o))

(defvar *zoom-contents* (make-hash-table) "a zoom scroll view's handle: its content's handle")

(defui "ui_zoom_scroll_new" (x y w h)
  (let ((v (%scroller x y w h))
        (content (%new "UIView" "initWithFrame:" 0d0 0d0 (float w 1d0) (float h 1d0))))
    (main v "setAlwaysBounceVertical:" :void 0)
    (with-objects ((gray (%gray 0.2))) (main content "setBackgroundColor:" :void gray))
    (main v "addSubview:" :void content)
    (main v "setContentSize:" :void (float w 1d0) (float h 1d0))
    (main v "setMinimumZoomScale:" :void 1d0)
    (main v "setMaximumZoomScale:" :void 4d0)
    (let* ((handle (%adopt v :zoom)) (o (%source-for handle 1)))
      (kiln-c:objc-recorder-answer o "viewForZoomingInScrollView:" content)
      (main v "setDelegate:" :void o)
      (setf (gethash handle *zoom-contents*) (%register content :view))
      handle)))

(defui "ui_zoom_content" (h)
  (or (gethash h *zoom-contents*) (%swift "ui_zoom_content" h)))

(defui "ui_paging_new" (pages x y w h)
  (let ((v (%new "UIScrollView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (main v "setPagingEnabled:" :void 1)
    (main v "setShowsHorizontalScrollIndicator:" :void 0)
    (main v "setContentSize:" :void (float (* w pages) 1d0) (float h 1d0))
    (let* ((handle (%adopt v :paging)) (o (%source-for handle 0)))
      (main v "setDelegate:" :void o)                                    ; scrollViewDidEndDecelerating: -> :page
      handle)))

(defun %shape-image (kind rgb size)
  "A UIImage (retained) of a shape SIZE points square: an oval (KIND 0) or a rounded square -- drawn on this thread,
   in an image context of its own (UIKit's drawing is safe off the main thread)."
  (let ((s (float size 1d0)))
    (kiln-c:c-call "UIGraphicsBeginImageContextWithOptions" :void                ; size, not opaque, the screen's scale
                   (kiln-c:cgfloat s) (kiln-c:cgfloat s) 0 (kiln-c:cgfloat 0))
    (unwind-protect
         (with-objects ((fill (%color rgb))
                        (path (if (zerop kind)
                                  (kiln-c:objc-send (kiln-c:objc-class "UIBezierPath") "bezierPathWithOvalInRect:" :retained 0d0 0d0 s s)
                                  (kiln-c:objc-send (kiln-c:objc-class "UIBezierPath") "bezierPathWithRoundedRect:cornerRadius:"
                                                    :retained 0d0 0d0 s s (/ s 4)))))
           (kiln-c:objc-send fill "setFill" :void)
           (kiln-c:objc-send path "fill" :void)
           (kiln-c:objc-retain (kiln-c:c-call "UIGraphicsGetImageFromCurrentImageContext" :pointer)))
      (kiln-c:c-call "UIGraphicsEndImageContext" :void))))

(defun %image-view (image x y size)
  (let ((v (%new "UIImageView" "initWithImage:" image)))
    (%frame v x y size size)
    (%adopt v :image)))

(defui "ui_drawn_image_new" (kind rgb size x y)
  (with-objects ((image (%shape-image kind rgb size))) (%image-view image x y size)))

(defui "ui_file_image_new" (kind rgb size x y)
  ;; the shape saved as a PNG in the app's temporary folder, then shown from the file
  (let ((path (format nil "~astorybook-shape.png"
                      (kiln-c:c-string (kiln-c:objc-send (kiln-c:c-call "NSTemporaryDirectory" :pointer) "UTF8String" :pointer)))))
    (with-objects ((image (%shape-image kind rgb size)) (file (%string path)))
      (let ((png (kiln-c:c-call "UIImagePNGRepresentation" :pointer image)))
        (unless (zerop png) (kiln-c:objc-send png "writeToFile:atomically:" :bool file 1)))
      (with-objects ((loaded (kiln-c:objc-send (kiln-c:objc-class "UIImage") "imageWithContentsOfFile:" :retained file)))
        (%image-view loaded x y size)))))

(defui "ui_resign" ()
  (let ((root (kiln-c:ui-root-view)))
    (unless (zerop root) (main root "endEditing:" :bool 1))
    (main (main (kiln-c:objc-class "UIApplication") "sharedApplication" :pointer)
          "sendAction:to:from:forEvent:" :bool (kiln-c:objc-sel "resignFirstResponder") 0 0 0)
    0))

(defui "ui_pixelate" (h k)
  (let ((v (%swift-view h)))
    (if (or (null v) (zerop v))
        0
        (let ((layer (main v "layer" :pointer)) (nearest (kiln-c:c-variable "kCAFilterNearest")))
          (main layer "setShouldRasterize:" :void 1)
          (main layer "setRasterizationScale:" :void (/ 10d0 (max k 10)))
          (main layer "setMagnificationFilter:" :void nearest)
          (main layer "setMinificationFilter:" :void nearest)
          1))))

(defui "app_quit" () (kiln-c:c-call "exit" :void 0))

;;; The keyboard: a view lifted clear of it as it comes up, back as it goes -- the notifications to a source object
;;; of the view's own, its frame then moved (as UI-ANIMATE-TO moves one, in a quarter second).

(defvar *keyboard-originals* (make-hash-table) "a view's frame before the keyboard lifted it")

(defun %keyboard (h note showing)
  (let ((v (%swift-view h)))
    (unless (or (null v) (zerop v))
      (if showing
          (let* ((info (kiln-c:objc-send note "userInfo" :pointer))
                 (value (if (zerop info) 0 (kiln-c:objc-send info "objectForKey:" :pointer
                                                             (kiln-c:c-variable "UIKeyboardFrameEndUserInfoKey"))))
                 (top (if (zerop value) 1d6 (second (multiple-value-list (kiln-c:objc-send value "CGRectValue" :doubles)))))
                 (original (or (gethash h *keyboard-originals*)
                               (setf (gethash h *keyboard-originals*) (multiple-value-list (main v "frame" :doubles))))))
            (destructuring-bind (x y w hh) original
              (let ((lift (max 0d0 (- (+ y hh) top -16))))
                (funcall (gethash "ui_animate_to" *calls*) h (round x) (round (- y lift)) (round w) (round hh) 250))))
          (let ((original (gethash h *keyboard-originals*)))
            (when original
              (destructuring-bind (x y w hh) original
                (funcall (gethash "ui_animate_to" *calls*) h (round x) (round y) (round w) (round hh) 250))
              (remhash h *keyboard-originals*)))))))

(defui "ui_keyboard_avoid_on" (h)
  (let ((v (%swift-view h)))
    (if (or (null v) (zerop v))
        0
        (let ((o (%source-for h 0))
              (center (kiln-c:objc-send (kiln-c:objc-class "NSNotificationCenter") "defaultCenter" :pointer)))
          (push o (gethash h *view-sources*))
          (main center "addObserver:selector:name:object:" :void o (kiln-c:objc-sel "keyboardShow:")
                (kiln-c:c-variable "UIKeyboardWillShowNotification") 0)
          (main center "addObserver:selector:name:object:" :void o (kiln-c:objc-sel "keyboardHide:")
                (kiln-c:c-variable "UIKeyboardWillHideNotification") 0)
          1))))

(defui "ui_keyboard_post" (height)
  (multiple-value-bind (rx ry width screen) (%root-bounds)
    (declare (ignore rx ry))
    (when (zerop width) (setf width 402d0 screen 874d0))
    (with-objects ((frame (main (kiln-c:objc-class "NSValue") "valueWithCGRect:" :retained
                                0d0 (- screen height) width (float height 1d0)))
                   (duration (%number 0.25))
                   (info (main (kiln-c:objc-class "NSMutableDictionary") "dictionary" :retained)))
      (main info "setObject:forKey:" :void frame (kiln-c:c-variable "UIKeyboardFrameEndUserInfoKey"))
      (main info "setObject:forKey:" :void duration (kiln-c:c-variable "UIKeyboardAnimationDurationUserInfoKey"))
      (main (kiln-c:objc-send (kiln-c:objc-class "NSNotificationCenter") "defaultCenter" :pointer)
            "postNotificationName:object:userInfo:" :void
            (kiln-c:c-variable (if (plusp height) "UIKeyboardWillShowNotification" "UIKeyboardWillHideNotification"))
            0 info))
    1))

(defui "ui_calendar_new" (seconds x y w h)
  (if (%tv-p)
      0
      (let ((v (%new "UICalendarView" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
        (%dark v)
        (with-objects ((date (main (kiln-c:objc-class "NSDate") "dateWithTimeIntervalSince1970:" :retained (float seconds 1d0))))
          (let ((parts (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSCalendar") "currentCalendar" :pointer)
                                         "components:fromDate:" :retained 28 date)))   ; year, month, day
            (main v "setVisibleDateComponents:" :void parts)
            (kiln-c:objc-release parts)))
        (let* ((handle (%adopt v :calendar)) (o (%source-for handle 0)))
          (push o (gethash handle *view-sources*))
          (with-objects ((selection (%new "UICalendarSelectionSingleDate" "initWithDelegate:" o)))
            (main v "setSelectionBehavior:" :void selection))                ; dateSelection:didSelectDate: -> :date
          handle))))

;;; Batch 7: view controllers.  A controller's handle is its view's (registered, as a view: UI-ADD puts things in
;;; it), and *CONTROLLERS* holds the controller (retained) by it -- a navigation, tab or page controller's own handle
;;; is minted, its pages' views registered each.

(defvar *controllers* (make-hash-table) "a controller's handle: the UIViewController (retained)")
(defvar *contents* (make-hash-table) "a navigation, tab or page controller's handle: its pages' view handles")
(defvar *pages* (make-hash-table) "a page view controller's handle: its pages' controllers, in order")

(defun %root-controller ()
  "The window's root controller -- found by the desk's view, or, once an app has made a navigation controller the
   window's root (darwin-nav.lisp), by the window's scene."
  (let* ((root (kiln-c:ui-root-view))
         (window (if (zerop root) 0 (main root "window" :pointer))))
    (when (and (zerop window) (fboundp '%key-window)) (setf window (funcall '%key-window)))
    (if (zerop window) 0 (main window "rootViewController" :pointer))))

(defun %page-controller ()
  "A plain controller (retained), its view the storybook's panel gray: (values controller view-handle)."
  (let ((vc (%new "UIViewController")))
    (with-objects ((gray (%gray 0.12))) (main (main vc "view" :pointer) "setBackgroundColor:" :void gray))
    (when (%watch-p) (main vc "setEdgesForExtendedLayout:" :void 0))   ; a watch's page starts below its bar
    (values vc (%register (kiln-c:objc-retain (main vc "view" :pointer)) :view))))

(defun %white-titles (bar)
  (with-objects ((white (%white)) (attrs (main (kiln-c:objc-class "NSMutableDictionary") "dictionary" :retained)))
    (main attrs "setObject:forKey:" :void white (kiln-c:c-variable "NSForegroundColorAttributeName"))
    (main bar "setBarStyle:" :void 1)                                        ; black
    (main bar "setTintColor:" :void white)
    (main bar "setTitleTextAttributes:" :void attrs)))

(defun %presenter ()
  "The controller to present from: the root's, or the one it presents, and so on up -- not one going away."
  (let ((top (%root-controller)))
    (loop until (zerop top)
          do (let ((next (main top "presentedViewController" :pointer)))
               (if (or (zerop next) (main next "isBeingDismissed" :bool)) (return) (setf top next))))
    top))

(defun %present (vc)
  (let ((host (%presenter)))
    (if (zerop host) 0 (progn (main host "presentViewController:animated:completion:" :void vc 1 0) 1))))

(defui "ui_modal_new" ()
  (multiple-value-bind (vc h) (%page-controller)
    (setf (gethash h *controllers*) vc)
    h))

(defui "ui_modal_present" (h large)
  (let ((vc (gethash h *controllers*)))
    (if (not vc)
        (%swift "ui_modal_present" h large)
        (if (%watch-p)
            ;; A WATCH'S: the whole screen, as SwiftUI's sheets there are, with their Close at the top left -- a tap
            ;; closes it and says so (:dismiss), as a swipe down does a phone's sheet
            (let ((close (%new "UIButton" "initWithFrame:" 4d0 26d0 64d0 28d0)))
              (main vc "setModalPresentationStyle:" :void 0)                ; full screen
              (with-objects ((title (%string "Close"))) (main close "setTitle:forState:" :void title 0))
              (%on close "watchClose:" +touch-up-inside+)
              (setf (gethash close *handles*) h)
              (prog1 (%present vc)
                ;; a navigation controller has its Close in its bar already (ui_nav_controller_new)
                (unless (kiln-c:objc-send vc "isKindOfClass:" :bool (kiln-c:objc-class "UINavigationController"))
                  (main (main vc "view" :pointer) "addSubview:" :void close))
                (kiln-c:objc-release close)))
        (progn
          (main vc "setModalPresentationStyle:" :void 1)                    ; page sheet
          (let ((sheet (main vc "sheetPresentationController" :pointer)))
            (unless (zerop sheet)
              (with-objects ((detent (main (kiln-c:objc-class "UISheetPresentationControllerDetent")
                                           (if (zerop large) "mediumDetent" "largeDetent") :retained)))
                (with-objects ((detents (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained detent)))
                  (main sheet "setDetents:" :void detents)))))
          (prog1 (%present vc)
            (let ((pc (main vc "presentationController" :pointer)))
              (unless (zerop pc) (main pc "setDelegate:" :void (%source-for h 0))))))))))   ; a swipe down: :dismiss

(defui "ui_modal_dismiss" (h)
  (let ((vc (gethash h *controllers*)))
    (if (not vc)
        (%swift "ui_modal_dismiss" h)
        (progn (main vc "dismissViewControllerAnimated:completion:" :void 1 0) 0))))

(defui "ui_nav_bar_new" (x y w h)
  (let ((v (%new "UINavigationBar" "initWithFrame:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0))))
    (%white-titles v)
    (let ((handle (%adopt v :nav-bar)))
      (main v "setDelegate:" :void (%source-for handle 0))                  ; navigationBar:didPopItem: -> :pop
      handle)))

(defui "ui_nav_push" (h tp tn rp rn)
  (if (not (eq (%kind h) :nav-bar))
      (%swift "ui_nav_push" h tp tn rp rn)
      (let ((right (%text rp rn)))
        (with-objects ((title (%string (%text tp tn))))
          (with-objects ((item (%new "UINavigationItem" "initWithTitle:" title)))
            (when (plusp (length right))
              (with-objects ((action (%action right :navtap h nil)))
                (with-objects ((button (%new "UIBarButtonItem" "initWithPrimaryAction:" action)))
                  (main item "setRightBarButtonItem:" :void button))))
            (main (%view h) "pushNavigationItem:animated:" :void item 0)))
        0)))

(defui "ui_nav_pop" (h)
  (if (not (eq (%kind h) :nav-bar))
      (%swift "ui_nav_pop" h)
      (progn (main (%view h) "popNavigationItemAnimated:" :pointer 0) 0)))

(defui "ui_nav_controller_new" ()
  (multiple-value-bind (root content) (%page-controller)
    (with-objects ((start (%string "start"))) (main root "setTitle:" :void start))
    (let ((nav (%new "UINavigationController" "initWithRootViewController:" root)) (h (%mint)))
      (kiln-c:objc-release root)                                              ; the navigation controller keeps it
      (%white-titles (main nav "navigationBar" :pointer))
      (setf (gethash h *controllers*) nav (gethash h *contents*) (list content))
      (when (%watch-p)
        ;; a watch's: Close in the bar (ui_modal_present's), and Back the way back, as SwiftUI's stack has them
        (let ((item (main (main nav "topViewController" :pointer) "navigationItem" :pointer)))
          (with-objects ((back (%string "Back")) (close (%string "Close")))
            (main item "setBackButtonTitle:" :void back)
            (let ((button (%new "UIBarButtonItem" "initWithTitle:style:target:action:" close 0 (%target)
                                (kiln-c:objc-sel "watchClose:"))))
              (main item "setLeftBarButtonItem:" :void button)
              (setf (gethash button *handles*) h)
              (kiln-c:objc-release button)))))
      h)))

(defui "ui_nav_root" (h) (or (first (gethash h *contents*)) (%swift "ui_nav_root" h)))

(defui "ui_nav_push_view" (h p n)
  (let ((nav (gethash h *controllers*)))
    (if (not (and nav (gethash h *contents*)))
        (%swift "ui_nav_push_view" h p n)
        (multiple-value-bind (vc content) (%page-controller)
          (with-objects ((title (%string (%text p n))) (back (%string "back")))
            (main vc "setTitle:" :void title)
            (main (main vc "navigationItem" :pointer) "setBackButtonTitle:" :void back))
          (when (%watch-p)
            ;; a watch's application (PUICApplication) styles its bars' buttons as PepperUICore's, which have no back
            ;; button ("a visual style that does not support back buttons": an assertion, the app ended) -- so the
            ;; system's is hidden, and a plain Back pops the page (%POLL's watchBack:)
            (let ((item (main vc "navigationItem" :pointer)))
              (main item "setHidesBackButton:" :void 1)
              (with-objects ((label (%string "Back")))
                (let ((button (%new "UIBarButtonItem" "initWithTitle:style:target:action:" label 0 (%target)
                                    (kiln-c:objc-sel "watchBack:"))))
                  (main item "setLeftBarButtonItem:" :void button)
                  (setf (gethash button *handles*) h)
                  (kiln-c:objc-release button)))))
          (setf (gethash h *contents*) (append (gethash h *contents*) (list content)))
          (main nav "pushViewController:animated:" :void vc 0)
          (kiln-c:objc-release vc)
          content))))

;; A WATCH'S TABS are vertical pages, as SwiftUI's TabView there is (.verticalPage): a paging scroll view of one page
;; per tab, read a frame at a time; the page it settles on is the :select event a tab bar's tap would send
(defvar *watch-pages* (make-hash-table)
  "a watch tab view's handle: (scroll-view page-height page count snapping), SNAPPING the frames an animated turn has
   left before the page is looked at again")

(defun %watch-pages-poll ()
  "Each tab view at rest settles on a page: the next (or the one before) once a drag has gone a quarter of a page that
   way -- UIKit's paging wants half, and SwiftUI's vertical pages turn sooner -- and a new page is a :select."
  (maphash (lambda (h c)
             (destructuring-bind (scroll height last count snapping) c
               (if (null (gethash h *controllers*))
                   (remhash h *watch-pages*)
                   (unless (or (main scroll "isDragging" :bool) (main scroll "isDecelerating" :bool)
                               ;; a turn animating: its offset is on its way, read mid-way it looks like a drag back
                               (and (plusp snapping)
                                    (multiple-value-bind (ox oy) (main scroll "contentOffset" :doubles)
                                      (declare (ignore ox))
                                      (and (> (abs (- oy (* last height))) 0.5d0) (setf (fifth c) (1- snapping))))))
                     (multiple-value-bind (ox oy) (main scroll "contentOffset" :doubles)
                       (declare (ignore ox))
                       (let* ((moved (- oy (* last height)))
                              (page (max 0 (min (1- count)
                                                (cond ((> moved (/ height 4)) (1+ last))
                                                      ((< moved (- (/ height 4))) (1- last))
                                                      (t last))))))
                         (if (> (abs (- oy (* page height))) 0.5d0)
                             (progn (main scroll "setContentOffset:animated:" :void 0d0 (* page height) 1)
                                    (setf (fifth c) 15))                       ; half a second at most
                             (setf (fifth c) 0))                               ; there: a drag is read at once
                         (unless (eql page last)
                           (setf (third c) page)
                           (kiln-swift::%deliver :select h page))))))))
           *watch-pages*)
  nil)

(defun %watch-tabs (titles)
  (multiple-value-bind (bx by bw bh) (%root-bounds)
    (declare (ignore bx by))
    (let* ((vc (%new "UIViewController")) (h (%mint)) (n (max 1 (length titles)))
           (top 56d0) (bh (- bh top))                               ; below the Close (ui_modal_present's)
           (scroll (%new "UIScrollView" "initWithFrame:" 0d0 top bw bh)) (contents '()))
      (with-objects ((gray (%gray 0.12))) (main (main vc "view" :pointer) "setBackgroundColor:" :void gray))
      (main scroll "setShowsVerticalScrollIndicator:" :void 0)             ; pages turned by %WATCH-PAGES-POLL
      (main scroll "setScrollsToTop:" :void 0)                             ; a tap up by the clock is the Close's
      (main scroll "setContentSize:" :void bw (* n bh))
      (main scroll "setAutoresizingMask:" :void 18)
      (dotimes (i n)
        (let ((page (%new "UIView" "initWithFrame:" 0d0 (* i bh) bw bh)))
          (main scroll "addSubview:" :void page)
          (push (%register page :view) contents)))
      (main (main vc "view" :pointer) "addSubview:" :void scroll)
      (setf (gethash h *controllers*) vc (gethash h *contents*) (nreverse contents)
            (gethash h *watch-pages*) (list scroll bh 0 n 0))
      (%start-poller 1 '%watch-pages-poll)
      h)))

(defui "ui_tab_controller_new" (p n)
  (if (%watch-p)
      (%watch-tabs (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
  (let* ((titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
         (tabs (%new "UITabBarController")) (h (%mint))
         (controllers (main (kiln-c:objc-class "NSMutableArray") "array" :retained)) (contents '()))
    (loop for title in titles for i from 0
          do (multiple-value-bind (vc content) (%page-controller)
               (with-objects ((s (%string title)))
                 (with-objects ((item (%new "UITabBarItem" "initWithTitle:image:tag:" s 0 i)))
                   (main vc "setTabBarItem:" :void item)))
               (main controllers "addObject:" :void vc)
               (kiln-c:objc-release vc)
               (push content contents)))
    (main tabs "setViewControllers:" :void controllers)
    (kiln-c:objc-release controllers)
    (setf (gethash h *controllers*) tabs (gethash h *contents*) (nreverse contents))
    (main tabs "setDelegate:" :void (%source-for h 0))                       ; didSelectViewController: -> :select
    h)))

(defui "ui_tab_content" (h i) (or (nth i (gethash h *contents*)) (%swift "ui_tab_content" h i)))

(defui "ui_page_controller_new" (count)
  (let ((pager (%new "UIPageViewController" "initWithTransitionStyle:navigationOrientation:options:" 1 0 0))  ; scroll
        (h (%mint)) (pages '()) (contents '()))
    (dotimes (i count)
      (multiple-value-bind (vc content) (%page-controller) (push vc pages) (push content contents)))
    (setf pages (nreverse pages) contents (nreverse contents))
    (let ((o (%source-for h 2)))
      ;; before and after: each page's neighbour, by the page (kind 3) -- the pages kept here, retained
      (multiple-value-bind (before nb) (kiln-c:c-pairs (loop for (a b) on pages while b collect (cons b a)))
        (kiln-c:objc-recorder-answer o "pageViewController:viewControllerBeforeViewController:" before :key-arg 3 :count nb))
      (multiple-value-bind (after na) (kiln-c:c-pairs (loop for (a b) on pages while b collect (cons a b)))
        (kiln-c:objc-recorder-answer o "pageViewController:viewControllerAfterViewController:" after :key-arg 3 :count na))
      (main pager "setDataSource:" :void o)
      (main pager "setDelegate:" :void o))
    (when pages
      (with-objects ((first (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained (first pages))))
        (main pager "setViewControllers:direction:animated:completion:" :void first 0 0 0)))
    (setf (gethash h *controllers*) pager (gethash h *contents*) contents (gethash h *pages*) pages)
    h))

(defui "ui_page_content" (h i) (or (nth i (gethash h *contents*)) (%swift "ui_page_content" h i)))

(defui "ui_popover_present" (h source)
  (let ((vc (gethash h *controllers*)) (anchor (%swift-view source)))
    (if (not vc)
        (%swift "ui_popover_present" h source)
        (if (or (null anchor) (zerop anchor))
            0
            (progn
              (main vc "setModalPresentationStyle:" :void 7)                    ; popover
              (let ((pop (main vc "popoverPresentationController" :pointer)))
                (unless (zerop pop)
                  (main pop "setSourceView:" :void anchor)
                  (multiple-value-bind (bx by bw bh) (main anchor "bounds" :doubles)
                    (main pop "setSourceRect:" :void bx by bw bh))))
              (%present vc))))))

(defui "ui_split_present" (primary secondary)
  (let ((p (gethash primary *controllers*)) (s (gethash secondary *controllers*)))
    (if (not (and p s))
        (%swift "ui_split_present" primary secondary)
        (let ((split (%new "UISplitViewController" "initWithStyle:" 2)) (h (%mint)))   ; double column
          (main split "setViewController:forColumn:" :void p 0)
          (main split "setViewController:forColumn:" :void s 1)
          (setf (gethash h *controllers*) split)
          (%present split)
          h))))

;;; Batch 8: the system's pickers and share sheet, and a field's own keys.

(defun %center-popover (vc)
  "VC, an action sheet or share sheet: on an iPad a popover, which must be anchored -- the screen's middle."
  (let* ((pop (main vc "popoverPresentationController" :pointer))
         (host (%presenter))
         (root (if (zerop host) (kiln-c:ui-root-view) (main host "view" :pointer))))   ; the desk's, or an app's screen
    (unless (or (zerop pop) (zerop root))
      (multiple-value-bind (bx by bw bh) (main root "bounds" :doubles)
        (main pop "setSourceView:" :void root)
        (main pop "setSourceRect:" :void (+ bx (/ bw 2)) (+ by (/ bh 2)) 1d0 1d0)
        (main pop "setPermittedArrowDirections:" :void 0)))))

(defun %present-new (vc)
  "VC (retained) presented, and let go: what presents it keeps it."
  (prog1 (%present vc) (kiln-c:objc-release vc)))

(defui "ui_document_picker_show" ()
  (with-objects ((type (%string "public.text")))
    (with-objects ((types (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained type)))
      (%present-new (%new "UIDocumentPickerViewController" "initWithDocumentTypes:inMode:" types 1)))))   ; open

(defui "ui_image_picker_show" ()
  (let ((picker (%new "UIImagePickerController")))
    (main picker "setSourceType:" :void
          (if (kiln-c:objc-send (kiln-c:objc-class "UIImagePickerController") "isSourceTypeAvailable:" :bool 0) 0 2))
    (%present-new picker)))                                                     ; the library, else saved photos

(defun %picker (class)
  (let ((picker (%new class)) (h (%mint)))
    (main picker "setDelegate:" :void (%source-for h 0))                       ; weak: the source kept in *SOURCES*
    (%present-new picker)
    h))

(defui "ui_color_picker_show" () (%picker "UIColorPickerViewController"))   ; didSelectColor: -> (:color h rgb)
(defui "ui_font_picker_show" () (%picker "UIFontPickerViewController"))     ; didPickFont: -> (:font h), dismissed

(defvar *shares* (make-array 1 :initial-element nil) "each share sheet's (block reader handle), a cell")

(defun %poll-shares ()
  (dolist (share (svref *shares* 0))
    (destructuring-bind (b reader h) share
      (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring b) reader))  ; (block type completed items error)
        (kiln-swift::%deliver :share h (if (zerop (logand (third call) 1)) 0 1))))))

(defui "ui_share_present" (p n)
  (with-objects ((s (%string (%text p n))))
    (with-objects ((items (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained s)))
      (let ((sheet (%new "UIActivityViewController" "initWithActivityItems:applicationActivities:" items 0))
            (h (%mint)) (b (kiln-c:c-block 4)))
        (push (list b (kiln-c:make-ring-reader) h) (svref *shares* 0))
        (%target)
        (main sheet "setCompletionWithItemsHandler:" :void b)
        (%center-popover sheet)
        (%present-new sheet)
        h))))

(defvar *input-keys* (make-hash-table) "an input view's key: (field . title)")

(defui "ui_input_keys_on" (h p n)
  (if (not (eq (%kind h) :text-field))
      (%swift "ui_input_keys_on" h p n)
      (let* ((field (%view h))
             (titles (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))
             (width (multiple-value-bind (x y w) (%root-bounds) (declare (ignore x y)) (if (plusp w) w 402d0)))
             (input (%new "UIInputView" "initWithFrame:inputViewStyle:" 0d0 0d0 width 60d0 1))   ; keyboard
             (row (%new "UIStackView" "initWithFrame:" 8d0 8d0 (- width 16d0) 44d0)))
        (main row "setAutoresizingMask:" :void 18)                             ; flexible width and height
        (main row "setDistribution:" :void 1)                                  ; fill equally
        (main row "setSpacing:" :void 8d0)
        (dolist (title titles)
          (let ((key (main (kiln-c:objc-class "UIButton") "buttonWithType:" :retained 1)))
            (with-objects ((s (%string title))) (main key "setTitle:forState:" :void s 0))
            (%on key "key:" +touch-up-inside+)
            (setf (gethash key *input-keys*) (cons field title))
            (main row "addArrangedSubview:" :void key)
            (kiln-c:objc-release key)))
        (main input "addSubview:" :void row)
        (kiln-c:objc-release row)
        (main field "setInputView:" :void input)
        (kiln-c:objc-release input)
        (main field "reloadInputViews" :void)
        1)))

;;; A live data source: a table asking Lisp, synchronously, for each cell as it scrolls into view (modus's mailbox,
;;; KILN-C:OBJC-CALLBACK-METHOD) -- a cell dequeued from the table there and then, which no table made ahead can do.
;;; The storybook's "live" story.

(defun %live-class ()
  (let ((existing (kiln-c:objc-class "ModusLiveSource")))
    (if (plusp existing)
        existing
        (let ((cls (kiln-c:c-call "objc_allocateClassPair" :pointer (kiln-c:objc-class "NSObject")
                                  (kiln-c::%octets "ModusLiveSource") 0)))
          (kiln-c:c-call "objc_registerClassPair" :void cls)
          (kiln-c:objc-callback-method cls "tableView:numberOfRowsInSection:" "q@:@q"
                                       (lambda (xs ds) (declare (ignore xs ds)) 40))
          (kiln-c:objc-callback-method cls "tableView:heightForRowAtIndexPath:" "d@:@@"
                                       (lambda (xs ds) (declare (ignore ds))
                                         (if (evenp (kiln-c:objc-send (fourth xs) "indexAtPosition:" :u64 1)) 44d0 60d0)))
          (kiln-c:objc-callback-method
           cls "tableView:cellForRowAtIndexPath:" "@@:@@"
           (lambda (xs ds)
             (declare (ignore ds))
             (let* ((table (third xs)) (ip (fourth xs))
                    (row (kiln-c:objc-send ip "indexAtPosition:" :u64 1))
                    (cell (main table "dequeueReusableCellWithIdentifier:forIndexPath:" :pointer
                                (kiln-c:objc-string "live") ip)))
               (with-objects ((s (%string (format nil "live ~d" (1+ row)))) (white (%white))
                              (clear (main (kiln-c:objc-class "UIColor") "clearColor" :retained)))
                 (let ((label (main cell "textLabel" :pointer)))
                   (main label "setText:" :void s)
                   (main label "setTextColor:" :void white))
                 (main cell "setBackgroundColor:" :void clear))
               cell)))
          cls))))

(defun story-live (x y w h)
  "A list of 40 rows whose cells Lisp makes as the table asks for them: its handle."
  (%live-class)                                                         ; the class first: its source is one
  (let ((v (%new "UITableView" "initWithFrame:style:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0) 0))
        (o (%new "ModusLiveSource")))
    (main v "registerClass:forCellReuseIdentifier:" :void (kiln-c:objc-class "UITableViewCell") (kiln-c:objc-string "live"))
    (with-objects ((clear (main (kiln-c:objc-class "UIColor") "clearColor" :retained)))
      (main v "setBackgroundColor:" :void clear))
    (let ((handle (%adopt v :live)))
      (push o (gethash handle *view-sources*))                         ; kept: a table's source is weak
      (main v "setDataSource:" :void o)
      (main v "setDelegate:" :void o)
      handle)))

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
      (%swift "ui_symbol_button_set" h on)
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
        (:edit-menu (when (and moving (not (fourth g)))
                      (setf (fourth g) t)
                      (multiple-value-bind (px py) (kiln-c:objc-send r "locationInView:" :doubles (kiln-c:objc-send r "view" :pointer))
                        (let ((config (kiln-c:objc-send (kiln-c:objc-class "UIEditMenuConfiguration")
                                                        "configurationWithIdentifier:sourcePoint:" :pointer 0 px py)))
                          (kiln-c:objc-send-main (third g) "presentEditMenuWithConfiguration:" :void config))))
                    (unless moving (setf (fourth g) nil)))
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
    ((not (%mine-p h))                              ; Swift's (a camera's preview): off the screen, and forgotten there
     (let ((v (%swift-view h)))
       (unless (or (null v) (zerop v)) (main v "removeFromSuperview" :void))
       (%swift "ui_forget" h)
       0))
    (t
      (let ((v (%view h)))
        (when v
          (main v "removeFromSuperview" :void)
          (remhash v *handles*) (remhash h *views*)
          (kiln-c:objc-release v))
        0))))

(defui "ui_send_tap" (h)
  (if (%mine-p h) (progn (main (%view h) "sendActionsForControlEvents:" :void +touch-up-inside+) 0)
      (%swift "ui_send_tap" h)))

(defui "ui_label_style" (h size rgb weight align)
  (if (not (and (%mine-p h) (eq (%kind h) :label) (< weight 10)))      ; pixel text (weight 10 up): Swift's still
      (if (%mine-p h) 0 (%swift "ui_label_style" h size rgb weight align))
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
      (%swift "ui_view_border" h width rgb radius)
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
