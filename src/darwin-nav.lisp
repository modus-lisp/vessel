;;;; darwin-nav.lisp -- an app that is an ordinary iPhone app: the navigation controller as the window's root,
;;;; screens pushed onto it, their bars' buttons and menus, a compose bar, the status ring -- ios-native.lisp's
;;;; "app_*" calls made from Lisp, in place of the navigation part of modus's host/ios/swift/Native.swift.  The
;;;; tables are darwin-table.lisp's and the browser darwin-browser.lisp's; the three share the screens and tables
;;;; here.  UIKit asks some things as it goes (a view laid out, a delegate's question): the classes here answer by
;;;; KILN-C:OBJC-DEFINE-CLASS, Lisp called back while the main thread waits.  Events are Native.swift's, queued and
;;;; delivered each frame (%SEND).  Load after darwin-native.lisp.

(in-package :kiln-ui)

#+kiln-c
(progn

;;; ---- what the three files share ----------------------------------------------------------------------------------

(defvar *objects* (make-hash-table) "an instance of a class of ours (its address): its Lisp side")
(defun %obj (self) (gethash self *objects*))

(defvar *screens* (make-hash-table) "a screen's handle: its UIViewController (retained)")
(defvar *screen-handles* (make-hash-table) "a screen's controller (address): its handle")
(defvar *navs* (make-hash-table) "a navigation controller's handle: its NNAV")
(defvar *bar-buttons* (make-hash-table) "a bar button's handle: its UIBarButtonItem (retained)")

(defun %cls (name) (kiln-c:objc-class name))
(defun %ui-color (name) "UIColor's NAME (\"labelColor\"), retained." (main (%cls "UIColor") name :retained))
(defun %style-font (style)
  "The preferred font of the text style STYLE (\"UIFontTextStyleBody\"), retained."
  (main (%cls "UIFont") "preferredFontForTextStyle:" :retained (kiln-c:c-variable style)))
(defun %symbol-image (name &optional (config 0))
  "The SF Symbol NAME, retained (0 if there is none)."
  (with-objects ((s (%string name)))
    (if (zerop config)
        (main (%cls "UIImage") "systemImageNamed:" :retained s)
        (main (%cls "UIImage") "systemImageNamed:withConfiguration:" :retained s config))))
(defun %nsarray (objects)
  "An NSArray (retained) of OBJECTS."
  (let ((a (main (%cls "NSMutableArray") "array" :retained)))
    (dolist (o objects) (unless (zerop o) (main a "addObject:" :void o)))
    a))
(defun %items (object selector)
  "OBJECT's array SELECTOR's objects, a list: the array held while it is read -- a getter's array is often a copy,
   autoreleased, which the main queue lets go between one call and the next."
  (with-objects ((a (main object selector :retained))) (%array-items a)))

(defun %text-of (object selector)
  "OBJECT's string SELECTOR, as Lisp text (\"\" for nil): held while it is read."
  (with-objects ((s (main object selector :retained))) (%ns-text s)))

(defun %array-items (array)
  "ARRAY's objects, a list (their addresses: whatever holds the array holds them)."
  (if (zerop array) '() (loop for i below (main array "count" :u64) collect (main array "objectAtIndex:" :pointer i))))
(defun %bounds (v) (main v "bounds" :doubles))
(defun %frame-of (v) (main v "frame" :doubles))
(defun %set-text (v text &optional (selector "setText:"))
  (if text (with-objects ((s (%string text))) (main v selector :void s)) (main v selector :void 0)))
(defun %ns-text (ns) (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))
(defun %tamic (v) (main v "setTranslatesAutoresizingMaskIntoConstraints:" :void 0))

;; a term's plist, read: (:TITLE "x" :ON t) by key name
(defun %pget (term key)
  (loop for (k v) on (if (listp term) term '()) by #'cddr
        when (and (symbolp k) (string= (symbol-name k) key)) return v))
(defun %flag (v) (and v (not (eql v 0))))
(defun %str (v) (and (stringp v) v))
(defun %int (v) (and (integerp v) v))

(defvar *dark-gray* (make-array 1 :initial-element 0))
(defun %term-color (v)
  "A colour term (retained, or 0): an RGB integer, or :LABEL :SECONDARY :TERTIARY :GRAY :DARKGRAY, which follow light
   and dark mode."
  (cond ((integerp v) (%color v))
        ((and v (symbolp v))
         (let ((name (symbol-name v)))
           (cond ((string= name "LABEL") (%ui-color "labelColor"))
                 ((string= name "SECONDARY") (%ui-color "secondaryLabelColor"))
                 ((string= name "TERTIARY") (%ui-color "tertiaryLabelColor"))
                 ((string= name "GRAY") (%ui-color "systemGrayColor"))
                 ((string= name "DARKGRAY")                    ; darkGray, or systemGray2 in the dark
                  (when (zerop (svref *dark-gray* 0))
                    (setf (svref *dark-gray* 0)
                          (main (%cls "UIColor") "colorWithDynamicProvider:" :retained
                                (kiln-c:c-closure-block
                                 (lambda (xs ds) (declare (ignore ds))
                                   (main (%cls "UIColor") (if (= 2 (main (second xs) "userInterfaceStyle" :s64))
                                                              "systemGray2Color" "darkGrayColor")
                                         :pointer))))))
                  (kiln-c:objc-retain (svref *dark-gray* 0)))
                 (t 0))))
        (t 0)))

;;; Events: queued here as Native.swift's went into its queue, and delivered from the frame loop -- never from
;;; inside a callback, where the main thread waits on whatever the app's handler does.

(defvar *sends* (make-array 1 :initial-element nil) "events not yet delivered, newest first")

(defun %flush-sends ()
  (let ((events (reverse (svref *sends* 0))))
    (setf (svref *sends* 0) nil)
    (dolist (e events) (kiln-swift::%deliver (first e) (second e) (third e))))
  nil)

(defun %send (kind h &optional value)
  (when (null (svref *sends* 0))
    (unless (member '%flush-sends kiln-swift::*pollers*) (kiln-swift:add-poller '%flush-sends)))
  (push (list kind h value) (svref *sends* 0)))

;;; Animation.  UIView's animation blocks run while the call that starts them is waiting, on this thread: one
;;; block runs whatever *ANIMATION* is then.  A completion comes later, a closure block of its own.

(defvar *animation* nil)
(defvar *animation-block* (make-array 1 :initial-element 0))
(defun %animation-block ()
  (when (zerop (svref *animation-block* 0))
    (setf (svref *animation-block* 0)
          (kiln-c:c-closure-block (lambda (xs ds) (declare (ignore xs ds)) (when *animation* (funcall *animation*)) 0))))
  (svref *animation-block* 0))

(defun %completion (fn)
  (if fn
      (kiln-c:c-closure-block (lambda (xs ds) (declare (ignore ds)) (funcall fn (logbitp 0 (second xs))) 0) :once t)
      0))

(defun %animate (duration thunk &key (delay 0d0) completion spring (velocity 0d0) (options 0))
  "THUNK's changes animated over DURATION seconds -- springing, with SPRING's damping (0-1), if given; COMPLETION
   called with whether it finished."
  (let ((*animation* thunk))
    (if spring
        (main (%cls "UIView") "animateWithDuration:delay:usingSpringWithDamping:initialSpringVelocity:options:animations:completion:"
              :void (float duration 1d0) (float delay 1d0) (float spring 1d0) (float velocity 1d0) options
              (%animation-block) (%completion completion))
        (main (%cls "UIView") "animateWithDuration:delay:options:animations:completion:"
              :void (float duration 1d0) (float delay 1d0) options (%animation-block) (%completion completion)))))

(defun %without-animation (thunk)
  (let ((*animation* thunk))
    (main (%cls "UIView") "performWithoutAnimation:" :void (%animation-block))))

(defun %cross-fade (view duration thunk)
  (let ((*animation* thunk))
    (main (%cls "UIView") "transitionWithView:duration:options:animations:completion:" :void
          view (float duration 1d0) (ash 5 20) (%animation-block) 0)))        ; UIViewAnimationOptionTransitionCrossDissolve

(defun %after (seconds fn)
  "FN called from the frame loop once SECONDS have passed: a poller.  Returns a cell; (SETF (SVREF cell 0) NIL)
   cancels it."
  (let ((at (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second))))
        (cell (make-array 1 :initial-element fn)))
    (kiln-swift:add-poller (lambda ()
                             (cond ((null (svref cell 0)) t)
                                   ((>= (get-internal-real-time) at)
                                    (let ((f (svref cell 0))) (setf (svref cell 0) nil) (funcall f))
                                    t))))
    cell))

;;; Layout by constraints: anchors, and constraints made and activated in a batch.

(defun %anchor (v name) (main v name :pointer))                     ; a view keeps its anchors
(defun %eq (a b &optional (c 0d0))
  (main a "constraintEqualToAnchor:constant:" :retained b (float c 1d0)))
(defun %eq-const (a c) (main a "constraintEqualToConstant:" :retained (float c 1d0)))
(defun %activate (constraints)
  (with-objects ((array (%nsarray constraints)))
    (main (%cls "NSLayoutConstraint") "activateConstraints:" :void array))
  (mapc #'kiln-c:objc-release constraints)
  nil)
(defun %pin-edges (v to)
  "V's four edges on TO's."
  (%activate (list (%eq (%anchor v "topAnchor") (%anchor to "topAnchor"))
                   (%eq (%anchor v "bottomAnchor") (%anchor to "bottomAnchor"))
                   (%eq (%anchor v "leadingAnchor") (%anchor to "leadingAnchor"))
                   (%eq (%anchor v "trailingAnchor") (%anchor to "trailingAnchor")))))

;;; The window, found by its scene (the app's root view is the desk's, no longer in the window once a navigation
;;; controller is its root).

(defun %key-window ()
  (let ((key 0) (first 0))
    (with-objects ((set (main (main (%cls "UIApplication") "sharedApplication" :pointer) "connectedScenes" :retained)))
     (with-objects ((scenes (main set "allObjects" :retained)))
      (dolist (scene (%array-items scenes))
        (when (main scene "isKindOfClass:" :bool (%cls "UIWindowScene"))
          (with-objects ((windows (main scene "windows" :retained)))
            (dolist (w (%array-items windows))
              (when (zerop first) (setf first w))
              (when (and (zerop key) (main w "isKeyWindow" :bool)) (setf key w))))))))
    (if (zerop key) first key)))

;;; ---- the theme ---------------------------------------------------------------------------------------------------

(defvar *mono-theme* (make-array 1 :initial-element nil))

(defun %apply-theme (window)
  (when (svref *mono-theme* 0)
    (with-objects ((label (%ui-color "labelColor"))) (main window "setTintColor:" :void label))))

(defui "app_theme" (mono)
  (setf (svref *mono-theme* 0) (/= mono 0))
  (when (/= mono 0)
    (let ((switch (main (%cls "UISwitch") "appearance" :pointer)))
      (with-objects ((label (%ui-color "labelColor")) (back (%ui-color "systemBackgroundColor")))
        (main switch "setOnTintColor:" :void label)
        (main switch "setThumbTintColor:" :void back)))            ; a dark thumb on a white track, in the dark
    (let ((w (%key-window))) (unless (zerop w) (%apply-theme w))))
  1)

;;; ---- the title: a view of its own, whose label fades ---------------------------------------------------------------
;;; It asks for more width than any bar has, so the bar gives it all the room between its buttons, and its text is
;;; centred in that.  With a subtitle the title moves up; with columns, a label per column (the browser's).

(defstruct tbox view label subtitle segments (seg-labels '()) span)

(defun %title-class ()
  (kiln-c:objc-define-class
   "ModusTitleBox" "UIView"
   (list (list "layoutSubviews" "v@:" (lambda (xs ds) (declare (ignore ds)) (%title-layout (first xs)) 0))
         (list "intrinsicContentSize" "{CGSize=dd}@:" (lambda (xs ds) (declare (ignore xs ds)) (list 2000d0 44d0))))))

(defun %title-layout (self)
  (kiln-c:objc-send-super self (%title-class) "layoutSubviews" :void)
  (let ((tb (%obj self)))
    (when tb
      (multiple-value-bind (x y w h) (%bounds self)
        (declare (ignore x y))
        (let* ((sub (tbox-subtitle tb))
               (top-y (if (main sub "isHidden" :bool) 0 1)) (top-h (if (main sub "isHidden" :bool) h (- h 17))))
          (%frame (tbox-label tb) 0 top-y w top-h)
          (%frame (tbox-segments tb) 0 top-y w top-h)
          (dolist (l (tbox-seg-labels tb))
            (multiple-value-bind (lx ly lw) (%frame-of l) (declare (ignore ly)) (%frame l lx 0 lw top-h)))
          (let ((span (and (not (main (tbox-segments tb) "isHidden" :bool)) (tbox-span tb))))
            (%frame sub (if span (first span) 0) (- h 18) (if span (third span) w) 15)))))))

(defun %make-title-box (&key text attributed (line-break 4))
  "A title box (its TBOX): TEXT in the headline font, or ATTRIBUTED (an NSAttributedString); LINE-BREAK its label's mode
   (4 truncating the tail, 3 the head)."
  (%title-class)                                                        ; the class before its first instance
  (let* ((v (%new "ModusTitleBox" "initWithFrame:" 0d0 0d0 0d0 44d0))
         (label (%new "UILabel")) (segments (%new "UIView")) (subtitle (%new "UILabel"))
         (tb (make-tbox :view v :label label :subtitle subtitle :segments segments)))
    (setf (gethash v *objects*) tb)
    (cond (attributed (main label "setAttributedText:" :void attributed))
          (text (%set-text label text)
                (with-objects ((f (%style-font "UIFontTextStyleHeadline"))) (main label "setFont:" :void f))))
    (main label "setTextAlignment:" :void 1)
    (main label "setLineBreakMode:" :void line-break)
    (main label "setFrame:" :void 0d0 0d0 0d0 44d0)
    (main label "setAutoresizingMask:" :void 18)                          ; flexible width and height
    (main v "addSubview:" :void label)
    (main segments "setAutoresizingMask:" :void 18)
    (main v "addSubview:" :void segments)
    (with-objects ((f (%style-font "UIFontTextStyleCaption1")) (c (%ui-color "secondaryLabelColor")))
      (main subtitle "setFont:" :void f)
      (main subtitle "setTextColor:" :void c))
    (main subtitle "setTextAlignment:" :void 1)
    (main subtitle "setLineBreakMode:" :void 5)                           ; the middle
    (main subtitle "setHidden:" :void 1)
    (main v "addSubview:" :void subtitle)
    (main v "setContentCompressionResistancePriority:forAxis:" :void 250.0 0)
    (%title-fit tb)
    tb))

(defun %title-fit (tb)
  (multiple-value-bind (x y w h) (%frame-of (tbox-view tb))
    (declare (ignore w))
    (%frame (tbox-view tb) x y 2000 h))
  (let ((sv (main (tbox-view tb) "superview" :pointer)))
    (unless (zerop sv) (main sv "setNeedsLayout" :void))))

(defun %title-subtitle (tb text)
  (%set-text (tbox-subtitle tb) text)
  (main (tbox-subtitle tb) "setHidden:" :void (if (plusp (length text)) 0 1))
  (main (tbox-view tb) "setNeedsLayout" :void))

(defun %title-span (tb span)
  (setf (tbox-span tb) span)
  (main (tbox-view tb) "setNeedsLayout" :void))

(defun %title-segments (tb items)
  "ITEMS (text (x y w h) current) each: a label per column instead of the one label; none, the one label again."
  (main (tbox-label tb) "setHidden:" :void (if items 1 0))
  (main (tbox-segments tb) "setHidden:" :void (if items 0 1))
  (loop while (< (length (tbox-seg-labels tb)) (length items))
        do (let ((l (%new "UILabel")))
             (main l "setTextAlignment:" :void 1)
             (main l "setLineBreakMode:" :void 5)
             (main (tbox-segments tb) "addSubview:" :void l)
             (setf (tbox-seg-labels tb) (append (tbox-seg-labels tb) (list l)))))
  (let ((height (fourth (multiple-value-list (%bounds (tbox-segments tb))))))
    (loop for l in (tbox-seg-labels tb) for i from 0
          do (if (>= i (length items))
                 (main l "setAlpha:" :void 0d0)
                 (destructuring-bind (text rect current) (nth i items)
                   (%set-text l text)
                   (with-objects ((f (%style-font (if current "UIFontTextStyleHeadline" "UIFontTextStyleBody")))
                                  (c (%ui-color (if current "labelColor" "secondaryLabelColor"))))
                     (main l "setFont:" :void f)
                     (main l "setTextColor:" :void c))
                   (%frame l (first rect) 0 (third rect) height)
                   (main l "setAlpha:" :void 1d0))))))

(defun %title-box-of (vc)
  "VC's title view's TBOX, if it is one of ours."
  (let ((tv (main (main vc "navigationItem" :pointer) "titleView" :pointer)))
    (and (plusp tv) (let ((o (%obj tv))) (and (tbox-p o) o)))))

(defun %path-string (parts)
  "PARTS as one attributed string (retained): the last in bold, the rest grey, \" / \" between; centred, the head
   giving way to an ellipsis."
  (let ((out (%new "NSMutableAttributedString")))
    (with-objects ((headline (%style-font "UIFontTextStyleHeadline")) (body (%style-font "UIFontTextStyleBody"))
                   (label (%ui-color "labelColor")) (secondary (%ui-color "secondaryLabelColor"))
                   (tertiary (%ui-color "tertiaryLabelColor")))
      (flet ((add (text font color)
               (with-objects ((s (%string text))
                              (attrs (main (%cls "NSDictionary") "dictionaryWithObjects:forKeys:count:" :retained
                                           (%ptrs (list font color))
                                           (%ptrs (list (kiln-c:c-variable "NSFontAttributeName")
                                                        (kiln-c:c-variable "NSForegroundColorAttributeName")))
                                           2)))
                 (with-objects ((piece (%new "NSAttributedString" "initWithString:attributes:" s attrs)))
                   (main out "appendAttributedString:" :void piece)))))
        (loop for (part . more) on parts
              do (add part (if more body headline) (if more secondary label))
                 (when more (add " / " body tertiary)))))
    (with-objects ((style (%new "NSMutableParagraphStyle")))
      (main style "setAlignment:" :void 1)
      (main style "setLineBreakMode:" :void 3)                              ; truncating the head
      (main out "addAttribute:value:range:" :void (kiln-c:c-variable "NSParagraphStyleAttributeName") style
            0 (main out "length" :u64)))
    out))

(defun %ptrs (words)
  "An octet vector of WORDS, 8 bytes each: a C array of pointers, for an argument."
  (let ((v (make-array (* 8 (max 1 (length words))) :element-type '(unsigned-byte 8) :initial-element 0)))
    (loop for w in words for i from 0
          do (loop for b below 8 do (setf (aref v (+ (* 8 i) b)) (ldb (byte 8 (* 8 b)) w))))
    v))

;;; ---- screens and the navigation controller ----------------------------------------------------------------------

(defstruct nnav controller delegate (shown '()) root status)

(defun %make-screen (title &optional vc)
  "A screen (a UIViewController, retained -- VC, or a new one) titled TITLE, registered: (values handle vc)."
  (let ((vc (or vc (%new "UIViewController"))) (h (%mint)))
    (with-objects ((bg (%ui-color "systemGroupedBackgroundColor")))
      (main (main vc "view" :pointer) "setBackgroundColor:" :void bg))
    (%set-text vc title "setTitle:")
    (let ((item (main vc "navigationItem" :pointer)))
      (main item "setBackButtonDisplayMode:" :void 2)                    ; minimal: a bare chevron
      (main item "setTitleView:" :void (tbox-view (%make-title-box :text title))))
    (setf (gethash h *screens*) vc (gethash vc *screen-handles*) h)
    (values h vc)))

(defun %forget-screen (h)
  (let ((vc (gethash h *screens*)))
    (when vc
      (remhash h *screens*) (remhash vc *screen-handles*) (remhash vc *right-bars*)
      (let ((tb (%title-box-of vc))) (when tb (remhash (tbox-view tb) *objects*)))
      (kiln-c:objc-release vc))))

(defun %nav-class ()
  (kiln-c:objc-define-class
   "ModusNavDelegate" "NSObject"
   (list (list "navigationController:willShowViewController:animated:" "v@:@@B"
               (lambda (xs ds) (declare (ignore ds)) (%nav-will-show (first xs) (third xs) (fourth xs) (logbitp 0 (fifth xs))) 0))
         (list "navigationController:didShowViewController:animated:" "v@:@@B"
               (lambda (xs ds) (declare (ignore ds)) (%nav-did-show (first xs) (third xs)) 0))
         (list "gestureRecognizerShouldBegin:" "B@:@"
               (lambda (xs ds) (declare (ignore ds)) (%nav-swipe-p (first xs)))))
   '("UINavigationControllerDelegate" "UIGestureRecognizerDelegate")))

(defun %vcs (nav) (with-objects ((a (main nav "viewControllers" :retained))) (%array-items a)))

;; THE SYSTEM'S BACK SWIPES (the edge's, and on iOS 26 the whole screen's): iOS turns them off for a screen that
;; hides its back button or puts its own in its place -- as the browser does -- unless their delegate says
;; otherwise.  This one allows them wherever there is a screen to go back to, except inside a browser's folders.
(defun %nav-swipe-p (self)
  (let* ((n (%obj self)) (nav (and n (nnav-controller n))))
    (and nav
         (> (length (%vcs nav)) 1)
         (let* ((top (main nav "topViewController" :pointer)) (h (gethash top *screen-handles*))
                (b (and h (%browser-of h))))
           (if b (%browser-swipe-leaves-p b) t)))))

;; A path title does not travel with its page: during a push or a pop -- the back swipe too -- the outgoing one
;; fades where it is and the incoming one appears once the page has landed.  A swipe given up puts the old one back.
(defun %nav-will-show (self nav vc animated)
  (let ((n (%obj self)))
    (when n (%status-follow n vc)))
  (when animated
    (let ((coordinator (main nav "transitionCoordinator" :pointer)))
      (unless (zerop coordinator)
        (let* ((in-box (%title-box-of vc))
               (from (main coordinator "viewControllerForKey:" :pointer
                           (kiln-c:c-variable "UITransitionContextFromViewControllerKey")))
               (out-box (and (plusp from) (%title-box-of from)))
               (incoming (and in-box (tbox-label in-box))) (outgoing (and out-box (tbox-label out-box))))
          (when (or incoming outgoing)
            (when incoming (main incoming "setAlpha:" :void 0d0))
            (main coordinator "animateAlongsideTransition:completion:" :bool
                  (kiln-c:c-closure-block
                   (lambda (xs ds) (declare (ignore xs ds)) (when outgoing (main outgoing "setAlpha:" :void 0d0)) 0)
                   :once t)
                  (kiln-c:c-closure-block
                   (lambda (xs ds) (declare (ignore ds))
                     (let* ((cancelled (main (second xs) "isCancelled" :bool))
                            (shown (if cancelled outgoing incoming)))
                       (when shown (%animate 0.15 (lambda () (main shown "setAlpha:" :void 1d0))))
                       (if cancelled
                           (when incoming (main incoming "setAlpha:" :void 1d0))
                           (when outgoing (main outgoing "setAlpha:" :void 1d0))))
                     0)
                   :once t))))))))

(defun %nav-did-show (self vc)
  (let* ((n (%obj self)) (nav (and n (nnav-controller n))))
    (when nav
      (let ((now (%vcs nav)))
        (dolist (gone (nnav-shown n))
          (unless (member gone now)
            (let ((h (gethash gone *screen-handles*)))
              (when h
                (let ((b (%browser-of h))) (when b (%browser-forget b)))
                (%send :pop h)
                (%forget-screen h)))))
        (let* ((h (gethash vc *screen-handles*)) (b (and h (%browser-of h))))
          (if b
              (%browser-update-gestures b)
              (%nav-swipes nav t)))
        (setf (nnav-shown n) now)))))

(defun %nav-swipes (nav on)
  (let ((g (main nav "interactivePopGestureRecognizer" :pointer)))
    (unless (zerop g) (main g "setEnabled:" :void (if on 1 0))))
  (when (main nav "respondsToSelector:" :bool (kiln-c:objc-sel "interactiveContentPopGestureRecognizer"))   ; iOS 26
    (let ((g (main nav "interactiveContentPopGestureRecognizer" :pointer)))
      (unless (zerop g) (main g "setEnabled:" :void (if on 1 0))))))

(defun %make-nav (title &key quiet)
  "A navigation controller with a root screen titled TITLE: its handle."
  (multiple-value-bind (root-h root) (%make-screen title)
    (let* ((nav (%new "UINavigationController" "initWithRootViewController:" root))
           (delegate (progn (%nav-class) (%new "ModusNavDelegate")))
           (h (%mint))
           (n (make-nnav :controller nav :delegate delegate :shown (list root) :root root-h)))
      (setf (gethash delegate *objects*) n)
      (main (main nav "navigationBar" :pointer) "setPrefersLargeTitles:" :void (if quiet 0 1))
      (main nav "setDelegate:" :void delegate)
      (let ((g (main nav "interactivePopGestureRecognizer" :pointer)))
        (unless (zerop g) (main g "setDelegate:" :void delegate)))
      (when (main nav "respondsToSelector:" :bool (kiln-c:objc-sel "interactiveContentPopGestureRecognizer"))
        (let ((g (main nav "interactiveContentPopGestureRecognizer" :pointer)))
          (unless (zerop g) (main g "setDelegate:" :void delegate))))
      (setf (gethash h *navs*) n)
      h)))

(defun %install-root (vc)
  "VC the window's root -- once there is a window: an app's first call can come before the scene has made one (the
   first launch after an install), and a root given to no window is never seen.  Until then, look again each frame."
  (let ((tries 600))
    (flet ((try ()
             (let ((w (%key-window)))
               (cond ((plusp w)
                      (%apply-theme w)
                      (main w "setRootViewController:" :void vc)
                      (main w "makeKeyAndVisible" :void)
                      t)
                     (t (<= (decf tries) 0))))))
      (unless (try) (kiln-swift:add-poller #'try)))))

(defui "app_nav_new" (p n quiet)
  (let ((h (%make-nav (%text p n) :quiet (/= quiet 0))))
    (%install-root (nnav-controller (gethash h *navs*)))
    h))

(defui "app_nav_present" (p n)
  (let ((host (%presenter)))
    (if (zerop host)
        0
        (let* ((h (%make-nav (%text p n) :quiet t)) (nav (nnav-controller (gethash h *navs*))) (w (%key-window)))
          (main nav "setModalPresentationStyle:" :void 0)                  ; full screen
          (unless (zerop w) (main nav "setOverrideUserInterfaceStyle:" :void (main w "overrideUserInterfaceStyle" :s64)))
          (main host "presentViewController:animated:completion:" :void nav 1 0)
          h))))

(defui "app_nav_dismiss" (h)
  (let ((n (gethash h *navs*)))
    (if n (progn (main (nnav-controller n) "dismissViewControllerAnimated:completion:" :void 1 0) 1) 0)))

(defui "app_nav_root" (h) (let ((n (gethash h *navs*))) (if n (nnav-root n) 0)))

(defui "app_push" (h p n)
  (let ((nv (gethash h *navs*)))
    (if (not nv)
        0
        (multiple-value-bind (sh vc) (%make-screen (%text p n))
          (main (main vc "navigationItem" :pointer) "setLargeTitleDisplayMode:" :void 2)   ; never
          (main (nnav-controller nv) "pushViewController:animated:" :void vc 1)
          sh))))

(defui "app_screen" (p n)
  (multiple-value-bind (sh vc) (%make-screen (%text p n))
    (main (main vc "navigationItem" :pointer) "setLargeTitleDisplayMode:" :void 2)
    sh))

;; app_show: the screen pushed, laid out first (what is added to a screen while its push animates would move into
;; place inside that animation), with the toolbar the screen it covers has
(defui "app_show" (h sh)
  (let ((nv (gethash h *navs*)) (vc (gethash sh *screens*)))
    (if (not (and nv vc))
        0
        (let* ((nav (nnav-controller nv)) (top (main nav "topViewController" :pointer)) (view (main vc "view" :pointer)))
          (unless (zerop top) (with-objects ((items (main top "toolbarItems" :retained))) (main vc "setToolbarItems:" :void items)))
          (multiple-value-bind (x y w ht) (%bounds (main nav "view" :pointer)) (%frame view x y w ht))
          (main view "layoutIfNeeded" :void)
          (main nav "pushViewController:animated:" :void vc 1)
          1))))

(defui "app_pop" (h)
  (let ((nv (gethash h *navs*)))
    (when nv (main (nnav-controller nv) "popViewControllerAnimated:" :pointer 1))
    1))

(defui "app_set_title" (h p n)
  (let ((vc (gethash h *screens*)))
    (if (not vc)
        0
        (let ((title (%text p n)))
          (%set-text vc title "setTitle:")
          (main (main vc "navigationItem" :pointer) "setTitleView:" :void (tbox-view (%make-title-box :text title)))
          1))))

(defui "app_path_title" (h p n)
  (let ((vc (gethash h *screens*)) (parts (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '())))))
    (if (not vc)
        0
        (with-objects ((s (%path-string parts)))
          (main (main vc "navigationItem" :pointer) "setTitleView:" :void
                (tbox-view (%make-title-box :attributed s :line-break 3)))
          (%set-text vc (car (last parts)) "setTitle:")
          1))))

(defui "app_orientation" (which)
  (let* ((w (%key-window)) (scene (if (zerop w) 0 (main w "windowScene" :pointer))))
    (if (zerop scene)
        0
        (with-objects ((prefs (%new "UIWindowSceneGeometryPreferencesIOS" "initWithInterfaceOrientations:"
                                    (if (= which 1) 8 2))))           ; landscape right, portrait (masks)
          (main scene "requestGeometryUpdateWithPreferences:errorHandler:" :void prefs 0)
          1))))

;;; ---- bar buttons, and the island they stand in ---------------------------------------------------------------------

(defconstant +bar-item-width+ 34d0)

(defun %menu-from (owner items &optional (event :menu))
  "ITEMS (plists of :ID :TITLE :SUBTITLE :IMAGE :ON :GROUP :HEADER :SUBMENU :SUBMENU-IMAGE) as a UIMenu (retained):
   items of one group together, a rule between groups; a choice an (EVENT OWNER id) event."
  (let ((groups '()))                                           ; (group header sub sub-image actions), newest first
    (dolist (item (if (listp items) items '()))
      (let ((id (%int (%pget item "ID"))))
        (when id
          (let* ((g (or (%int (%pget item "GROUP")) 0))
                 (action (%action (or (%str (%pget item "TITLE")) "") event owner id)))
            (let ((image (if (%str (%pget item "IMAGE")) (%symbol-image (%pget item "IMAGE")) 0)))
              (main action "setImage:" :void image)
              (kiln-c:objc-release image))
            (when (%flag (%pget item "ON")) (main action "setState:" :void 1))
            (when (%str (%pget item "SUBTITLE")) (%set-text action (%pget item "SUBTITLE") "setSubtitle:"))
            (if (and groups (eql (first (first groups)) g))
                (push action (fifth (first groups)))
                (push (list g (%str (%pget item "HEADER")) (%str (%pget item "SUBMENU")) (%str (%pget item "SUBMENU-IMAGE"))
                            (list action))
                      groups))))))
    (let ((children
            (loop for (nil header sub sub-image actions) in (reverse groups)
                  collect (with-objects ((kids (%nsarray (reverse actions))))
                            (mapc #'kiln-c:objc-release actions)
                            (if sub
                                (with-objects ((title (%string sub)) (empty (%string ""))
                                               (image (if sub-image (%symbol-image sub-image) 0)))
                                  (with-objects ((inner (main (%cls "UIMenu") "menuWithTitle:image:identifier:options:children:"
                                                              :retained title image 0 0 kids)))
                                    (with-objects ((one (%nsarray (list inner))))
                                      (main (%cls "UIMenu") "menuWithTitle:image:identifier:options:children:" :retained
                                            empty 0 0 1 one))))
                                (with-objects ((title (%string (or header ""))))
                                  (main (%cls "UIMenu") "menuWithTitle:image:identifier:options:children:" :retained
                                        title 0 0 1 kids)))))))      ; display inline
      (with-objects ((kids (%nsarray children)) (empty (%string "")))
        (mapc #'kiln-c:objc-release children)
        (main (%cls "UIMenu") "menuWithTitle:children:" :retained empty kids)))))

;; THE ISLAND: a screen's right-hand buttons drawn as one bar item -- a row of buttons -- so the space between them
;; is ours: the bar's own gap between items in its group is wide, and a narrow glyph stands far from its
;; neighbours.  Each button follows its item (image, action, menu, enabled).  Items that stand apart (the status)
;; are the bar's own, in glass of their own, which the bar animates in and out itself.

(defstruct rbar (sources '()) island island-item)
(defstruct island view row (width 0d0))
(defstruct ibutton view source width menu-open leaving action)

(defvar *right-bars* (make-hash-table) "a screen's controller (address): its RBAR")
(defvar *island-buttons* (make-hash-table) "a bar item (address): its IBUTTON in an island")
(defvar *standalone-items* (make-array 1 :initial-element nil) "items that stand apart from the island (the status)")
(defvar *standalone-gaps* (make-hash-table) "an item that stands apart: the fixed space before it, the same each time")

(defun %island-class ()
  (kiln-c:objc-define-class
   "ModusIsland" "UIView"
   (list (list "intrinsicContentSize" "{CGSize=dd}@:"
               (lambda (xs ds) (declare (ignore ds))
                 (let ((i (%obj (first xs)))) (list (if i (island-width i) 0d0) 36d0))))
         ;; laid out at once even inside the bar's animation: the bar moves the island at once too
         (list "layoutSubviews" "v@:"
               (lambda (xs ds) (declare (ignore ds))
                 (let ((self (first xs)))
                   (%without-animation (lambda () (kiln-c:objc-send-super self (%island-class) "layoutSubviews" :void))))
                 0)))))

(defun %island-button-class ()
  (kiln-c:objc-define-class
   "ModusIslandButton" "UIButton"
   ;; while its menu is open it holds still -- a new image under an open menu reloads it -- and catches up after
   (list (list "contextMenuInteraction:willDisplayMenuForConfiguration:animator:" "v@:@@@"
               (lambda (xs ds) (declare (ignore ds))
                 (destructuring-bind (self sel i c a . nil) xs
                   (declare (ignore sel))
                   (kiln-c:objc-send-super self (%island-button-class)
                                           "contextMenuInteraction:willDisplayMenuForConfiguration:animator:" :void i c a)
                   (let ((b (%obj self))) (when b (setf (ibutton-menu-open b) t))))
                 0))
         (list "contextMenuInteraction:willEndForConfiguration:animator:" "v@:@@@"
               (lambda (xs ds) (declare (ignore ds))
                 (destructuring-bind (self sel i c a . nil) xs
                   (declare (ignore sel))
                   (kiln-c:objc-send-super self (%island-button-class)
                                           "contextMenuInteraction:willEndForConfiguration:animator:" :void i c a)
                   (let ((b (%obj self)))
                     (when b
                       (setf (ibutton-menu-open b) nil)
                       (%island-fill b (ibutton-source b)))))
                 0)))))

(defun %right-items (vc)
  (let ((r (gethash vc *right-bars*)))
    (if r
        (rbar-sources r)
        (%items (main vc "navigationItem" :pointer) "rightBarButtonItems"))))

(defun %standalone-p (item) (member item (svref *standalone-items* 0)))

(defun %standalone-gap (item)
  (or (gethash item *standalone-gaps*)
      (setf (gethash item *standalone-gaps*) (main (%cls "UIBarButtonItem") "fixedSpaceItemOfWidth:" :retained 0d0))))

(defun %island-fill (b item)
  "B's look and action, its ITEM's."
  (unless (ibutton-menu-open b)                                  ; after it closes
    (let ((v (ibutton-view b)) (image (main item "image" :pointer)))
      (with-objects ((c (main v "configuration" :retained)))
        (unless (or (zerop c) (= image (main c "image" :pointer)))
          (main c "setImage:" :void image)
          (main v "setConfiguration:" :void c)))
      (let ((enabled (main item "isEnabled" :bool)))
        (unless (eq enabled (main v "isEnabled" :bool)) (main v "setEnabled:" :void (if enabled 1 0))))
      (with-objects ((label (main item "accessibilityLabel" :retained)) (value (main item "accessibilityValue" :retained)))
        (main v "setAccessibilityLabel:" :void label)
        (main v "setAccessibilityValue:" :void value))
      (when (ibutton-action b)
        (main v "removeAction:forControlEvents:" :void (ibutton-action b) (ash 1 13))   ; primary action triggered
        (kiln-c:objc-release (ibutton-action b))
        (setf (ibutton-action b) nil))
      (let ((action (main item "primaryAction" :pointer)))
        (if (plusp action)
            (progn (main v "addAction:forControlEvents:" :void action (ash 1 13))
                   (setf (ibutton-action b) (kiln-c:objc-retain action))
                   (main v "setMenu:" :void 0)
                   (main v "setShowsMenuAsPrimaryAction:" :void 0))
            (let ((menu (main item "menu" :pointer)))
              ;; the same menu, not given again: that would refresh it while it is open
              (unless (= menu (main v "menu" :pointer)) (main v "setMenu:" :void menu))
              (main v "setShowsMenuAsPrimaryAction:" :void (if (plusp menu) 1 0))))))))

(defun %refresh-island (item)
  "ITEM changed (its image, menu, action): its button in an island, if it has one, the same."
  (let ((b (gethash item *island-buttons*))) (when b (%island-fill b item))))

(defun %set-right-items (vc items)
  (let* ((state (or (gethash vc *right-bars*) (setf (gethash vc *right-bars*) (make-rbar))))
         (grouped (remove-if #'%standalone-p items))
         (animated (plusp (main (main vc "view" :pointer) "window" :pointer))))
    (setf (rbar-sources state) items)
    (labels ((compose ()
               ;; the bar's items: the island (rightmost), then those that stand apart
               (let ((bar (if (and (rbar-island state) (rbar-island-item state)) (list (rbar-island-item state)) '())))
                 (dolist (item (rbar-sources state))
                   (when (%standalone-p item)
                     (when bar (setf bar (append bar (list (%standalone-gap item)))))
                     (setf bar (append bar (list item)))))
                 (let* ((item-of (main vc "navigationItem" :pointer))
                        (now (%items item-of "rightBarButtonItems")))
                   (unless (equal now bar)
                     (with-objects ((array (%nsarray bar)))
                       (main item-of "setRightBarButtonItems:animated:" :void array
                             (if (plusp (main (main vc "view" :pointer) "window" :pointer)) 1 0))))))))
      (let ((island (rbar-island state)))
        (unless island
          (when (null grouped) (compose) (return-from %set-right-items nil))
          (setf island (%make-island)
                (rbar-island state) island
                (rbar-island-item state) (%new "UIBarButtonItem" "initWithCustomView:" (island-view island))))
        (let* ((row (island-row island))
               (wanted (reverse grouped))                         ; rightBarButtonItems run right to left
               (old (remove nil (mapcar #'%obj (%items row "arrangedSubviews"))))
               (coming '())
               (going (remove-if (lambda (b) (or (ibutton-leaving b) (member (ibutton-source b) wanted))) old)))
          (dolist (b going) (setf (ibutton-leaving b) t))
          (%without-animation
           (lambda ()
             (loop for item in wanted for i from 0
                   do (let ((b (or (find-if (lambda (b) (and (= (ibutton-source b) item) (not (ibutton-leaving b)))) old)
                                   (let ((b (%make-island-button item)))
                                     (when animated (main (ibutton-view b) "setAlpha:" :void 0d0) (push b coming))
                                     b))))
                        (setf (gethash item *island-buttons*) b)
                        ;; its place among the buttons that stay (a leaving one keeps its place until it has gone)
                        (let* ((arranged (%items row "arrangedSubviews"))
                               (staying (remove-if (lambda (v) (let ((o (%obj v))) (and o (ibutton-leaving o)))) arranged)))
                          (unless (eql (position (ibutton-view b) staying) i)
                            (let ((at (if (< i (length staying))
                                          (or (position (nth i staying) arranged) (length arranged))
                                          (length arranged))))
                              (main row "insertArrangedSubview:atIndex:" :void (ibutton-view b) at))))))))
          ;; a lone button as wide as the bar's own round ones; side by side, a little more room each
          (let ((each (if (= 1 (length wanted)) 36d0 40d0)))
            (flet ((settle ()
                     (dolist (v (%items row "arrangedSubviews"))
                       (let ((b (%obj v))) (when b (main (ibutton-width b) "setConstant:" :void each))))
                     (setf (island-width island) (* each (length wanted)))
                     (%frame (island-view island) 0 0 (island-width island) 36)
                     (main (island-view island) "invalidateIntrinsicContentSize" :void))
                   (vacate ()
                     ;; no buttons left: no island (an empty one would still draw its glass)
                     (when (and (null (remove-if #'%standalone-p (rbar-sources state))) (eq (rbar-island state) island))
                       (setf (rbar-island state) nil))
                     (compose)))
              (%without-animation (lambda () (main row "layoutIfNeeded" :void)))
              (cond ((or (not animated) (and (null coming) (null going)))
                     (dolist (b going) (%island-button-gone b))
                     (settle)
                     (vacate))
                    (t
                     (%animate 0.25 (lambda ()
                                      (dolist (b coming) (main (ibutton-view b) "setAlpha:" :void 1d0))
                                      (dolist (b going) (main (ibutton-view b) "setAlpha:" :void 0d0)))
                               :completion (lambda (finished)
                                             (declare (ignore finished))
                                             (%without-animation
                                              (lambda ()
                                                (dolist (b going) (when (ibutton-leaving b) (%island-button-gone b)))
                                                (main row "layoutIfNeeded" :void)))))
                     (settle)
                     (compose)
                     (when (null wanted) (%after 0.25 #'vacate)))))))))))

(defun %make-island ()
  (%island-class)
  (let* ((v (%new "ModusIsland" "initWithFrame:" 0d0 0d0 0d0 36d0)) (row (%new "UIStackView"))
         (i (make-island :view v :row row)))
    (setf (gethash v *objects*) i)
    (main row "setAxis:" :void 0)
    (main row "setSpacing:" :void 0d0)
    (%tamic row)
    (main v "addSubview:" :void row)
    (%activate (list (%eq (%anchor row "trailingAnchor") (%anchor v "trailingAnchor"))
                     (%eq (%anchor row "topAnchor") (%anchor v "topAnchor"))
                     (%eq (%anchor row "bottomAnchor") (%anchor v "bottomAnchor"))))
    i))

(defun %make-island-button (item)
  (%island-button-class)
  (with-objects ((config (main (%cls "UIButtonConfiguration") "plainButtonConfiguration" :retained)))
    (let* ((v (main (%cls "ModusIslandButton") "buttonWithConfiguration:primaryAction:" :retained config 0))
           (width (%eq-const (%anchor v "widthAnchor") 40d0))
           (b (make-ibutton :view v :source item :width width)))
      (setf (gethash v *objects*) b)
      (main width "setActive:" :void 1)
      (let ((height (%eq-const (%anchor v "heightAnchor") 36d0)))
        (main height "setActive:" :void 1)
        (kiln-c:objc-release height))
      (%island-fill b item)
      b)))

(defun %island-button-gone (b)
  (main (ibutton-view b) "removeFromSuperview" :void)
  (remhash (ibutton-view b) *objects*)
  (when (eq (gethash (ibutton-source b) *island-buttons*) b) (remhash (ibutton-source b) *island-buttons*))
  (when (ibutton-action b) (kiln-c:objc-release (ibutton-action b)))
  (kiln-c:objc-release (ibutton-width b))
  (kiln-c:objc-release (ibutton-view b)))

(defun %add-bar-item (vc item right)
  (if right
      (%set-right-items vc (append (%right-items vc) (list item)))
      (let* ((nav-item (main vc "navigationItem" :pointer))
             (left (%items nav-item "leftBarButtonItems")))
        (with-objects ((array (%nsarray (append left (list item)))))
          (main nav-item "setLeftBarButtonItems:" :void array)))))

(defui "app_bar_button" (h p n right)
  (let ((vc (gethash h *screens*)))
    (if (not vc)
        0
        (let* ((bh (%mint)) (name (%text p n)) (image (%symbol-image name))
               ;; an SF Symbol when NAME names one, else a text button: the action carries either
               (action (%action (if (plusp image) "" name) :tap bh nil))
               (item (progn (unless (zerop image) (main action "setImage:" :void image))
                            (%new "UIBarButtonItem" "initWithPrimaryAction:" action))))
          (unless (zerop image) (main item "setImage:" :void image))
          (kiln-c:objc-release image) (kiln-c:objc-release action)
          (setf (gethash bh *bar-buttons*) item)
          (main item "setWidth:" :void +bar-item-width+)
          (%add-bar-item vc item (/= right 0))
          bh))))

(defui "app_bar_menu" (h p n)
  (let ((vc (gethash h *screens*)) (term (%term p n)))
    (if (not vc)
        0
        (let* ((bh (%mint))
               (image (%symbol-image (or (%str (%pget term "SYMBOL")) "ellipsis")))
               (menu (%menu-from bh (%pget term "ITEMS")))
               (item (%new "UIBarButtonItem" "initWithImage:menu:" image menu)))
          (kiln-c:objc-release image) (kiln-c:objc-release menu)
          (setf (gethash bh *bar-buttons*) item)
          (main item "setWidth:" :void +bar-item-width+)
          (%add-bar-item vc item (%flag (%pget term "RIGHT")))
          bh))))

(defui "app_bar_menu_set" (h p n)
  (let ((item (gethash h *bar-buttons*)))
    (when item
      (with-objects ((menu (%menu-from h (%term p n))))
        (main item "setMenu:" :void menu))
      (%refresh-island item))
    1))

(defui "app_bar_button_enable" (h on)
  (let ((item (gethash h *bar-buttons*)))
    (when item
      (main item "setEnabled:" :void (if (/= on 0) 1 0))
      (%refresh-island item))
    1))

;;; ---- the compose bar ------------------------------------------------------------------------------------------------
;;; A text field and a send button along a screen's bottom, above the keyboard when it is up -- what a chat is
;;; written in.  Send (or Return) is a COMPOSE event with the text, and the field is emptied.  The screen's tables
;;; end above it, and one scrolled to its end stays there as the bar moves.

(defstruct composer view handle field screen)

(defun %composer-class ()
  (kiln-c:objc-define-class
   "ModusComposer" "UIView"
   (list (list "layoutSubviews" "v@:" (lambda (xs ds) (declare (ignore ds)) (%composer-layout (first xs)) 0))
         (list "textFieldShouldReturn:" "B@:@"
               (lambda (xs ds) (declare (ignore ds)) (let ((c (%obj (first xs)))) (when c (%composer-send c))) nil)))
   '("UITextFieldDelegate")))

(defun %composer-send (c)
  (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return) (%text-of (composer-field c) "text"))))
    (when (plusp (length text))
      (%set-text (composer-field c) "")
      (%send :compose (composer-handle c) text))))

(defun %composer-layout (self)
  (kiln-c:objc-send-super self (%composer-class) "layoutSubviews" :void)
  (let* ((c (%obj self)) (screen (and c (composer-screen c))))
    (when screen
      (let ((top (second (multiple-value-list (%frame-of self)))))
        (dolist (v (%items (main screen "view" :pointer) "subviews"))
          (when (main v "isKindOfClass:" :bool (%cls "UITableView"))
            (multiple-value-bind (tx ty tw th) (%frame-of v)
              (declare (ignore tx tw))
              (let* ((safe-bottom (third (multiple-value-list (main v "safeAreaInsets" :doubles))))   ; top left BOTTOM right
                     (cover (- (max 0 (- (+ ty th) top)) safe-bottom)))
                (multiple-value-bind (it il ib ir) (main v "contentInset" :doubles)
                  (when (> (abs (- ib cover)) 0.5)
                    (let ((at-end (%scrolled-to-end-p v)))
                      (main v "setContentInset:" :void it il (max 0d0 cover) ir)
                      (multiple-value-bind (st sl sb sr) (main v "verticalScrollIndicatorInsets" :doubles)
                        (declare (ignore sb))
                        (main v "setVerticalScrollIndicatorInsets:" :void st sl (max 0d0 cover) sr))
                      (when at-end (%scroll-to-end v nil)))))))))))))

(defun %scrolled-to-end-p (table)
  (let ((y (second (multiple-value-list (main table "contentOffset" :doubles))))
        (h (fourth (multiple-value-list (%bounds table))))
        (ch (second (multiple-value-list (main table "contentSize" :doubles))))
        (bottom (third (multiple-value-list (main table "adjustedContentInset" :doubles)))))
    (>= (+ y h) (- (+ ch bottom) 20))))

(defun %scroll-to-end (table animated)
  "TABLE scrolled to its last row."
  (let ((sections (main table "numberOfSections" :s64)))
    (when (plusp sections)
      (let ((rows (main table "numberOfRowsInSection:" :s64 (1- sections))))
        (when (plusp rows)
          (with-objects ((ip (main (%cls "NSIndexPath") "indexPathForRow:inSection:" :retained (1- rows) (1- sections))))
            (main table "scrollToRowAtIndexPath:atScrollPosition:animated:" :void ip 3 (if animated 1 0))))))))   ; bottom

(defvar *composers* (make-hash-table) "a compose bar's handle: its COMPOSER")

(defui "app_compose" (h p n)
  (let ((vc (gethash h *screens*)))
    (if (not vc)
        0
        (let* ((ch (%mint)) (bar (progn (%composer-class) (%new "ModusComposer" "initWithFrame:" 0d0 0d0 0d0 0d0)))
               (field (%new "UITextField")) (rule (%new "UIView"))
               (c (make-composer :view bar :handle ch :field field :screen vc))
               (view (main vc "view" :pointer)))
          (setf (gethash bar *objects*) c (gethash ch *composers*) c)
          (with-objects ((bg (%ui-color "systemBackgroundColor")) (sep (%ui-color "separatorColor"))
                         (fieldbg (%ui-color "secondarySystemBackgroundColor")))
            (main bar "setBackgroundColor:" :void bg)
            (main rule "setBackgroundColor:" :void sep)
            (main field "setBackgroundColor:" :void fieldbg))
          (%set-text field (%text p n) "setPlaceholder:")
          (main field "setBorderStyle:" :void 0)
          (main (main field "layer" :pointer) "setCornerRadius:" :void 18d0)
          (with-objects ((pad (%new "UIView" "initWithFrame:" 0d0 0d0 14d0 1d0)))
            (main field "setLeftView:" :void pad))
          (main field "setLeftViewMode:" :void 3)                          ; always
          (main field "setReturnKeyType:" :void 7)                         ; send
          (main field "setDelegate:" :void bar)
          (let ((send (with-objects ((action (%action "" (lambda () (%composer-send c)) ch nil))
                                     (config (main (%cls "UIImageSymbolConfiguration") "configurationWithPointSize:" :retained 30d0)))
                        (with-objects ((image (%symbol-image "arrow.up.circle.fill" config)))
                          (let ((b (main (%cls "UIButton") "systemButtonWithPrimaryAction:" :retained action)))
                            (main b "setImage:forState:" :void image 0)
                            b)))))
            (with-objects ((label (%ui-color "labelColor"))) (main send "setTintColor:" :void label))
            (%set-text send "Send" "setAccessibilityLabel:")
            (dolist (v (list rule field send)) (%tamic v) (main bar "addSubview:" :void v))
            (let ((margins (main bar "layoutMarginsGuide" :pointer)))
              (%activate (list (%eq (%anchor rule "topAnchor") (%anchor bar "topAnchor"))
                               (%eq (%anchor rule "leadingAnchor") (%anchor bar "leadingAnchor"))
                               (%eq (%anchor rule "trailingAnchor") (%anchor bar "trailingAnchor"))
                               (%eq-const (%anchor rule "heightAnchor") 0.5d0)
                               (%eq (%anchor field "topAnchor") (%anchor bar "topAnchor") 8)
                               (%eq (%anchor field "bottomAnchor") (%anchor bar "bottomAnchor") -8)
                               (%eq (%anchor field "leadingAnchor") (%anchor margins "leadingAnchor"))
                               (%eq-const (%anchor field "heightAnchor") 36d0)
                               (%eq (%anchor send "leadingAnchor") (%anchor field "trailingAnchor") 8)
                               (%eq (%anchor send "trailingAnchor") (%anchor margins "trailingAnchor"))
                               (%eq (%anchor send "centerYAnchor") (%anchor field "centerYAnchor")))))
            (kiln-c:objc-release send))
          (kiln-c:objc-release rule)
          (%tamic bar)
          (main view "addSubview:" :void bar)
          (let ((keyboard (main view "keyboardLayoutGuide" :pointer)))
            (%activate (list (%eq (%anchor bar "leadingAnchor") (%anchor view "leadingAnchor"))
                             (%eq (%anchor bar "trailingAnchor") (%anchor view "trailingAnchor"))
                             (%eq (%anchor bar "bottomAnchor") (%anchor keyboard "topAnchor"))))
            (main keyboard "setUsesBottomSafeArea:" :void 1))
          ch))))

;;; ---- the status: a ring in the bar, as Files and Safari show a download ----------------------------------------
;;; A bar button like the bar's others, standing apart from the island: its image a ring filled to the progress, the
;;; system's turning arrows while there is no measure, or a checkmark.  A working status opens a panel that follows
;;; it, with Cancel; a result, an alert.

(defstruct nstatus item (shown nil) (message "") (last-fill 0d0) spinning finishing clearing pending (shown-since 0)
  panel panel-action nav-handle)

(defconstant +status-measured+ 0.95d0)   ; all the work is 95% of the ring: the last 5% fills when it is done
(defconstant +status-grace+ 0.5d0)       ; work quicker than this shows no ring
(defconstant +status-held+ 1d0)          ; a ring shown stays at least this long
(defconstant +status-linger+ 0.25d0)     ; and this long after its work ends (a next status may follow at once)

(defun %now () (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun %ring-image (fill)
  "A ring at the bar's symbol size, filled to FILL (0-1): a template image (retained), so it takes the bar's tint."
  (let ((r (%new "UIGraphicsImageRenderer" "initWithSize:" 22d0 22d0)))
    (prog1
        (with-objects ((track (main (%cls "UIBezierPath") "bezierPathWithArcCenter:radius:startAngle:endAngle:clockwise:"
                                    :retained 11d0 11d0 9d0 0d0 (* 2 pi) 1))
                       (faint (main (%cls "UIColor") "colorWithWhite:alpha:" :retained 0d0 0.25d0))
                       (black (%ui-color "blackColor")))
          (main track "setLineWidth:" :void 2d0)
          (let ((arc (when (plusp fill)
                       (main (%cls "UIBezierPath") "bezierPathWithArcCenter:radius:startAngle:endAngle:clockwise:" :retained
                             11d0 11d0 9d0 (/ pi -2) (+ (/ pi -2) (* 2 pi fill)) 1))))
            (when arc (main arc "setLineWidth:" :void 2.5d0) (main arc "setLineCapStyle:" :void 1))
            (let ((*animation* (lambda ()                        ; the renderer's drawing block runs during the call
                                 (main faint "setStroke" :void) (main track "stroke" :void)
                                 (when arc (main black "setStroke" :void) (main arc "stroke" :void)))))
              (with-objects ((image (main r "imageWithActions:" :retained (%animation-block))))
                (when arc (kiln-c:objc-release arc))
                (main image "imageWithRenderingMode:" :retained 2)))))   ; always template
      (kiln-c:objc-release r))))

(defun %status-image (s image)
  "S's item's image IMAGE (retained, let go here)."
  (main (nstatus-item s) "setImage:" :void image)
  (kiln-c:objc-release image))

(defun %status-stop-spinning (s)
  (when (nstatus-spinning s)
    (setf (nstatus-spinning s) nil)
    (when (main (nstatus-item s) "respondsToSelector:" :bool (kiln-c:objc-sel "removeAllSymbolEffects"))
      (main (nstatus-item s) "removeAllSymbolEffects" :void))))

(defun %status-show (s progress done)
  "PROGRESS 0-1, or NIL: no measure (turning arrows); DONE: a checkmark.  The ring fills forward only."
  (when (nstatus-finishing s) (setf (svref (nstatus-finishing s) 0) nil (nstatus-finishing s) nil))
  (cond (done
         (%status-stop-spinning s)
         (if (plusp (nstatus-last-fill s))
             (%status-finish s)
             (%status-image s (%symbol-image "checkmark.circle"))))
        (progress
         (%status-stop-spinning s)
         (let ((v (max (nstatus-last-fill s) (* (max 0d0 (min 1d0 progress)) +status-measured+))))
           (setf (nstatus-last-fill s) v)
           (%status-image s (%ring-image v))))
        (t
         (setf (nstatus-last-fill s) 0d0)
         (%status-image s (%symbol-image "arrow.trianglehead.2.clockwise"))
         (unless (nstatus-spinning s)
           (setf (nstatus-spinning s) t)
           (let ((item (nstatus-item s)))
             (when (main item "respondsToSelector:" :bool (kiln-c:objc-sel "addSymbolEffect:options:"))   ; iOS 18
               (with-objects ((effect (main (%cls "NSSymbolRotateEffect") "effect" :retained))
                              (repeat (main (%cls "NSSymbolEffectOptionsRepeatBehavior") "behaviorContinuous" :retained)))
                 (with-objects ((options (main (%cls "NSSymbolEffectOptions") "optionsWithRepeatBehavior:" :retained repeat)))
                   (main item "addSymbolEffect:options:" :void effect options)))))))))

(defun %status-finish (s)
  "A ring that was filling: its rest filled in a quarter of a second, then the checkmark."
  (let* ((from (nstatus-last-fill s)) (start (%now)) (cell (make-array 1 :initial-element t)))
    (setf (nstatus-last-fill s) 0d0 (nstatus-finishing s) cell)
    (kiln-swift:add-poller
     (lambda ()
       (cond ((null (svref cell 0)) t)
             (t (let ((k (min 1d0 (/ (- (%now) start) 0.25d0))))
                  (cond ((< k 1d0) (%status-image s (%ring-image (+ from (* (- 1 from) k)))) (%refresh-island (nstatus-item s)) nil)
                        (t (setf (nstatus-finishing s) nil)
                           (%status-image s (%symbol-image "checkmark.circle"))
                           (%refresh-island (nstatus-item s))
                           t)))))))))

(defun %status-reset (s)
  (setf (nstatus-last-fill s) 0d0)
  (when (nstatus-finishing s) (setf (svref (nstatus-finishing s) 0) nil (nstatus-finishing s) nil))
  (%status-stop-spinning s))

(defun %status-place (s screen nav)
  "S on SCREEN's bar (the screen on top), leftmost of its right-hand buttons -- or (SCREEN 0) on none."
  (let ((item (nstatus-item s)))
    (dolist (vc (%vcs nav))
      (unless (= vc screen)
        (let ((items (%right-items vc)))
          (when (member item items) (%set-right-items vc (remove item items))))))
    (unless (zerop screen)
      (let ((items (%right-items screen)))
        (unless (member item items) (%set-right-items screen (append items (list item))))))))

(defun %status-appear (s nav)
  (setf (nstatus-shown s) t (nstatus-shown-since s) (%now))
  (%status-place s (main nav "topViewController" :pointer) nav))

(defun %status-follow (n vc)
  "N's status moved to the screen coming on top (the navigation delegate calls this)."
  (let ((s (nnav-status n)))
    (when (and s (nstatus-shown s)) (%status-place s vc (nnav-controller n)))))

(defun %status-detail (text)
  "A status's detail, its short parts kept whole when it wraps (no-break spaces), the dot ending the line it closes."
  (let ((parts (loop with start = 0 for at = (search "  ·  " text :start2 start)
                     collect (subseq text start at) while at do (setf start (+ at 5)))))
    (format nil (concatenate 'string "~{~a~^" (string (code-char 160)) (string (code-char 160)) "·  ~}")
            (mapcar (lambda (p) (if (<= (length p) 24) (substitute (code-char 160) #\Space p) p)) parts))))

(defun %split-dash (message)
  (let ((at (search " — " message)))
    (if at (values (subseq message 0 at) (subseq message (+ at 3))) (values message nil))))

;;; The panel: a popover of the app's own (a menu cannot change while it is open), so its lines follow the status.

(defstruct spanel controller title detail stack (width 300d0) on-cancel)

(defun %panel-class ()
  (kiln-c:objc-define-class
   "ModusStatusPanel" "UIViewController"
   ;; a popover on a phone too, not a sheet
   (list (list "adaptivePresentationStyleForPresentationController:traitCollection:" "q@:@@"
               (lambda (xs ds) (declare (ignore xs ds)) -1)))                      ; UIModalPresentationNone
   '("UIPopoverPresentationControllerDelegate")))

(defun %make-panel (item on-cancel)
  (%panel-class)
  (let* ((vc (%new "ModusStatusPanel" "initWithNibName:bundle:" 0 0))
         (icon (with-objects ((image (%symbol-image "arrow.down.circle"))) (%new "UIImageView" "initWithImage:" image)))
         (title (%label "" :style "UIFontTextStyleBody" :lines 0 :align 0))
         (detail (%label "" :style "UIFontTextStyleSubheadline" :lines 0 :align 0 :color "secondaryLabelColor"))
         (all (%new "UIStackView"))
         (p (make-spanel :controller vc :title title :detail detail :stack all :on-cancel on-cancel)))
    (main vc "setModalPresentationStyle:" :void 7)                         ; popover
    (let ((pop (main vc "popoverPresentationController" :pointer)))
      (main pop "setSourceItem:" :void item)
      (main pop "setDelegate:" :void vc))
    (with-objects ((label (%ui-color "labelColor"))
                   (config (main (%cls "UIImageSymbolConfiguration") "configurationWithTextStyle:" :retained
                                 (kiln-c:c-variable "UIFontTextStyleBody"))))
      (main icon "setTintColor:" :void label)
      (main icon "setPreferredSymbolConfiguration:" :void config))
    (main icon "setContentHuggingPriority:forAxis:" :void 1000.0 0)
    (with-objects ((words-list (%nsarray (list title detail))))
      (let ((words (%new "UIStackView" "initWithArrangedSubviews:" words-list)))
        (main words "setAxis:" :void 1)
        (main words "setSpacing:" :void 2d0)
        (with-objects ((top-list (%nsarray (list icon words))))
          (let ((top (%new "UIStackView" "initWithArrangedSubviews:" top-list)) (rule (%new "UIView")))
            (main top "setSpacing:" :void 12d0)
            (main top "setAlignment:" :void 2)                              ; first baseline
            (with-objects ((sep (%ui-color "separatorColor"))) (main rule "setBackgroundColor:" :void sep))
            (let ((c (%eq-const (%anchor rule "heightAnchor")
                                (/ 1d0 (main (main (%cls "UIScreen") "mainScreen" :pointer) "scale" :double)))))
              (main c "setActive:" :void 1) (kiln-c:objc-release c))
            (let ((button (with-objects ((config (main (%cls "UIButtonConfiguration") "plainButtonConfiguration" :retained))
                                         (x (%symbol-image "xmark")) (red (%ui-color "systemRedColor"))
                                         (action (%action "" (lambda ()
                                                               (when (spanel-on-cancel p) (funcall (spanel-on-cancel p)))
                                                               (main vc "dismissViewControllerAnimated:completion:" :void 1 0))
                                                          0 nil)))
                            (main config "setImage:" :void x)
                            (main config "setImagePadding:" :void 12d0)
                            (%set-text config "Cancel" "setTitle:")
                            (main config "setBaseForegroundColor:" :void red)
                            (main config "setContentInsets:" :void 10d0 0d0 10d0 0d0)
                            (main (%cls "UIButton") "buttonWithConfiguration:primaryAction:" :retained config action))))
              (main button "setContentHorizontalAlignment:" :void 4)          ; leading
              (dolist (v (list top rule button)) (main all "addArrangedSubview:" :void v))
              (kiln-c:objc-release button))
            (kiln-c:objc-release top) (kiln-c:objc-release rule)))
        (kiln-c:objc-release words)))
    (kiln-c:objc-release icon)
    (main all "setAxis:" :void 1)
    (main all "setSpacing:" :void 10d0)
    (%tamic all)
    (let ((view (main vc "view" :pointer)))
      (main view "addSubview:" :void all)
      (%activate (list (%eq (%anchor all "leadingAnchor") (%anchor view "leadingAnchor") 18)
                       (%eq (%anchor all "trailingAnchor") (%anchor view "trailingAnchor") -18)
                       (%eq (%anchor all "topAnchor") (%anchor view "topAnchor") 16)
                       (%eq-const (%anchor all "widthAnchor") (- (spanel-width p) 36)))))
    p))

(defun %panel-show (p message)
  "Its lines from MESSAGE (\"Doing x — how far\"), and its size to fit them."
  (multiple-value-bind (title rest) (%split-dash message)
    (%set-text (spanel-title p) title)
    (%set-text (spanel-detail p) (and rest (%status-detail rest)))
    (main (spanel-detail p) "setHidden:" :void (if rest 0 1)))
  (let ((h (second (multiple-value-list
                    (main (spanel-stack p) "systemLayoutSizeFittingSize:withHorizontalFittingPriority:verticalFittingPriority:"
                          :doubles (- (spanel-width p) 36) 0d0 1000.0 50.0)))))
    (main (spanel-controller p) "setPreferredContentSize:" :void (spanel-width p) (+ (fceiling h) 28))))

(defun %status-close-panel (s)
  (when (nstatus-panel s)
    (main (spanel-controller (nstatus-panel s)) "dismissViewControllerAnimated:completion:" :void 1 0)
    (setf (nstatus-panel s) nil)))

(defun %status-action (s fn)
  "S's item's tap: FN."
  (with-objects ((action (%action "" fn (nstatus-nav-handle s) nil)))
    (main action "setImage:" :void (main (nstatus-item s) "image" :pointer))
    (main (nstatus-item s) "setPrimaryAction:" :void action)))

(defui "app_status" (h p n permille cancellable)
  (let ((nv (gethash h *navs*)))
    (if (not nv)
        0
        (let* ((nav (nnav-controller nv))
               (s (or (nnav-status nv)
                      (setf (nnav-status nv)
                            (let ((item (with-objects ((circle (%symbol-image "circle")))
                                          (%new "UIBarButtonItem" "initWithImage:menu:" circle 0))))
                              (%set-text item "Status" "setAccessibilityLabel:")
                              (push item (svref *standalone-items* 0))
                              (make-nstatus :item item :nav-handle h)))))
               (message (%text p n)))
          (when (nstatus-clearing s) (setf (svref (nstatus-clearing s) 0) nil (nstatus-clearing s) nil))
          ;; When the ring comes and goes (each time, the bar's buttons move):
          ;;   hidden  -- work begins: pending; it shows only if the work is still going a moment later
          ;;   pending -- the work ends first: hidden again, never shown; a result: shown at once
          ;;   shown   -- held at least a little while, then taken away a moment after the work ends
          (cond
            ((zerop (length message))
             (%status-close-panel s)
             (setf (nstatus-panel-action s) nil)
             (cond ((nstatus-pending s)
                    (setf (svref (nstatus-pending s) 0) nil (nstatus-pending s) nil)
                    (%status-reset s)
                    (main (nstatus-item s) "setMenu:" :void 0))
                   ((nstatus-shown s)
                    (setf (nstatus-clearing s)
                          (%after (max +status-linger+ (- +status-held+ (- (%now) (nstatus-shown-since s))))
                                  (lambda ()
                                    (setf (nstatus-clearing s) nil (nstatus-shown s) nil)
                                    (%status-reset s)
                                    (main (nstatus-item s) "setMenu:" :void 0)
                                    (%status-place s 0 nav))))))
             1)
            (t
             (let ((working (/= cancellable 0)))
               (%status-show s (and working (<= permille 1000) (/ permille 1000d0)) (not working))
               (setf (nstatus-message s) message)
               (cond (working
                      ;; a tap opens its panel, which follows the status while it is open
                      (main (nstatus-item s) "setMenu:" :void 0)
                      (unless (nstatus-panel-action s)
                        (setf (nstatus-panel-action s) t)
                        (%status-action s (lambda ()
                                            (let ((host (%presenter)))
                                              (unless (or (nstatus-panel s) (zerop host))
                                                (let ((panel (%make-panel (nstatus-item s) (lambda () (%send :statuscancel h)))))
                                                  (%panel-show panel (nstatus-message s))
                                                  (setf (nstatus-panel s) panel)
                                                  (main host "presentViewController:animated:completion:" :void
                                                        (spanel-controller panel) 1 0)))))))
                      (when (nstatus-panel s) (%panel-show (nstatus-panel s) message)))
                     (t
                      ;; a result: a tap pops it up in full, and OK clears the checkmark
                      (%status-close-panel s)
                      (setf (nstatus-panel-action s) nil)
                      (main (nstatus-item s) "setMenu:" :void 0)
                      (%status-action s (lambda () (%status-result-alert s nav message)))))
               (%set-text (nstatus-item s) message "setAccessibilityValue:")
               (%refresh-island (nstatus-item s))
               (cond ((nstatus-shown s))
                     (working
                      (unless (nstatus-pending s)
                        (setf (nstatus-pending s)
                              (%after +status-grace+ (lambda () (setf (nstatus-pending s) nil) (%status-appear s nav))))))
                     (t
                      (when (nstatus-pending s) (setf (svref (nstatus-pending s) 0) nil (nstatus-pending s) nil))
                      (%status-appear s nav))))
             1))))))

(defun %status-result-alert (s nav message)
  (let ((host (%presenter)))
    (unless (zerop host)
      (multiple-value-bind (title rest) (%split-dash message)
        (with-objects ((ttl (%string title)) (msg (if rest (%string rest) 0)) (ok (%string "OK")))
          (let* ((alert (main (%cls "UIAlertController") "alertControllerWithTitle:message:preferredStyle:" :retained
                              ttl msg 1))
                 (a (main (%cls "UIAlertAction") "actionWithTitle:style:handler:" :retained ok 0
                          (kiln-c:c-closure-block
                           (lambda (xs ds) (declare (ignore xs ds))
                             (%after 0 (lambda () (setf (nstatus-shown s) nil) (%status-place s 0 nav)))
                             0)
                           :once t))))
            (main alert "addAction:" :void a)
            (kiln-c:objc-release a)
            (main host "presentViewController:animated:completion:" :void alert 1 0)
            (kiln-c:objc-release alert)))))))

;;; ---- names, resolved by the system's resolver --------------------------------------------------------------------
;;; The one that knows the VPN's DNS, .local names and the phone's own settings.  getaddrinfo blocks for as long as
;;; DNS takes, so a thread of its own calls it -- touching only C memory (the name, the answer, a done flag), which
;;; is all a worker may write -- and the frame loop looks for the flag.

(defui "app_resolve" (p n)
  (let* ((name (seal:utf8-encode (%text p n))) (h (%mint))
         (mem (kiln-c:c-alloc (+ 64 (length name) 1)))          ; +0 hints (48), +48 the answer, +56 done, +64 the name
         (lookup (kiln-c:c-symbol "getaddrinfo")) (mark (kiln-c:c-symbol "memset")))
    (kiln-c:c-copy-in name (+ mem 64))
    (kiln-c:c-set mem 0 (ash 2 32))                              ; ai_flags 0, ai_family AF_INET
    (kiln-c:c-set mem 8 1)                                       ; ai_socktype SOCK_STREAM, ai_protocol 0
    (sb-thread:make-thread (lambda ()
                             (kiln-c:c-call lookup :s32 (+ mem 64) 0 mem (+ mem 48))
                             (kiln-c:c-call mark :pointer (+ mem 56) 1 1))
                           :name "resolve")
    (kiln-swift:add-poller
     (lambda ()
       (when (plusp (kiln-c:c-ref-u8 mem 56))
         (let ((first (kiln-c:c-ref mem 48)) (out ""))
           (unless (zerop first)
             (let ((buf (kiln-c:c-alloc 16)))
               (unless (zerop (kiln-c:c-call "inet_ntop" :pointer 2 (+ (kiln-c:c-ref first 32) 4) buf 16))
                 (setf out (kiln-c:c-string buf)))
               (kiln-c:c-free buf))
             (kiln-c:c-call "freeaddrinfo" :void first))
           (kiln-c:c-free mem)
           (%send :resolved h out))
         t)))
    h))

) ; #+kiln-c
