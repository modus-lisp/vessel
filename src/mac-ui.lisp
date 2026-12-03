;;;; mac-ui.lisp -- the native components on a Mac (AppKit), made from Lisp: views by objc_msgSend (darwin-c.lisp), in
;;;; place of modus's host/macos/swift/ModusSwiftMac.swift, for the Mac host built with no Apple tool (vessel's
;;;; mac-host.lisp).  The phone's are darwin-ui.lisp's (UIKit); the calls keep the same names ("ui_label_new" ...), the
;;;; same arguments and the same events, so kiln-swift's SWIFT-CALL and the storybook run on either.  mac-host.lisp's
;;;; table answers them, ahead of Swift, where that host is the one.
;;;;
;;;; HANDLES.  A view made here is named by a handle from 3,000,000 up (mac-host.lisp's menus are 2,000,000 up).
;;;;
;;;; THE VIEWS go into the window's view (mac-host.lisp's, which is flipped: y grows down), so a frame means what it
;;;; means on the phone: x, y from the top left, in points.  A view of ours that holds others is flipped too -- by a
;;;; constant method (%FLIPPED-CLASS), not a Lisp one, which AppKit asks too often, and from whichever thread.
;;;;
;;;; EVENTS.  A control's action goes to one object of a class made here, whose method records it (modus's
;;;; MODUS_RECORD_METHOD); each frame (kiln-swift's pump) they are read and given to the handlers ON-EVENT keeps, as
;;;; Swift's were: (:tap h), (:switch h 1|0), (:slider h value), (:select h index), (:step h value), (:text h) ...
;;;; A data source AppKit asks while it draws (a list's rows) answers from tables put in ahead (MODUS_ANSWER_METHOD).
;;;;
;;;; mac-ui2.lisp and mac-native.lisp build on this: DEFUI, %ADOPT, %ON-ACTION, %CONTAINER, %DELIVER.

(defpackage #:kiln-mac-ui
  (:use #:cl)
  (:export #:defui #:active-p))

(in-package #:kiln-mac-ui)

#+kiln-c
(progn

(defun active-p () (kiln-mac-host:active-p))

(defmacro defui (name args &body body)
  "NAME's function here (mac-host.lisp's table, which SWIFT-CALL asks first): ARGS as SWIFT-CALL passes them (missing
   ones 0)."
  `(setf (gethash ,name kiln-mac-host::*calls*)
         (lambda (&optional ,@(loop for a in args collect `(,a 0)) &rest more)
           (declare (ignore more) (ignorable ,@args))
           ,@body)))

(defmacro main (object selector return &rest args) `(kiln-c:objc-send-main ,object ,selector ,return ,@args))

(defmacro with-objects ((&rest bindings) &body body)
  "BODY with retained objects bound, released after."
  `(let ,bindings (unwind-protect (progn ,@body) (mapc #'kiln-c:objc-release (list ,@(mapcar #'first bindings))))))

(defun %cls (name) (kiln-c:objc-class name))

(defun %deliver (kind handle &optional value) (kiln-swift::%deliver kind handle value))

;;; ---- text, terms, objects ----------------------------------------------------------------------------------------

(defun %text (bytes n)
  "The UTF-8 text in BYTES (an octet vector, as SWIFT-CALL is given, or an address), N long."
  (cond ((or (not (integerp n)) (<= n 0)) "")
        ((vectorp bytes) (seal:utf8-decode bytes :end (min n (length bytes))))
        ((and (integerp bytes) (plusp bytes))
         (let ((v (make-array n :element-type '(unsigned-byte 8)))) (kiln-c:c-copy-out bytes v) (seal:utf8-decode v)))
        (t "")))

(defun %term (bytes n)
  "The term encoded in BYTES, N long (a list of titles, a list's rows) -- decoded from C memory, which no collection
   moves."
  (when (and (vectorp bytes) (plusp n))
    (let ((p (kiln-c:c-alloc n)))
      (unwind-protect
           (progn (kiln-c:c-copy-in bytes p :end n)
                  (setf (cl-user::mem-ref (cl-user::decode-ptr-addr) :u64) p)
                  (ignore-errors (cl-user::term-decode-step)))
        (kiln-c:c-free p)))))

(defun %titles (bytes n)
  (remove-if-not #'stringp (let ((term (%term bytes n))) (if (listp term) term '()))))

(defun %string (text)
  "An NSString of TEXT, retained (made off the main thread, where nothing would let it go)."
  (kiln-c:objc-retain (kiln-c:with-autorelease-pool () (kiln-c:objc-retain (kiln-c:objc-string text)))))

(defun %lisp-text (ns) (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))

(defun %new (class &optional (init "init") &rest args)
  "[[CLASS alloc] INIT args...], made on the main thread (+1)."
  (let ((o (main (%cls class) "alloc" :pointer)))
    (kiln-c::%call-main (kiln-c:c-symbol "objc_msgSend") :pointer (list* o (kiln-c:objc-sel init) args))))

(defun %d (x) (float x 1d0))

(defun %new-frame (class x y w h) (%new class "initWithFrame:" (%d x) (%d y) (%d w) (%d h)))

(defun %frame (v x y w h) (main v "setFrame:" :void (%d x) (%d y) (%d w) (%d h)))

(defun %color (rgb &optional (alpha 1d0))
  "An NSColor of 0xRRGGBB (retained)."
  (main (%cls "NSColor") "colorWithSRGBRed:green:blue:alpha:" :retained
        (/ (ldb (byte 8 16) rgb) 255d0) (/ (ldb (byte 8 8) rgb) 255d0) (/ (ldb (byte 8 0) rgb) 255d0) (%d alpha)))

(defun %gray (white &optional (alpha 1d0)) (main (%cls "NSColor") "colorWithWhite:alpha:" :retained (%d white) (%d alpha)))

(defun %named-color (name) (main (%cls "NSColor") name :retained))

(defun %rgb-of (color)
  "COLOR (an NSColor) as 0xRRGGBB."
  (let ((c (main color "colorUsingColorSpace:" :retained (main (%cls "NSColorSpace") "sRGBColorSpace" :pointer))))
    (if (zerop c)
        0
        (flet ((byte-of (sel) (max 0 (min 255 (round (* 255 (main c sel :double)))))))
          (prog1 (logior (ash (byte-of "redComponent") 16) (ash (byte-of "greenComponent") 8) (byte-of "blueComponent"))
            (kiln-c:objc-release c))))))

(defun %font (size &optional (weight 0d0))
  (main (%cls "NSFont") "systemFontOfSize:weight:" :retained (%d size) (%d weight)))

(defun %set-font (v size &optional (weight 0d0))
  (with-objects ((f (%font size weight))) (main v "setFont:" :void f)))

(defun %set-color (v selector rgb-or-color)
  "V's color (setTextColor:, setBackgroundColor: ...) from 0xRRGGBB, or a color made by %NAMED-COLOR (released)."
  (with-objects ((c (if (integerp rgb-or-color) (%color rgb-or-color) rgb-or-color))) (main v selector :void c)))

(defun %cg-set (object selector color)
  "OBJECT (a layer) sent SELECTOR with COLOR's CGColor, held across the calls: an NSColor's CGColor is autoreleased,
   and the main queue lets it go between one call and the next."
  (let ((cg (main color "CGColor" :retained)))
    (main object selector :void cg)
    (kiln-c:c-call "CGColorRelease" :void cg)))

(defun %layer-color (v rgb &optional (alpha 1d0))
  "V layer-backed, its background RGB."
  (main v "setWantsLayer:" :void 1)
  (with-objects ((c (%color rgb alpha)))
    (%cg-set (main v "layer" :pointer) "setBackgroundColor:" c)))

(defun %array (objects)
  "An NSArray of OBJECTS (retained)."
  (let ((a (main (%cls "NSMutableArray") "array" :retained)))
    (dolist (o objects a) (main a "addObject:" :void o))))

(defun %string-array (titles)
  "An NSArray of TITLES as NSStrings (retained)."
  (let ((strings (mapcar #'%string titles)))
    (prog1 (%array strings) (mapc #'kiln-c:objc-release strings))))

(defun %dark (v)
  (main v "setAppearance:" :void
        (main (%cls "NSAppearance") "appearanceNamed:" :pointer (kiln-c:c-variable "NSAppearanceNameDarkAqua"))))

;;; ---- flipped views: by a constant method --------------------------------------------------------------------------

(defun %flip (class)
  "CLASS (one of ours) answering isFlipped YES with no Lisp: AppKit asks it constantly, from inside its layout."
  (kiln-mac-host::constant-methods class '(("isFlipped" "B@:" t))))

(defun %flipped-class (&optional (name "ModusLispFlippedView") (super "NSView"))
  (let ((existing (%cls name)))
    (if (plusp existing)
        existing
        (let ((cls (kiln-c:c-call "objc_allocateClassPair" :pointer (%cls super) (kiln-c::%octets name) 0)))
          (%flip cls)
          (kiln-c:c-call "objc_registerClassPair" :void cls)
          cls))))

(defun %flipped (x y w h &optional (name "ModusLispFlippedView") (super "NSView"))
  "A flipped view (+1): y grows down inside it."
  (%flipped-class name super)
  (%new-frame name x y w h))

;;; ---- handles -------------------------------------------------------------------------------------------------------


(defvar *views* (make-hash-table) "handle -> (view kind extra): the NSView (retained) and what it is")
(defvar *handles* (make-hash-table) "a view's (or control's, or recognizer's) address -> its handle")
(defvar *next* (make-array 1 :initial-element 3000000) "the next handle: ours are 3,000,000 up")
(defvar *containers* (make-hash-table)
  "handle -> (view . how): where UI_ADD puts a child of it -- :ARRANGED (a stack's arranged subview), :FILL (a
   subview sized to it), or :SUBVIEW.  A handle not here takes its children as subviews of its view.")
(defvar *pixel-labels* (make-hash-table) "a pixel label's handle: (size weight)")
(defvar *kept* (make-hash-table) "handle -> objects (retained) let go with it")
(defvar *attached* (make-hash-table) "handle -> views (retained) beside it, taken off the screen with it")

(defun %mint ()
  "A new handle, for something that is not a view (an alert)."
  (let ((h (svref *next* 0))) (setf (svref *next* 0) (1+ h)) h))

(defun %mine-p (h) (and (integerp h) (>= h 3000000)))

(defun %register (view kind &optional extra)
  "VIEW (retained) given a handle, not put anywhere: the handle."
  (let ((h (%mint)))
    (setf (gethash h *views*) (list view kind extra)
          (gethash view *handles*) h)
    h))

(defun %root () (kiln-mac-host:root-view))

(defun %adopt (view kind &optional extra)
  "VIEW (retained) into the window's view, dark unless it says otherwise: its handle."
  (let ((h (%register view kind extra)) (root (%root)))
    (when (zerop (main view "appearance" :pointer)) (%dark view))
    (unless (zerop root) (main root "addSubview:" :void view))
    h))

(defun %gpu-view (h)
  "H's NSView when H is a GPU view (gpu.lisp's, a Lisp object -- a UI handle all the same), else NIL."
  (let ((type (find-symbol "GVIEW" "KILN-GPU")))
    (and type (typep h type) (funcall (find-symbol "GVIEW-VIEW" "KILN-GPU") h))))

(defun %view (h) (or (first (gethash h *views*)) (%gpu-view h)))
(defun %kind (h) (second (gethash h *views*)))
(defun %extra (h) (third (gethash h *views*)))
(defun %keep (h object) (push object (gethash h *kept*)) object)
(defun %container (h view how) (setf (gethash h *containers*) (cons view how)))

;;; ---- actions: one target, recorded, read each frame -----------------------------------------------------------------

(defvar *target* (make-array 1 :initial-element 0) "the object every control's action goes to")
(defvar *reader* (kiln-c:make-ring-reader))
(defvar *actions* (make-hash-table)
  "a sender's address -> (lambda (sender)): what its action delivers, called as the frame reads it")
(defvar *later* '() "functions to run at the next poll, oldest first")
(defvar *pollers* '() "(lambda ()) each frame, after the actions: the data sources, the blocks (other files add theirs)")

(defun %target ()
  (when (zerop (svref *target* 0))
    (let ((cls (kiln-c:objc-define-recorder-class
                "ModusMacTarget" nil
                (mapcar (lambda (s) (cons s "v@:@"))
                        '("act:" "gesture:" "controlTextDidChange:" "textDidChange:" "tableViewSelectionDidChange:")))))
      (setf (svref *target* 0) (kiln-c:objc-recorder cls 256))
      (kiln-swift:add-poller '%poll)))
  (svref *target* 0))

(defun %on-action (control fn)
  "CONTROL's action (and any sender's: a menu item, a recognizer) to our target; FN, of the sender, when it comes."
  (setf (gethash control *actions*) fn)
  (main control "setTarget:" :void (%target))
  (main control "setAction:" :void (kiln-c:objc-sel "act:"))
  control)

(defun %on-text (h control)
  "CONTROL's text changes (a field's, a search field's: NSControl; a text view's: NSText) as (:text h)."
  (setf (gethash control *handles*) h)
  (main control "setDelegate:" :void (%target)))

(defun %poll ()
  (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (svref *target* 0)) *reader*))
    (let ((name (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call))))
          (sender (third call)))
      (handler-case
          (cond ((or (string= name "act:") (string= name "gesture:"))
                 (let ((fn (gethash sender *actions*))) (when fn (funcall fn sender))))
                ((or (string= name "controlTextDidChange:") (string= name "textDidChange:"))
                 (let ((h (gethash (kiln-c:objc-send sender "object" :pointer) *handles*)))
                   (when h (%deliver :text h))))
                ((string= name "tableViewSelectionDidChange:")
                 (%list-selected (kiln-c:objc-send sender "object" :pointer))))
        (serious-condition (e) (format t "~&mac-ui: ~a: ~a~%" name e)))
      (kiln-c:objc-release-recorded call)))
  (loop while *later*
        do (let ((fn (pop *later*))) (handler-case (funcall fn) (serious-condition (e) (format t "~&mac-ui: ~a~%" e)))))
  (dolist (p *pollers*) (handler-case (funcall p) (serious-condition (e) (format t "~&mac-ui poller: ~a~%" e))))
  nil)

;;; ---- the controls --------------------------------------------------------------------------------------------------

(defun %label (text x y w h &key (size 18d0) (rgb #xffffff) wrap)
  "An NSTextField label (+1): not selectable, as a phone's label is."
  (let ((v (with-objects ((s (%string text)))
             (main (%cls "NSTextField") (if wrap "wrappingLabelWithString:" "labelWithString:")
                                       :retained s))))
    (main v "setSelectable:" :void 0)
    (%frame v x y w h)
    (%set-font v size)
    (%set-color v "setTextColor:" rgb)
    v))

(defui "ui_label_new" (p n x y w h)
  (%adopt (%label (%text p n) x y w h :wrap t) :label))

(defun %button (title &optional (bezel 1))
  "An NSButton titled TITLE (+1), its BEZEL style (1 rounded, 10 small square, 13 recessed)."
  (let ((b (with-objects ((s (%string title)))
             (main (%cls "NSButton") "buttonWithTitle:target:action:" :retained s 0 0))))
    (main b "setBezelStyle:" :void bezel)
    b))

(defun %tap-button (b h) (%on-action b (lambda (sender) (declare (ignore sender)) (%deliver :tap h))))

(defui "ui_button_new" (p n x y w h)
  (let* ((b (%button (%text p n))) (handle (progn (%frame b x y w h) (%adopt b :button))))
    (%tap-button b handle)
    handle))

(defun %symbol-image (name &optional (description name))
  "The SF Symbol NAME (retained), or 0."
  (with-objects ((s (%string name)) (d (%string description)))
    (main (%cls "NSImage") "imageWithSystemSymbolName:accessibilityDescription:" :retained s d)))

(defui "ui_symbol_button_new" (p n x y w h)
  (let* ((name (%text p n))
         (b (with-objects ((image (%symbol-image name)))
              (main (%cls "NSButton") "buttonWithImage:target:action:" :retained image 0 0))))
    (main b "setBezelStyle:" :void 1)
    (%frame b x y w h)
    (let ((handle (%adopt b :button)))
      (%tap-button b handle)
      handle)))

(defui "ui_symbol_button_set" (h on)
  (let ((b (%view h)))
    (when b
      (if (zerop on)
          (progn (main b "setBezelColor:" :void 0) (main b "setContentTintColor:" :void 0))
          (progn (with-objects ((accent (%named-color "controlAccentColor"))) (main b "setBezelColor:" :void accent))
                 (with-objects ((white (%color #xffffff))) (main b "setContentTintColor:" :void white))))
      (main b "setState:" :void (if (zerop on) 0 1))
      1)))

(defun %at-fitting (v x y)
  "V at X, Y in the size it fits."
  (multiple-value-bind (w h) (main v "fittingSize" :doubles)
    (%frame v x y w h)))

(defui "ui_switch_new" (on x y)
  (let ((v (%new "NSSwitch")))
    (main v "setState:" :void (if (zerop on) 0 1))
    (%at-fitting v x y)
    (let ((handle (%adopt v :switch)))
      (%on-action v (lambda (s) (%deliver :switch handle (if (= 1 (kiln-c:objc-send s "state" :s64)) 1 0))))
      handle)))

(defui "ui_slider_new" (value x y w h)
  (let ((v (main (%cls "NSSlider") "sliderWithValue:minValue:maxValue:target:action:" :retained
                                     (%d value) 0d0 100d0 0 0)))
    (%frame v x y w h)
    (main v "setContinuous:" :void 1)
    (let ((handle (%adopt v :slider)))
      (%on-action v (lambda (s) (%deliver :slider handle (kiln-c:objc-send s "doubleValue" :double))))
      handle)))

(defui "ui_text_field_new" (p n x y w h)
  (let ((v (%new-frame "NSTextField" x y w h)))
    (with-objects ((s (%string (%text p n)))) (main v "setPlaceholderString:" :void s))
    (main v "setBezelStyle:" :void 1)                                   ; rounded
    (%set-font v 15d0)
    (let ((handle (%adopt v :field)))
      (%on-text handle v)
      handle)))

(defvar *text-views* (make-hash-table) "a text view's handle: its NSTextView (in the scroll view the handle names)")

(defui "ui_text_view_new" (p n x y w h)
  (let* ((scroll (main (%cls "NSTextView") "scrollableTextView" :retained))
         (tv (main scroll "documentView" :pointer)))
    (%frame scroll x y w h)
    (with-objects ((s (%string (%text p n)))) (main tv "setString:" :void s))
    (%set-font tv 16d0)
    (%set-color tv "setTextColor:" #xffffff)
    (%set-color tv "setBackgroundColor:" (%gray 0.12d0))
    (%set-color tv "setInsertionPointColor:" #xffffff)
    (main scroll "setWantsLayer:" :void 1)
    (main (main scroll "layer" :pointer) "setCornerRadius:" :void 8d0)
    (let ((handle (%adopt scroll :text-view)))
      (setf (gethash handle *text-views*) tv)
      (%on-text handle tv)
      handle)))

(defun %segments (titles x y w h)
  "A segmented control of TITLES (+1), the first chosen."
  (let ((v (with-objects ((labels (%string-array titles)))
             (main (%cls "NSSegmentedControl") "segmentedControlWithLabels:trackingMode:target:action:"
                                       :retained labels 0 0 0))))
    (%frame v x y w h)
    (when titles (main v "setSelectedSegment:" :void 0))
    v))

(defun %on-select-segment (v h)
  (%on-action v (lambda (s) (%deliver :select h (kiln-c:objc-send s "selectedSegment" :s64)))))

(defui "ui_segmented_new" (p n x y w h)
  (let* ((v (%segments (%titles p n) x y w h)) (handle (%adopt v :segments)))
    (%on-select-segment v handle)
    handle))

(defui "ui_tab_bar_new" (p n x y w h)
  (let ((v (%segments (%titles p n) x y w h)))
    (main v "setSegmentDistribution:" :void 2)                         ; fill equally
    (let ((handle (%adopt v :segments)))
      (%on-select-segment v handle)
      handle)))

(defui "ui_progress_new" (percent x y w h)
  (let ((v (%new-frame "NSProgressIndicator" x y w h)))
    (main v "setStyle:" :void 0)                                       ; bar
    (main v "setIndeterminate:" :void 0)
    (main v "setMinValue:" :void 0d0)
    (main v "setMaxValue:" :void 100d0)
    (main v "setDoubleValue:" :void (%d (min percent 100)))
    (%adopt v :progress)))

(defui "ui_spinner_new" (x y w h)
  (let ((v (%new-frame "NSProgressIndicator" x y w h)))
    (main v "setStyle:" :void 1)                                       ; spinning
    (main v "startAnimation:" :void 0)
    (%adopt v :spinner)))

(defui "ui_stepper_new" (value x y)
  (let ((v (%new "NSStepper")))
    (main v "setMinValue:" :void 0d0)
    (main v "setMaxValue:" :void 100d0)
    (main v "setIncrement:" :void 1d0)
    (main v "setValueWraps:" :void 0)
    (main v "setDoubleValue:" :void (%d value))
    (%at-fitting v x y)
    (let ((handle (%adopt v :stepper)))
      (%on-action v (lambda (s) (%deliver :step handle (kiln-c:objc-send s "doubleValue" :double))))
      handle)))

;;; PAGE DOTS: a row of dots, the current one white; a click on one picks it (:page h i)
(defun %dots-show (h)
  (destructuring-bind (count current dots) (%extra h)
    (declare (ignore count))
    (loop for d in dots for i from 0
          do (with-objects ((c (if (= i current) (%color #xffffff) (%gray 0.35d0))))
               (%cg-set (main d "layer" :pointer) "setBackgroundColor:" c)))))

(defui "ui_page_new" (pages current x y)
  (let* ((v (%flipped x y (+ 8 (* 16 pages)) 24))
         (dots (loop for i below pages
                     collect (let ((d (%new-frame "NSView" (+ 4 (* 16 i)) 8 8 8)))
                               (main d "setWantsLayer:" :void 1)
                               (main (main d "layer" :pointer) "setCornerRadius:" :void 4d0)
                               (main v "addSubview:" :void d)
                               d)))
         (handle (%adopt v :page (list pages current dots))))
    (%dots-show handle)
    (%recognize handle "NSClickGestureRecognizer"
                (lambda (r)
                  (let ((i (floor (kiln-c:objc-send r "locationInView:" :doubles v) 16)))
                    (when (and (= 3 (%state r)) (< -1 i pages))
                      (lambda ()
                        (setf (second (%extra handle)) i)
                        (%dots-show handle)
                        (%deliver :page handle i))))))
    handle))

(defun %date (seconds) (main (%cls "NSDate") "dateWithTimeIntervalSince1970:" :retained (%d seconds)))

(defun %date-picker (seconds x y w h style)
  (let ((v (%new-frame "NSDatePicker" x y w h)))
    (main v "setDatePickerStyle:" :void style)                         ; 0 text field and stepper, 1 calendar
    (main v "setDatePickerElements:" :void #xe0)                       ; year, month, day
    (with-objects ((date (%date seconds))) (main v "setDateValue:" :void date))
    (%at-fitting v x y)
    (let ((handle (%adopt v :date)))
      (%on-action v (lambda (s) (%deliver :date handle (kiln-c:objc-send (kiln-c:objc-send s "dateValue" :pointer)
                                                                        "timeIntervalSince1970" :double))))
      handle)))

(defui "ui_date_new" (seconds x y) (%date-picker seconds x y 100 24 0))
(defui "ui_calendar_new" (seconds x y w h) (%date-picker seconds x y w h 1))

;;; ---- gestures ------------------------------------------------------------------------------------------------------


;;; GESTURES WHOSE STATE MATTERS (a drag's end, its travel): read as AppKit sends the action -- by the time a recorded
;;; action is read, a frame later, the recognizer has gone back to "possible" and its translation with it.  A gesture's
;;; action comes from AppKit's event loop, never its layout, so a Lisp method may answer it: FN, of the recognizer,
;;; reads what it needs there and then, and returns a function to run at the frame's poll (or NIL).

(defvar *gesture-fns* (make-hash-table) "a recognizer of ours -> (lambda (r)), called as its action comes")
(defvar *gesture-target* (make-array 1 :initial-element 0))

(defun %gesture-target ()
  (when (zerop (svref *gesture-target* 0))
    (let ((cls (kiln-c:objc-define-class
                "ModusMacUi2Gesture" "NSObject"
                (list (list "gesture:" "v@:@"
                            (lambda (xs ds) (declare (ignore ds))
                              (let* ((r (third xs)) (fn (gethash r *gesture-fns*)))
                                (when fn
                                  (let ((then (funcall fn r)))
                                    (when (functionp then) (setf *later* (append *later* (list then)))))))
                              0))))))
      (setf (svref *gesture-target* 0) (main (main cls "alloc" :pointer) "init" :pointer))
      (%target)))
  (svref *gesture-target* 0))

(defun %recognize-now (h class fn &key (view (%view h)) setup)
  "A recognizer of CLASS on VIEW (H's), FN of it called as its action comes (on this thread, AppKit waiting): the
   recognizer (kept with H)."
  (let ((r (%new class "initWithTarget:action:" (%gesture-target) (kiln-c:objc-sel "gesture:"))))
    (setf (gethash r *gesture-fns*) fn)
    (when setup (funcall setup r))
    (main view "addGestureRecognizer:" :void r)
    (%keep h r)
    r))

(defun %gesture-state (r) (kiln-c:objc-send r "state" :s64))       ; as the action comes: AppKit is waiting
(defun %gesture-x (r selector view) (nth-value 0 (kiln-c:objc-send r selector :doubles view)))

(defun %recognize (h class fn &key (view (%view h)) setup)
  "A recognizer of CLASS on H's VIEW: FN of it, called as its action comes, returns what to run at the frame's poll
   (or NIL).  1, or 0 with no view."
  (if (or (null view) (zerop view)) 0 (progn (%recognize-now h class fn :view view :setup setup) 1)))

(defun %state (r) (%gesture-state r))                              ; 1 began, 2 changed, 3 ended

(defui "ui_long_press_on" (h ms)
  (%recognize h "NSPressGestureRecognizer" (lambda (r) (when (= 1 (%state r)) (lambda () (%deliver :longpress h))))
              :setup (lambda (r) (main r "setMinimumPressDuration:" :void (/ ms 1000d0)))))

(defui "ui_tap_on" (h)
  (%recognize h "NSClickGestureRecognizer" (lambda (r) (when (= 3 (%state r)) (lambda () (%deliver :tap h))))))

(defun %pan (h want)
  "A pan: its horizontal travel when it ends (:pan h dx), or -- WANT a direction, 0 left 1 right 2 up 3 down -- a
   swipe that way of 40 points or more (:swipe h dir)."
  (%recognize h "NSPanGestureRecognizer"
              (lambda (r)
                (when (= 3 (%state r))
                  (let ((view (kiln-c:objc-send r "view" :pointer)))
                    (multiple-value-bind (tx ty) (kiln-c:objc-send r "translationInView:" :doubles view)
                      (if (null want)
                          (lambda () (%deliver :pan h tx))
                          (let* ((down (if (kiln-c:objc-send view "isFlipped" :bool) ty (- ty)))
                                 (dir (if (>= (abs tx) (abs down)) (if (minusp tx) 0 1) (if (minusp down) 2 3))))
                            (when (and (= dir want) (>= (max (abs tx) (abs down)) 40))
                              (lambda () (%deliver :swipe h dir)))))))))))

(defui "ui_pan_on" (h) (%pan h nil))
(defui "ui_swipe_on" (h dir) (%pan h dir))

;;; ---- alerts ----------------------------------------------------------------------------------------------------------

(defvar *alerts* (make-hash-table) "an alert's handle: its NSAlert (retained)")

(defui "ui_alert_new" (tp tn mp mn)
  (let ((a (%new "NSAlert")) (h (%mint)))
    (with-objects ((title (%string (%text tp tn))) (message (%string (%text mp mn))))
      (main a "setMessageText:" :void title)
      (main a "setInformativeText:" :void message))
    (setf (gethash h *alerts*) a)
    h))

(defui "ui_alert_action" (h p n)
  (let ((a (gethash h *alerts*)))
    (when a (with-objects ((s (%string (%text p n)))) (main a "addButtonWithTitle:" :pointer s)))
    0))

(defvar *blocks* '() "(block reader fn) each: a completion block's calls, FN of each call's x1..x7, read each frame")

(defun %completion (fn &key (entries 4) retain)
  "A block whose calls FN gets, a frame later (its arguments after the block: x1 ...)."
  (let ((b (kiln-c:c-block entries :retain retain)))
    (push (list b (kiln-c:make-ring-reader) fn) *blocks*)
    (%target)
    b))

(defun %poll-blocks ()
  (dolist (entry *blocks*)
    (destructuring-bind (b reader fn) entry
      (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring b) reader))
        (apply fn (rest call))))))

(defui "ui_alert_present" (h)
  (let ((a (gethash h *alerts*)) (window (main (%root) "window" :pointer)))
    (if (or (null a) (zerop window))
        0
        (progn
          (main a "beginSheetModalForWindow:completionHandler:" :void window
                (%completion (lambda (response &rest more) (declare (ignore more))
                               (%deliver :alert h (- response 1000)))))   ; NSAlertFirstButtonReturn
          1))))

;;; ---- lists: a table whose rows are views made ahead ----------------------------------------------------------------

(defun %source-class ()
  (kiln-c:objc-define-recorder-class
   "ModusMacListSource" nil
   '(("numberOfRowsInTableView:" "q@:@" :answer)
     ("tableView:objectValueForTableColumn:row:" "@@:@@q" :answer)   ; nil: AppKit wants it said, view-based or not
     ("tableView:viewForTableColumn:row:" "@@:@@q" :answer)
     ("tableView:isGroupRow:" "B@:@q" :answer)
     ("tableView:shouldSelectRow:" "B@:@q" :answer)
     ("tableView:rowActionsForRow:edge:" "@@:@qq" :answer))))

(defstruct (lstate (:constructor %make-lstate)) handle source table (rows '()) (shown '()) (mem '()) (objects '())
  (actions '()) (action-objects '()) editing)

(defvar *lists* (make-hash-table) "a list's handle: its LSTATE")
(defvar *tables* (make-hash-table) "a list's NSTableView: its handle")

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

(defun %shown-of (rows)
  "What the table shows: a section's header (:header title) where the section changes, then each row."
  (let ((out '()) (section :none))
    (dolist (row rows (nreverse out))
      (unless (equal section (fourth row))
        (setf section (fourth row))
        (when section (push (list :header section) out)))
      (push row out))))

(defun %row-view (row)
  "A row's view (+1): its title, and its subtitle under it."
  (if (eq (first row) :header)
      (let ((v (%label (second row) 0 0 200 18 :size 12d0)))
        (%set-font v 12d0 0.4d0)
        (%set-color v "setTextColor:" (%named-color "secondaryLabelColor"))
        v)
      (let ((title (%label (second row) 0 0 200 20 :size 15d0)))
        (if (null (third row))
            title
            (let ((sub (%label (third row) 0 0 200 16 :size 12d0 :rgb #xd3d3d3)))
              (with-objects ((views (%array (list title sub))))
                (let ((stack (main (%cls "NSStackView") "stackViewWithViews:" :retained views)))
                  (main stack "setOrientation:" :void 1)                 ; vertical
                  (main stack "setAlignment:" :void 5)                   ; leading
                  (main stack "setSpacing:" :void 2d0)
                  (kiln-c:objc-release title) (kiln-c:objc-release sub)
                  stack)))))))

(defun %editable (h row content)
  "CONTENT behind a red minus: clicked, the row is deleted (:delete h index)."
  (let ((minus (with-objects ((image (%symbol-image "minus.circle.fill" "Delete")))
                 (main (%cls "NSButton") "buttonWithImage:target:action:" :retained image 0 0))))
    (main minus "setBordered:" :void 0)
    (%set-color minus "setContentTintColor:" (%named-color "systemRedColor"))
    (%on-action minus (lambda (s) (declare (ignore s)) (%list-delete h (first row))))
    (with-objects ((views (%array (list minus content))))
      (let ((stack (main (%cls "NSStackView") "stackViewWithViews:" :retained views)))
        (main stack "setOrientation:" :void 0)
        (main stack "setSpacing:" :void 8d0)
        (kiln-c:objc-release minus) (kiln-c:objc-release content)
        stack))))

(defun %list-load (h rows)
  "The list H shows ROWS: their views made, the source's answers put in -- with the table not asking while they
   change (its data source off, then back and reloaded) -- and the old ones let go."
  (let* ((l (gethash h *lists*)) (o (lstate-source l)) (table (lstate-table l))
         (shown (%shown-of rows)) (n (length shown))
         (views (mapcar (lambda (r) (let ((v (%row-view r)))
                                      (if (and (lstate-editing l) (not (eq (first r) :header))) (%editable h r v) v)))
                        shown))
         (cells (kiln-c:c-alloc (* 8 (max 1 n)))) (groups (kiln-c:c-alloc (* 8 (max 1 n))))
         (selectable (kiln-c:c-alloc (* 8 (max 1 n)))) (actions (kiln-c:c-alloc (* 8 (max 1 n))))
         (old-mem (lstate-mem l)) (old-objects (lstate-objects l)))
    (loop for v in views for r in shown for i from 0
          do (let ((header (eq (first r) :header)))
               (kiln-c:c-set cells (* 8 i) v)
               (kiln-c:c-set groups (* 8 i) (if header 1 0))
               (kiln-c:c-set selectable (* 8 i) (if header 0 1))
               (kiln-c:c-set actions (* 8 i) (if (or header (null (lstate-actions l))) 0 (lstate-actions l)))))
    (main table "setDataSource:" :void 0)
    (main table "setDelegate:" :void 0)
    (kiln-c:objc-recorder-answer o "numberOfRowsInTableView:" n)
    (kiln-c:objc-recorder-answer o "tableView:objectValueForTableColumn:row:" 0)
    (kiln-c:objc-recorder-answer o "tableView:viewForTableColumn:row:" cells :index-arg 4 :count n)
    (kiln-c:objc-recorder-answer o "tableView:isGroupRow:" groups :index-arg 3 :count n)
    (kiln-c:objc-recorder-answer o "tableView:shouldSelectRow:" selectable :index-arg 3 :count n)
    (kiln-c:objc-recorder-answer o "tableView:rowActionsForRow:edge:" actions :index-arg 3 :count n)
    (main table "setRowHeight:" :void (if (some #'third rows) 46d0 32d0))
    (main table "setDataSource:" :void o)
    (main table "setDelegate:" :void o)
    (main table "reloadData" :void)
    (setf (lstate-rows l) rows (lstate-shown l) shown
          (lstate-mem l) (list cells groups selectable actions) (lstate-objects l) views)
    (mapc #'kiln-c:c-free old-mem)
    (mapc #'kiln-c:objc-release old-objects)))

(defun %list-selected (table)
  "The row clicked in TABLE: (:select h index), and the selection let go."
  (let* ((h (gethash table *tables*)) (l (and h (gethash h *lists*))))
    (when l
      (let* ((i (kiln-c:objc-send table "selectedRow" :s64)) (row (and (>= i 0) (nth i (lstate-shown l)))))
        (when (and row (not (eq (first row) :header)))
          (main table "deselectAll:" :void 0)
          (%deliver :select h (first row)))))))

(defun %list-delete (h index)
  (let ((l (gethash h *lists*)))
    (when l
      (%list-load h (remove index (lstate-rows l) :key #'first))
      (%deliver :delete h index))))

(defui "ui_list_new" (x y w h)
  (let* ((scroll (%new-frame "NSScrollView" x y w h))
         (table (%new "NSTableView"))
         (column (with-objects ((id (%string "row"))) (%new "NSTableColumn" "initWithIdentifier:" id)))
         (o (kiln-c:objc-recorder (%source-class) 16 :answers 7)))
    (main scroll "setHasVerticalScroller:" :void 1)
    (main scroll "setDrawsBackground:" :void 0)
    (main column "setWidth:" :void (%d w))
    (main column "setResizingMask:" :void 1)                          ; autoresizing
    (main table "addTableColumn:" :void column)
    (main table "setColumnAutoresizingStyle:" :void 5)                ; the first column only
    (main table "setHeaderView:" :void 0)
    (with-objects ((clear (%named-color "clearColor"))) (main table "setBackgroundColor:" :void clear))
    (main table "setStyle:" :void 4)                                   ; plain
    (main scroll "setDocumentView:" :void table)
    ;; the selection's news to our target (the source answers; it records nothing)
    (main (main (%cls "NSNotificationCenter") "defaultCenter" :pointer) "addObserver:selector:name:object:" :void
          (%target) (kiln-c:objc-sel "tableViewSelectionDidChange:")
          (kiln-c:c-variable "NSTableViewSelectionDidChangeNotification") table)
    (let ((handle (%adopt scroll :list)))
      (setf (gethash handle *lists*) (%make-lstate :handle handle :source o :table table)
            (gethash table *tables*) handle)
      (%keep handle column)
      (%list-load handle '())
      handle)))

(defui "ui_list_set_data" (h p n)
  (when (gethash h *lists*) (%list-load h (%rows-of (%term p n))))
  0)

(defui "ui_list_editing" (h on)
  (let ((l (gethash h *lists*)))
    (when l
      (setf (lstate-editing l) (/= on 0))
      (%list-load h (lstate-rows l)))
    0))

(defui "ui_list_actions" (h p n)
  ;; a row's actions: the trackpad's swipe (trailing), each an NSTableViewRowAction whose handler records which
  (let ((l (gethash h *lists*)))
    (when l
      (let* ((titles (%titles p n))
             (b (%completion (lambda (action &rest more) (declare (ignore more))
                               (let ((i (position action (lstate-action-objects l))))
                                 (when i (%deliver :rowaction h i))))))
             (objects (loop for title in titles
                            collect (with-objects ((s (%string title)))
                                      (main (%cls "NSTableViewRowAction") "rowActionWithStyle:title:handler:" :retained 0 s b)))))
        (mapc #'kiln-c:objc-release (lstate-action-objects l))
        (when (lstate-actions l) (kiln-c:objc-release (lstate-actions l)))
        (setf (lstate-action-objects l) objects
              (lstate-actions l) (if objects (%array objects) nil))
        (%list-load h (lstate-rows l))))
    0))

(defui "ui_refresh_on" (h) (if (gethash h *lists*) 1 0))
(defui "ui_send_refresh" (h) (%deliver :refresh h) 0)

;;; ---- containers, pickers, grids, menus -------------------------------------------------------------------------

(defui "ui_search_bar_new" (p n x y w h)
  (let ((v (%new-frame "NSSearchField" x y w h)))
    (with-objects ((s (%string (%text p n)))) (main v "setPlaceholderString:" :void s))
    (let ((handle (%adopt v :field)))
      (%on-text handle v)
      handle)))

(defun %stack (axis spacing x y w h)
  "An NSStackView (+1): AXIS 1 a row, else a column."
  (let ((v (%new-frame "NSStackView" x y w h)))
    (main v "setOrientation:" :void (if (= axis 1) 0 1))
    (main v "setSpacing:" :void (%d spacing))
    (main v "setAlignment:" :void (if (= axis 1) 10 5))               ; centre y, or leading
    v))

(defui "ui_toolbar_new" (p n x y w h)
  (let* ((bar (%stack 1 8 x y w h)) (handle (%adopt bar :toolbar)))
    (main bar "setDistribution:" :void 3)                             ; equal spacing
    (main bar "setEdgeInsets:" :void 0d0 16d0 0d0 16d0)
    (%layer-color bar #x1f1f1f)
    (loop for title in (%titles p n) for i from 0
          do (let ((b (%button title 13)) (index i))
               (%on-action b (lambda (s) (declare (ignore s)) (%deliver :select handle index)))
               (main bar "addArrangedSubview:" :void b)
               (kiln-c:objc-release b)))
    handle))

(defui "ui_picker_new" (p n x y w h)
  (let ((v (%new "NSPopUpButton" "initWithFrame:pullsDown:" (%d x) (%d y) (%d (min w 240)) 28d0 0)))
    (with-objects ((titles (%string-array (%titles p n)))) (main v "addItemsWithTitles:" :void titles))
    (let ((handle (%adopt v :picker)))
      (%on-action v (lambda (s) (%deliver :select handle (kiln-c:objc-send s "indexOfSelectedItem" :s64))))
      handle)))

(defui "ui_menu_button_new" (p n x y w h)
  (let ((v (%new "NSPopUpButton" "initWithFrame:pullsDown:" (%d x) (%d y) (%d w) (%d h) 1)))
    (with-objects ((first (%string "options"))) (main v "addItemWithTitle:" :void first))
    (with-objects ((titles (%string-array (%titles p n)))) (main v "addItemsWithTitles:" :void titles))
    (let ((handle (%adopt v :menu-button)))
      (%on-action v (lambda (s) (let ((i (1- (kiln-c:objc-send s "indexOfSelectedItem" :s64))))
                                  (when (>= i 0) (%deliver :menu handle i)))))
      handle)))

(defui "ui_color_well_new" (rgb x y w h)
  (let ((v (%new-frame "NSColorWell" x y w h)))
    (%set-color v "setColor:" rgb)
    (let ((handle (%adopt v :color-well)))
      (%on-action v (lambda (s) (%deliver :color handle (%rgb-of (kiln-c:objc-send s "color" :pointer)))))
      handle)))

(defui "ui_blur_new" (x y w h)
  (let ((v (%new-frame "NSVisualEffectView" x y w h))
        (content (%flipped 0 0 w h)))
    (main v "setMaterial:" :void 13)                                   ; HUD window
    (main v "setBlendingMode:" :void 1)                                ; within the window
    (main v "setState:" :void 1)                                       ; active
    (main content "setAutoresizingMask:" :void 18)                     ; width and height
    (main v "addSubview:" :void content)
    (let ((handle (%adopt v :blur)))
      (%keep handle content)
      (%container handle content :subview)
      handle)))

(defui "ui_grid_new" (p n x y w h)
  (let* ((grid (%flipped x y w h)) (handle (%adopt grid :grid)) (per (max 1 (floor (+ w 8) 108))))
    (loop for title in (%titles p n) for i from 0
          do (let ((b (%button title 10)) (index i))
               (%frame b (* 108 (mod i per)) (* 68 (floor i per)) 100 60)
               (%on-action b (lambda (s) (declare (ignore s)) (%deliver :select handle index)))
               (main grid "addSubview:" :void b)
               (kiln-c:objc-release b)))
    handle))

;;; A NAVIGATION BAR: Back on the left (shown with more than one item), the top item's title, its right button
(defui "ui_nav_bar_new" (x y w h)
  (let* ((bar (%flipped x y w h))
         (back (%button "‹ Back" 13)) (right (%button "" 13))
         (title (%label "" 96 (/ (- h 22) 2d0) (max 0 (- w 192)) 22 :size 16d0)))
    (%set-font title 16d0 0.4d0)
    (main title "setAlignment:" :void 1)                               ; centre
    (%layer-color bar #x1a1a1a)
    (%frame back 8 (/ (- h 24) 2d0) 80 24)
    (%frame right (- w 88) (/ (- h 24) 2d0) 80 24)
    (main right "setAutoresizingMask:" :void 1)                        ; its left margin grows
    (main title "setAutoresizingMask:" :void 2)                        ; its width grows
    (dolist (v (list back title right)) (main bar "addSubview:" :void v))
    (let ((handle (%adopt bar :nav-bar (list '() back title right))))
      (%on-action back (lambda (s) (declare (ignore s))
                         (when (> (length (first (%extra handle))) 1)
                           (pop (first (%extra handle)))
                           (%nav-show handle)
                           (%deliver :pop handle))))
      (%on-action right (lambda (s) (declare (ignore s)) (%deliver :navtap handle)))
      (%nav-show handle)
      handle)))

(defun %nav-show (h)
  (destructuring-bind (items back title right) (%extra h)
    (let ((top (first items)))
      (with-objects ((s (%string (or (first top) "")))) (main title "setStringValue:" :void s))
      (main back "setHidden:" :void (if (< (length items) 2) 1 0))
      (with-objects ((s (%string (or (second top) "")))) (main right "setTitle:" :void s))
      (main right "setHidden:" :void (if (plusp (length (or (second top) ""))) 0 1)))))

(defui "ui_nav_push" (h tp tn rp rn)
  (when (eq (%kind h) :nav-bar)
    (push (list (%text tp tn) (%text rp rn)) (first (%extra h)))
    (%nav-show h))
  0)

(defui "ui_nav_pop" (h)
  (when (and (eq (%kind h) :nav-bar) (> (length (first (%extra h))) 1))
    (pop (first (%extra h)))
    (%nav-show h)
    (%deliver :pop h))
  0)

(defun %menu-of (titles fn)
  "An NSMenu (+1) of TITLES: choosing the i-th calls FN with i."
  (let ((menu (%new "NSMenu")))
    (loop for title in titles for i from 0
          do (let ((item (with-objects ((s (%string title)) (k (%string "")))
                           (%new "NSMenuItem" "initWithTitle:action:keyEquivalent:" s 0 k)))
                   (index i))
               (%on-action item (lambda (s) (declare (ignore s)) (funcall fn index)))
               (main menu "addItem:" :void item)
               (kiln-c:objc-release item)))
    menu))

(defui "ui_context_menu_on" (h p n)
  (let ((v (%view h)))
    (if (null v)
        0
        (let ((menu (%menu-of (%titles p n) (lambda (i) (%deliver :context h i)))))
          (main v "setMenu:" :void menu)
          (%keep h menu)
          1))))

;;; ---- animation -------------------------------------------------------------------------------------------------

(defun %animate (ms changes &optional done)
  "CHANGES (a function, run on the main thread inside an animation group, its context given) over MS; DONE (a
   function) a frame after it finishes."
  (main (%cls "NSAnimationContext") "runAnimationGroup:completionHandler:" :void
        (kiln-c:c-closure-block (lambda (xs ds) (declare (ignore ds))
                                  (let ((context (second xs)))
                                    (main context "setDuration:" :void (/ ms 1000d0))
                                    (funcall changes))
                                  0)
                                :once t)
        (if done (%completion (lambda (&rest args) (declare (ignore args)) (funcall done))) 0)))

(defui "ui_animate_to" (h x y w hh ms)
  (let ((v (%view h)))
    (when v
      (%animate ms (lambda () (main (main v "animator" :pointer) "setFrame:" :void (%d x) (%d y) (%d w) (%d hh)))))
    0))

(defui "ui_fade_to" (h percent ms)
  (let ((v (%view h)))
    (when v
      (%animate ms (lambda () (main (main v "animator" :pointer) "setAlphaValue:" :void (/ (min percent 100) 100d0)))
                (lambda () (%deliver :fade h))))
    0))

(defui "ui_shape_new" (kind x y w h rgb)
  (let* ((v (%flipped x y w h)) (shape (%new "CAShapeLayer"))
         (path (if (zerop kind)
                   (kiln-c:c-call "CGPathCreateWithEllipseInRect" :pointer 0d0 0d0 (%d w) (%d h) 0)
                   (kiln-c:c-call "CGPathCreateWithRoundedRect" :pointer 0d0 0d0 (%d w) (%d h) 16d0 16d0 0))))
    (main v "setWantsLayer:" :void 1)
    (main shape "setPath:" :void path)
    (kiln-c:c-call "CGPathRelease" :void path)
    (with-objects ((c (%color rgb))) (%cg-set shape "setFillColor:" c))
    (main (main v "layer" :pointer) "addSublayer:" :void shape)
    (kiln-c:objc-release shape)
    (%adopt v :shape)))

;;; ---- sharing, accessibility, feedback ---------------------------------------------------------------------------

(defun %share-class ()
  (kiln-c:objc-define-recorder-class
   "ModusMacShareDelegate" "NSSharingServicePickerDelegate"
   '(("sharingServicePicker:didChooseSharingService:" . "v@:@@"))))

(defvar *shares* '() "(delegate reader handle) each")

(defun %poll-shares ()
  (dolist (s *shares*)
    (destructuring-bind (o reader h) s
      (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring o) reader))
        (%deliver :share h (if (zerop (fourth call)) 0 1))
        (kiln-c:objc-release-recorded call)))))

(defui "ui_share_present" (p n)
  (let ((root (%root)))
    (if (zerop root)
        0
        (let* ((h (%mint)) (o (kiln-c:objc-recorder (%share-class) 8))
               (picker (with-objects ((s (%string (%text p n))))
                         (with-objects ((items (%array (list s))))
                           (%new "NSSharingServicePicker" "initWithItems:" items)))))
          (main picker "setDelegate:" :void o)
          (push (list o (kiln-c:make-ring-reader) h) *shares*)
          (%target)
          (multiple-value-bind (bx by bw bh) (main root "bounds" :doubles)
            (main picker "showRelativeToRect:ofView:preferredEdge:" :void
                  (+ bx (/ bw 2)) (+ by (/ bh 2)) 1d0 1d0 root 1))           ; NSRectEdgeMinY
          h))))

(defui "ui_set_accessibility" (h p n)
  (let ((v (%view h)))
    (when v (with-objects ((s (%string (%text p n)))) (main v "setAccessibilityLabel:" :void s)))
    0))

(defui "ui_announce" (p n)
  (with-objects ((s (%string (%text p n)))
                 (info (main (%cls "NSMutableDictionary") "dictionary" :retained)))
    (main info "setObject:forKey:" :void s (kiln-c:c-variable "NSAccessibilityAnnouncementKey"))
    (with-objects ((high (main (%cls "NSNumber") "numberWithLongLong:" :retained 90)))   ; NSAccessibilityPriorityHigh
      (main info "setObject:forKey:" :void high (kiln-c:c-variable "NSAccessibilityPriorityKey")))
    (kiln-c:c-call-main "NSAccessibilityPostNotificationWithUserInfo" :void
                        (main (%cls "NSApplication") "sharedApplication" :pointer)
                        (kiln-c:c-variable "NSAccessibilityAnnouncementRequestedNotification") info))
  0)

(defui "ui_haptic" (style)
  (main (main (%cls "NSHapticFeedbackManager") "defaultPerformer" :pointer) "performFeedbackPattern:performanceTime:"
        :void (case style (0 0) (1 1) (t 2)) 1)                        ; generic, alignment, level change; now
  0)

;;; ---- plain views -----------------------------------------------------------------------------------------------------

(defui "ui_unavailable_new" (p n x y w h)
  (let* ((image (with-objects ((tray (%symbol-image "tray")))
                  (main (%cls "NSImageView") "imageViewWithImage:" :retained tray)))
         (title (%label (%text p n) 0 0 w 22 :size 17d0))
         (detail (%label "Nothing here yet." 0 0 w 18 :size 13d0 :rgb #xd3d3d3 :wrap t)))
    (%set-color image "setContentTintColor:" #xd3d3d3)
    (with-objects ((config (main (%cls "NSImageSymbolConfiguration") "configurationWithPointSize:weight:" :retained 36d0 0d0)))
      (main image "setSymbolConfiguration:" :void config))
    (%set-font title 17d0 0.4d0)
    (main detail "setAlignment:" :void 1)
    (with-objects ((views (%array (list image title detail))))
      (let ((stack (main (%cls "NSStackView") "stackViewWithViews:" :retained views)))
        (mapc #'kiln-c:objc-release (list image title detail))
        (main stack "setOrientation:" :void 1)
        (main stack "setAlignment:" :void 9)                           ; centre x
        (main stack "setSpacing:" :void 8d0)
        (%frame stack x y w h)
        (%adopt stack :unavailable)))))

(defui "ui_panel_new" (x y w h rgb)
  (let* ((full (zerop w))
         (panel (if full
                    (multiple-value-bind (bx by bw bh) (main (%root) "bounds" :doubles)
                      (declare (ignore bx by))
                      (%flipped x y bw bh))
                    (%flipped x y w h))))
    (%layer-color panel rgb)
    (when full (main panel "setAutoresizingMask:" :void 18))
    (%adopt panel :panel)))

(defui "ui_stack_new" (axis spacing x y w h)
  (let* ((v (%stack axis spacing x y w h)) (handle (%adopt v :stack)))
    (%container handle v :arranged)
    handle))

(defun %constrain (a-anchor b-anchor &optional constant)
  "A-ANCHOR equal to B-ANCHOR (CONSTANT points on), active -- the anchors and the constraint held across the calls."
  (let ((c (if constant
               (main a-anchor "constraintEqualToAnchor:constant:" :retained b-anchor (%d constant))
               (main a-anchor "constraintEqualToAnchor:" :retained b-anchor))))
    (main c "setActive:" :void 1)
    (mapc #'kiln-c:objc-release (list c a-anchor b-anchor))))

(defun %pin (a sel b &optional (constant 0d0))
  "A's anchor SEL equal to B's, CONSTANT points on, active."
  (%constrain (main a sel :retained) (main b sel :retained) constant))

(defui "ui_scroll_new" (x y w h)
  ;; a scroll view whose document is a column of views (UI_ADD's), as wide as the scroll view, as tall as they are
  (let* ((scroll (%new-frame "NSScrollView" x y w h))
         (document (%flipped 0 0 w h))
         (content (%stack 0 12 0 0 w h))
         (clip (main scroll "contentView" :pointer)))
    (main scroll "setHasVerticalScroller:" :void 1)
    (main scroll "setDrawsBackground:" :void 0)
    (main document "setTranslatesAutoresizingMaskIntoConstraints:" :void 0)
    (main content "setTranslatesAutoresizingMaskIntoConstraints:" :void 0)
    (main scroll "setDocumentView:" :void document)
    (main document "addSubview:" :void content)
    (%pin document "topAnchor" clip)
    (%pin document "leadingAnchor" clip)
    (%constrain (main document "widthAnchor" :retained) (main clip "widthAnchor" :retained))
    (%pin content "topAnchor" document 12d0)
    (%pin content "bottomAnchor" document -12d0)
    (%pin content "leadingAnchor" document 12d0)
    (%pin content "trailingAnchor" document -12d0)
    (let ((handle (%adopt scroll :scroll)))
      (%keep handle document) (%keep handle content)
      (%container handle content :arranged)
      handle)))

(defui "ui_image_new" (p n x y w h)
  (let ((v (%new-frame "NSImageView" x y w h)))
    (with-objects ((image (%symbol-image (%text p n)))) (main v "setImage:" :void image))
    (%set-color v "setContentTintColor:" #xffffff)
    (main v "setImageScaling:" :void 3)                                ; proportionally up or down
    (with-objects ((config (main (%cls "NSImageSymbolConfiguration") "configurationWithPointSize:weight:" :retained
                                 (* 0.8d0 (min w h)) 0d0)))
      (main v "setSymbolConfiguration:" :void config))
    (%adopt v :image)))

(defui "ui_add" (parent child)
  (let ((c (%view child)) (inside (gethash parent *containers*)))
    (when c
      (cond ((null inside) (let ((p (%view parent))) (when p (main p "addSubview:" :void c))))
            ((eq (cdr inside) :arranged) (main (car inside) "addArrangedSubview:" :void c))
            ((eq (cdr inside) :fill)
             (main (car inside) "addSubview:" :void c)
             (when (= 18 (logand 18 (main c "autoresizingMask" :u64)))
               (multiple-value-bind (bx by bw bh) (main (car inside) "bounds" :doubles) (%frame c bx by bw bh))))
            (t (main (car inside) "addSubview:" :void c))))
    0))

(defui "ui_set_text" (h p n)
  (let ((s (%text p n)) (tv (gethash h *text-views*)) (v (%view h)))
    (with-objects ((ns (%string s)))
      (cond (tv (main tv "setString:" :void ns))
            ((null v))
            ((eq (%kind h) :button) (main v "setTitle:" :void ns))
            (t (main v "setStringValue:" :void ns)
               (when (gethash h *pixel-labels*) (%fit-pixel h)))))
    0))

(defui "ui_set_value" (h value)
  (let ((v (%view h)))
    (when v
      (case (%kind h)
        (:switch (main v "setState:" :void (if (zerop value) 0 1)))
        ((:slider :stepper) (main v "setDoubleValue:" :void (%d value)))
        (:progress (main v "setDoubleValue:" :void (%d (min value 100))))
        (:spinner (main v (if (zerop value) "stopAnimation:" "startAnimation:") :void 0))
        (:page (setf (second (%extra h)) value) (%dots-show h))
        (:date (with-objects ((date (%date value))) (main v "setDateValue:" :void date)))
        ((:picker :menu-button) (main v "selectItemAtIndex:" :void value))
        (:color-well (%set-color v "setColor:" value))
        (:segments (main v "setSelectedSegment:" :void value))))
    0))

(defui "ui_text_value" (h buf cap)
  (let* ((tv (gethash h *text-views*)) (v (%view h))
         (text (cond (tv (%lisp-text (main tv "string" :pointer)))
                     ((and v (member (%kind h) '(:field :label))) (%lisp-text (main v "stringValue" :pointer)))
                     (t "")))
         (bytes (seal:utf8-encode text)))
    (when (and (vectorp buf) (plusp (length bytes)) (<= (length bytes) cap))
      (replace buf bytes))
    (length bytes)))

(defui "ui_set_frame" (h x y w hh)
  (let ((v (%view h))) (when v (%frame v x y w hh)) 0))


(defun %pixelate (v size)
  "V drawn coarse, its text's pixels SIZE/24 points across."
  (main v "setWantsLayer:" :void 1)
  (let ((layer (main v "layer" :pointer))
        (pixel (max (/ 1d0 (max 1 (kiln-mac-host::s%-scale kiln-mac-host::*screen*))) (/ size 24d0))))
    (main layer "setShouldRasterize:" :void 1)
    (main layer "setRasterizationScale:" :void (/ 1d0 pixel))
    (main layer "setMagnificationFilter:" :void (kiln-c:c-variable "kCAFilterNearest"))
    (main layer "setMinificationFilter:" :void (kiln-c:c-variable "kCAFilterNearest"))))

(defun %fit-pixel (h)
  "A pixel label's font: monospaced, shrunk (to half at most) until its text fits its width."
  (destructuring-bind (size weight) (gethash h *pixel-labels*)
    (let* ((v (%view h)) (room (- (third (multiple-value-list (main v "bounds" :doubles))) 2))
           (s size) (text (main v "stringValue" :retained)))
      (flet ((font (s) (main (%cls "NSFont") "monospacedSystemFontOfSize:weight:" :retained (%d s) (%d weight))))
        (loop
          (let ((f (font s)))
            (let ((width (with-objects ((attrs (main (%cls "NSMutableDictionary") "dictionary" :retained)))
                           (main attrs "setObject:forKey:" :void f (kiln-c:c-variable "NSFontAttributeName"))
                           (main text "sizeWithAttributes:" :doubles attrs))))
              (if (or (<= room 0) (<= s (* size 0.5)) (<= width room))
                  (progn (main v "setFont:" :void f) (kiln-c:objc-release f) (return))
                  (progn (kiln-c:objc-release f) (decf s 0.5d0)))))))
      (kiln-c:objc-release text)
      (%pixelate v s))))

(defui "ui_label_style" (h size rgb weight align)
  (let ((v (%view h)) (s (%d (max size 1))))
    (when v
      (if (>= weight 10)
          (progn (setf (gethash h *pixel-labels*) (list s (if (= weight 10) 0.4d0 0.56d0)))
                 (%fit-pixel h))
          (with-objects ((font (if (= weight 4)
                                   (main (%cls "NSFont") "monospacedDigitSystemFontOfSize:weight:" :retained s 0.4d0)
                                   (%font s (svref #(0d0 0.3d0 0.4d0 0.56d0 0.4d0) (min weight 4))))))
            (main v "setFont:" :void font)))
      (%set-color v "setTextColor:" rgb)
      (main v "setAlignment:" :void (case align (1 1) (2 2) (t 0)))    ; left, centre, right
      1)))

(defui "ui_pixelate" (h k)
  (let ((v (%view h)))
    (when v
      (main v "setWantsLayer:" :void 1)
      (let ((layer (main v "layer" :pointer)))
        (main layer "setShouldRasterize:" :void 1)
        (main layer "setRasterizationScale:" :void (/ 10d0 (max k 10)))
        (main layer "setMagnificationFilter:" :void (kiln-c:c-variable "kCAFilterNearest"))
        (main layer "setMinificationFilter:" :void (kiln-c:c-variable "kCAFilterNearest")))
      1)))

(defui "ui_view_border" (h width rgb radius)
  (let ((v (%view h)))
    (when v
      (main v "setWantsLayer:" :void 1)
      (let ((layer (main v "layer" :pointer)))
        (main layer "setBorderWidth:" :void (%d width))
        (with-objects ((c (%color rgb))) (%cg-set layer "setBorderColor:" c))
        (main layer "setCornerRadius:" :void (%d radius)))
      1)))

(defui "ui_remove" (h)
  (if (%gpu-view h)                                 ; a GPU view: off the screen, its layer and depth let go
      (progn (funcall (find-symbol "%D-REMOVE" "KILN-GPU") h) 0)
      (%remove h)))

(defun %remove (h)
  (let ((v (%view h)))
    (when v
      (main v "removeFromSuperview" :void)
      (dolist (a (gethash h *attached*)) (main a "removeFromSuperview" :void) (kiln-c:objc-release a))
      (mapc #'kiln-c:objc-release (gethash h *kept*))
      (dolist (table (list *attached* *kept* *containers* *text-views* *pixel-labels* *lists*)) (remhash h table))
      (remhash v *handles*) (remhash h *views*)
      (kiln-c:objc-release v))
    0))

(defui "ui_send_tap" (h)
  (let ((v (%view h))) (when (and v (eq (%kind h) :button)) (main v "performClick:" :void 0)) 0))

(defui "ui_resign" ()
  (let ((root (%root)))
    (unless (zerop root) (main (main root "window" :pointer) "makeFirstResponder:" :bool root))
    0))

(defun %root-size ()
  (let ((root (%root)))
    (if (zerop root) (values 0 0)
        (multiple-value-bind (x y w h) (main root "bounds" :doubles) (declare (ignore x y)) (values (floor w) (floor h))))))

(defui "ui_screen_width" () (nth-value 0 (%root-size)))
(defui "ui_screen_height" () (nth-value 1 (%root-size)))
(defui "ui_safe_area_top" () 0)

(defui "app_quit" ()
  (main (main (%cls "NSApplication") "sharedApplication" :pointer) "terminate:" :void 0)
  1)

(setf *pollers* (list '%poll-blocks '%poll-shares))

) ; #+kiln-c
