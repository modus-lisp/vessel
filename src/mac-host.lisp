;;;; mac-host.lisp -- the Mac's window, its pixels, the mouse, the keys and the menu bar, made by the image itself: what
;;;; modus's host/macos/modus-ui-mac.m did in Objective-C and host/macos/swift/MacWindow.swift and MacChrome.swift did
;;;; in Swift, here in Lisp by C-CALL, for the host built with no Apple tool (modus's host/macos/shim-mac.lisp,
;;;; mvm/build-mac-app.lisp).  That host keeps only what must be native -- AppKit started beside the image, the app's
;;;; delegate, the frame clock, the pixel loops, the mailbox -- and this makes the rest.
;;;;
;;;; The image's pseudo-syscalls stay as they were (ios.lisp's %KILN-SYS): 1001, 1004 and 1006 are answered here, the
;;;; pasteboard (1007) and what was opened with the app (1009) too, and 1002, 1003, 1005 and 1008 still go to the host,
;;;; which draws into the surface made here.  The Mac's own calls -- kiln-mac's window_*, menu_*, status_item_*,
;;;; dock_*, mac_on_quit -- are answered here by name, ahead of SWIFT-CALL, and their events (MENU, STATUS, OPENED,
;;;; DROPPED, APPSTATE, QUIT) delivered to kiln-swift's handlers each frame, as the Swift side's were.
;;;;
;;;; It answers only where the host says it is that host (1050, the application: an older host's ENOSYS leaves
;;;; everything to modus-ui-mac.m and Swift, as before).  Load after darwin-c.lisp and mac-window.lisp.
;;;;
;;;; Not here yet: the native components over the desk (ui_*, app_*: modus's ModusSwiftMac.swift, NativeMac.swift),
;;;; more windows (window_new) and glass panels, which hold them, and printing the window.

(defpackage #:kiln-mac-host
  (:use #:cl)
  (:export #:active-p #:take-opened #:copy-text #:root-view))

(in-package #:kiln-mac-host)

#+kiln-c
(progn

(defun %raw (n &optional (a 0) (b 0) (c 0) (d 0)) (modus-int::%gc-safe-block-6 n a b c d))

(defvar *probe* (make-array 2 :initial-element 0) "whether this host is the Lisp-built one, and in which process")

(defun active-p ()
  "True where the host is modus's toolchain-free one (it answers 1050) on a Mac (AppKit, not UIKit): the window is
   this file's to make.  (The phone's is darwin-host.lisp's; a world for both loads both.)"
  (let ((here (kiln-c::%lookup "dlsym")) (cell *probe*))
    (unless (= (svref cell 1) here)
      (setf (svref cell 0) (if (and (zerop (kiln-c:objc-class "UIApplication")) (plusp (kiln-c:objc-class "NSApplication"))
                                    (>= (%raw 1050) 0))
                               1 -1)
            (svref cell 1) here))
    (plusp (svref cell 0))))

(defmacro with-objects ((&rest bindings) &body body)
  `(let ,bindings (unwind-protect (progn ,@body) (mapc #'kiln-c:objc-release (list ,@(mapcar #'first bindings))))))

(defmacro m (object selector return &rest args) `(kiln-c:objc-send-main ,object ,selector ,return ,@args))
(defmacro e (object selector return &rest args) `(kiln-c:objc-send ,object ,selector ,return ,@args))
(defun %cls (name) (kiln-c:objc-class name))
(defun %ns (text) (kiln-c:objc-retain (kiln-c:with-autorelease-pool () (kiln-c:objc-retain (kiln-c:objc-string text)))))
(defun %lisp-text (ns) (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))
(defun %app () (m (%cls "NSApplication") "sharedApplication" :pointer))

;;; ---- the state, and the events the image reads (1004): modus-ui-mac.m's words ------------------------------------

(defstruct (screen (:conc-name s%-)) (w 0) (h 0) (cap 0) (scale 2) (top 0) surface base stride view layer window
  (events (make-array 512 :initial-element 0)) (head 0) (tail 0) (opened '()) ready
  (buttons 0) (modifiers 0) (moving nil) (locked nil) (cursor 0) (acc-x 0d0) (acc-y 0d0))

(defvar *screen* (make-screen))

(defun %push (word)
  "WORD queued for the image.  A resize (6) or a hover (5) replaces one of its kind still waiting at the end: only the
   latest matters, and a drag of the window's edge sends dozens."
  (let* ((s *screen*) (type (ldb (byte 8 40) word)) (ev (s%-events s)))
    (if (and (member type '(5 6)) (/= (s%-tail s) (s%-head s))
             (= type (ldb (byte 8 40) (svref ev (mod (1- (s%-tail s)) 512)))))
        (setf (svref ev (mod (1- (s%-tail s)) 512)) word)
        (when (< (- (s%-tail s) (s%-head s)) 512)
          (setf (svref ev (mod (s%-tail s) 512)) word)
          (incf (s%-tail s))))))

(defun %clamp (v hi) (max 0 (min (1- hi) v)))

(defun %pixel (view event)
  "EVENT's place in VIEW, in pixels (the view is flipped: y grows down).  Converted on the main thread: the view says
   it is flipped by a Lisp method, which this, the image's own thread, cannot be asked."
  (multiple-value-bind (wx wy) (e event "locationInWindow" :doubles)
    (multiple-value-bind (x y) (m view "convertPoint:fromView:" :doubles wx wy 0)
      (let ((scale (s%-scale *screen*)))
        (values (floor (* x scale)) (floor (* y scale)))))))

(defun %push-pointer (type x y)
  (let ((s *screen*))
    (%push (logior (ash type 40) (ash (%clamp y (s%-h s)) 20) (%clamp x (s%-w s))))))

(defun %push-mask (mask x y)
  "The buttons held, X11's mask (1 left, 2 middle, 4 right; 8 16 32 64 a wheel's notch), at X Y: type 12."
  (let ((s *screen*))
    (%push (logior (ash (logand mask #xFF) 48) (ash 12 40) (ash (%clamp y (s%-h s)) 20) (%clamp x (s%-w s))))))

(defun %push-motion (dx dy)
  "The locked pointer's move (type 13): DX in the low 20 bits, DY in the next, two's complement, points."
  (let ((x (round dx)) (y (round dy)))
    (unless (and (zerop x) (zerop y))
      (%push (logior (ash 13 40) (ash (logand y #xFFFFF) 20) (logand x #xFFFFF))))))

(defun %push-gesture (kind phase amount)
  "A trackpad gesture (type 15): KIND 0 pinch, 1 rotation, 2 smart zoom, 3 swipe; PHASE 0 began, 1 changed, 2 ended."
  (%push (logior (ash 15 40) (ash (logand phase 3) 36) (ash (logand kind 15) 32) (logand (round amount) #xFFFFFFFF))))

(defun %phase (p) (cond ((logtest p 1) 0) ((logtest p (logior 8 16)) 2) (t 1)))   ; NSEventPhaseBegan, Ended|Cancelled

(defun %push-key (keysym &optional (type 4)) (%push (logior (ash type 40) keysym)))

;;; ---- keys --------------------------------------------------------------------------------------------------------

;; NSEventModifierFlag's: #x20000 Shift, #x40000 Control, #x80000 Option, #x100000 Command
(defparameter +modifier-keys+
  '((#.(ash 1 17) . #xffe1) (#.(ash 1 18) . #xffe3) (#.(ash 1 19) . #xffe9) (#.(ash 1 20) . #xffeb))
  "Shift, Control, Option, Command: their flags and the keysyms they are sent as (Shift_L Control_L Alt_L Super_L).")


(defun %set-modifiers (now)
  "Each modifier whose state changed, sent as its own press (8) or release (9)."
  (let ((s *screen*))
    (loop for (flag . keysym) in +modifier-keys+
          unless (eq (logtest now flag) (logtest (s%-modifiers s) flag))
            do (%push-key keysym (if (logtest now flag) 8 9)))
    (setf (s%-modifiers s) now)))

(defun %sync-modifiers (event)
  (%set-modifiers (logand (e event "modifierFlags" :u64) (reduce #'logior (mapcar #'car +modifier-keys+)))))

(defun %keysym (cp)
  (cond ((or (= cp 10) (= cp 13)) #xff0d)
        ((= cp 9) #xff09)
        ((<= #x20 cp #xff) cp)
        ((< #xff cp #x110000) (logior #x01000000 cp))
        (t 0)))

(defun %special-keysym (code)
  "The keys with no character, by their hardware code (the same on every layout); 0 for the rest."
  (case code ((36 76) #xff0d) (48 #xff09) (51 #xff08) (117 #xffff) (53 #xff1b)
    (123 #xff51) (124 #xff53) (125 #xff54) (126 #xff52) (t 0)))

(defun %keysym-of (event)
  "EVENT's keysym: by its code, or its one character -- the key's own with Control or Command held (c for Control-C,
   not the control code AppKit makes of it).  0: none, or more than one character."
  (let ((ks (%special-keysym (logand (e event "keyCode" :u64) #xFFFF))))
    (if (plusp ks)
        ks
        (let* ((chord (logtest (e event "modifierFlags" :u64) (logior #x100000 #x40000)))
               (text (%lisp-text (e event (if chord "charactersIgnoringModifiers" "characters") :pointer))))
          (if (= (length text) 1) (%keysym (char-code (char text 0))) 0)))))

(defun %type-text (text)
  "TEXT typed in: each character a press and its release (type 4)."
  (loop for ch across text
        for k = (%keysym (char-code ch))
        when (plusp k) do (%push-key k)))

(defun %key-down (event)
  (%sync-modifiers event)
  (let ((ks (%keysym-of event)) (command (logtest (e event "modifierFlags" :u64) #x100000)))
    (cond ((plusp ks)
           ;; AppKit sends no release of a key pressed with Command held: that one is pressed and released at once
           (unless (and command (e event "isARepeat" :bool)) (%push-key ks 8))
           (when command (%push-key ks 9)))
          (t (%type-text (%lisp-text (e event "characters" :pointer)))))))

(defun %key-up (event)
  (unless (logtest (e event "modifierFlags" :u64) #x100000)
    (let ((ks (%keysym-of event)))
      (when (plusp ks) (%push-key ks 9)))
    (%sync-modifiers event)))

(defun %command-chord (letter)
  "Command with LETTER, as the keys they are (Cut, Copy and Select All from the Edit menu, for the image's app)."
  (let ((held (logtest (s%-modifiers *screen*) #x100000)))
    (unless held (%push-key #xffeb 8))
    (%push-key letter 8) (%push-key letter 9)
    (unless held (%push-key #xffeb 9))))

(defun %paste ()
  "The clipboard's text typed in -- with Command up, or each character would be a Command key to the image."
  (let ((text (with-objects ((ns (m (m (%cls "NSPasteboard") "generalPasteboard" :pointer) "stringForType:" :retained
                                     (kiln-c:c-variable "NSPasteboardTypeString"))))
                (%lisp-text ns)))
        (held (logtest (s%-modifiers *screen*) #x100000)))
    (when (plusp (length text))
      (when held (%push-key #xffeb 9))
      (%type-text text)
      (when held (%push-key #xffeb 8)))))

;;; ---- the mouse ---------------------------------------------------------------------------------------------------

(defun %mouse (view event what)
  (let ((s *screen*))
    (case what
      (:down (if (logtest (e event "modifierFlags" :u64) #x100000)
                 ;; Command-drag moves the window (a full-bleed one has no title bar to take hold of)
                 (progn (setf (s%-moving s) t) (m (m view "window" :pointer) "performWindowDragWithEvent:" :void event))
                 (multiple-value-bind (x y) (%pixel view event)
                   (setf (s%-buttons s) (logior (s%-buttons s) 1))
                   (%push-pointer 1 x y))))
      (:drag (cond ((s%-locked s) (%push-motion (e event "deltaX" :double) (e event "deltaY" :double)))
                   ((s%-moving s))
                   (t (multiple-value-bind (x y) (%pixel view event) (%push-pointer 2 x y)))))
      (:up (if (s%-moving s)
               (setf (s%-moving s) nil)
               (multiple-value-bind (x y) (%pixel view event)
                 (setf (s%-buttons s) (logand (s%-buttons s) (lognot 1)))
                 (%push-pointer 3 x y))))
      (:move (cond ((s%-locked s) (%push-motion (e event "deltaX" :double) (e event "deltaY" :double)))
                   ((zerop (s%-buttons s))
                    (unless (zerop (s%-cursor s)) (m (%cursor) "set" :void))    ; the shape the image asked for
                    (multiple-value-bind (x y) (%pixel view event) (%push-pointer 5 x y))))))))

(defun %button (view event bit down)
  "The right (4) or middle (2) button, in the mask with whatever else is held."
  (let ((s *screen*))
    (setf (s%-buttons s) (if down (logior (s%-buttons s) bit) (logand (s%-buttons s) (lognot bit))))
    (multiple-value-bind (x y) (%pixel view event) (%push-mask (s%-buttons s) x y))))

(defun %scroll (view event)
  "The wheel's notches: a press and a release of its button each.  A mouse counts lines, a trackpad points (about 16
   to a notch); the sign is the person's own."
  (let* ((s *screen*) (per (if (e event "hasPreciseScrollingDeltas" :bool) 16d0 1d0)) (b (s%-buttons s)))
    (incf (s%-acc-y s) (/ (e event "scrollingDeltaY" :double) per))
    (incf (s%-acc-x s) (/ (e event "scrollingDeltaX" :double) per))
    (multiple-value-bind (x y) (%pixel view event)
      (flet ((notch (bit) (%push-mask (logior b bit) x y) (%push-mask b x y)))
        (loop while (>= (s%-acc-y s) 1) do (notch 8) (decf (s%-acc-y s)))
        (loop while (<= (s%-acc-y s) -1) do (notch 16) (incf (s%-acc-y s)))
        (loop while (>= (s%-acc-x s) 1) do (notch 32) (decf (s%-acc-x s)))
        (loop while (<= (s%-acc-x s) -1) do (notch 64) (incf (s%-acc-x s)))))))

(defun %swipe (event)
  (let ((dx (e event "deltaX" :double)) (dy (e event "deltaY" :double)))
    (let ((dir (cond ((plusp dx) 1) ((minusp dx) 2) ((plusp dy) 3) ((minusp dy) 4) (t 0))))
      (when (plusp dir) (%push-gesture 3 2 dir)))))

;;; THE POINTER'S SHAPE over the window: 0 arrow, 1 I-beam, 2 pointing hand, 3 open hand, 4 closed hand, 5 crosshair,
;;; 6 resize left-right, 7 resize up-down, 8 not allowed
(defparameter +cursors+ #("arrowCursor" "IBeamCursor" "pointingHandCursor" "openHandCursor" "closedHandCursor"
                          "crosshairCursor" "resizeLeftRightCursor" "resizeUpDownCursor" "operationNotAllowedCursor"))

(defun %cursor () (m (%cls "NSCursor") (svref +cursors+ (s%-cursor *screen*)) :pointer))

(defun pointer-shape (kind)
  (let ((s *screen*) (kind (if (<= 0 kind 8) kind 0)))
    (unless (= kind (s%-cursor s))
      (setf (s%-cursor s) kind)
      (let ((view (s%-view s)))
        (when view
          (unless (s%-locked s)                  ; and now, if the pointer is over the window already
            (multiple-value-bind (wx wy) (m (m view "window" :pointer) "mouseLocationOutsideOfEventStream" :doubles)
              (multiple-value-bind (x y) (m view "convertPoint:fromView:" :doubles wx wy 0)
                (multiple-value-bind (bx by bw bh) (m view "bounds" :doubles)
                  (when (and (<= bx x (+ bx bw)) (<= by y (+ by bh)))
                    (m (%cursor) "set" :void)))))))))
    1))

(defun pointer-lock (on)
  "A game's mouse-look: the pointer hidden and held still, its moves sent as motions; let go with the keyboard too."
  (let ((s *screen*))
    (unless (eq (and on t) (s%-locked s))
      (setf (s%-locked s) (and on t))
      (kiln-c:c-call-main "CGAssociateMouseAndMouseCursorPosition" :s32 (if on 0 1))
      (m (%cls "NSCursor") (if on "hide" "unhide") :void))
    1))

;;; ---- the window, its view, its delegate ----------------------------------------------------------------------------

(defun %const (v) (lambda (xs ds) (declare (ignore xs ds)) v))

(defmacro %on ((self event) &body body)
  "A method handler: SELF and the event (its first argument)."
  `(lambda (xs ds) (declare (ignore ds)) (let ((,self (first xs)) (,event (third xs))) (declare (ignorable ,self ,event)) ,@body) 0))

;;; CONSTANT ANSWERS WITH NO LISP.  AppKit asks a view whether it is flipped (and the like) constantly, from inside its
;;; layout and display; a Lisp method there has the main thread wait for the image, and run the image's queued calls
;;; as it waits -- which change the layout under the layout being done (seen: a corrupted heap, in NSISEngine).  So
;;; these are answered by methods that answer YES (NSObject's +accessInstanceVariablesDirectly) or NO (-isProxy)
;;; whatever they are sent to.  Lisp methods are kept for events, which AppKit sends from its event loop.
(defun %yes-imp ()
  (kiln-c:c-call "method_getImplementation" :pointer
                 (kiln-c:c-call "class_getClassMethod" :pointer (%cls "NSObject")
                                (kiln-c:objc-sel "accessInstanceVariablesDirectly"))))

(defun %no-imp ()
  (kiln-c:c-call "method_getImplementation" :pointer
                 (kiln-c:c-call "class_getInstanceMethod" :pointer (%cls "NSObject") (kiln-c:objc-sel "isProxy"))))

(defun constant-methods (class answers)
  "CLASS's methods ANSWERS -- (selector encoding yes) each -- answering YES (YES true) or NO, with no Lisp."
  (loop for (selector encoding yes) in answers
        do (kiln-c:c-call "class_addMethod" :bool class (kiln-c:objc-sel selector) (if yes (%yes-imp) (%no-imp))
                          (kiln-c::%octets encoding)))
  class)

(defun %view-class ()
  (or (let ((c (%cls "ModusLispMacView"))) (and (plusp c) c))
      (constant-methods
       (%view-class-methods)
       '(("isFlipped" "B@:" t)                                       ; y grows down, as the framebuffer does
         ("acceptsFirstResponder" "B@:" t)
         ("acceptsFirstMouse:" "B@:@" t)                             ; the first click on a window not key counts too
         ("wantsUpdateLayer" "B@:" nil)))))

(defun %view-class-methods ()
  (kiln-c:objc-define-class
   "ModusLispMacView" "NSView"
   (list (list "mouseDown:" "v@:@" (%on (v ev) (%mouse v ev :down)))
         (list "mouseDragged:" "v@:@" (%on (v ev) (%mouse v ev :drag)))
         (list "mouseUp:" "v@:@" (%on (v ev) (%mouse v ev :up)))
         (list "mouseMoved:" "v@:@" (%on (v ev) (%mouse v ev :move)))
         (list "rightMouseDown:" "v@:@" (%on (v ev) (%button v ev 4 t)))
         (list "rightMouseDragged:" "v@:@"
               (%on (v ev) (if (s%-locked *screen*)
                               (%push-motion (e ev "deltaX" :double) (e ev "deltaY" :double))
                               (%button v ev 4 t))))
         (list "rightMouseUp:" "v@:@" (%on (v ev) (%button v ev 4 nil)))
         (list "otherMouseDown:" "v@:@" (%on (v ev) (when (= 2 (e ev "buttonNumber" :s64)) (%button v ev 2 t))))
         (list "otherMouseDragged:" "v@:@" (%on (v ev) (when (= 2 (e ev "buttonNumber" :s64)) (%button v ev 2 t))))
         (list "otherMouseUp:" "v@:@" (%on (v ev) (when (= 2 (e ev "buttonNumber" :s64)) (%button v ev 2 nil))))
         (list "scrollWheel:" "v@:@" (%on (v ev) (%scroll v ev)))
         (list "magnifyWithEvent:" "v@:@"
               (%on (v ev) (%push-gesture 0 (%phase (e ev "phase" :u64)) (* 1000 (e ev "magnification" :double)))))
         (list "rotateWithEvent:" "v@:@"
               (%on (v ev) (%push-gesture 1 (%phase (e ev "phase" :u64)) (* 1000 (e ev "rotation" :float)))))
         (list "smartMagnifyWithEvent:" "v@:@" (%on (v ev) (%push-gesture 2 2 0)))
         (list "swipeWithEvent:" "v@:@" (%on (v ev) (%swipe ev)))
         (list "flagsChanged:" "v@:@" (%on (v ev) (%sync-modifiers ev)))
         (list "keyDown:" "v@:@" (%on (v ev) (%key-down ev)))
         (list "keyUp:" "v@:@" (%on (v ev) (%key-up ev)))
         ;; THE EDIT MENU's selectors: Paste types the clipboard in; Cut, Copy and Select All are their Command keys
         (list "paste:" "v@:@" (%on (v ev) (%paste)))
         (list "copy:" "v@:@" (%on (v ev) (%command-chord (char-code #\c))))
         (list "cut:" "v@:@" (%on (v ev) (%command-chord (char-code #\x))))
         (list "selectAll:" "v@:@" (%on (v ev) (%command-chord (char-code #\a))))
         ;; FILES DROPPED on the window: a DROPPED event each, as files opened with the app are OPENED
         (list "draggingEntered:" "Q@:@" (%const 1))                ; NSDragOperationCopy
         (list "performDragOperation:" "B@:@" (lambda (xs ds) (declare (ignore ds)) (%dropped (third xs)))))))

(defun %window-class ()
  "A window that can be key and main with no title bar too (a full-bleed one still takes the keys), with Close and
   Minimize of its own, so the Window menu's work when the buttons are hidden or gone."
  (kiln-c:objc-define-class
   "ModusLispWindow" "NSWindow"
   (list (list "canBecomeKeyWindow" "B@:" (%const t))
         (list "canBecomeMainWindow" "B@:" (%const t))
         (list "modusClose:" "v@:@" (%on (w ev) (m w "close" :void)))
         (list "modusMinimize:" "v@:@" (%on (w ev) (m w "miniaturize:" :void ev))))))

(defun %delegate-class ()
  (kiln-c:objc-define-class
   "ModusLispWindowDelegate" "NSObject"
   (list (list "windowDidResize:" "v@:@" (%on (d n) (refit)))
         (list "windowDidResignKey:" "v@:@" (%on (d n) (pointer-lock nil) (%set-modifiers 0))))
   '("NSWindowDelegate")))

(defun refit ()
  "The view's size in pixels, and how much of its top a transparent title bar covers; a change is a resize event."
  (let* ((s *screen*) (view (s%-view s)) (window (s%-window s)) (scale (s%-scale s)))
    (when view
      (multiple-value-bind (bx by bw bh) (m view "bounds" :doubles)
        (declare (ignore bx by))
        (let ((w (min (s%-cap s) (max 1 (floor (* bw scale))))) (h (min (s%-cap s) (max 1 (floor (* bh scale)))))
              (top (if (logtest (m window "styleMask" :u64) (ash 1 15))   ; NSWindowStyleMaskFullSizeContentView
                       (multiple-value-bind (cx cy cw ch) (m window "contentLayoutRect" :doubles)
                         (declare (ignore cx cy cw))
                         (max 0 (floor (* (- bh ch) scale))))
                       0)))
          (unless (and (= w (s%-w s)) (= h (s%-h s)) (= top (s%-top s)))
            (setf (s%-w s) w (s%-h s) h (s%-top s) top)
            (%raw 1053 w h)
            (%push (logior (ash 6 40) (ash h 20) w))))))))

(defun %number (n) (m (%cls "NSNumber") "numberWithLongLong:" :retained n))

(defun %surface (side)
  "An IOSurface SIDE x SIDE, 32-bit BGRA (retained): what the view shows and the host draws into."
  (let ((keys (list "kIOSurfaceWidth" "kIOSurfaceHeight" "kIOSurfaceBytesPerElement" "kIOSurfacePixelFormat"))
        (values (list (%number side) (%number side) (%number 4) (%number #x42475241))))   ; 'BGRA'
    (let ((dict (m (%cls "NSMutableDictionary") "dictionary" :retained)))
      (loop for k in keys for v in values do (m dict "setObject:forKey:" :void v (kiln-c:c-variable k)))
      (mapc #'kiln-c:objc-release values)
      (prog1 (kiln-c:c-call "IOSurfaceCreate" :pointer dict) (kiln-c:objc-release dict)))))

(defun %app-name ()
  (let ((name (with-objects ((key (%ns "CFBundleDisplayName")))
                (%lisp-text (m (m (%cls "NSBundle") "mainBundle" :pointer) "objectForInfoDictionaryKey:" :pointer key)))))
    (if (plusp (length name)) name "modus")))

(defun %menu-item (menu title action key &optional (mask #x100000))
  (with-objects ((ti (%ns title)) (k (%ns key)))
    (let ((item (m menu "addItemWithTitle:action:keyEquivalent:" :pointer ti (if action (kiln-c:objc-sel action) 0) k)))
      (unless (= mask #x100000) (m item "setKeyEquivalentModifierMask:" :void mask))
      item)))

(defun %submenu (bar title)
  (let ((item (m (m (%cls "NSMenuItem") "alloc" :pointer) "init" :pointer))
        (menu (with-objects ((ti (%ns title))) (m (m (%cls "NSMenu") "alloc" :pointer) "initWithTitle:" :pointer ti))))
    (m bar "addItem:" :void item)
    (m item "setSubmenu:" :void menu)
    menu))

(defun %menu-bar ()
  "The app's menu (Quit), Edit (Cut, Copy, Paste, Select All: the view's, and a native text field's own), and Window
   (Minimize, Close, Full Screen, whichever chrome the window has)."
  (let* ((bar (m (m (%cls "NSMenu") "alloc" :pointer) "init" :pointer))
         (name (%app-name))
         (app-menu (%submenu bar name))
         (edit (%submenu bar "Edit"))
         (window (%submenu bar "Window")))
    (%menu-item app-menu (format nil "Quit ~a" name) "terminate:" "q")
    (%menu-item edit "Cut" "cut:" "x")
    (%menu-item edit "Copy" "copy:" "c")
    (%menu-item edit "Paste" "paste:" "v")
    (%menu-item edit "Select All" "selectAll:" "a")
    (%menu-item window "Minimize" "modusMinimize:" "m")
    (%menu-item window "Close" "modusClose:" "w")
    (%menu-item window "Enter Full Screen" "toggleFullScreen:" "f" (logior #x100000 #x40000))
    (m (%app) "setWindowsMenu:" :void window)
    (m (%app) "setMainMenu:" :void bar)))

(defun %screens-cap (scale)
  "The surface's side: the largest screen's longer side, in pixels (the window can be made as large), at least the
   window's first size."
  (with-objects ((screens (m (%cls "NSScreen") "screens" :retained)))
    (let ((most 1280d0))
      (dotimes (i (m screens "count" :u64))
        (multiple-value-bind (x y w h) (m (m screens "objectAtIndex:" :pointer i) "frame" :doubles)
          (declare (ignore x y))
          (setf most (max most w h))))
      (* scale (ceiling most)))))

(defun ensure-screen ()
  "The window, made the first time it is asked for -- once AppKit has finished launching (the image starts before it)."
  (let ((s *screen*))
    (unless (s%-ready s)
      ;; this thread answers AppKit's questions from now on (the frame loop's, which says so again as it waits)
      (setf (svref kiln-c::*ui-thread* 0) (kiln-c:c-call "pthread_self" :pointer))
      (let ((app 0))
        (loop repeat 3000 until (plusp (setf app (%raw 1050))) do (sleep 0.01))
        (when (zerop app) (error "mac-host: AppKit did not finish launching"))
        (kiln-c:c-library "/System/Library/Frameworks/IOSurface.framework/IOSurface")
        (let* ((scale (max 1 (floor (m (m (%cls "NSScreen") "mainScreen" :pointer) "backingScaleFactor" :double))))
               (cap (%screens-cap scale))
               (surface (%surface cap))
               (want-w 1280d0) (want-h 800d0))
          (setf (s%-scale s) scale (s%-cap s) cap (s%-surface s) surface
                (s%-base s) (kiln-c:c-call "IOSurfaceGetBaseAddress" :pointer surface)
                (s%-stride s) (floor (kiln-c:c-call "IOSurfaceGetBytesPerRow" :u64 surface) 4))
          (%view-class) (%window-class) (%delegate-class)
          (let* ((window (m (m (%cls "ModusLispWindow") "alloc" :pointer) "initWithContentRect:styleMask:backing:defer:"
                            :pointer 0d0 0d0 want-w want-h 15 2 0))   ; titled closable miniaturizable resizable; buffered
                 (delegate (m (m (%cls "ModusLispWindowDelegate") "alloc" :pointer) "init" :pointer))
                 (view (m (m (%cls "ModusLispMacView") "alloc" :pointer) "initWithFrame:" :pointer 0d0 0d0 want-w want-h))
                 (layer 0))
            (with-objects ((title (%ns (%app-name)))) (m window "setTitle:" :void title))
            (m window "setDelegate:" :void delegate)
            (m window "setReleasedWhenClosed:" :void 0)
            (m window "setAcceptsMouseMovedEvents:" :void 1)                ; hover
            ;; full screen in any chrome: a borderless window is not offered it unless it asks
            (m window "setCollectionBehavior:" :void (logior (m window "collectionBehavior" :u64) 128))
            (m view "setWantsLayer:" :void 1)
            (m window "setContentView:" :void view)
            (setf layer (m view "layer" :pointer))
            (m layer "setMagnificationFilter:" :void (kiln-c:c-variable "kCAFilterNearest"))
            (m layer "setContentsScale:" :void (float scale 1d0))
            (m layer "setOpaque:" :void 1)
            (m layer "setGeometryFlipped:" :void 1)          ; row 0 of the surface is the top of the view
            ;; one to one from the top left, never stretched: BOTTOM-left as Core Animation names it, the geometry
            ;; being flipped; and the window cuts off the rest of the (larger) surface
            (m layer "setContentsGravity:" :void (kiln-c:c-variable "kCAGravityBottomLeft"))
            (m layer "setMasksToBounds:" :void 1)
            (m layer "setContents:" :void surface)
            ;; THE POINTER'S MOVES while the window is key (hover), and files dropped on it
            (with-objects ((area (m (m (%cls "NSTrackingArea") "alloc" :pointer) "initWithRect:options:owner:userInfo:"
                                    :pointer 0d0 0d0 0d0 0d0 (logior 2 #x20 #x200) view 0)))
              (m view "addTrackingArea:" :void area))
            (with-objects ((types (m (%cls "NSArray") "arrayWithObject:" :retained
                                     (kiln-c:c-variable "NSPasteboardTypeFileURL"))))
              (m view "registerForDraggedTypes:" :void types))
            (setf (s%-window s) window (s%-view s) view (s%-layer s) layer
                  (s%-w s) (floor (* want-w scale)) (s%-h s) (floor (* want-h scale)))
            (%raw 1052 surface (s%-base s) (s%-stride s) layer)
            ;; opaque black where nothing is drawn yet: the whole surface, then the window's part of it
            (%raw 1053 cap cap)
            (%raw 1002 0 (logior (ash cap 16) cap) 0)
            (%raw 1053 (s%-w s) (s%-h s))
            (%menu-bar)
            (m window "makeFirstResponder:" :bool view)
            (m window "center" :void)
            (m window "makeKeyAndOrderFront:" :void 0)
            (m window "orderFrontRegardless" :void)
            ;; THE FRAME CLOCK: the host's ticker, signalled by the view's display link once a refresh (it follows the
            ;; window to another screen)
            (let ((link (m view "displayLinkWithTarget:selector:" :retained          ; kept: the run loop has it
                           (m (m (%cls "ModusFrameTicker") "alloc" :pointer) "init" :pointer)
                           (kiln-c:objc-sel "tick:"))))
              (m link "addToRunLoop:forMode:" :void (m (%cls "NSRunLoop") "mainRunLoop" :pointer)
                 (kiln-c:c-variable "NSRunLoopCommonModes")))
            (%app-events)
            (pushnew 'pump cl-user::*kiln-frame-hooks*)
            (setf (s%-ready s) t))))))
  *screen*)

(defun root-view ()
  "The view the native components go into (the window's), or 0 where this host is not the one."
  (if (active-p) (or (s%-view (ensure-screen)) 0) 0))

;;; ---- the app's events: opened, dropped, its state, a quit ------------------------------------------------------

(defvar *events* '() "(kind handle value) for kiln-swift's handlers, oldest first: delivered by PUMP each frame")

(defun %event (kind handle &optional value)
  (setf *events* (append *events* (list (list kind handle value)))))

(defun %dropped (info)
  (let* ((pb (e info "draggingPasteboard" :pointer))
         (classes (e (%cls "NSArray") "arrayWithObject:" :pointer (%cls "NSURL")))
         (options (e (%cls "NSDictionary") "dictionaryWithObject:forKey:" :pointer
                     (e (%cls "NSNumber") "numberWithBool:" :pointer 1)
                     (kiln-c:c-variable "NSPasteboardURLReadingFileURLsOnlyKey")))
         (urls (e pb "readObjectsForClasses:options:" :pointer classes options))
         (n (if (zerop urls) 0 (e urls "count" :u64))))
    (dotimes (i n) (%event :dropped 0 (%lisp-text (e (e urls "objectAtIndex:" :pointer i) "path" :pointer))))
    (plusp n)))

(defvar *quit* (make-array 2 :initial-element nil) "whether the image hears of a quit, and when one it heard came")

(defun %app-events ()
  "The app becoming active or not, hidden or shown (APPSTATE), and a quit the image asked to hear of (QUIT)."
  (dolist (pair '(("NSApplicationDidBecomeActiveNotification" . "active")
                  ("NSApplicationDidResignActiveNotification" . "inactive")
                  ("NSApplicationDidHideNotification" . "hidden")
                  ("NSApplicationDidUnhideNotification" . "shown")))
    (let ((state (cdr pair)))
      (m (m (%cls "NSNotificationCenter") "defaultCenter" :pointer) "addObserverForName:object:queue:usingBlock:" :pointer
         (kiln-c:c-variable (car pair)) 0 (m (%cls "NSOperationQueue") "mainQueue" :pointer)
         (kiln-c:c-closure-block (lambda (xs ds) (declare (ignore xs ds)) (%event :appstate 0 state) 0)))))
  (kiln-c:objc-callback-method
   (%cls "ModusAppDelegate") "applicationShouldTerminate:" "Q@:@"
   (lambda (xs ds) (declare (ignore xs ds))
     (if (svref *quit* 0)
         (progn (setf (svref *quit* 1) (get-internal-real-time)) (%event :quit 0) 2)   ; NSTerminateLater
         1))))                                                                          ; NSTerminateNow

(defun %quit-reply ()
  (setf (svref *quit* 1) nil)
  (m (%app) "replyToApplicationShouldTerminate:" :void 1)
  1)

(defun pump ()
  "Each frame: the events kept for kiln-swift's handlers, delivered; a quit left unanswered five seconds, let go."
  (let ((deliver (find-symbol "%DELIVER" "KILN-SWIFT")))
    (loop repeat 16 while *events*
          do (destructuring-bind (kind handle value) (pop *events*)
               (when deliver (funcall deliver kind handle value)))))
  (let ((asked (svref *quit* 1)))
    (when (and asked (> (- (get-internal-real-time) asked) (* 5 internal-time-units-per-second)))
      (%quit-reply))))

;;; ---- the window's chrome, menus, status items, the Dock (MacWindow.swift and MacChrome.swift's calls) ---------------

(defvar *calls* (make-hash-table :test 'equal) "a call's name -> its function here")
(defvar *objects* (make-hash-table) "handle -> a menu, a menu item or a status item (retained)")
(defvar *next* (make-array 1 :initial-element 2000000))

(defmacro defcall (name args &body body)
  `(setf (gethash ,name *calls*)
         (lambda (&optional ,@(loop for a in args collect `(,a 0)) &rest more)
           (declare (ignore more) (ignorable ,@args))
           ,@body)))

(defun %text (bytes n)
  "The UTF-8 text in BYTES (an octet vector, or an address -- kiln-mac passes its vector's), N long."
  (cond ((zerop n) "")
        ((vectorp bytes) (seal:utf8-decode bytes :end (min n (length bytes))))
        (t (let ((v (make-array n :element-type '(unsigned-byte 8))))
             (kiln-c:c-copy-out bytes v) (seal:utf8-decode v)))))

(defun %handle (object)
  (let ((h (svref *next* 0)))
    (setf (svref *next* 0) (1+ h) (gethash h *objects*) object)
    h))

(defun %target ()
  "The one object every menu item's and status item's action goes to: a MENU or STATUS event, by the sender's tag."
  (or (gethash :target *objects*)
      (setf (gethash :target *objects*)
            (m (m (kiln-c:objc-define-class
                   "ModusLispChromeTarget" "NSObject"
                   (list (list "chose:" "v@:@" (%on (o sender) (%event :menu (e sender "tag" :s64))))
                         (list "clicked:" "v@:@" (%on (o sender) (%event :status (e sender "tag" :s64))))))
                  "alloc" :pointer)
               "init" :pointer))))

(defcall "window_title" (p n)
  (with-objects ((ti (%ns (%text p n)))) (m (s%-window (ensure-screen)) "setTitle:" :void ti))
  0)

(defcall "window_chrome" (style)
  (let* ((s (ensure-screen)) (window (s%-window s)) (layer (s%-layer s)))
    (when (<= 0 style 4)
      (with-objects ((title (m window "title" :retained)))
        (let ((edges (logior 2 4 8)))                                ; closable miniaturizable resizable
          (if (= style 4)
              (progn (m window "setStyleMask:" :void (logior edges (ash 1 15)))   ; full bleed: no title bar at all
                     (m window "setOpaque:" :void 0)
                     (with-objects ((c (m (%cls "NSColor") "clearColor" :retained)))
                       (m window "setBackgroundColor:" :void c))
                     (m layer "setCornerRadius:" :void 12d0))
              (progn (m window "setStyleMask:" :void (logior edges 1 (if (>= style 2) (ash 1 15) 0)))
                     (m window "setOpaque:" :void 1)
                     (with-objects ((c (m (%cls "NSColor") "windowBackgroundColor" :retained)))
                       (m window "setBackgroundColor:" :void c))
                     (m layer "setCornerRadius:" :void 0d0)
                     (m window "setTitlebarAppearsTransparent:" :void (if (>= style 2) 1 0))
                     (m window "setTitleVisibility:" :void (if (>= style 1) 1 0))
                     (dotimes (b 3)                                  ; close, miniaturize, zoom
                       (let ((button (m window "standardWindowButton:" :pointer b)))
                         (unless (zerop button) (m button "setHidden:" :void (if (= style 3) 1 0))))))))
        (m layer "setMasksToBounds:" :void 1)
        (m window "setTitle:" :void title))
      (m window "setHasShadow:" :void 1)
      (m window "invalidateShadow" :void)
      (refit)
      1)))

(defcall "window_size" (w h)
  (when (and (plusp w) (plusp h))
    (m (s%-window (ensure-screen)) "setContentSize:" :void (float w 1d0) (float h 1d0))
    1))

(defcall "window_min_size" (w h)
  (m (s%-window (ensure-screen)) "setContentMinSize:" :void (float w 1d0) (float h 1d0))
  0)

(defcall "window_fullscreen" (on)
  (let ((window (s%-window (ensure-screen))))
    (unless (eq (logtest (m window "styleMask" :u64) (ash 1 14)) (/= on 0))   ; NSWindowStyleMaskFullScreen
      (m window "toggleFullScreen:" :void 0))
    1))

(defcall "window_remember" (p n)
  (let ((name (%text p n)) (window (s%-window (ensure-screen))))
    (if (zerop (length name))
        0
        (with-objects ((ns (%ns name)))
          (m window "setFrameUsingName:" :bool ns)
          (if (m window "setFrameAutosaveName:" :bool ns) 1 0)))))

(defcall "window_pointer_lock" (on) (ensure-screen) (pointer-lock (/= on 0)))
(defcall "window_pointer_shape" (kind) (ensure-screen) (pointer-shape (min kind 8)))

(defcall "menu_new" (p n inbar)
  (ensure-screen)
  (let* ((title (%text p n))
         (menu (with-objects ((ti (%ns title))) (m (m (%cls "NSMenu") "alloc" :pointer) "initWithTitle:" :pointer ti))))
    (m menu "setAutoenablesItems:" :void 0)
    (when (/= inbar 0)
      (let ((bar (m (%app) "mainMenu" :pointer)))
        (unless (zerop bar)
          (let ((item (with-objects ((ti (%ns title)) (k (%ns "")))
                        (m (m (%cls "NSMenuItem") "alloc" :pointer) "initWithTitle:action:keyEquivalent:" :pointer ti 0 k)))
                (at (m bar "indexOfItemWithSubmenu:" :s64 (m (%app) "windowsMenu" :pointer))))
            (m item "setSubmenu:" :void menu)
            (m bar "insertItem:atIndex:" :void item (if (minusp at) (m bar "numberOfItems" :s64) at))))))
    (%handle menu)))

(defcall "menu_item_new" (menu p n kp kn)
  (let ((nsmenu (gethash menu *objects*)))
    (if (null nsmenu)
        0
        (let ((item (with-objects ((ti (%ns (%text p n))) (k (%ns (%text kp kn))))
                      (m (m (%cls "NSMenuItem") "alloc" :pointer) "initWithTitle:action:keyEquivalent:" :pointer
                         ti (kiln-c:objc-sel "chose:") k)))
              (h (svref *next* 0)))
          (m item "setTarget:" :void (%target))
          (m item "setTag:" :void h)
          (m nsmenu "addItem:" :void item)
          (%handle item)))))

(defcall "menu_separator" (menu)
  (let ((nsmenu (gethash menu *objects*)))
    (if nsmenu
        (with-objects ((sep (m (%cls "NSMenuItem") "separatorItem" :retained))) (m nsmenu "addItem:" :void sep) 1)
        0)))

(defcall "menu_item_set" (item checked enabled)
  (let ((i (gethash item *objects*)))
    (if (null i) 0
        (progn (m i "setState:" :void (if (/= checked 0) 1 0))
               (m i "setEnabled:" :void (if (/= enabled 0) 1 0))
               1))))

(defcall "status_item_new" (p n sp sn)
  (ensure-screen)
  (let* ((item (m (m (%cls "NSStatusBar") "systemStatusBar" :pointer) "statusItemWithLength:" :retained -1d0))
         (button (m item "button" :pointer))
         (title (%text p n)) (symbol (%text sp sn))
         (h (svref *next* 0)))
    (unless (zerop button)
      (with-objects ((ti (%ns title))) (m button "setTitle:" :void ti))
      (when (plusp (length symbol))
        (with-objects ((sy (%ns symbol)))
          (with-objects ((image (m (%cls "NSImage") "imageWithSystemSymbolName:accessibilityDescription:" :retained sy sy)))
            (m button "setImage:" :void image)))
        (m button "setImagePosition:" :void (if (zerop (length title)) 1 7)))   ; image only, or leading
      (m button "setTag:" :void h)
      (m button "setTarget:" :void (%target))
      (m button "setAction:" :void (kiln-c:objc-sel "clicked:")))
    (%handle item)))

(defcall "status_item_title" (item p n)
  (let* ((i (gethash item *objects*)) (button (if i (m i "button" :pointer) 0)))
    (if (zerop button) 0
        (let ((title (%text p n)))
          (with-objects ((ti (%ns title))) (m button "setTitle:" :void ti))
          (unless (zerop (m button "image" :pointer))
            (m button "setImagePosition:" :void (if (zerop (length title)) 1 7)))
          1))))

(defcall "status_item_menu" (item menu)
  (let ((i (gethash item *objects*)) (nsmenu (gethash menu *objects*)))
    (if (and i nsmenu) (progn (m i "setMenu:" :void nsmenu) 1) 0)))

(defcall "mac_on_quit" (on) (setf (svref *quit* 0) (/= on 0)) 1)
(defcall "mac_quit_reply" () (%quit-reply))

(defcall "dock_badge" (p n)
  (let ((text (%text p n)) (tile (m (%app) "dockTile" :pointer)))
    (if (zerop (length text))
        (m tile "setBadgeLabel:" :void 0)
        (with-objects ((ns (%ns text))) (m tile "setBadgeLabel:" :void ns)))
    1))

(defcall "dock_bounce" (critical)
  (m (%app) "requestUserAttention:" :s64 (if (/= critical 0) 0 10))   ; NSCriticalRequest, NSInformationalRequest
  1)

;;; ---- the calls ---------------------------------------------------------------------------------------------------

(defun %answer (n a b c d)
  (case n
    (1001 (let ((s (ensure-screen)))
            (case a (0 (s%-w s)) (1 (s%-h s)) (2 (s%-scale s)) (3 (s%-top s)) ((4 5 6) 0) (t -22))))
    (1004 (let ((s (ensure-screen)))
            (if (= (s%-head s) (s%-tail s))
                0
                (prog1 (svref (s%-events s) (mod (s%-head s) 512)) (incf (s%-head s))))))
    (1006 (let ((s (ensure-screen)))                    ; a Mac has no on-screen keyboard: this only moves focus
            (m (s%-window s) "makeFirstResponder:" :bool (if (zerop a) 0 (s%-view s)))
            0))
    (t (ensure-screen) (%raw n a b c d))))

(defun %drain-opened ()
  "Files and links opened with the app (an NSArray of NSURLs a time, the delegate's): a file's path, or a link."
  (loop for urls = (%raw 1051) until (zerop urls)
        do (dotimes (i (kiln-c:objc-send urls "count" :u64))
             (let* ((url (kiln-c:objc-send urls "objectAtIndex:" :pointer i))
                    (text (%lisp-text (kiln-c:objc-send url (if (kiln-c:objc-send url "isFileURL" :bool) "path" "absoluteString")
                                                        :pointer))))
               (when (plusp (length text))
                 (setf (s%-opened *screen*) (append (s%-opened *screen*) (list text))))))
           (kiln-c:objc-release urls)))

(defun take-opened ()
  "The oldest file or link opened with the app, or NIL."
  (%drain-opened)
  (pop (s%-opened *screen*)))

(defun copy-text (text)
  (with-objects ((s (%ns text)))
    (let ((pb (m (%cls "NSPasteboard") "generalPasteboard" :pointer)))
      (m pb "clearContents" :s64)
      (m pb "setString:forType:" :bool s (kiln-c:c-variable "NSPasteboardTypeString"))))
  t)

(defvar cl-user::*kiln-host-sys* nil)
(defvar cl-user::*kiln-host-opened* nil)
(defvar cl-user::*kiln-host-copy* nil)
;; ios.lisp's %KILN-SYS and its friends ask here first (they answer for themselves where this host is not the one)
;; ...and where this host is not the one, whoever was asked before (the phone's darwin-host.lisp, in a world for both)
(defvar *before* (list cl-user::*kiln-host-sys* cl-user::*kiln-host-opened* cl-user::*kiln-host-copy*))
(setf cl-user::*kiln-host-sys* (lambda (n a b c d)
                                 (cond ((active-p) (%answer n a b c d))
                                       ((first *before*) (funcall (first *before*) n a b c d))
                                       (t :pass)))
      cl-user::*kiln-host-opened* (lambda ()
                                    (cond ((active-p) (or (take-opened) ""))
                                          ((second *before*) (funcall (second *before*)))
                                          (t :pass)))
      cl-user::*kiln-host-copy* (lambda (text)
                                  (cond ((active-p) (copy-text text))
                                        ((third *before*) (funcall (third *before*) text))
                                        (t :pass))))

;; kiln-swift's SWIFT-CALL looks here first, where this host is the one: the Mac's own calls answered here
(defvar *swift-call* nil)
(let ((sym (find-symbol "SWIFT-CALL" "KILN-SWIFT")))
  (when (and sym (null *swift-call*))
    (setf *swift-call* (fdefinition sym)
          (fdefinition sym)
          (lambda (name &rest args)
            (let ((fn (and (active-p) (gethash name *calls*))))
              (if fn (apply fn args) (apply *swift-call* name args)))))))

) ; #+kiln-c
