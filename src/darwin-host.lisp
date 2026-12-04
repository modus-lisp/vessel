;;;; darwin-host.lisp -- the iPhone's screen and input, made by the image itself: what modus's host/ios/modus-ui.m did
;;;; in Objective-C, here in Lisp by C-CALL, for the host built with no Apple tool (modus's host/ios/shim-ios.lisp,
;;;; mvm/build-ios-app.lisp).  That host keeps only what must be native -- UIKit started beside the image, the scene,
;;;; the frame clock, the pixel loops, the mailbox -- and this makes the rest: the window, the view, the screen's
;;;; surface, touches and keys, the keyboard's frame, the safe area, a turn of the phone, the pasteboard, files opened
;;;; with the app.  The image's pseudo-syscalls stay as they were (ios.lisp's %KILN-SYS): 1001, 1004, 1006 and 1009 are
;;;; answered here, and 1002, 1003, 1005 and 1008 still go to the host, which draws into the surface made here.
;;;;
;;;; It answers only where the host says it is that host (1050, the scene: an older host's ENOSYS leaves everything to
;;;; modus-ui.m, as before).  Load after darwin-c.lisp.

(defpackage #:kiln-host
  (:use #:cl)
  (:export #:active-p #:take-opened #:copy-text))

(in-package #:kiln-host)

#+kiln-c
(progn

(defun %raw (n &optional (a 0) (b 0) (c 0) (d 0)) (modus-int::%gc-safe-block-6 n a b c d))

(defvar *probe* (make-array 2 :initial-element 0) "whether this host is the Lisp-built one, and in which process")

(defun active-p ()
  "True where the host is modus's toolchain-free one (it answers 1050) on UIKit: the screen is this file's to make.
   (The Mac's is mac-host.lisp's; a world for both loads both.)"
  (let ((here (kiln-c::%lookup "dlsym")) (cell *probe*))
    (unless (= (svref cell 1) here)
      (setf (svref cell 0) (if (and (plusp (kiln-c:objc-class "UIApplication")) (>= (%raw 1050) 0)) 1 -1)
            (svref cell 1) here))
    (plusp (svref cell 0))))

(defmacro with-objects ((&rest bindings) &body body)
  `(let ,bindings (unwind-protect (progn ,@body) (mapc #'kiln-c:objc-release (list ,@(mapcar #'first bindings))))))

(defmacro m (object selector return &rest args) `(kiln-c:objc-send-main ,object ,selector ,return ,@args))
(defun %cls (name) (kiln-c:objc-class name))
(defun %ns (text) (kiln-c:objc-retain (kiln-c:with-autorelease-pool () (kiln-c:objc-retain (kiln-c:objc-string text)))))
(defun %lisp-text (ns) (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))

;;; ---- the state, and the events the image reads (1004): modus-ui.m's words ----------------------------------------

(defstruct (screen (:conc-name s%-)) (w 0) (h 0) (cap 0) (scale 2) (safe (list 0 0 0 0)) surface base stride view layer
  window controller (edit-menu 0) (events (make-array 512 :initial-element 0)) (head 0) (tail 0) (fingers (make-array 10 :initial-element 0))
  (opened '()) ready)

(defvar *screen* (make-screen))

(defun %push (word)
  (let ((s *screen*))
    (when (< (- (s%-tail s) (s%-head s)) 512)
      (setf (svref (s%-events s) (mod (s%-tail s) 512)) word)
      (incf (s%-tail s)))))

(defun %clamp (v hi) (max 0 (min (1- hi) v)))

(defun %push-touch (type touch x y)
  "A touch at X Y (points): the pointer's event (TYPE 1 down, 2 move, 3 up) and the finger's own (14: which finger, held
   from its touch's start to its end, and the phase), as modus-ui.m's."
  (let* ((s *screen*) (px (%clamp (floor (* x (s%-scale s))) (s%-w s))) (py (%clamp (floor (* y (s%-scale s))) (s%-h s))))
    (%push (logior (ash type 40) (ash py 20) px))
    (let* ((fingers (s%-fingers s))
           (slot (or (position touch fingers)
                     (and (= type 1) (let ((free (position 0 fingers))) (when free (setf (svref fingers free) touch)) free)))))
      (when slot
        (let ((phase (case type (1 0) (2 1) (t 2))))
          (when (= phase 2) (setf (svref fingers slot) 0))
          (%push (logior (ash phase 52) (ash slot 48) (ash 14 40) (ash py 20) px)))))))

(defun %keysym (cp)
  (cond ((or (= cp 10) (= cp 13)) #xff0d)
        ((= cp 9) #xff09)
        ((<= #x20 cp #xff) cp)
        (t (logior #x01000000 cp))))

(defun %push-key (keysym &optional (type 4)) (%push (logior (ash type 40) keysym)))

;;; ---- the view and its controller ------------------------------------------------------------------------------------

(defun %touches (self set type)
  (with-objects ((all (kiln-c:objc-send set "allObjects" :retained)))
    (dotimes (i (kiln-c:objc-send all "count" :u64))
      (let ((touch (kiln-c:objc-send all "objectAtIndex:" :pointer i)))
        (multiple-value-bind (x y) (m touch "locationInView:" :doubles self)
          (%push-touch type touch x y))))))

(defun %press-keysym (press)
  (let ((key (kiln-c:objc-send press "key" :pointer)))
    (if (zerop key)
        0
        (case (kiln-c:objc-send key "keyCode" :s64)
          (80 #xff51) (82 #xff52) (79 #xff53) (81 #xff54) (41 #xff1b)   ; UIKeyboardHIDUsage arrows, Escape
          (t 0)))))

(defun %presses (self sel set event type)
  "Arrows and Escape, as keys (TYPE 8 a press, 9 a release); the rest to UIKit, whose they are."
  (let ((rest (m (%cls "NSMutableSet") "set" :retained)))
    (with-objects ((all (kiln-c:objc-send set "allObjects" :retained)))
      (dotimes (i (kiln-c:objc-send all "count" :u64))
        (let* ((p (kiln-c:objc-send all "objectAtIndex:" :pointer i)) (ks (%press-keysym p)))
          (if (plusp ks) (%push-key ks type) (m rest "addObject:" :void p)))))
    (when (plusp (kiln-c:objc-send rest "count" :u64))
      (kiln-c:objc-send-super self (%view-class) sel :void rest event))
    (kiln-c:objc-release rest)))

(defun %insert (ns)
  (let ((text (%lisp-text ns)))
    (loop for ch across text do (%push-key (%keysym (char-code ch))))))

;; PASTE: the clipboard's text goes in as keys, as typing would (a newline is Return, a tab Tab) -- Cmd-V on a hardware
;; keyboard, the system's own paste, and the menu a two-finger press brings up (one finger stays the pointer)
(defun %tv-p ()
  (= 2 (kiln-c:objc-send (kiln-c:objc-send (%cls "UIDevice") "currentDevice" :pointer) "userInterfaceIdiom" :s64)))

(defun %pasteboard () (m (%cls "UIPasteboard") "generalPasteboard" :pointer))

(defun %paste ()
  (with-objects ((text (m (%pasteboard) "string" :retained)))
    (unless (zerop text) (%insert text))))

(defvar *kept-answers* (make-array 2 :initial-element 0)
  "what the view's methods last handed UIKit, held here: 0 the key commands (made once), 1 the edit menu (the latest)")

(defun %key-commands ()
  "Cmd-V, an array -- made once and kept (retained): an answer to UIKit must outlive the call that made it, and one
   made on the main thread is autoreleased there between one call and the next."
  (when (zerop (svref *kept-answers* 0))
    (with-objects ((v (%ns "v")))
      (with-objects ((cmd (m (%cls "UIKeyCommand") "keyCommandWithInput:modifierFlags:action:" :retained
                             v (ash 1 20) (kiln-c:objc-sel "paste:"))))         ; UIKeyModifierCommand
        (setf (svref *kept-answers* 0) (m (%cls "NSArray") "arrayWithObject:" :retained cmd)))))
  (svref *kept-answers* 0))

(defun %two-finger-press (self g)
  (when (= 1 (kiln-c:objc-send g "state" :s64))                       ; began
    (multiple-value-bind (x y) (m g "locationInView:" :doubles self)
      (let ((interaction (s%-edit-menu *screen*)))
        (unless (zerop interaction)
          (m interaction "presentEditMenuWithConfiguration:" :void
             (m (%cls "UIEditMenuConfiguration") "configurationWithIdentifier:sourcePoint:" :pointer 0 x y)))))))

(defun %edit-menu ()
  "The edit menu's one item, Paste, or nil (0) when there is nothing to paste.  Held until the next is made, as
   %KEY-COMMANDS holds its answer."
  (if (not (m (%pasteboard) "hasStrings" :bool))
      0
      (with-objects ((title (%ns "Paste")))
        (let ((paste (m (%cls "UIAction") "actionWithTitle:image:identifier:handler:" :retained title 0 0
                        (kiln-c:c-closure-block (lambda (xs ds) (declare (ignore xs ds)) (%paste) 0) :once t))))
          (with-objects ((paste paste)
                         (children (m (%cls "NSArray") "arrayWithObject:" :retained paste)))
            (let ((menu (m (%cls "UIMenu") "menuWithChildren:" :retained children)))
              (kiln-c:objc-release (shiftf (svref *kept-answers* 1) menu))
              menu))))))

(defun %view-class ()
  (kiln-c:objc-define-class
   "ModusLispView" "UIView"
   (flet ((const (v) (lambda (xs ds) (declare (ignore xs ds)) v)))
     (list (list "canBecomeFirstResponder" "B@:" (const t))
           (list "hasText" "B@:" (const t))                       ; so Backspace is always offered
           (list "insertText:" "v@:@" (lambda (xs ds) (declare (ignore ds)) (%insert (third xs)) 0))
           (list "deleteBackward" "v@:" (lambda (xs ds) (declare (ignore xs ds)) (%push-key #xff08) 0))
           ;; the keys as typed: no autocorrection, no capitals, no smart quotes
           (list "autocorrectionType" "q@:" (const 1))
           (list "autocapitalizationType" "q@:" (const 0))
           (list "spellCheckingType" "q@:" (const 1))
           (list "smartQuotesType" "q@:" (const 1))
           (list "smartDashesType" "q@:" (const 1))
           (list "touchesBegan:withEvent:" "v@:@@" (lambda (xs ds) (declare (ignore ds)) (%touches (first xs) (third xs) 1) 0))
           (list "touchesMoved:withEvent:" "v@:@@" (lambda (xs ds) (declare (ignore ds)) (%touches (first xs) (third xs) 2) 0))
           (list "touchesEnded:withEvent:" "v@:@@" (lambda (xs ds) (declare (ignore ds)) (%touches (first xs) (third xs) 3) 0))
           (list "touchesCancelled:withEvent:" "v@:@@" (lambda (xs ds) (declare (ignore ds)) (%touches (first xs) (third xs) 3) 0))
           (list "pressesBegan:withEvent:" "v@:@@"
                 (lambda (xs ds) (declare (ignore ds)) (%presses (first xs) "pressesBegan:withEvent:" (third xs) (fourth xs) 8) 0))
           (list "pressesEnded:withEvent:" "v@:@@"
                 (lambda (xs ds) (declare (ignore ds)) (%presses (first xs) "pressesEnded:withEvent:" (third xs) (fourth xs) 9) 0))
           (list "paste:" "v@:@" (lambda (xs ds) (declare (ignore xs ds)) (%paste) 0))
           (list "canPerformAction:withSender:" "B@::@"
                 (lambda (xs ds) (declare (ignore ds))
                   (if (= (third xs) (kiln-c:objc-sel "paste:"))
                       (m (%pasteboard) "hasStrings" :bool)
                       (kiln-c:objc-send-super (first xs) (%view-class) "canPerformAction:withSender:" :bool
                                               (third xs) (fourth xs)))))
           (list "keyCommands" "@@:" (lambda (xs ds) (declare (ignore xs ds)) (%key-commands)))
           (list "twoFingerPress:" "v@:@" (lambda (xs ds) (declare (ignore ds)) (%two-finger-press (first xs) (third xs)) 0))
           (list "editMenuInteraction:menuForConfiguration:suggestedActions:" "@@:@@@"
                 (lambda (xs ds) (declare (ignore xs ds)) (%edit-menu)))
           (list "pressesCancelled:withEvent:" "v@:@@"
                 (lambda (xs ds) (declare (ignore ds)) (%presses (first xs) "pressesCancelled:withEvent:" (third xs) (fourth xs) 9) 0))))
   '("UIKeyInput" "UIEditMenuInteractionDelegate")))

(defun %note-safe-area (view)
  (let ((scale (s%-scale *screen*)))
    (multiple-value-bind (top left bottom right) (m view "safeAreaInsets" :doubles)
      (setf (s%-safe *screen*) (mapcar (lambda (v) (floor (* v scale))) (list top left bottom right))))))

(defun %show-part ()
  "The shown part of the square surface: its top-left W x H, through the layer's contentsRect."
  (let ((s *screen*))
    (when (and (s%-layer s) (plusp (s%-cap s)))
      (m (%cls "CATransaction") "begin" :void)
      (m (%cls "CATransaction") "setDisableActions:" :void 1)
      (m (s%-layer s) "setContentsRect:" :void 0d0 0d0
         (/ (float (s%-w s) 1d0) (s%-cap s)) (/ (float (s%-h s) 1d0) (s%-cap s)))
      (m (%cls "CATransaction") "commit" :void))))

(defun %resized (w h)
  (let ((s *screen*))
    (setf (s%-w s) (min w (s%-cap s)) (s%-h s) (min h (s%-cap s)))
    (%raw 1053 (s%-w s) (s%-h s))
    (%show-part)
    (%push (logior (ash 6 40) (ash (s%-h s) 20) (s%-w s)))))

;; TURNING THE PHONE: the new size at the turn's start, so the image lays the new screen out while it animates; the
;; safe area the new shape's once it has settled (a RESIZE again if it changed)
(defun %will-turn (self w h coordinator)
  (let ((scale (s%-scale *screen*)))
    (%resized (floor (* w scale)) (floor (* h scale)))
    (unless (zerop coordinator)
      (m coordinator "animateAlongsideTransition:completion:" :bool 0
         (kiln-c:c-closure-block
          (lambda (xs ds) (declare (ignore xs ds))
            (let ((view (m self "view" :pointer)) (before (s%-safe *screen*)))
              (let ((window (m view "window" :pointer)))
                (unless (zerop window) (multiple-value-call #'m view "setFrame:" :void (m window "bounds" :doubles))))
              (%note-safe-area view)
              (unless (equal before (s%-safe *screen*))
                (%push (logior (ash 6 40) (ash (s%-h *screen*) 20) (s%-w *screen*)))))
            0)
          :once t)))))

(defun %controller-class ()
  (kiln-c:objc-define-class
   "ModusLispController" "UIViewController"
   (list (list "supportedInterfaceOrientations" "Q@:" (lambda (xs ds) (declare (ignore xs ds)) 26))   ; all but upside down
         (list "viewSafeAreaInsetsDidChange" "v@:"
               (lambda (xs ds) (declare (ignore ds))
                 (kiln-c:objc-send-super (first xs) (%controller-class) "viewSafeAreaInsetsDidChange" :void)
                 (%note-safe-area (m (first xs) "view" :pointer))
                 0))
         (list "viewWillTransitionToSize:withTransitionCoordinator:" "v@:{CGSize=dd}@"
               (lambda (xs ds)
                 (kiln-c:objc-send-super (first xs) (%controller-class) "viewWillTransitionToSize:withTransitionCoordinator:"
                                         :void (first ds) (second ds) (third xs))
                 (%will-turn (first xs) (first ds) (second ds) (third xs))
                 0)))))

;;; ---- making the screen: once the scene is there --------------------------------------------------------------------

(defun %number (n) (m (%cls "NSNumber") "numberWithLongLong:" :retained n))

(defun %surface (side)
  "An IOSurface SIDE x SIDE, 32-bit BGRA (retained): what the view shows and the host draws into."
  (let ((keys (list "kIOSurfaceWidth" "kIOSurfaceHeight" "kIOSurfaceBytesPerElement" "kIOSurfacePixelFormat"))
        (values (list (%number side) (%number side) (%number 4) (%number #x42475241))))   ; 'BGRA'
    (let ((dict (m (%cls "NSMutableDictionary") "dictionary" :retained)))
      (loop for k in keys for v in values do (m dict "setObject:forKey:" :void v (kiln-c:c-variable k)))
      (mapc #'kiln-c:objc-release values)
      (prog1 (kiln-c:c-call "IOSurfaceCreate" :pointer dict) (kiln-c:objc-release dict)))))

(defun %keyboard-observer (name)
  "The on-screen keyboard's frame as it comes, goes and changes: how much of the view it covers, a type-7 event."
  (m (m (%cls "NSNotificationCenter") "defaultCenter" :pointer) "addObserverForName:object:queue:usingBlock:" :pointer
     (kiln-c:c-variable name) 0 (m (%cls "NSOperationQueue") "mainQueue" :pointer)
     (kiln-c:c-closure-block
      (lambda (xs ds) (declare (ignore ds))
        (let ((view (s%-view *screen*)) (cover 0d0))
          (when (string= name "UIKeyboardWillChangeFrameNotification")
            (let* ((info (kiln-c:objc-send (second xs) "userInfo" :pointer))
                   (value (kiln-c:objc-send info "objectForKey:" :pointer (kiln-c:c-variable "UIKeyboardFrameEndUserInfoKey"))))
              (unless (zerop value)
                (multiple-value-bind (kx ky kw kh) (kiln-c:objc-send value "CGRectValue" :doubles)
                  (multiple-value-bind (ix iy iw ih)
                      (m view "convertRect:fromCoordinateSpace:" :doubles kx ky kw kh
                         (m (m (%cls "UIScreen") "mainScreen" :pointer) "coordinateSpace" :pointer))
                    (declare (ignore ix iw))
                    (multiple-value-bind (bx by bw bh) (m view "bounds" :doubles)
                      (declare (ignore bx bw))
                      (setf cover (if (or (<= ih 0) (>= iy (+ by bh))) 0d0 (- (+ by bh) iy)))))))))
          (%push (logior (ash 7 40) (max 0 (floor (* cover (s%-scale *screen*)))))))
        0))))

(defun ensure-screen ()
  "The screen, made the first time it is asked for -- once UIKit has connected the scene (the image starts before it)."
  (let ((s *screen*))
    (unless (s%-ready s)
      ;; this thread answers UIKit's questions from now on (the frame loop's, which says so again as it waits): the
      ;; main thread asks some while the window is put up, and waits for the answer
      (setf (svref kiln-c::*ui-thread* 0) (kiln-c:c-call "pthread_self" :pointer))
      (let ((scene 0))
        (loop repeat 3000 until (plusp (setf scene (%raw 1050))) do (sleep 0.01))
        (when (zerop scene) (error "darwin-host: no scene came"))
        (kiln-c:c-library "/System/Library/Frameworks/IOSurface.framework/IOSurface")
        (let ((screen (m (%cls "UIScreen") "mainScreen" :pointer)))
          (multiple-value-bind (bx by bw bh) (m screen "bounds" :doubles)
            (declare (ignore bx by))
            (let* ((scale (max 1 (floor (m screen "scale" :double))))
                   (w (* (floor bw) scale)) (h (* (floor bh) scale)) (cap (max w h))
                   (surface (%surface cap)))
              (setf (s%-scale s) scale (s%-w s) w (s%-h s) h (s%-cap s) cap (s%-surface s) surface)
              (setf (s%-base s) (kiln-c:c-call "IOSurfaceGetBaseAddress" :pointer surface)
                    (s%-stride s) (floor (kiln-c:c-call "IOSurfaceGetBytesPerRow" :u64 surface) 4))
              (kiln-c:c-call "memset" :pointer (s%-base s) 0 (kiln-c:c-call "IOSurfaceGetAllocSize" :u64 surface))
              (%view-class) (%controller-class)
              (let* ((window (m (m (%cls "UIWindow") "alloc" :pointer) "initWithWindowScene:" :pointer scene))
                     (vc (m (m (%cls "ModusLispController") "alloc" :pointer) "init" :pointer))
                     (view (m (m (%cls "ModusLispView") "alloc" :pointer) "initWithFrame:" :pointer 0d0 0d0 bw bh))
                     (layer (m view "layer" :pointer)))
                (m view "setMultipleTouchEnabled:" :void 1)
                (unless (%tv-p)                       ; a TV has no clipboard and no edit menu
                  (with-objects ((press (m (m (%cls "UILongPressGestureRecognizer") "alloc" :pointer)
                                           "initWithTarget:action:" :pointer view (kiln-c:objc-sel "twoFingerPress:")))
                                 (menu (m (m (%cls "UIEditMenuInteraction") "alloc" :pointer) "initWithDelegate:" :pointer view)))
                    (m press "setNumberOfTouchesRequired:" :void 2)
                    (m view "addGestureRecognizer:" :void press)
                    (m view "addInteraction:" :void menu)
                    (setf (s%-edit-menu s) (kiln-c:objc-retain menu))))
                (with-objects ((black (m (%cls "UIColor") "blackColor" :retained)))
                  (m view "setBackgroundColor:" :void black))
                (m layer "setMagnificationFilter:" :void (kiln-c:c-variable "kCAFilterNearest"))
                (m layer "setContents:" :void surface)
                (m view "setAutoresizingMask:" :void 18)
                (m vc "setView:" :void view)
                (m window "setRootViewController:" :void vc)
                (m window "makeKeyAndVisible" :void)
                (setf (s%-window s) window (s%-controller s) vc (s%-view s) view (s%-layer s) layer)
                (%raw 1052 surface (s%-base s) (s%-stride s) layer)
                (%raw 1053 w h)
                (%show-part)
                (%note-safe-area view)
                (%keyboard-observer "UIKeyboardWillChangeFrameNotification")
                (%keyboard-observer "UIKeyboardWillHideNotification")
                ;; THE FRAME CLOCK: the host's ticker, signalled by a display link once a refresh
                (let ((link (m (%cls "CADisplayLink") "displayLinkWithTarget:selector:" :retained   ; kept: the run loop has it
                               (m (m (%cls "ModusFrameTicker") "alloc" :pointer) "init" :pointer)
                               (kiln-c:objc-sel "tick:"))))
                  (m link "addToRunLoop:forMode:" :void (m (%cls "NSRunLoop") "mainRunLoop" :pointer)
                     (kiln-c:c-variable "NSRunLoopCommonModes")))
                (setf (s%-ready s) t))))))))
  *screen*)

;;; ---- the calls ---------------------------------------------------------------------------------------------------

(defun %answer (n a b c d)
  (case n
    (1001 (let ((s (ensure-screen)))
            (case a (0 (s%-w s)) (1 (s%-h s)) (2 (s%-scale s))
              ((3 4 5 6) (nth (- a 3) (s%-safe s))) (t -22))))
    (1004 (let ((s (ensure-screen)))
            (if (= (s%-head s) (s%-tail s))
                0
                (prog1 (svref (s%-events s) (mod (s%-head s) 512)) (incf (s%-head s))))))
    (1006 (let ((s (ensure-screen)))
            (m (s%-view s) (if (zerop a) "resignFirstResponder" "becomeFirstResponder") :bool)
            0))
    (t (ensure-screen) (%raw n a b c d))))

(defun %drain-opened ()
  "Files and links opened with the app (the scene's), as text: a file's path, or a link as it is -- its scope entered
   for the run, as a file from another app's storage is readable only inside it."
  (loop for set = (%raw 1051) until (zerop set)
        do (with-objects ((all (kiln-c:objc-send set "allObjects" :retained)))
             (dotimes (i (kiln-c:objc-send all "count" :u64))
               (let* ((url (kiln-c:objc-send (kiln-c:objc-send all "objectAtIndex:" :pointer i) "URL" :pointer))
                      (file (kiln-c:objc-send url "isFileURL" :bool)))
                 (when file (kiln-c:objc-send url "startAccessingSecurityScopedResource" :bool))
                 (let ((text (%lisp-text (kiln-c:objc-send url (if file "path" "absoluteString") :pointer))))
                   (when (plusp (length text))
                     (setf (s%-opened *screen*) (append (s%-opened *screen*) (list text))))))))
           (kiln-c:objc-release set)))

(defun take-opened ()
  "The oldest file or link opened with the app, or NIL."
  (%drain-opened)
  (pop (s%-opened *screen*)))

(defun copy-text (text)
  (with-objects ((s (%ns text)))
    (m (m (%cls "UIPasteboard") "generalPasteboard" :pointer) "setString:" :void s))
  t)

(defvar cl-user::*kiln-host-sys* nil)
(defvar cl-user::*kiln-host-opened* nil)
(defvar cl-user::*kiln-host-copy* nil)
;; ios.lisp's %KILN-SYS and its friends ask here first (they answer for themselves where this host is not the one)
;; ...and where this host is not the one, whoever was asked before (the Mac's mac-host.lisp, in a world for both)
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

) ; #+kiln-c
