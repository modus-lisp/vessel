;;;; mac-nav.lisp -- an app that is an ordinary Mac app: ios-native.lisp's "app_*" calls made from Lisp on AppKit, in
;;;; place of modus's host/macos/swift/NativeMac.swift -- the same names, the same arguments, the same events as the
;;;; phone's (darwin-nav.lisp and its two siblings), so the apps built on ios-native.lisp run on either.  Here: the
;;;; screens and the navigation container (a bar on top -- back, the title between the bar's buttons, the buttons and
;;;; menus -- over the screen on top of the stack), a compose bar, the status bar along the bottom, sheets, alerts
;;;; with fields, forms, the Lightning invoice, Quick Look, the open panel, sharing, files, the pasteboard, a name
;;;; resolved.  The tables are mac-table.lisp's and the browser mac-browser.lisp's; the three share what is here.
;;;;
;;;; NOTHING HERE ANSWERS APPKIT FROM LISP WHILE IT LAYS OUT OR DRAWS (mac-ui.lisp says why).  Where NativeMac.swift
;;;; subclassed a view to lay out its parts (setFrameSize:), the parts carry autoresizing masks, and Lisp lays them
;;;; out again a frame after a resize -- the container's frame-change notification, recorded (KILN-C's recorder
;;;; classes) and read each frame.  Where it drew a fill (FillView), an NSBox of the custom kind draws it, in the
;;;; appearance's colour.  A table's rows are views made ahead and answered from tables (mac-table.lisp).  Clicks are
;;;; mac-ui.lisp's actions: recorded, and given to their closures a frame later.  Events are queued (%SEND) and
;;;; delivered from the frame loop, as NativeMac.swift's send() queued them.
;;;;
;;;; Where the Mac Swift used a Lisp-unreachable override, the nearest thing without one (see the report in each
;;;; place): Command-[ and Command-R are a Go menu's items; a bar menu is a pull-down NSPopUpButton; a table's right
;;;; click menus are made with its rows.  Load after mac-ui.lisp.

(defpackage #:kiln-mac-native
  (:use #:cl)
  (:import-from #:kiln-mac-ui #:defui #:main #:with-objects #:%cls #:%text #:%term #:%string #:%lisp-text #:%new #:%d
                #:%new-frame #:%frame #:%color #:%gray #:%named-color #:%font #:%set-font #:%set-color #:%cg-set #:%array
                #:%string-array #:%dark #:%flipped #:%mint #:%root #:%target #:%on-action #:%completion #:%symbol-image
                #:%constrain #:%pin #:%animate #:%deliver))

(in-package #:kiln-mac-native)

#+kiln-c
(progn

;;; ---- small things ------------------------------------------------------------------------------------------------

(defun %items (object selector)
  "OBJECT's array SELECTOR's objects, a list -- the array held while it is read."
  (with-objects ((a (main object selector :retained)))
    (if (zerop a) '() (loop for i below (main a "count" :u64) collect (main a "objectAtIndex:" :pointer i)))))

(defun %text-of (object selector)
  "OBJECT's string SELECTOR, as Lisp text (\"\" for nil), held while it is read."
  (with-objects ((s (main object selector :retained))) (%lisp-text s)))

(defun %set-text (v text &optional (selector "setStringValue:"))
  (if text (with-objects ((s (%string text))) (main v selector :void s)) (main v selector :void 0)))

(defun %bounds (v) (main v "bounds" :doubles))
(defun %width (v) (third (multiple-value-list (%bounds v))))
(defun %height (v) (fourth (multiple-value-list (%bounds v))))
(defun %frame-of (v) (main v "frame" :doubles))
(defun %origin (v x y) (main v "setFrameOrigin:" :void (%d x) (%d y)))
(defun %mask (v mask) (main v "setAutoresizingMask:" :void mask))
(defun %hide (v hidden) (main v "setHidden:" :void (if hidden 1 0)))
(defun %hidden-p (v) (main v "isHidden" :bool))
(defun %tamic (v) (main v "setTranslatesAutoresizingMaskIntoConstraints:" :void 0))
(defun %window-of (v) (main v "window" :pointer))
(defun %fitting (v) (main v "fittingSize" :doubles))
(defun %release (&rest objects) (dolist (o objects) (when (and o (integerp o)) (kiln-c:objc-release o))))

(defun %color-of (name) "NSColor's class color NAME (\"labelColor\"), retained." (%named-color name))

(defun %bold (size) (main (%cls "NSFont") "boldSystemFontOfSize:" :retained (%d size)))
(defun %mono (size &optional (weight 0d0))
  (main (%cls "NSFont") "monospacedSystemFontOfSize:weight:" :retained (%d size) (%d weight)))

(defun %escape () (string (code-char 27)))
(defun %return-key () (string (code-char 13)))

;; a term's plist, read: (:TITLE "x" :ON t) by key name
(defun %pget (term key)
  (loop for (k v) on (if (listp term) term '()) by #'cddr
        when (and (symbolp k) (string= (symbol-name k) key)) return v))
(defun %flag (v) (and v (not (eql v 0))))
(defun %str (v) (and (stringp v) v))
(defun %int (v) (and (integerp v) v))
(defun %strings (v) (remove-if-not #'stringp (if (listp v) v '())))

(defun %term-color (v)
  "A colour term (retained, or 0): an RGB integer, or :LABEL :SECONDARY :TERTIARY :GRAY :DARKGRAY -- here the dark
   appearance's."
  (cond ((integerp v) (%color (logand v #xffffff)))
        ((and v (symbolp v))
         (let ((name (symbol-name v)))
           (cond ((string= name "LABEL") (%color-of "labelColor"))
                 ((string= name "SECONDARY") (%color-of "secondaryLabelColor"))
                 ((string= name "TERTIARY") (%color-of "tertiaryLabelColor"))
                 ((string= name "GRAY") (%color-of "systemGrayColor"))
                 ((string= name "DARKGRAY")                     ; the phone's dark systemGray2
                  (main (%cls "NSColor") "colorWithSRGBRed:green:blue:alpha:" :retained 0.39d0 0.39d0 0.4d0 1d0))
                 (t 0))))
        (t 0)))

(defun %dark-appearance ()
  (main (%cls "NSAppearance") "appearanceNamed:" :pointer (kiln-c:c-variable "NSAppearanceNameDarkAqua")))

(defun %attrs (&rest pairs)
  "An NSMutableDictionary (retained) of PAIRS: an attribute's name (the C variable's, \"NSFontAttributeName\"), then
   its value -- an object, which the dictionary keeps."
  (let ((d (main (%cls "NSMutableDictionary") "dictionary" :retained)))
    (loop for (k v) on pairs by #'cddr
          do (unless (or (null v) (zerop v)) (main d "setObject:forKey:" :void v (kiln-c:c-variable k))))
    d))

(defun %astring (text &rest pairs)
  "An NSAttributedString (retained) of TEXT with the attributes PAIRS (as %ATTRS's)."
  (with-objects ((s (%string text)) (d (apply #'%attrs pairs)))
    (%new "NSAttributedString" "initWithString:attributes:" s d)))

(defun %paragraph (alignment line-break)
  "An NSMutableParagraphStyle (retained): ALIGNMENT (0 left, 1 centre, 2 right) and LINE-BREAK (3 head, 4 tail ...)."
  (let ((p (%new "NSMutableParagraphStyle")))
    (main p "setAlignment:" :void alignment)
    (main p "setLineBreakMode:" :void line-break)
    p))

;;; ---- events: queued, and delivered from the frame loop ------------------------------------------------------------

(defvar *sends* (make-array 1 :initial-element nil) "events not yet delivered, newest first")
(defvar *timers* (make-array 1 :initial-element nil) "(time . cell) each: CELL's function, called once TIME has come")
(defvar *sources* (make-array 1 :initial-element nil) "(object reader fn) each: a recorder of ours, read each frame")
(defvar *started* (make-array 1 :initial-element nil))

(defun %send (kind h &optional value)
  (%start)
  (push (list kind h value) (svref *sends* 0)))

(defun %now () (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun %after (seconds fn)
  "FN from the frame loop once SECONDS have passed.  Returns a cell; (SETF (SVREF cell 0) NIL) cancels it."
  (%start)
  (let ((cell (make-array 1 :initial-element fn)))
    (push (cons (+ (%now) seconds) cell) (svref *timers* 0))
    cell))

(defun %cancel (cell) (when cell (setf (svref cell 0) nil)) nil)

(defun %poll-native ()
  ;; the recorders' calls
  (dolist (s (svref *sources* 0))
    (destructuring-bind (o reader fn) s
      (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring o) reader))
        (handler-case
            (funcall fn (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call))) call)
          (serious-condition (e) (format t "~&mac-native: ~a~%" e)))
        (kiln-c:objc-release-recorded call))))
  ;; the timers whose time has come
  (let ((now (%now)) (due '()))
    (setf (svref *timers* 0)
          (remove-if (lambda (entry)
                       (cond ((null (svref (cdr entry) 0)) t)
                             ((>= now (car entry)) (push (cdr entry) due) t)))
                     (svref *timers* 0)))
    (dolist (cell (nreverse due))
      (let ((fn (svref cell 0)))
        (setf (svref cell 0) nil)
        (when fn (handler-case (funcall fn) (serious-condition (e) (format t "~&mac-native timer: ~a~%" e)))))))
  ;; the events
  (let ((events (reverse (svref *sends* 0))))
    (setf (svref *sends* 0) nil)
    (dolist (e events) (%deliver (first e) (second e) (third e))))
  nil)

(defun %start ()
  (unless (svref *started* 0)
    (setf (svref *started* 0) t)
    (%target)                                                  ; mac-ui.lisp's actions, read each frame
    (kiln-swift:add-poller '%poll-native)))

;;; THE RECORDERS: one class for what a table, a view's frame and a search field tell us.  A data source's questions
;;; are answered from tables put in ahead; the rest is recorded, and FN (of the selector's name and the call) has it
;;; a frame later.

(defun %source-class ()
  (kiln-c:objc-define-recorder-class
   "ModusMacNativeSource" "NSTableViewDataSource"
   '(("numberOfRowsInTableView:" "q@:@" :answer)
     ("tableView:viewForTableColumn:row:" "@@:@@q" :answer)
     ("tableView:isGroupRow:" "B@:@q" :answer)
     ("tableView:shouldSelectRow:" "B@:@q" :answer)
     ("tableView:rowActionsForRow:edge:" "@@:@qq" :answer)
     ("tableViewSelectionDidChange:" . "v@:@")
     ("controlTextDidChange:" . "v@:@")
     ("viewChanged:" . "v@:@"))))

(defun %source (fn &key (entries 32) (answers 6))
  "A recorder of ours (retained, kept), FN given its calls each frame."
  (%start)
  (let ((o (kiln-c:objc-recorder (%source-class) entries :answers answers)))
    (push (list o (kiln-c:make-ring-reader) fn) (svref *sources* 0))
    o))

(defun %forget-source (o)
  (setf (svref *sources* 0) (remove o (svref *sources* 0) :key #'first)))

(defun %observe (o view name)
  "O's viewChanged: when VIEW posts NAME (\"NSViewFrameDidChangeNotification\")."
  (main (main (%cls "NSNotificationCenter") "defaultCenter" :pointer) "addObserver:selector:name:object:" :void
        o (kiln-c:objc-sel "viewChanged:") (kiln-c:c-variable name) view))

(defun %unobserve (o)
  (main (main (%cls "NSNotificationCenter") "defaultCenter" :pointer) "removeObserver:" :void o))

;;; ---- views: fills, rules, labels, buttons ---------------------------------------------------------------------------

(defun %fill-box (color-name)
  "An NSBox of the custom kind (+1) filled with NSColor's COLOR-NAME, borderless, sized to its superview: what
   NativeMac.swift's FillView drew -- drawn by AppKit, in the appearance's colour."
  (let ((box (%new-frame "NSBox" 0 0 10 10)))
    (main box "setBoxType:" :void 4)                                   ; custom
    (main box "setTitlePosition:" :void 0)                             ; no title
    (main box "setBorderWidth:" :void 0d0)
    (main box "setContentViewMargins:" :void 0d0 0d0)
    (with-objects ((c (if (stringp color-name) (%color-of color-name) (kiln-c:objc-retain color-name))))
      (main box "setFillColor:" :void c))
    (%mask box 18)
    box))

(defun %fill-view (color-name &optional (x 0) (y 0) (w 10) (h 10))
  "A flipped view (+1) filled with COLOR-NAME behind whatever goes into it."
  (let ((v (%flipped x y w h)) (box (%fill-box color-name)))
    (%frame box 0 0 w h)
    (main v "addSubview:" :void box)
    (kiln-c:objc-release box)
    v))

(defun %rule ()
  "A separator line (+1): an NSBox of the separator kind, drawn along its length."
  (let ((r (%new-frame "NSBox" 0 0 10 1)))
    (main r "setBoxType:" :void 2)
    r))

(defun %tlabel (text &key (size 13) (color "labelColor") bold (line-break 4))
  "A label (+1): an NSTextField's label, truncated at its tail."
  (let ((l (with-objects ((s (%string text))) (main (%cls "NSTextField") "labelWithString:" :retained s))))
    (with-objects ((f (if bold (%bold size) (%font size)))) (main l "setFont:" :void f))
    (with-objects ((c (if (stringp color) (%color-of color) (kiln-c:objc-retain color)))) (main l "setTextColor:" :void c))
    (main l "setLineBreakMode:" :void line-break)
    l))

(defun %wrapping-label (text &key (size 13) (color "labelColor") (width 360) (align 0))
  (let ((l (with-objects ((s (%string text))) (main (%cls "NSTextField") "wrappingLabelWithString:" :retained s))))
    (%set-font l size)
    (with-objects ((c (%color-of color))) (main l "setTextColor:" :void c))
    (main l "setAlignment:" :void align)
    (main l "setPreferredMaxLayoutWidth:" :void (%d width))
    l))

(defvar *mono-theme* (make-array 1 :initial-element nil) "app_theme: black and white rather than the accent")

(defun %accent ()
  "The theme's colour (retained): the system's accent, or the label colour."
  (%color-of (if (svref *mono-theme* 0) "labelColor" "controlAccentColor")))

(defun %clicks (control fn)
  "CONTROL's click calls FN (of nothing), a frame later."
  (%start)
  (%on-action control (lambda (sender) (declare (ignore sender)) (funcall fn))))

(defun %symbol-p (name)
  (let ((i (%symbol-image name))) (prog1 (plusp i) (%release i))))

(defun %bar-button (symbol title fn)
  "A bar's button (+1): the SF Symbol SYMBOL if there is one, else TITLE as text; its border shows under the
   pointer.  A click calls FN."
  (let* ((image (if symbol (with-objects ((d (%string title))) (with-objects ((s (%string symbol)))
                                                                 (main (%cls "NSImage") "imageWithSystemSymbolName:accessibilityDescription:"
                                                                       :retained s d)))
                    0))
         (b (%new-frame "NSButton" 0 0 30 28)))
    (main b "setBezelStyle:" :void 13)                                 ; recessed
    (main b "setShowsBorderOnlyWhileMouseInside:" :void 1)
    (if (plusp image)
        (progn (main b "setImage:" :void image)
               (main b "setImagePosition:" :void 1)                    ; image only
               (with-objects ((config (main (%cls "NSImageSymbolConfiguration") "configurationWithPointSize:weight:"
                                            :retained 15d0 0d0)))
                 (main b "setSymbolConfiguration:" :void config))
               (%set-text b title "setToolTip:")
               (%set-text b "" "setTitle:")
               (%set-text b title "setAccessibilityLabel:"))
        (%set-text b title "setTitle:"))
    (%release image)
    (when (svref *mono-theme* 0) (with-objects ((c (%color-of "labelColor"))) (main b "setContentTintColor:" :void c)))
    (when fn (%clicks b fn))
    b))

(defun %push-button (title fn)
  "A rounded push button (+1) titled TITLE; a click calls FN."
  (let ((b (with-objects ((s (%string title)))
             (main (%cls "NSButton") "buttonWithTitle:target:action:" :retained s 0 0))))
    (main b "setBezelStyle:" :void 1)
    (when fn (%clicks b fn))
    b))

(defun %key-equivalent (b key) (%set-text b key "setKeyEquivalent:"))

(defun %escape-button (fn)
  "A button no one sees (+1) whose key is Escape: FN.  What a sheet's cancelOperation: was."
  (let ((b (%push-button "" fn)))
    (%frame b 0 0 0 0)
    (%key-equivalent b (%escape))
    b))

;;; ---- menus -------------------------------------------------------------------------------------------------------

(defun %menu-item (title fn &key image on destructive)
  "A menu item (+1) whose choice calls FN."
  (let ((item (with-objects ((s (%string title)) (k (%string "")))
                (%new "NSMenuItem" "initWithTitle:action:keyEquivalent:" s 0 k))))
    (when fn (%clicks item fn))
    (when image
      (with-objects ((i (%symbol-image image))) (unless (zerop i) (main item "setImage:" :void i))))
    (main item "setState:" :void (if on 1 0))
    (when destructive
      (with-objects ((red (%color-of "systemRedColor"))
                     (font (main (%cls "NSFont") "menuFontOfSize:" :retained 0d0)))
        (with-objects ((a (%astring title "NSForegroundColorAttributeName" red "NSFontAttributeName" font)))
          (main item "setAttributedTitle:" :void a))))
    item))

(defun %menu (&optional (title ""))
  (let ((m (with-objects ((s (%string title))) (%new "NSMenu" "initWithTitle:" s))))
    (main m "setAutoenablesItems:" :void 0)
    m))

(defun %add-item (menu item) (main menu "addItem:" :void item) (%release item))
(defun %add-separator (menu) (%add-item menu (main (%cls "NSMenuItem") "separatorItem" :retained)))

(defun %section-header (menu title)
  (if (main (%cls "NSMenuItem") "respondsToSelector:" :bool (kiln-c:objc-sel "sectionHeaderWithTitle:"))
      (with-objects ((s (%string title))) (%add-item menu (main (%cls "NSMenuItem") "sectionHeaderWithTitle:" :retained s)))
      (let ((item (%menu-item title nil))) (main item "setEnabled:" :void 0) (%add-item menu item))))

(defun %menu-choices (term)
  "A term's menu choices: (id title image destructive) each."
  (loop for item in (if (listp term) term '())
        when (%int (%pget item "ID"))
          collect (list (%pget item "ID") (or (%str (%pget item "TITLE")) "") (%str (%pget item "IMAGE"))
                        (%flag (%pget item "DESTRUCTIVE")))))

(defun %bar-menu (bh items &key (event :menu) title-item)
  "A bar menu (+1) of ITEMS (plists of :ID :TITLE :SUBTITLE :IMAGE :ON :GROUP :HEADER :SUBMENU :SUBMENU-IMAGE): a
   rule between groups, a group's header, or the group a submenu.  A choice is EVENT with BH and the item's id.
   TITLE-ITEM: an item (retained, let go here) first -- a pull-down button's face."
  (let ((menu (%menu)) (group nil) (into nil))
    (setf into menu)
    (when title-item (%add-item menu title-item))
    (dolist (m (if (listp items) items '()))
      (let ((id (%int (%pget m "ID"))))
        (when id
          (let ((g (or (%int (%pget m "GROUP")) 0)))
            (unless (eql group g)
              (when group (%add-separator menu))
              (setf into menu)
              (let ((sub (%str (%pget m "SUBMENU"))) (header (%str (%pget m "HEADER"))))
                (cond (sub
                       (let ((holder (%menu-item sub nil :image (%str (%pget m "SUBMENU-IMAGE")))) (inner (%menu sub)))
                         (main holder "setSubmenu:" :void inner)
                         (main menu "addItem:" :void holder)
                         (%release holder)
                         (setf into inner)
                         (kiln-c:objc-release inner)))                  ; the holder keeps it
                      (header (%section-header menu header))))
              (setf group g))
            (let ((item (%menu-item (or (%str (%pget m "TITLE")) "") (lambda () (%send event bh id))
                                    :image (%str (%pget m "IMAGE")) :on (%flag (%pget m "ON")))))
              (when (and (%str (%pget m "SUBTITLE")) (main item "respondsToSelector:" :bool (kiln-c:objc-sel "setSubtitle:")))
                (%set-text item (%pget m "SUBTITLE") "setSubtitle:"))
              (%add-item into item))))))
    menu))

(defun %menu-button (symbol title)
  "A bar button (+1) that opens a menu: a pull-down pop-up button, the SF Symbol SYMBOL its face, no arrow.  AppKit
   opens the menu itself, and a choice is the item's action."
  (let ((b (%new "NSPopUpButton" "initWithFrame:pullsDown:" 0d0 0d0 34d0 28d0 1)))
    (main b "setBezelStyle:" :void 13)
    (main b "setShowsBorderOnlyWhileMouseInside:" :void 1)
    (main (main b "cell" :pointer) "setArrowPosition:" :void 0)       ; no arrow
    (%set-text b title "setToolTip:")
    (%set-text b title "setAccessibilityLabel:")
    (setf symbol (or symbol "ellipsis"))
    b))

(defun %face-item (symbol title)
  "A pull-down button's first item (+1): its face, the SF Symbol SYMBOL."
  (let ((item (%menu-item "" nil)))
    (with-objects ((i (with-objects ((s (%string symbol)) (d (%string title)))
                        (main (%cls "NSImage") "imageWithSystemSymbolName:accessibilityDescription:" :retained s d))))
      (unless (zerop i)
        (with-objects ((config (main (%cls "NSImageSymbolConfiguration") "configurationWithPointSize:weight:"
                                     :retained 15d0 0d0)))
          (with-objects ((sized (main i "imageWithSymbolConfiguration:" :retained config)))
            (main item "setImage:" :void (if (zerop sized) i sized))))))
    item))

(defun %set-pull-down (b menu)
  "The pull-down button B's menu MENU (let go here)."
  (main b "setMenu:" :void menu)
  (main b "selectItemAtIndex:" :void 0)
  (%release menu))

;;; ---- sheets -----------------------------------------------------------------------------------------------------

(defun %host-window ()
  "The window to show over: the modus window, or the sheet on top of it."
  (let ((root (%root)))
    (if (zerop root)
        0
        (let ((w (%window-of root)))
          (loop until (zerop w)
                do (let ((s (main w "attachedSheet" :pointer))) (if (zerop s) (return) (setf w s))))
          w))))

(defun %begin-sheet (content w h &key resizable)
  "A sheet (+1) on the host window holding CONTENT, W by H: NIL if there is no window."
  (let ((parent (%host-window)))
    (unless (zerop parent)
      (let ((sheet (%new "NSWindow" "initWithContentRect:styleMask:backing:defer:" 0d0 0d0 (%d w) (%d h)
                         (if resizable 9 1) 2 0)))             ; titled (and resizable); buffered
        (main sheet "setAppearance:" :void (%dark-appearance))
        (main sheet "setReleasedWhenClosed:" :void 0)
        (%frame content 0 0 w h)
        (%mask content 18)
        (main sheet "setContentView:" :void content)
        (main parent "beginSheet:completionHandler:" :void sheet 0)
        sheet))))

(defun %end-sheet (sheet)
  (let ((parent (main sheet "sheetParent" :pointer)))
    (unless (zerop parent) (main parent "endSheet:" :void sheet)))
  (main sheet "orderOut:" :void 0))

(defun %sheet-content (stack)
  "A content view (+1) for a sheet, STACK pinned inside it, and the size it needs: (values view w h)."
  (let ((container (%fill-view "windowBackgroundColor")))
    (%tamic stack)
    (main container "addSubview:" :void stack)
    (dolist (edge '("topAnchor" "bottomAnchor" "leadingAnchor" "trailingAnchor")) (%pin stack edge container))
    (multiple-value-bind (w h) (%fitting container)
      (values container w h))))

(defun %vstack (&key (spacing 8) (alignment 5) insets)
  "A vertical NSStackView (+1): ALIGNMENT 5 leading, 9 centre x; INSETS (top left bottom right)."
  (let ((s (%new "NSStackView")))
    (main s "setOrientation:" :void 1)
    (main s "setAlignment:" :void alignment)
    (main s "setSpacing:" :void (%d spacing))
    (when insets (destructuring-bind (top left bottom right) insets
                   (main s "setEdgeInsets:" :void (%d top) (%d left) (%d bottom) (%d right))))
    s))

(defun %hstack (views &key (spacing 8))
  "A horizontal NSStackView (+1) of VIEWS (each let go here)."
  (let ((s (with-objects ((a (%array views))) (main (%cls "NSStackView") "stackViewWithViews:" :retained a))))
    (main s "setOrientation:" :void 0)
    (main s "setSpacing:" :void (%d spacing))
    (apply #'%release views)
    s))

(defun %arrange (stack view) "VIEW (let go here) the last of STACK's." (main stack "addArrangedSubview:" :void view) (%release view))

(defun %width-is (v w)
  (with-objects ((a (main v "widthAnchor" :retained)))
    (with-objects ((c (main a "constraintEqualToConstant:" :retained (%d w)))) (main c "setActive:" :void 1))))

(defun %height-is (v h)
  (with-objects ((a (main v "heightAnchor" :retained)))
    (with-objects ((c (main a "constraintEqualToConstant:" :retained (%d h)))) (main c "setActive:" :void 1))))

;;; ---- the title ------------------------------------------------------------------------------------------------------
;;; One label centred in the room between the bar's buttons, a smaller line under it when there is a subtitle, or --
;;; the browser's columns -- a label over each column, the current in bold.

(defstruct (mtitle (:conc-name tt-)) view label subtitle segments (seg-labels '()) span)

(defun %make-title ()
  (let* ((v (%flipped 0 0 100 43)) (label (%tlabel "" :line-break 3)) (sub (%tlabel "" :size 11 :color "secondaryLabelColor" :line-break 5))
         (segments (%flipped 0 0 100 43)) (tt (make-mtitle :view v :label label :subtitle sub :segments segments)))
    (main label "setAlignment:" :void 1)
    (main label "setMaximumNumberOfLines:" :void 1)
    (main sub "setAlignment:" :void 1)
    (%hide sub t)
    (%hide segments t)
    (dolist (x (list label segments sub)) (main v "addSubview:" :void x))
    tt))

(defun %title-plain (tt text)
  (with-objects ((style (%paragraph 1 4)) (font (%bold 14)) (c (%color-of "labelColor")))
    (with-objects ((a (%astring text "NSFontAttributeName" font "NSForegroundColorAttributeName" c
                                "NSParagraphStyleAttributeName" style)))
      (main (tt-label tt) "setAttributedStringValue:" :void a))))

(defun %path-string (parts)
  "PARTS as one attributed string (retained): the last in bold, the rest grey, \" / \" between; centred, the head
   giving way to an ellipsis."
  (let ((out (%new "NSMutableAttributedString")))
    (with-objects ((bold (%bold 14)) (body (%font 14)) (label (%color-of "labelColor"))
                   (secondary (%color-of "secondaryLabelColor")) (tertiary (%color-of "tertiaryLabelColor")))
      (flet ((add (text font color)
               (with-objects ((a (%astring text "NSFontAttributeName" font "NSForegroundColorAttributeName" color)))
                 (main out "appendAttributedString:" :void a))))
        (loop for (part . more) on parts
              do (add part (if more body bold) (if more secondary label))
                 (when more (add " / " body tertiary)))))
    (with-objects ((style (%paragraph 1 3)))
      (main out "addAttribute:value:range:" :void (kiln-c:c-variable "NSParagraphStyleAttributeName") style
            0 (main out "length" :u64)))
    out))

(defun %title-path (tt parts)
  (with-objects ((s (%path-string parts))) (main (tt-label tt) "setAttributedStringValue:" :void s)))

(defun %title-subtitle (tt text)
  (%set-text (tt-subtitle tt) text)
  (%hide (tt-subtitle tt) (zerop (length text)))
  (%title-relayout tt))

(defun %title-segments (tt items)
  "ITEMS (text (x y w h) current) each: a label per column instead of the one label; none, the one label again."
  (%hide (tt-label tt) items)
  (%hide (tt-segments tt) (null items))
  (loop while (< (length (tt-seg-labels tt)) (length items))
        do (let ((l (%tlabel "" :size 14 :line-break 5)))
             (main l "setAlignment:" :void 1)
             (main (tt-segments tt) "addSubview:" :void l)
             (setf (tt-seg-labels tt) (append (tt-seg-labels tt) (list l)))))
  (let ((height (%height (tt-segments tt))))
    (loop for l in (tt-seg-labels tt) for i from 0
          do (if (>= i (length items))
                 (%hide l t)
                 (destructuring-bind (text rect current) (nth i items)
                   (%hide l nil)
                   (%set-text l text)
                   (with-objects ((f (if current (%bold 14) (%font 14)))
                                  (c (%color-of (if current "labelColor" "secondaryLabelColor"))))
                     (main l "setFont:" :void f)
                     (main l "setTextColor:" :void c))
                   (%frame l (first rect) (/ (- height 20) 2) (third rect) 20))))))

(defun %title-relayout (tt)
  "With a subtitle, the title (or the column titles) moves up to make room for it beneath."
  (multiple-value-bind (x y w h) (%bounds (tt-view tt))
    (declare (ignore x y))
    (let* ((sub-shown (not (%hidden-p (tt-subtitle tt))))
           (top-y (if sub-shown 1 0)) (top-h (if sub-shown (- h 16) h))
           (span (and (not (%hidden-p (tt-segments tt))) (tt-span tt))))
      (%frame (tt-label tt) 0 (- (+ top-y (/ top-h 2)) 10) w 20)
      (%frame (tt-segments tt) 0 top-y w top-h)
      (dolist (l (tt-seg-labels tt))
        (multiple-value-bind (lx ly lw) (%frame-of l) (declare (ignore ly)) (%frame l lx (/ (- top-h 20) 2) lw 20)))
      (%frame (tt-subtitle tt) (if span (first span) 0) (- h 18) (if span (third span) w) 15))))

;;; ---- screens and the navigation container -----------------------------------------------------------------------

(defstruct (mscreen (:conc-name scr-)) handle view title path (subtitle "") (left '()) (right '()) (tables '()) composer nav)
(defstruct (mnav (:conc-name nav-)) handle view bar back left-row right-row title content status (stack '()) sheet
  (root 0) source back-shown escape)

(defvar *navs* (make-hash-table) "a navigation container's handle: its MNAV")
(defvar *screens* (make-hash-table) "a screen's handle: its MSCREEN")
(defvar *bar-items* (make-hash-table) "a bar button's handle: (button . menu-p)")
(defvar *composers* (make-hash-table) "a compose bar's handle: its MCOMPOSER")
(defvar *tables* (make-hash-table) "a table's handle: its MTABLE (mac-table.lisp)")
(defvar *browsers* (make-hash-table) "a browser screen's handle: its MBROWSER (mac-browser.lisp)")

(defun %browser-of (h) (gethash h *browsers*))
(defun %top (n) (first (nav-stack n)))

(defun %make-screen (title)
  (let* ((v (%flipped 0 0 100 100)) (s (make-mscreen :handle (%mint) :view v :title title)))
    (main v "setWantsLayer:" :void 1)
    (%mask v 18)
    (setf (gethash (scr-handle s) *screens*) s)
    s))

(defun %screen-relayout (s)
  "S's view's parts in its bounds: its tables over its compose bar, or its browser's pages and pane."
  (multiple-value-bind (bx by bw bh) (%bounds (scr-view s))
    (declare (ignore bx by))
    (let* ((c (scr-composer s)) (bottom (if c 52 0)))
      (dolist (th (scr-tables s))
        (let ((tb (gethash th *tables*)))
          (when tb (%frame (%table-box tb) 0 0 bw (max 0 (- bh bottom))) (%table-layout tb))))
      (when c (%frame (comp-view c) 0 (- bh bottom) bw bottom) (%composer-layout c))
      (let ((b (%browser-of (scr-handle s)))) (when b (%browser-layout b))))))

(defun %bar-changed (s)
  "S's bar changed: the bar shows it again, if S is the screen on top."
  (let ((n (scr-nav s))) (when (and n (eq (%top n) s)) (%refresh-bar n))))

(defun %make-nav (title)
  (%start)
  (let* ((v (%fill-view "controlBackgroundColor"))
         (bar (%fill-view "windowBackgroundColor" 0 0 100 44))
         (rule (%rule))
         (n (make-mnav :handle (%mint) :view v :bar bar
                       :left-row (%hstack '() :spacing 2) :right-row (%hstack '() :spacing 2)
                       :title (%make-title)
                       :content (%fill-view "controlBackgroundColor")
                       :status (%make-status-bar))))
    (setf (nav-back n) (%bar-button "chevron.backward" "Back" (lambda () (%go-back n))))
    (main v "setWantsLayer:" :void 1)
    (main v "setAppearance:" :void (%dark-appearance))
    (main (nav-content n) "setWantsLayer:" :void 1)
    (main (main (nav-content n) "layer" :pointer) "setMasksToBounds:" :void 1)
    (%hide (nav-back n) t)
    (dolist (x (list (nav-back n) (nav-left-row n) (nav-right-row n) (tt-view (nav-title n)))) (main bar "addSubview:" :void x))
    (%frame rule 0 43 100 1)
    (main bar "addSubview:" :void rule)
    (%mask rule 2)
    (%release rule)
    (dolist (x (list (nav-content n) (st-view (nav-status n)) bar)) (main v "addSubview:" :void x))
    (%mask bar 2)
    (%mask (nav-content n) 18)
    (%mask (st-view (nav-status n)) 10)                                  ; its width, and the margin above it
    (%hide (st-view (nav-status n)) t)
    (setf (nav-escape n) (%escape-button (lambda () (%go-back n))))
    (main v "addSubview:" :void (nav-escape n))
    ;; resized (the window, a sheet): laid out again, a frame later
    (let ((o (%source (lambda (name call) (declare (ignore call))
                        (when (string= name "viewChanged:") (%nav-relayout n))))))
      (setf (nav-source n) o)
      (main v "setPostsFrameChangedNotifications:" :void 1)
      (%observe o v "NSViewFrameDidChangeNotification"))
    (let ((root (%make-screen title)))
      (setf (nav-root n) (scr-handle root))
      (%nav-push n root nil))
    (setf (gethash (nav-handle n) *navs*) n)
    (%watch-keys)
    n))

(defun %nav-relayout (n)
  (multiple-value-bind (bx by w h) (%bounds (nav-view n))
    (declare (ignore bx by))
    (let* ((status (nav-status n)) (sh (if (st-shown status) 32 0)))
      (%frame (nav-bar n) 0 0 w 44)
      (%frame (nav-content n) 0 44 w (max 0 (- h 44 sh)))
      (%frame (st-view status) 0 (- h sh) w sh)
      (%hide (st-view status) (zerop sh))
      (when (plusp sh) (%status-relayout status))
      (multiple-value-bind (cx cy cw ch) (%bounds (nav-content n))
        (declare (ignore cx cy))
        (dolist (s (nav-stack n))
          (let ((x (if (%hidden-p (scr-view s)) 0 (first (multiple-value-list (%frame-of (scr-view s)))))))
            (%frame (scr-view s) x 0 cw ch)
            (%screen-relayout s))))
      (%layout-bar n))))

(defun %arranged-p (row) (plusp (length (%items row "arrangedSubviews"))))

(defun %layout-bar (n)
  (let* ((w (%width (nav-bar n))) (h 44) (x 8))
    (unless (%hidden-p (nav-back n))
      (%frame (nav-back n) 6 (/ (- h 28) 2) 34 28)
      (setf x 44))
    (let ((lw (if (%arranged-p (nav-left-row n)) (nth-value 0 (%fitting (nav-left-row n))) 0)))
      (%frame (nav-left-row n) x (/ (- h 28) 2) lw 28)
      (when (plusp lw) (incf x (+ lw 8)))
      (let* ((rw (if (%arranged-p (nav-right-row n)) (nth-value 0 (%fitting (nav-right-row n))) 0))
             (right (- w 8 rw (if (plusp rw) 8 0))))
        (%frame (nav-right-row n) (- w 8 rw) (/ (- h 28) 2) rw 28)
        (%mask (nav-right-row n) 1)                                    ; its left margin grows
        (%frame (tt-view (nav-title n)) x 0 (max 0 (- right x)) (1- h))
        (%mask (tt-view (nav-title n)) 2)
        (%title-relayout (nav-title n))))
    (let* ((top (%top n)) (b (and top (%browser-of (scr-handle top)))))
      (when b (%browser-layout-title b)))))

(defun %refresh-bar (n)
  "The bar as the screen on top has it: back when there is somewhere to go back to (a screen, or a browser's
   folder), its buttons, its title."
  (let ((top (%top n)))
    (when top
      (let* ((b (%browser-of (scr-handle top)))
             (back (or (> (length (nav-stack n)) 1) (and b (> (length (%browser-pages b)) 1)))))
        (setf (nav-back-shown n) back)
        (%hide (nav-back n) (not back))
        (dolist (row (list (nav-left-row n) (nav-right-row n)))
          (dolist (v (%items row "arrangedSubviews"))
            (main row "removeArrangedSubview:" :void v)
            (main v "removeFromSuperview" :void)))
        (dolist (bh (scr-left top)) (main (nav-left-row n) "addArrangedSubview:" :void (car (gethash bh *bar-items*))))
        ;; the phone's right-hand items run right to left: the first added is the rightmost
        (dolist (bh (reverse (scr-right top))) (main (nav-right-row n) "addArrangedSubview:" :void (car (gethash bh *bar-items*))))
        (if (scr-path top) (%title-path (nav-title n) (scr-path top)) (%title-plain (nav-title n) (scr-title top)))
        (unless b (%title-segments (nav-title n) '()))
        (%title-subtitle (nav-title n) (scr-subtitle top))
        (%layout-bar n)))))

(defun %content-size (n)
  (multiple-value-bind (x y w h) (%bounds (nav-content n)) (declare (ignore x y)) (values w h)))

(defun %nav-push (n s animated)
  (let ((below (%top n)))
    (push s (nav-stack n))
    (setf (scr-nav s) n)
    (%hide (scr-view s) nil)
    (multiple-value-bind (w h) (%content-size n)
      (%frame (scr-view s) 0 0 w h)
      (main (nav-content n) "addSubview:" :void (scr-view s))
      (%screen-relayout s)
      (%refresh-bar n)
      (if (or (not animated) (null below) (zerop (%window-of (nav-view n))))
          (when below (%hide (scr-view below) t))
          (let ((sv (scr-view s)) (bv (scr-view below)))
            (%origin sv w 0)
            (%animate 280 (lambda ()
                            (main (main sv "animator" :pointer) "setFrameOrigin:" :void 0d0 0d0)
                            (main (main bv "animator" :pointer) "setFrameOrigin:" :void (%d (* w -0.3)) 0d0))
                      (lambda ()
                        (unless (eq (%top n) below)
                          (%hide bv t)
                          (%origin bv 0 0)))))))))

(defun %nav-pop (n animated)
  "Back one screen: it slides away, and a POP for it follows (for a browser's screen, its pages go with it)."
  (when (> (length (nav-stack n)) 1)
    (let* ((top (pop (nav-stack n))) (below (%top n)) (tv (scr-view top)) (bv (scr-view below)))
      (%hide bv nil)
      (multiple-value-bind (w h) (%content-size n)
        (%frame bv 0 0 w h)
        (%screen-relayout below)
        (%refresh-bar n)
        (if (or (not animated) (zerop (%window-of (nav-view n))))
            (progn (main tv "removeFromSuperview" :void) (%popped top))
            (progn
              (%origin bv (* w -0.3) 0)
              (%animate 250 (lambda ()
                              (main (main tv "animator" :pointer) "setFrameOrigin:" :void (%d w) 0d0)
                              (main (main bv "animator" :pointer) "setFrameOrigin:" :void 0d0 0d0))
                        (lambda () (main tv "removeFromSuperview" :void) (%popped top)))))))))

(defun %popped (s)
  (let ((b (%browser-of (scr-handle s))))
    (when b
      (%browser-close-preview b nil)
      (%browser-forget b)))
  (dolist (th (scr-tables s)) (%forget-table th))
  (%send :pop (scr-handle s))
  (remhash (scr-handle s) *screens*))

(defun %go-back (n)
  "The back button, Escape in a sheet, or Command-[: a browser goes up a folder (and from its first, leaves); a
   screen pops.  True if it went."
  (let ((top (%top n)))
    (when (and top (nav-back-shown n))
      (let ((b (%browser-of (scr-handle top))))
        (if b (%browser-back b) (%nav-pop n t)))
      t)))

(defun %refresh-shown (n)
  "Command-R: the tables of the screen on top that refresh (a browser's: the page on top), each a REFRESH."
  (let* ((top (%top n)) (b (and top (%browser-of (scr-handle top))))
         (handles (cond ((null top) '())
                        (b (let ((p (car (last (%browser-pages b))))) (if p (list (%page-table-handle p)) '())))
                        (t (scr-tables top)))))
    (dolist (th handles)
      (let ((tb (gethash th *tables*))) (when (and tb (%table-refreshable-p tb)) (%table-begin-refresh tb))))))

(defun %front-nav ()
  "The front navigation container: the newest one whose window is shown -- the key window's, if one is."
  (let ((key (main (main (%cls "NSApplication") "sharedApplication" :pointer) "keyWindow" :pointer))
        (best nil) (best-key nil))
    (maphash (lambda (h n)
               (let ((w (%window-of (nav-view n))))
                 (when (and (plusp w) (main w "isVisible" :bool) (not (%hidden-p (nav-view n))))
                   (when (or (null best) (> h (nav-handle best))) (setf best n))
                   (when (and (= w key) (or (null best-key) (> h (nav-handle best-key)))) (setf best-key n)))))
             *navs*)
    (or best-key best)))

;; COMMAND-[ AND COMMAND-R: NativeMac.swift watched the keys (a local event monitor, which would ask Lisp at every key
;; press); here they are a Go menu's items, whose keys AppKit matches itself.
(defvar *keys-watched* (make-array 1 :initial-element nil))

(defun %watch-keys ()
  (unless (svref *keys-watched* 0)
    (let ((bar (main (main (%cls "NSApplication") "sharedApplication" :pointer) "mainMenu" :pointer)))
      (unless (zerop bar)
        (setf (svref *keys-watched* 0) t)
        (let ((menu (%menu "Go")) (holder (%menu-item "Go" nil)))
          (let ((back (%menu-item "Back" (lambda () (let ((n (%front-nav))) (when n (%go-back n)))))))
            (%key-equivalent back "[")
            (%add-item menu back))
          (let ((refresh (%menu-item "Refresh" (lambda () (let ((n (%front-nav))) (when n (%refresh-shown n)))))))
            (%key-equivalent refresh "r")
            (%add-item menu refresh))
          (main holder "setSubmenu:" :void menu)
          (%release menu)
          (%add-item bar holder))))))

(defun %install-root (n)
  "N fills the modus window -- once there is a window (the image can start before it)."
  (let ((tries 600))
    (flet ((try ()
             (let ((root (%root)))
               (cond ((plusp root)
                      (multiple-value-bind (x y w h) (%bounds root) (%frame (nav-view n) x y w h))
                      (%mask (nav-view n) 18)
                      (main root "addSubview:" :void (nav-view n))
                      (%nav-relayout n)
                      t)
                     (t (<= (decf tries) 0))))))
      (unless (try) (kiln-swift:add-poller #'try)))))

(defui "app_nav_new" (p n quiet)
  (let ((nav (%make-nav (%text p n))))
    (%install-root nav)
    (nav-handle nav)))

(defui "app_nav_present" (p n)
  (let ((host (%host-window)))
    (if (zerop host)
        0
        (let ((nav (%make-nav (%text p n))))
          (multiple-value-bind (hw hh) (let ((c (main host "contentView" :pointer)))
                                         (if (zerop c) (values 900 640) (values (%width c) (%height c))))
            (let ((sheet (%begin-sheet (nav-view nav) (max 520 (- hw 60)) (max 400 (- hh 60)) :resizable t)))
              (if (null sheet)
                  0
                  (progn (setf (nav-sheet nav) sheet)
                         (%nav-relayout nav)
                         (nav-handle nav)))))))))

(defui "app_nav_dismiss" (h)
  (let ((n (gethash h *navs*)))
    (if (null n) 0 (progn (when (nav-sheet n) (%end-sheet (nav-sheet n))) 1))))

(defui "app_nav_root" (h) (let ((n (gethash h *navs*))) (if n (nav-root n) 0)))

(defui "app_push" (h p n)
  (let ((nav (gethash h *navs*)))
    (if (null nav) 0 (let ((s (%make-screen (%text p n)))) (%nav-push nav s t) (scr-handle s)))))

(defui "app_screen" (p n) (scr-handle (%make-screen (%text p n))))

(defui "app_show" (h sh)
  (let ((nav (gethash h *navs*)) (s (gethash sh *screens*)))
    (if (and nav s) (progn (%nav-push nav s t) 1) 0)))

(defui "app_pop" (h)
  (let ((nav (gethash h *navs*))) (when nav (%nav-pop nav t)) 1))

(defui "app_path_title" (h p n)
  (let ((s (gethash h *screens*)))
    (if (null s)
        0
        (let ((parts (%strings (%term p n))))
          (setf (scr-path s) parts (scr-title s) (or (car (last parts)) ""))
          (%bar-changed s)
          1))))

(defui "app_set_title" (h p n)
  (let ((s (gethash h *screens*)))
    (if (null s) 0 (progn (setf (scr-title s) (%text p n) (scr-path s) nil) (%bar-changed s) 1))))

(defvar *menu-symbols* (make-hash-table) "a menu button: the symbol on its face")

(defun %add-bar-item (s bh button right &optional menu-p)
  (setf (gethash bh *bar-items*) (cons button menu-p))
  (if right
      (setf (scr-right s) (append (scr-right s) (list bh)))
      (setf (scr-left s) (append (scr-left s) (list bh))))
  (%bar-changed s))

(defui "app_bar_button" (h p n right)
  (let ((s (gethash h *screens*)))
    (if (null s)
        0
        (let* ((bh (%mint)) (name (%text p n))
               (b (%bar-button (and (%symbol-p name) name) name (lambda () (%send :tap bh)))))
          (%add-bar-item s bh b (/= right 0))
          bh))))

(defui "app_bar_menu" (h p n)
  (let ((s (gethash h *screens*)) (term (%term p n)))
    (if (null s)
        0
        (let* ((bh (%mint)) (symbol (or (%str (%pget term "SYMBOL")) "ellipsis"))
               (b (%menu-button symbol "Menu")))
          (%set-pull-down b (%bar-menu bh (%pget term "ITEMS") :title-item (%face-item symbol "Menu")))
          (setf (gethash b *menu-symbols*) symbol)
          (%add-bar-item s bh b (%flag (%pget term "RIGHT")) t)
          bh))))

(defui "app_bar_menu_set" (h p n)
  (let ((item (gethash h *bar-items*)))
    (when (and item (cdr item))
      (let ((symbol (gethash (car item) *menu-symbols* "ellipsis")))
        (%set-pull-down (car item) (%bar-menu h (%term p n) :title-item (%face-item symbol "Menu")))))
    1))

(defui "app_bar_button_enable" (h on)
  (let ((item (gethash h *bar-items*)))
    (when item (main (car item) "setEnabled:" :void (if (/= on 0) 1 0)))
    1))

(defui "app_theme" (mono)
  (setf (svref *mono-theme* 0) (/= mono 0))
  1)

(defui "app_orientation" (which) 1)                                  ; a Mac is always landscape

;;; ---- the compose bar ------------------------------------------------------------------------------------------------
;;; A text field and a send button along a screen's bottom.  Send (or Return, the field's action) is a COMPOSE event
;;; with the text, and the field is emptied.  The screen's tables end above it.

(defstruct (mcomposer (:conc-name comp-)) handle view field rule send)

(defun %composer-send (c)
  (let ((text (string-trim '(#\Space #\Tab #\Newline #\Return) (%text-of (comp-field c) "stringValue"))))
    (when (plusp (length text))
      (%set-text (comp-field c) "")
      (%send :compose (comp-handle c) text))))

(defun %composer-layout (c)
  (multiple-value-bind (x y w h) (%bounds (comp-view c))
    (declare (ignore x y))
    (%frame (comp-rule c) 0 0 w 1)
    (%frame (comp-field c) 12 (/ (- h 28) 2) (max 0 (- w 12 48)) 28)
    (%frame (comp-send c) (- w 42) (/ (- h 32) 2) 32 32)))

(defun %make-composer (h placeholder)
  (let* ((v (%fill-view "windowBackgroundColor" 0 0 400 52))
         (c (make-mcomposer :handle h :view v :field (%new-frame "NSTextField" 12 12 300 28) :rule (%rule))))
    (%set-text (comp-field c) placeholder "setPlaceholderString:")
    (main (comp-field c) "setBezelStyle:" :void 1)                    ; rounded
    (%set-font (comp-field c) 13d0)
    (%clicks (comp-field c) (lambda () (%composer-send c)))           ; Return
    (let ((b (%bar-button "arrow.up.circle.fill" "Send" (lambda () (%composer-send c)))))
      (with-objects ((config (main (%cls "NSImageSymbolConfiguration") "configurationWithPointSize:weight:" :retained 22d0 0d0)))
        (main b "setSymbolConfiguration:" :void config))
      (main b "setShowsBorderOnlyWhileMouseInside:" :void 0)
      (main b "setBordered:" :void 0)
      (setf (comp-send c) b))
    (dolist (x (list (comp-rule c) (comp-field c) (comp-send c))) (main v "addSubview:" :void x))
    (%mask (comp-rule c) 2) (%mask (comp-field c) 2) (%mask (comp-send c) 1)
    c))

(defui "app_compose" (h p n)
  (let ((s (gethash h *screens*)))
    (if (null s)
        0
        (let* ((ch (%mint)) (c (%make-composer ch (%text p n))))
          (when (scr-composer s) (main (comp-view (scr-composer s)) "removeFromSuperview" :void))
          (setf (scr-composer s) c (gethash ch *composers*) c)
          (main (scr-view s) "addSubview:" :void (comp-view c))
          (%mask (comp-view c) 10)
          (%screen-relayout s)
          ch))))

;;; ---- the status bar --------------------------------------------------------------------------------------------
;;; What the app is doing, along the bottom of the navigation container: a spinner while there is no measure, a bar
;;; filled to the progress (forward only), or a checkmark for a result; the text ("Doing x — how far"); Cancel while it
;;; works (a STATUSCANCEL), OK on a result (which clears it).

(defstruct (mstatus (:conc-name st-)) view icon spinner meter text cancel ok shown clearing on-cancel on-change
  (last-fill 0d0) measured finishing)


(defun %make-status-bar ()
  (let* ((v (%fill-view "windowBackgroundColor" 0 0 400 32))
         (rule (%rule))
         (s (make-mstatus :view v :icon (%new-frame "NSImageView" 12 8 16 16)
                          :spinner (%new-frame "NSProgressIndicator" 12 8 16 16)
                          :meter (%new-frame "NSProgressIndicator" 36 10 140 12)
                          :text (%tlabel "" :line-break 5))))
    (main (st-spinner s) "setStyle:" :void 1)
    (main (st-spinner s) "setControlSize:" :void 1)                    ; small
    (main (st-spinner s) "setDisplayedWhenStopped:" :void 0)
    (let ((m (st-meter s)))
      (main m "setStyle:" :void 0)
      (main m "setIndeterminate:" :void 0)
      (main m "setMinValue:" :void 0d0)
      (main m "setMaxValue:" :void 1d0)
      (main m "setControlSize:" :void 1))
    (with-objects ((check (%symbol-image "checkmark.circle" "Done")) (green (%color-of "systemGreenColor")))
      (main (st-icon s) "setImage:" :void check)
      (main (st-icon s) "setContentTintColor:" :void green))
    (setf (st-cancel s) (%push-button "Cancel" (lambda () (when (st-on-cancel s) (funcall (st-on-cancel s)))))
          (st-ok s) (%push-button "OK" (lambda ()
                                         (setf (st-shown s) nil)
                                         (%status-reset s)
                                         (when (st-on-change s) (funcall (st-on-change s))))))
    (dolist (b (list (st-cancel s) (st-ok s))) (main b "setControlSize:" :void 1))
    (%frame rule 0 0 400 1)
    (%mask rule 2)
    (dolist (x (list rule (st-icon s) (st-spinner s) (st-meter s) (st-text s) (st-cancel s) (st-ok s)))
      (main v "addSubview:" :void x))
    (%release rule)
    s))

(defun %status-relayout (s)
  (multiple-value-bind (bx by w h) (%bounds (st-view s))
    (declare (ignore bx by))
    (let ((x 12))
      (%frame (st-icon s) x (/ (- h 16) 2) 16 16)
      (%frame (st-spinner s) x (/ (- h 16) 2) 16 16)
      (incf x 24)
      (when (st-measured s)
        (%frame (st-meter s) x (/ (- h 12) 2) 140 12)
        (incf x 152))
      (%frame (if (%hidden-p (st-ok s)) (st-cancel s) (st-ok s)) (- w 84) (/ (- h 22) 2) 76 22)
      (%frame (st-text s) x (/ (- h 16) 2) (max 0 (- w 92 x)) 16))))

(defun %split-dash (message)
  (let ((at (search " — " message)))
    (if at (values (subseq message 0 at) (subseq message (+ at 3))) (values message nil))))

(defun %status-show (s message progress done)
  "PROGRESS 0-1, or NIL: no measure; DONE: a result."
  (multiple-value-bind (head rest) (%split-dash message)
    (let ((out (%new "NSMutableAttributedString")))
      (with-objects ((f12 (%font 12)) (f11 (%font 11)) (label (%color-of "labelColor"))
                     (secondary (%color-of "secondaryLabelColor")))
        (with-objects ((a (%astring head "NSFontAttributeName" f12 "NSForegroundColorAttributeName" label)))
          (main out "appendAttributedString:" :void a))
        (when rest
          (with-objects ((a (%astring (concatenate 'string "   " rest) "NSFontAttributeName" f11
                                      "NSForegroundColorAttributeName" secondary)))
            (main out "appendAttributedString:" :void a))))
      (main (st-text s) "setAttributedStringValue:" :void out)
      (%release out)))
  (%set-text (st-text s) message "setToolTip:")
  (setf (st-finishing s) (%cancel (st-finishing s)))
  (let ((was-measured (and (st-measured s) (plusp (st-last-fill s)))))
    (%hide (st-cancel s) done)
    (%hide (st-ok s) (not done))
    (setf (st-measured s) (and (not done) progress t))
    (cond
      ((and done was-measured)
       ;; the meter's last stretch filled, then the checkmark
       (main (st-spinner s) "stopAnimation:" :void 0)
       (%hide (st-icon s) t)
       (%hide (st-meter s) nil)
       (let ((m (st-meter s)))
         (%animate 250 (lambda () (main (main m "animator" :pointer) "setDoubleValue:" :void 1d0))))
       (setf (st-last-fill s) 0d0
             (st-finishing s) (%after 0.3 (lambda () (setf (st-finishing s) nil) (%hide (st-meter s) t) (%hide (st-icon s) nil)))))
      (t
       (%hide (st-icon s) (not done))
       (%hide (st-meter s) (not (st-measured s)))
       (cond (done (main (st-spinner s) "stopAnimation:" :void 0))
             (progress
              (main (st-spinner s) "stopAnimation:" :void 0)
              (setf (st-last-fill s) (max (st-last-fill s) (* (max 0d0 (min 1d0 progress)) 0.95d0)))
              (main (st-meter s) "setDoubleValue:" :void (%d (st-last-fill s))))
             (t (setf (st-last-fill s) 0d0)
                (main (st-spinner s) "startAnimation:" :void 0)))))
    (%status-relayout s)))

(defun %status-reset (s)
  (setf (st-last-fill s) 0d0)
  (main (st-spinner s) "stopAnimation:" :void 0))

(defui "app_status" (h p n permille cancellable)
  (let ((nav (gethash h *navs*)))
    (if (null nav)
        0
        (let ((s (nav-status nav)) (message (%text p n)))
          (setf (st-clearing s) (%cancel (st-clearing s)))
          (unless (st-on-change s) (setf (st-on-change s) (lambda () (%nav-relayout nav))))
          (cond
            ((zerop (length message))
             ;; a moment later, so a status given straight after does not make the bar go and come back
             (when (st-shown s)
               (setf (st-clearing s) (%after 0.25 (lambda ()
                                                    (setf (st-clearing s) nil (st-shown s) nil)
                                                    (%status-reset s)
                                                    (%nav-relayout nav))))))
            (t
             (let ((working (/= cancellable 0)))
               (setf (st-on-cancel s) (lambda () (%send :statuscancel h)))
               (%status-show s message (and working (<= permille 1000) (/ permille 1000d0)) (not working))
               (unless (st-shown s)
                 (setf (st-shown s) t)
                 (%nav-relayout nav)))))
          1))))

;;; ---- alerts with fields ------------------------------------------------------------------------------------------

(defstruct (malert (:conc-name al-)) title message (actions '()) (fields '()))
(defvar *alerts* (make-hash-table) "an alert's handle: its MALERT")

(defui "app_alert" (tp tn mp mn sheet)
  (let ((h (%mint)))
    (setf (gethash h *alerts*) (make-malert :title (and (plusp tn) (%text tp tn)) :message (and (plusp mn) (%text mp mn))))
    h))

(defui "app_alert_action" (h p n style)
  (let ((a (gethash h *alerts*)))
    (if (null a)
        0
        (progn (setf (al-actions a) (append (al-actions a) (list (cons (%text p n) style))))
               (1- (length (al-actions a)))))))

(defui "app_alert_field" (h pp pn tp tn secure)
  (let ((a (gethash h *alerts*)))
    (if (null a)
        0
        (progn (setf (al-fields a) (append (al-fields a) (list (list (%text pp pn) (%text tp tn) (/= secure 0)))))
               1))))

(defun %text-field (placeholder text &key secure (width 260))
  "A text field (+1), held to WIDTH by a constraint."
  (let ((f (%new (if secure "NSSecureTextField" "NSTextField"))))
    (%set-text f placeholder "setPlaceholderString:")
    (%set-text f text)
    (%tamic f)
    (%width-is f width)
    f))

(defui "app_alert_show" (h)
  ;; the Mac's default button is its rightmost: the first added that is not a cancel -- or the cancel, where the only
  ;; other choice destroys something
  (let ((a (gethash h *alerts*)) (host (%host-window)))
    (if (or (null a) (zerop host))
        0
        (let* ((alert (%new "NSAlert"))
               (actions (al-actions a))
               (cancels (loop for (nil . style) in actions for i from 0 when (= style 1) collect i))
               (others (loop for (nil . style) in actions for i from 0 unless (= style 1) collect i))
               (only-destructive (and others (every (lambda (i) (= 2 (cdr (nth i actions)))) others)))
               (order (if only-destructive (append cancels others) (append others cancels)))
               (fields '()))
          (main (main alert "window" :pointer) "setAppearance:" :void (%dark-appearance))
          (if (plusp (length (or (al-title a) "")))
              (progn (%set-text alert (al-title a) "setMessageText:")
                     (%set-text alert (or (al-message a) "") "setInformativeText:"))
              (%set-text alert (or (al-message a) "") "setMessageText:"))
          (loop for i in order for k from 0
                do (destructuring-bind (title . style) (nth i actions)
                     (let ((b (with-objects ((s (%string title))) (main alert "addButtonWithTitle:" :pointer s))))
                       (when (= style 2) (main b "setHasDestructiveAction:" :void 1))
                       (when (and (= style 1) (plusp k)) (%key-equivalent b (%escape))))))
          (when (al-fields a)
            (let ((stack (%vstack :spacing 8)))
              (dolist (f (al-fields a))
                (destructuring-bind (placeholder text secure) f
                  (let ((field (%text-field placeholder text :secure secure)))
                    (main stack "addArrangedSubview:" :void field)
                    (setf fields (append fields (list field))))))
              (multiple-value-bind (w hh) (%fitting stack) (%frame stack 0 0 w hh))
              (main alert "setAccessoryView:" :void stack)
              (%release stack)
              (main (main alert "window" :pointer) "setInitialFirstResponder:" :void (first fields))))
          (main alert "beginSheetModalForWindow:completionHandler:" :void host
                (%completion (lambda (response &rest more)
                               (declare (ignore more))
                               (let* ((k (- response 1000)) (index (if (< -1 k (length order)) (nth k order) 0)))
                                 (%send :alert h (cons index (mapcar (lambda (f) (%text-of f "stringValue")) fields)))
                                 (apply #'%release fields)
                                 (%release alert)
                                 (remhash h *alerts*)))))
          (when fields (main (main alert "window" :pointer) "makeFirstResponder:" :bool (first fields)))
          1))))

;;; ---- forms -------------------------------------------------------------------------------------------------------
;;; A record edited in a sheet: labelled fields, buttons (a TAP each) under them, a note, Cancel and Save.  Closing it
;;; is a FORM event: (1 value ...) or (0).

(defstruct (mform (:conc-name fm-)) handle title save (fields '()) (buttons '()) note (controls '()) sheet)
(defvar *forms* (make-hash-table) "a form's handle: its MFORM")

(defui "app_form" (tp tn sp sn)
  (let ((h (%mint)))
    (setf (gethash h *forms*) (make-mform :handle h :title (%text tp tn) :save (if (plusp sn) (%text sp sn) "Save")))
    h))

(defui "app_form_field" (h p n)
  (let ((f (gethash h *forms*)) (m (%term p n)))
    (if (null f)
        0
        (progn
          (setf (fm-fields f)
                (append (fm-fields f)
                        (list (list (or (%str (%pget m "LABEL")) "") (or (%str (%pget m "VALUE")) "")
                                    (or (%str (%pget m "PLACEHOLDER")) "") (max 0 (or (%int (%pget m "KIND")) 0))
                                    (%strings (%pget m "CHOICES"))))))
          (1- (length (fm-fields f)))))))

(defui "app_form_button" (h p n)
  (let ((f (gethash h *forms*)))
    (if (null f) 0 (let ((bh (%mint))) (setf (fm-buttons f) (append (fm-buttons f) (list (cons (%text p n) bh)))) bh))))

(defui "app_form_note" (h p n)
  (let ((f (gethash h *forms*))) (when f (setf (fm-note f) (%text p n))) 1))

(defun %form-value (f i)
  (destructuring-bind (label value placeholder kind choices) (nth i (fm-fields f))
    (declare (ignore label placeholder choices))
    (let ((c (nth i (fm-controls f))))
      (case kind
        (4 (if (= 1 (main c "state" :s64)) "1" "0"))
        (5 (princ-to-string (max 0 (main c "indexOfSelectedItem" :s64))))
        (t (if c (%text-of c "stringValue") value))))))

(defun %form-close (f saved)
  (when (gethash (fm-handle f) *forms*)
    (when (fm-sheet f) (main (fm-sheet f) "makeFirstResponder:" :bool 0))   ; the field being edited, ended
    (%send :form (fm-handle f) (if saved (cons 1 (loop for i below (length (fm-fields f)) collect (%form-value f i))) (list 0)))
    (when (fm-sheet f) (%end-sheet (fm-sheet f)))
    (remhash (fm-handle f) *forms*)))

(defun %form-show (f)
  (let ((stack (%vstack :spacing 16 :alignment 5 :insets '(20 24 20 24))) (rows '()))
    (%arrange stack (%tlabel (fm-title f) :size 15 :bold t))
    (setf (fm-controls f) '())
    (dolist (field (fm-fields f))
      (destructuring-bind (label value placeholder kind choices) field
        (let ((name (%tlabel label))
              (control (case kind
                         (4 (let ((sw (%new "NSSwitch"))) (main sw "setState:" :void (if (equal value "1") 1 0)) sw))
                         (5 (let ((popup (%new "NSPopUpButton" "initWithFrame:pullsDown:" 0d0 0d0 160d0 26d0 0)))
                              (with-objects ((titles (%string-array choices))) (main popup "addItemsWithTitles:" :void titles))
                              (main popup "selectItemAtIndex:" :void (or (ignore-errors (parse-integer value)) 0))
                              popup))
                         (t (%text-field placeholder value :secure (= kind 2) :width 280)))))
          (main name "setAlignment:" :void 2)                          ; right
          (setf (fm-controls f) (append (fm-controls f) (list control)))
          (push (list name control) rows))))
    (when rows
      (let ((grid (let ((inner (mapcar (lambda (r) (%array r)) (reverse rows))))
                    (prog1 (with-objects ((all (%array inner)))
                             (main (%cls "NSGridView") "gridViewWithViews:" :retained all))
                      (apply #'%release inner)
                      (apply #'%release (mapcar #'first rows))))))
        (main (main grid "columnAtIndex:" :pointer 0) "setXPlacement:" :void 3)   ; trailing
        (main grid "setRowAlignment:" :void 2)                              ; first baseline
        (main grid "setRowSpacing:" :void 10d0)
        (main grid "setColumnSpacing:" :void 12d0)
        (main stack "addArrangedSubview:" :void grid)
        ;; the sheet as wide as the grid and its margins: a stack does not hold its own width to an arranged view's
        (let ((gw (nth-value 0 (%fitting grid))))
          (with-objects ((a (main stack "widthAnchor" :retained)))
            (with-objects ((c (main a "constraintGreaterThanOrEqualToConstant:" :retained (%d (+ gw 48)))))
              (main c "setActive:" :void 1))))
        (%release grid)))
    (when (fm-buttons f)
      (%arrange stack (%hstack (loop for (title . bh) in (fm-buttons f)
                                     collect (let ((bh bh)) (%push-button title (lambda () (%send :tap bh))))))))
    (when (plusp (length (or (fm-note f) "")))
      (%arrange stack (%wrapping-label (fm-note f) :size 11 :color "secondaryLabelColor" :width 400)))
    (let ((cancel (%push-button "Cancel" (lambda () (%form-close f nil))))
          (ok (%push-button (fm-save f) (lambda () (%form-close f t))))
          (bottom (%new "NSStackView")))
      (%key-equivalent cancel (%escape))
      (%key-equivalent ok (%return-key))
      (with-objects ((views (%array (list cancel ok)))) (main bottom "setViews:inGravity:" :void views 3))
      (main bottom "setSpacing:" :void 8d0)
      (main stack "addArrangedSubview:" :void bottom)
      (with-objects ((a (main bottom "widthAnchor" :retained)) (b (main stack "widthAnchor" :retained)))
        (with-objects ((c (main a "constraintEqualToAnchor:constant:" :retained b -48d0))) (main c "setActive:" :void 1)))
      (%release cancel ok bottom))
    (multiple-value-bind (content w h) (%sheet-content stack)
      (%release stack)
      (let ((sheet (%begin-sheet content (max w 420) h)))
        (%release content)
        (when sheet
          (setf (fm-sheet f) sheet)
          (let ((first (find-if (lambda (c) (main c "isKindOfClass:" :bool (%cls "NSTextField"))) (fm-controls f))))
            (when first (main sheet "makeFirstResponder:" :bool first)))
          t)))))

(defui "app_form_show" (h)
  (let ((f (gethash h *forms*))) (if (and f (%form-show f)) 1 0)))

;;; ---- a Lightning invoice ------------------------------------------------------------------------------------------
;;; The amount, the QR code a wallet scans, the bolt11 in small monospaced text, Copy and Open in Wallet (a lightning:
;;; URL), and a status line Lisp updates as it polls.  Done closes it: an INVOICE event.

(defstruct (minvoice (:conc-name inv-)) handle bolt11 status sheet)
(defvar *invoices* (make-hash-table) "an invoice's handle: its MINVOICE")

(defun %frameworks ()
  (dolist (f '("CoreImage" "ImageIO" "Quartz" "UniformTypeIdentifiers"))
    (kiln-c:c-library (format nil "/System/Library/Frameworks/~a.framework/~a" f f))))

(defun %qr-image (text)
  "An NSImage (retained) of TEXT's QR code, its modules scaled by a whole number to at least 520 pixels, shown at
   260 points -- or 0."
  (%frameworks)
  (let ((filter (main (%cls "CIFilter") "filterWithName:" :retained (kiln-c:objc-string "CIQRCodeGenerator"))))
    (if (zerop filter)
        0
        (let ((bytes (seal:utf8-encode text)))
          (with-objects ((data (main (%cls "NSData") "dataWithBytes:length:" :retained bytes (length bytes)))
                         (key (%string "inputMessage")) (level (%string "M")) (level-key (%string "inputCorrectionLevel")))
            (main filter "setValue:forKey:" :void data key)
            (main filter "setValue:forKey:" :void level level-key))
          (let ((raw (main filter "outputImage" :retained)) (m (kiln-c:c-alloc 48)))
            (unwind-protect
                 (if (zerop raw)
                     0
                     (let* ((ew (nth-value 2 (main raw "extent" :doubles)))
                            (scale (if (plusp ew) (fceiling (/ 520d0 ew)) 8d0)))
                       ;; a CGAffineTransform is six doubles, more than registers carry: passed by its address
                       (loop for v in (list scale 0d0 0d0 scale 0d0 0d0) for i from 0
                             do (kiln-c:c-set m (* 8 i) (kiln-c::%double-bits v)))
                       (with-objects ((big (main raw "imageByApplyingTransform:" :retained m))
                                      (ctx (main (%cls "CIContext") "context" :retained)))
                         (multiple-value-bind (ex ey ew2 eh) (main big "extent" :doubles)
                           (let ((cg (main ctx "createCGImage:fromRect:" :pointer big ex ey ew2 eh)))
                             (if (zerop cg)
                                 0
                                 (prog1 (%new "NSImage" "initWithCGImage:size:" cg 260d0 260d0)
                                   (kiln-c:c-call "CGImageRelease" :void cg))))))))
              (%release raw filter)
              (kiln-c:c-free m)))))))

(defun %copy-string (text)
  (with-objects ((s (%string text)))
    (let ((pb (main (%cls "NSPasteboard") "generalPasteboard" :pointer)))
      (main pb "clearContents" :s64)
      (main pb "setString:forType:" :bool s (kiln-c:c-variable "NSPasteboardTypeString")))))

(defun %open-wallet (inv)
  (with-objects ((s (%string (concatenate 'string "lightning:" (inv-bolt11 inv)))))
    (let ((url (main (%cls "NSURL") "URLWithString:" :retained s)) (ws (main (%cls "NSWorkspace") "sharedWorkspace" :pointer)))
      (when (or (zerop url) (zerop (main ws "URLForApplicationToOpenURL:" :pointer url)) (not (main ws "openURL:" :bool url)))
        (%set-text (inv-status inv) "No wallet on this Mac opens lightning: links. Copy the invoice instead."))
      (%release url))))

(defun %invoice-close (inv)
  (when (gethash (inv-handle inv) *invoices*)
    (%send :invoice (inv-handle inv))
    (when (inv-sheet inv) (%end-sheet (inv-sheet inv)))
    (remhash (inv-handle inv) *invoices*)))

(defun %image-button (title symbol fn)
  (let ((b (%push-button title fn)))
    (with-objects ((i (%symbol-image symbol))) (unless (zerop i) (main b "setImage:" :void i)))
    (main b "setImagePosition:" :void 7)                               ; leading
    b))

(defui "app_invoice" (zero p n)
  (let* ((m (%term p n)) (h (%mint)) (bolt11 (or (%str (%pget m "BOLT11")) ""))
         (inv (make-minvoice :handle h :bolt11 bolt11
                             :status (%wrapping-label "Waiting for payment..." :size 12 :color "secondaryLabelColor"
                                                      :width 320 :align 1)))
         (stack (%vstack :spacing 16 :alignment 9 :insets '(20 28 20 28))))
    (%arrange stack (%tlabel (or (%str (%pget m "TITLE")) "Invoice") :size 13 :color "secondaryLabelColor" :bold t))
    (%arrange stack (%tlabel (or (%str (%pget m "AMOUNT")) "") :size 26))
    (let ((qr (%new "NSImageView")))
      (with-objects ((image (%qr-image (string-upcase bolt11)))) (unless (zerop image) (main qr "setImage:" :void image)))
      (main qr "setImageScaling:" :void 3)                             ; proportionally up or down
      (main qr "setWantsLayer:" :void 1)
      (with-objects ((white (%color #xffffff))) (%cg-set (main qr "layer" :pointer) "setBackgroundColor:" white))
      (main (main qr "layer" :pointer) "setMagnificationFilter:" :void (kiln-c:c-variable "kCAFilterNearest"))
      (%tamic qr) (%width-is qr 260) (%height-is qr 260)
      (%arrange stack qr))
    (let ((code (%wrapping-label bolt11 :size 10 :color "secondaryLabelColor" :width 320 :align 1)))
      (with-objects ((f (%mono 10))) (main code "setFont:" :void f))
      (main code "setMaximumNumberOfLines:" :void 3)
      (main code "setLineBreakMode:" :void 1)                          ; by characters
      (main code "setSelectable:" :void 1)
      (%arrange stack code))
    (let ((copy (%image-button "Copy" "doc.on.doc" (lambda () (%copy-string bolt11) (%set-text (inv-status inv) "Copied"))))
          (open (%image-button "Open in Wallet" "bolt.fill" (lambda () (%open-wallet inv)))))
      (with-objects ((accent (%color-of "controlAccentColor"))) (main open "setBezelColor:" :void accent))
      (%arrange stack (%hstack (list copy open) :spacing 12)))
    (main stack "addArrangedSubview:" :void (inv-status inv))
    (let ((done (%push-button "Done" (lambda () (%invoice-close inv)))))
      (%key-equivalent done (%return-key))
      (%arrange stack done))
    (let ((esc (%escape-button (lambda () (%invoice-close inv))))) (%arrange stack esc))
    (multiple-value-bind (content w hh) (%sheet-content stack)
      (%release stack)
      (let ((sheet (%begin-sheet content (max w 380) hh)))
        (%release content)
        (if (null sheet)
            0
            (progn (setf (inv-sheet inv) sheet (gethash h *invoices*) inv) h))))))

(defui "app_invoice_status" (h p n)
  (let ((inv (gethash h *invoices*)) (m (%term p n)))
    (if (null inv)
        0
        (progn
          (%set-text (inv-status inv) (or (%str (%pget m "TEXT")) ""))
          (when (and (%int (%pget m "PAID")) (/= 0 (%pget m "PAID")))
            (with-objects ((green (%color-of "systemGreenColor"))) (main (inv-status inv) "setTextColor:" :void green))
            (with-objects ((f (%bold 13))) (main (inv-status inv) "setFont:" :void f)))
          1))))

;;; ---- pictures, small: a thumbnail's pixels, a smaller JPEG (ImageIO: no AppKit, any thread) ---------------------

(defun %url (path) (kiln-c:objc-send (%cls "NSURL") "fileURLWithPath:" :retained (kiln-c:objc-string path)))

(defun %thumbnail-image (path max-side)
  "A CGImage (+1) of the picture at PATH, scaled to fit MAX-SIDE pixels and turned upright -- 0 if it does not decode."
  (%frameworks)
  (with-objects ((url (%url path))
                 (opts (kiln-c:objc-send (%cls "NSMutableDictionary") "dictionary" :retained))
                 (side (kiln-c:objc-send (%cls "NSNumber") "numberWithInteger:" :retained max-side)))
    (let ((yes (kiln-c:c-variable "kCFBooleanTrue")))
      (kiln-c:objc-send opts "setObject:forKey:" :void yes (kiln-c:c-variable "kCGImageSourceCreateThumbnailFromImageAlways"))
      (kiln-c:objc-send opts "setObject:forKey:" :void yes (kiln-c:c-variable "kCGImageSourceCreateThumbnailWithTransform"))
      (kiln-c:objc-send opts "setObject:forKey:" :void side (kiln-c:c-variable "kCGImageSourceThumbnailMaxPixelSize")))
    (let ((src (kiln-c:c-call "CGImageSourceCreateWithURL" :pointer url 0)))
      (if (zerop src)
          0
          (prog1 (kiln-c:c-call "CGImageSourceCreateThumbnailAtIndex" :pointer src 0 opts)
            (kiln-c:c-call "CFRelease" :void src))))))

(defui "app_thumbnail" (p n max-side buf cap bg)
  ;; the pixels as a glass framebuffer's: one little-endian word each, #x00RRGGBB, over BG; (W << 16) | H, or 0
  (let ((img (%thumbnail-image (%text p n) max-side)))
    (if (zerop img)
        0
        (let* ((w (kiln-c:c-call "CGImageGetWidth" :u64 img)) (h (kiln-c:c-call "CGImageGetHeight" :u64 img))
               (bytes (* w h 4)))
          (prog1
              (if (or (zerop w) (zerop h) (>= w 65536) (>= h 65536) (> bytes cap) (not (vectorp buf)) (> bytes (length buf)))
                  0
                  (let ((mem (kiln-c:c-alloc bytes)) (space (kiln-c:c-call "CGColorSpaceCreateDeviceRGB" :pointer)))
                    (unwind-protect
                         ;; BGRA in memory, alpha skipped: noneSkipFirst (6) | byteOrder32Little (2 << 12)
                         (let ((ctx (kiln-c:c-call "CGBitmapContextCreate" :pointer mem w h 8 (* w 4) space 8198)))
                           (if (zerop ctx)
                               0
                               (progn
                                 (kiln-c:c-call "CGContextSetRGBFillColor" :void ctx (/ (ldb (byte 8 16) bg) 255d0)
                                                (/ (ldb (byte 8 8) bg) 255d0) (/ (ldb (byte 8 0) bg) 255d0) 1d0)
                                 (kiln-c:c-call "CGContextFillRect" :void ctx 0d0 0d0 (float w 1d0) (float h 1d0))
                                 (kiln-c:c-call "CGContextDrawImage" :void ctx 0d0 0d0 (float w 1d0) (float h 1d0) img)
                                 (kiln-c:c-call "CFRelease" :void ctx)
                                 (kiln-c:c-copy-out mem buf :end bytes)
                                 (logior (ash w 16) h))))
                      (kiln-c:c-call "CGColorSpaceRelease" :void space)
                      (kiln-c:c-free mem))))
            (kiln-c:c-call "CGImageRelease" :void img))))))

(defun %file-size (path)
  (let ((a (%attributes path)))
    (if (zerop a)
        0
        (prog1 (let ((size (kiln-c:objc-send a "objectForKey:" :pointer (kiln-c:c-variable "NSFileSize"))))
                 (if (zerop size) 0 (kiln-c:objc-send size "unsignedLongLongValue" :u64)))
          (kiln-c:objc-release a)))))

(defui "app_image_jpeg" (p n max-side op on quality)
  (let ((img (%thumbnail-image (%text p n) max-side)) (out (%text op on)))
    (if (zerop img)
        0
        (prog1
            (with-objects ((url (%url out)) (type (%string "public.jpeg"))
                           (opts (kiln-c:objc-send (%cls "NSMutableDictionary") "dictionary" :retained))
                           (q (kiln-c:objc-send (%cls "NSNumber") "numberWithDouble:" :retained (/ quality 100d0))))
              (kiln-c:objc-send opts "setObject:forKey:" :void q (kiln-c:c-variable "kCGImageDestinationLossyCompressionQuality"))
              (let ((dst (kiln-c:c-call "CGImageDestinationCreateWithURL" :pointer url type 1 0)))
                (if (zerop dst)
                    0
                    (progn
                      (kiln-c:c-call "CGImageDestinationAddImage" :void dst img opts)
                      (prog1 (if (kiln-c:c-call "CGImageDestinationFinalize" :bool dst) (%file-size out) 0)
                        (kiln-c:c-call "CFRelease" :void dst))))))
          (kiln-c:c-call "CGImageRelease" :void img)))))

;;; ---- files: dates, size, the app's folder, the pasteboard, the clock ------------------------------------------------

(defun %file-manager () (kiln-c:objc-send (%cls "NSFileManager") "defaultManager" :pointer))

(defun %attributes (path)
  (kiln-c:with-autorelease-pool ()
    (kiln-c:objc-retain (kiln-c:objc-send (%file-manager) "attributesOfItemAtPath:error:" :pointer (kiln-c:objc-string path) 0))))

(defui "app_file_stamp" (p n)
  (let ((a (%attributes (%text p n))))
    (if (zerop a)
        0
        (prog1 (let ((date (kiln-c:objc-send a "objectForKey:" :pointer (kiln-c:c-variable "NSFileModificationDate"))))
                 (if (zerop date) 0 (max 0 (floor (kiln-c:objc-send date "timeIntervalSince1970" :double)))))
          (kiln-c:objc-release a)))))

(defui "app_file_size" (p n) (%file-size (%text p n)))

(defui "app_set_mtime" (p n secs)
  (with-objects ((date (kiln-c:objc-send (%cls "NSDate") "dateWithTimeIntervalSince1970:" :retained (float secs 1d0)))
                 (attrs (kiln-c:objc-send (%cls "NSMutableDictionary") "dictionary" :retained)))
    (kiln-c:objc-send attrs "setObject:forKey:" :void date (kiln-c:c-variable "NSFileModificationDate"))
    (if (kiln-c:objc-send (%file-manager) "setAttributes:ofItemAtPath:error:" :bool attrs (kiln-c:objc-string (%text p n)) 0)
        1 0)))

(defun %put-text (text buf cap)
  "TEXT's UTF-8 into BUF (an octet vector, CAP long) when it fits: its length in bytes."
  (let ((bytes (seal:utf8-encode text)))
    (when (and (vectorp buf) (<= (length bytes) (min cap (length buf)))) (replace buf bytes))
    (length bytes)))

(defun %make-folder (path)
  (kiln-c:with-autorelease-pool ()
    (kiln-c:objc-send (%file-manager) "createDirectoryAtPath:withIntermediateDirectories:attributes:error:" :bool
                      (kiln-c:objc-string path) 1 0 0)))

(defun %documents-folder ()
  "The app's own folder: under Application Support -- the one files_documents names (~/Documents is the person's)."
  (let* ((urls (kiln-c:objc-send (%file-manager) "URLsForDirectory:inDomains:" :pointer 14 1))   ; Application Support
         (url (if (zerop urls) 0 (kiln-c:objc-send urls "firstObject" :pointer)))
         (path (format nil "~a/org.modus-lisp.modus/Documents"
                       (if (zerop url) "/tmp" (%lisp-text (kiln-c:objc-send url "path" :pointer))))))
    (%make-folder path)
    path))

(defui "app_documents" (buf cap) (%put-text (%documents-folder) buf cap))

(defui "app_copy" (p n) (%copy-string (%text p n)) 1)

(defui "app_utc_offset" ()
  (+ 86400 (kiln-c:objc-send (kiln-c:objc-send (%cls "NSTimeZone") "localTimeZone" :pointer) "secondsFromGMT" :s64)))

;;; ---- the open panel, sharing, Quick Look -------------------------------------------------------------------------

(defun %free-name (name dir)
  "A path in DIR not yet taken: NAME, then \"stem 2.ext\", ..."
  (let* ((dot (position #\. name :from-end t))
         (stem (if (and dot (plusp dot)) (subseq name 0 dot) name)) (ext (if (and dot (plusp dot)) (subseq name dot) "")))
    (loop for k from 1
          for path = (format nil "~a/~a" dir (if (= k 1) name (format nil "~a ~d~a" stem k ext)))
          unless (probe-file path) return path)))

(defvar *held* (make-hash-table) "what answers later (a panel, a preview, a share): held until it has")

(defui "app_pick_file" ()
  (let ((host (%host-window)))
    (if (zerop host)
        0
        (let ((h (%mint)) (panel (main (%cls "NSOpenPanel") "openPanel" :retained)))
          (main panel "setCanChooseFiles:" :void 1)
          (main panel "setCanChooseDirectories:" :void 0)
          (main panel "setAllowsMultipleSelection:" :void 0)
          (setf (gethash h *held*) panel)
          (main panel "beginSheetModalForWindow:completionHandler:" :void host
                (%completion (lambda (response &rest more)
                               (declare (ignore more))
                               (let ((path ""))
                                 (when (= response 1)
                                   (let* ((url (main panel "URL" :retained))
                                          (from (if (zerop url) "" (%text-of url "path"))))
                                     (%release url)
                                     (when (plusp (length from))
                                       (let* ((inbox (format nil "~aInbox" (%lisp-text (kiln-c:c-call "NSTemporaryDirectory" :pointer))))
                                              (dest (progn (%make-folder inbox)
                                                           (%free-name (subseq from (1+ (or (position #\/ from :from-end t) -1))) inbox))))
                                         (if (kiln-c:with-autorelease-pool ()
                                               (kiln-c:objc-send (%file-manager) "copyItemAtPath:toPath:error:" :bool
                                                                 (kiln-c:objc-string from) (kiln-c:objc-string dest) 0))
                                             (setf path dest)
                                             (format t "~&app_pick_file: ~a: not copied~%" from))))))
                                 (%send :picked h path)
                                 (remhash h *held*)
                                 (%release panel)))))
          h))))

(defun %share-class ()
  (kiln-c:objc-define-recorder-class
   "ModusMacFileShare" "NSSharingServicePickerDelegate"
   '(("sharingServicePicker:didChooseSharingService:" . "v@:@@")
     ("sharingServicePicker:delegateForSharingService:" "@@:@@" :answer)
     ("sharingService:didShareItems:" . "v@:@@")
     ("sharingService:didFailToShareItems:error:" . "v@:@@@"))))

(defun %share-picker (url-path view x y w h &optional handle)
  "The share menu for the file at URL-PATH, shown from the rect X Y W H of VIEW.  HANDLE: a service chosen and done
   is SHARE 1 with it; none chosen, or a failure, SHARE 0."
  (with-objects ((url (%url url-path)))
    (with-objects ((items (%array (list url))))
      (let ((picker (%new "NSSharingServicePicker" "initWithItems:" items)))
        (when handle
          (%start)
          (let* ((o (kiln-c:objc-recorder (%share-class) 8 :answers 1)) (finished nil))
            (kiln-c:objc-recorder-answer o "sharingServicePicker:delegateForSharingService:" o)
            (flet ((finish (done)
                     (unless finished
                       (setf finished t)
                       (%send :share handle (if done 1 0))
                       (%forget-source o))))
              (push (list o (kiln-c:make-ring-reader)
                          (lambda (name call)
                            (cond ((string= name "sharingServicePicker:didChooseSharingService:")
                                   (when (zerop (fourth call)) (finish nil)))
                                  ((string= name "sharingService:didShareItems:") (finish t))
                                  ((string= name "sharingService:didFailToShareItems:error:") (finish nil)))))
                    (svref *sources* 0)))
            (main picker "setDelegate:" :void o)
            (setf (gethash handle *held*) o)))
        ;; a menu, tracked while this call waits
        (main picker "showRelativeToRect:ofView:preferredEdge:" :void (%d x) (%d y) (%d w) (%d h) view 1)
        (%release picker)))))

(defui "app_share_file" (p n)
  (let ((host (%host-window)))
    (if (zerop host)
        0
        (let ((h (%mint)) (n (%front-nav)) (path (%text p n)))
          ;; from the front bar's right-hand buttons, where the share button usually is; else the window's middle
          (if (and n (%arranged-p (nav-right-row n)))
              (multiple-value-bind (x y w hh) (%bounds (nav-right-row n)) (%share-picker path (nav-right-row n) x y w hh h))
              (let ((view (main host "contentView" :pointer)))
                (multiple-value-bind (x y w hh) (%bounds view)
                  (%share-picker path view (+ x (/ w 2)) (+ y (/ hh 2)) 1 1 h))))
          h))))

(defun %ql-view ()
  "A Quick Look view (+1), or 0."
  (%frameworks)
  (if (zerop (%cls "QLPreviewView")) 0 (%new "QLPreviewView" "initWithFrame:style:" 0d0 0d0 100d0 100d0 0)))

(defun %ql-show (ql path)
  (with-objects ((url (%url path))) (main ql "setPreviewItem:" :void url)))

(defui "app_preview" (p n)
  (let ((host (%host-window)) (path (%text p n)))
    (if (zerop host)
        0
        (let ((ql (%ql-view)))
          (if (zerop ql)
              0
              (let* ((h (%mint)) (c (main host "contentView" :pointer))
                     (w (min 900 (max 480 (- (%width c) 80)))) (hh (min 700 (max 360 (- (%height c) 80))))
                     (bar 44) (content (%fill-view "windowBackgroundColor" 0 0 w hh))
                     (sheet nil) (done nil))
                (flet ((finish ()
                         (when (gethash h *held*)
                           (remhash h *held*)
                           (main ql "close" :void)
                           (when sheet (%end-sheet sheet))
                           (%send :previewed h))))
                  (%frame ql 0 0 w (- hh bar))
                  (%mask ql 18)
                  (%ql-show ql path)
                  (let ((name (%tlabel (subseq path (1+ (or (position #\/ path :from-end t) -1))) :bold t))
                        (share nil))
                    (%frame name 16 (+ (- hh bar) 13) (- w 220) 18)
                    (%mask name (logior 2 8))
                    (setf share (%push-button "Share…" (lambda ()
                                                          (multiple-value-bind (x y sw sh) (%bounds share)
                                                            (%share-picker path share x y sw sh)))))
                    (%frame share (- w 196) (+ (- hh bar) 9) 90 26)
                    (%mask share (logior 1 8))
                    (setf done (%push-button "Done" #'finish))
                    (%key-equivalent done (%return-key))
                    (%frame done (- w 100) (+ (- hh bar) 9) 88 26)
                    (%mask done (logior 1 8))
                    (let ((esc (%escape-button #'finish)))
                      (dolist (v (list ql name share done esc)) (main content "addSubview:" :void v))
                      (%release name share done esc ql)))
                  (setf sheet (%begin-sheet content w hh :resizable t))
                  (%release content)
                  (if (null sheet)
                      0
                      (progn (setf (gethash h *held*) sheet) h)))))))))

;;; ---- names, resolved by the system's resolver --------------------------------------------------------------------
;;; The one that knows the VPN's DNS and .local names.  getaddrinfo blocks for as long as DNS takes, so a thread of its
;;; own calls it -- touching only C memory -- and the frame loop looks for its done flag.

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
