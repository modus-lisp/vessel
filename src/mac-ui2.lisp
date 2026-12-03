;;;; mac-ui2.lisp -- the rest of the phone's components on a Mac (AppKit), made from Lisp: in place of modus's
;;;; host/macos/swift/ModusSwiftMac2.swift, and of MacChrome.swift's calls that hold components (glass_new,
;;;; glass_button, window_new and its friends, print_window).  The same names, the same arguments and the same events
;;;; as the Swift; where a Mac has no such thing, the nearest one it has:
;;;;
;;;;   the phone's sheet (modal_*)          a sheet on the window, under a bar with Done: Done or Escape is the DISMISS
;;;;                                        the phone sends when its sheet is dragged away (modal_dismiss is not)
;;;;   tabs, a navigation stack, pages      the same contents, as views a sheet shows (NSTabView; a bar and a stack;
;;;;                                        pages under dots, turned by a click on a dot or a drag)
;;;;   popover, split view                  NSPopover from the source view; NSSplitView in a sheet
;;;;   paging and zoom scroll views         a scroll view that settles on a page; magnification from 1x to 4x
;;;;   tilt parallax                        the mouse: the view leans towards the pointer
;;;;   gravity                              a fall, easing in, to the bottom of its superview
;;;;   the keyboard (avoid, post)           a Mac has no on-screen keyboard: keyboard_post moves what keyboard_avoid_on
;;;;                                        keeps clear of one that high, so a story and its test still run
;;;;   input keys                           a row of key buttons under the field
;;;;   document, photo, colour, font        NSOpenPanel (text, images), NSColorPanel, NSFontPanel
;;;;   edge pan                             a drag in from the window's left edge
;;;;
;;;; Built on mac-ui.lisp (DEFUI, %ADOPT, %ON-ACTION, %RECOGNIZE, %CONTAINER ...).  What AppKit tells (a tab picked, a
;;;; scroll that ended, a window closed) goes to recorder objects (MODUS_RECORD_METHOD), read each frame by %POLL-UI2;
;;;; what must be read as it happens (a drag's travel, the pointer's place) is noted by a Lisp method or block that
;;;; AppKit's event loop calls, and acted on at the poll -- no Lisp runs inside AppKit's layout or display.  Shapes are drawn into bitmaps here, not by
;;;; a drawing handler AppKit would call as it draws.

(in-package #:kiln-mac-ui)

#+kiln-c
(progn

;;; ---- recorders: what AppKit tells, read each frame ----------------------------------------------------------------

(defvar *recorders* '() "(recorder reader handle) each: a recorder of ours, the handle its calls are about")
(defvar *contents* (make-hash-table) "handle -> the view modal_present, popover_present, split_present show")
(defvar *sheets* (make-hash-table) "handle -> its sheet (an NSWindow, retained) while shown")
(defvar *retired* '() "sheets taken down: let go at the next one's showing (AppKit may still be animating them)")
(defvar *popovers* (make-hash-table) "handle -> its NSPopover (retained) while shown")
(defvar *tab-pages* (make-hash-table) "a tab view's handle: its pages' handles")
(defvar *navs* (make-hash-table) "a navigation stack's handle: (bar-handle . pages), pages a list of views, top first")
(defvar *nav-roots* (make-hash-table) "a navigation stack's handle: its root page's handle")
(defvar *pagers* (make-hash-table) "a page controller's handle: (pages dots-handle current)")
(defvar *page-handles* (make-hash-table) "a page controller's handle: its pages' handles")
(defvar *zoom-contents* (make-hash-table) "a zoom scroll view's handle: its content's handle")
(defvar *paging-widths* (make-hash-table) "a paging scroll view's handle: its page's width")
(defvar *parallaxed* '() "(view x y amount) each: a view (retained) leaning towards the pointer from X Y")
(defvar *pointer* (make-array 3 :initial-contents (list nil 0 nil))
  "where a mouse move last had the pointer (x . y in the window, or NIL), the local monitor (or 0), its block")
(defvar *keyboard-avoiders* (make-hash-table) "handle -> its frame before the keyboard lifted it, or :rest")
(defvar *edit-menus* (make-hash-table) "handle -> its edit menu (an NSMenu)")
(defvar *edge-watch* (make-array 4 :initial-contents (list 0 nil nil '()))
  "the edge drag's local monitor (or 0), its block, where a drag started (x in the window, or NIL), the handles")
(defvar *windows* (make-hash-table) "window_new's handle -> its NSWindow (retained)")

(defun %ui2-class ()
  (kiln-c:objc-define-recorder-class
   "ModusMacUi2Recorder" nil
   '(("tabView:didSelectTabViewItem:" . "v@:@@")
     ("scrollEnded:" . "v@:@")
     ("zoomEnded:" . "v@:@")
     ("windowShouldClose:" . "B@:@")                                   ; answers NO: the window is hidden, not closed
     ("windowDidResize:" . "v@:@")
     ("cancelOperation:" . "v@:@"))))

(defun %recorder (h &optional (entries 32))
  "A recorder of ours (+1, kept) whose calls are about H."
  (let ((o (kiln-c:objc-recorder (%ui2-class) entries)))
    (push (list o (kiln-c:make-ring-reader) h) *recorders*)
    (%target)                                                          ; the frame's poll runs from now on
    o))

(defun %observe (o selector name object)
  "O sent SELECTOR when the notification NAME (an AppKit constant's name) is posted about OBJECT."
  (main (main (%cls "NSNotificationCenter") "defaultCenter" :pointer) "addObserver:selector:name:object:" :void
        o (kiln-c:objc-sel selector) (kiln-c:c-variable name) object))

(defun %sel-name (sel) (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer sel)))

(defun %poll-ui2 ()
  (dolist (r *recorders*)
    (destructuring-bind (o reader h) r
      (let ((calls (kiln-c:c-ring-take (kiln-c:objc-recorder-ring o) reader)))
        (dolist (call calls)
          (let ((name (%sel-name (second call))) (arg (third call)))
            (handler-case
                (cond ((string= name "tabView:didSelectTabViewItem:")
                       (unless (zerop (fourth call))
                         (%deliver :select h (main arg "indexOfTabViewItem:" :s64 (fourth call)))))
                      ((string= name "scrollEnded:") (%paging-ended h))
                      ((string= name "zoomEnded:")
                       (let ((v (%view h)))
                         (when v (%deliver :zoom h (truncate (* 100 (main v "magnification" :double)))))))
                      ((string= name "windowShouldClose:")
                       (main arg "orderOut:" :void 0)
                       (%deliver :winclose h))
                      ((string= name "windowDidResize:")
                       (let ((window (gethash h *windows*)))
                         (when window
                           (multiple-value-bind (bx by bw bh) (main (main window "contentView" :pointer) "bounds" :doubles)
                             (declare (ignore bx by))
                             (%deliver :winresize h (+ (* 65536 (truncate bw)) (truncate bh)))))))
                      ((string= name "cancelOperation:") (%close-sheet h t)))
              (serious-condition (e) (format t "~&mac-ui2: ~a: ~a~%" name e)))))
        (mapc #'kiln-c:objc-release-recorded calls))))
  (when (or *parallaxed* (plusp (svref *pointer* 1)))
    (handler-case (%lean) (serious-condition (e) (format t "~&mac-ui2 parallax: ~a~%" e))))
  nil)

;;; ---- views of the sheets' colour --------------------------------------------------------------------------------------

(defun %dark-view (w h)
  "A flipped view (+1), W x H, of the sheets' dark gray."
  (let ((v (%flipped 0 0 w h)))
    (%layer-color v #x1f1f1f)
    v))

(defun %content (view kind)
  "VIEW (retained) given a handle, not on the window: something modal_present (and the rest) shows."
  (let ((h (%register view kind)))
    (setf (gethash h *contents*) view)
    h))

;;; ---- sheets ---------------------------------------------------------------------------------------------------------

(defun %window () (let ((root (%root))) (if (zerop root) 0 (main root "window" :pointer))))

(defun %present-sheet (h content w hh)
  "CONTENT in a sheet on the window, W x HH, under a bar with Done: 1, or 0 (no window, or H's sheet is up)."
  (let ((parent (%window)))
    (if (or (zerop parent) (gethash h *sheets*))
        0
        (let* ((bar 36)
               (sheet (%new "NSWindow" "initWithContentRect:styleMask:backing:defer:" 0d0 0d0 (%d w) (%d (+ hh bar))
                            1 2 0))                                    ; titled; buffered
               (holder (%dark-view w (+ hh bar)))
               (done (%button "Done" 1))
               (o (%recorder h 8)))
          (mapc #'kiln-c:objc-release *retired*)
          (setf *retired* '())
          (main sheet "setReleasedWhenClosed:" :void 0)
          (%dark sheet)
          (%frame done (- w 88) 6 80 24)
          (%frame content 0 bar w hh)
          (main content "setAutoresizingMask:" :void 18)                 ; width and height
          (main holder "addSubview:" :void content)
          (main holder "addSubview:" :void done)
          (main sheet "setContentView:" :void holder)
          (kiln-c:objc-release holder)
          (main sheet "setDelegate:" :void o)                            ; Escape: its cancelOperation:
          (%on-action done (lambda (s) (declare (ignore s)) (%close-sheet h t)))
          (%keep h done)
          (setf (gethash h *sheets*) sheet)
          (main parent "beginSheet:completionHandler:" :void sheet 0)
          1))))

(defun %close-sheet (h event)
  "H's sheet taken down -- a DISMISS event with EVENT (Done, Escape), none from code."
  (let ((sheet (gethash h *sheets*)))
    (when sheet
      (remhash h *sheets*)
      (let ((parent (main sheet "sheetParent" :pointer)))
        (if (zerop parent) (main sheet "orderOut:" :void 0) (main parent "endSheet:" :void sheet)))
      (push sheet *retired*)
      (when event (%deliver :dismiss h))
      t)))

(defui "ui_modal_new" ()
  (%content (%dark-view 440 380) :modal))

(defui "ui_modal_present" (h large)
  (let ((content (gethash h *contents*)))
    (if (null content)
        0
        (if (zerop large) (%present-sheet h content 440 380) (%present-sheet h content 520 620)))))

(defui "ui_modal_dismiss" (h)
  ;; a sheet goes away with no event; so does a popover (the Swift left a popover up: it was transient)
  (let ((popover (gethash h *popovers*)))
    (when popover
      (remhash h *popovers*)
      (main popover "close" :void)
      (kiln-c:objc-release popover)))
  (%close-sheet h nil)
  0)

(defui "ui_popover_present" (h source)
  (let ((content (gethash h *contents*)) (anchor (%view source)))
    (if (or (null content) (null anchor))
        0
        (let ((controller (%new "NSViewController")) (popover (%new "NSPopover")))
          (main controller "setView:" :void content)
          (main popover "setContentViewController:" :void controller)
          (kiln-c:objc-release controller)
          (multiple-value-bind (cx cy cw ch) (main content "frame" :doubles)
            (declare (ignore cx cy))
            (main popover "setContentSize:" :void (%d (min cw 360)) (%d (min ch 300))))
          (main popover "setBehavior:" :void 1)                          ; transient
          (main popover "setAppearance:" :void
                (main (%cls "NSAppearance") "appearanceNamed:" :pointer (kiln-c:c-variable "NSAppearanceNameDarkAqua")))
          (multiple-value-bind (bx by bw bh) (main anchor "bounds" :doubles)
            (main popover "showRelativeToRect:ofView:preferredEdge:" :void bx by bw bh anchor 3))   ; NSRectEdgeMaxY
          (let ((old (gethash h *popovers*))) (when old (kiln-c:objc-release old)))
          (setf (gethash h *popovers*) popover)
          1))))

(defui "ui_split_present" (primary secondary)
  (let ((a (gethash primary *contents*)) (b (gethash secondary *contents*)))
    (if (not (and a b))
        0
        (let* ((split (%new-frame "NSSplitView" 0 0 760 480)) (h (%content split :split)))
          (main split "setVertical:" :void 1)
          (main split "setDividerStyle:" :void 2)                        ; thin
          (main split "addArrangedSubview:" :void a)
          (main split "addArrangedSubview:" :void b)
          (main split "setPosition:ofDividerAtIndex:" :void 280d0 0)
          (if (zerop (%present-sheet h split 760 480)) 0 h)))))

;;; ---- controllers, shown as sheets -----------------------------------------------------------------------------------

(defui "ui_tab_controller_new" (p n)
  (let* ((tabs (%new-frame "NSTabView" 0 0 440 380)) (h (%content tabs :tabs)) (pages '()))
    (dolist (title (%titles p n))
      (let ((item (with-objects ((s (%string title))) (%new "NSTabViewItem" "initWithIdentifier:" s)))
            (page (%dark-view 0 0)))
        (with-objects ((s (%string title))) (main item "setLabel:" :void s))
        (main item "setView:" :void page)
        (main tabs "addTabViewItem:" :void item)
        (kiln-c:objc-release item)
        (push (%register page :view) pages)))
    (main tabs "setDelegate:" :void (%recorder h))                    ; after the items: no SELECT for the first
    (setf (gethash h *tab-pages*) (nreverse pages))
    h))

(defui "ui_tab_content" (h i) (or (nth i (gethash h *tab-pages*)) 0))

;;; A navigation stack: mac-ui's bar (ui_nav_bar_new) over the top page; its back button pops.
(defun %nav-push (h page title)
  (let* ((entry (gethash h *navs*)) (stack (%view h)) (bar (car entry)))
    (when (cdr entry) (main (first (cdr entry)) "setHidden:" :void 1))
    (multiple-value-bind (bx by bw bh) (main stack "bounds" :doubles)
      (declare (ignore bx by))
      (%frame page 0 44 bw (max 0 (- bh 44))))
    (main page "setAutoresizingMask:" :void 18)
    (main stack "addSubview:" :void page)
    (push page (cdr entry))
    (push (list title "") (first (%extra bar)))
    (%nav-show bar)))

(defun %nav-pop (h)
  (let* ((entry (gethash h *navs*)) (bar (car entry)))
    (when (and entry (> (length (cdr entry)) 1))
      (main (pop (cdr entry)) "removeFromSuperview" :void)
      (main (first (cdr entry)) "setHidden:" :void 0)
      (pop (first (%extra bar)))
      (%nav-show bar))))

(defui "ui_nav_controller_new" ()
  (let* ((stack (%dark-view 440 380)) (h (%content stack :nav))
         (bar (funcall (gethash "ui_nav_bar_new" kiln-mac-host::*calls*) 0 0 440 44))
         (root (%dark-view 0 0)) (rh (%register root :view)))
    (main stack "addSubview:" :void (%view bar))                      ; off the window, into the stack
    (main (%view bar) "setAutoresizingMask:" :void 2)                  ; as wide as it
    (setf (gethash h *navs*) (cons bar '()) (gethash h *nav-roots*) rh)
    (%nav-push h root "start")
    (%on-action (second (%extra bar)) (lambda (s) (declare (ignore s)) (%nav-pop h)))   ; its back button
    h))

(defui "ui_nav_root" (h) (or (gethash h *nav-roots*) 0))

(defui "ui_nav_push_view" (h p n)
  (if (null (gethash h *navs*))
      0
      (let* ((page (%dark-view 0 0)) (ph (%register page :view)))
        (%nav-push h page (%text p n))
        ph)))

;;; Pages under a row of dots: a click on a dot, or a drag across, turns the page; a page shown is a PAGE event.
(defun %pager-show (h i)
  (destructuring-bind (pages dots current) (gethash h *pagers*)
    (declare (ignore current))
    (when (< -1 i (length pages))
      (loop for page in pages for j from 0 do (main page "setHidden:" :void (if (= i j) 0 1)))
      (setf (third (gethash h *pagers*)) i
            (second (%extra dots)) i)
      (%dots-show dots)
      t)))

(defui "ui_page_controller_new" (count)
  (let* ((w 440) (hh 380)
         (pager (%dark-view w hh)) (h (%content pager :pager))
         (pages (loop repeat count
                      collect (let ((page (%dark-view w (- hh 32))))
                                (main page "setAutoresizingMask:" :void 18)
                                (main pager "addSubview:" :void page)
                                page)))
         (dots-width (+ 8 (* 16 count)))
         (dots-view (%flipped (/ (- w dots-width) 2d0) (- hh 28) dots-width 24))
         (dots (loop for i below count
                     collect (let ((d (%new-frame "NSView" (+ 4 (* 16 i)) 8 8 8)))
                               (main d "setWantsLayer:" :void 1)
                               (main (main d "layer" :pointer) "setCornerRadius:" :void 4d0)
                               (main dots-view "addSubview:" :void d)
                               (kiln-c:objc-release d)
                               d)))
         (dh (%register dots-view :page (list count 0 dots))))
    (main dots-view "setAutoresizingMask:" :void 13)                    ; centred, at the bottom
    (main pager "addSubview:" :void dots-view)
    (setf (gethash h *pagers*) (list pages dh 0)
          (gethash h *page-handles*) (mapcar (lambda (page) (%register page :view)) pages))
    (%recognize dh "NSClickGestureRecognizer"
                (lambda (r)
                  (let ((i (floor (kiln-c:objc-send r "locationInView:" :doubles dots-view) 16)))
                    (when (= 3 (%state r))
                      (lambda () (when (%pager-show h i) (%deliver :page h i)))))))
    (%recognize-now h "NSPanGestureRecognizer"
                    (lambda (r)
                      (when (= 3 (%gesture-state r))
                        (let ((dx (%gesture-x r "translationInView:" pager)))
                          (when (> (abs dx) 40)
                            (lambda ()
                              (let ((next (+ (third (gethash h *pagers*)) (if (minusp dx) 1 -1))))
                                (when (%pager-show h next) (%deliver :page h next)))))))))
    (%pager-show h 0)
    h))

(defui "ui_page_content" (h i) (or (nth i (gethash h *page-handles*)) 0))

;;; ---- paging and zoom ------------------------------------------------------------------------------------------------

(defun %paging-ended (h)
  "H's scroll come to rest: on the nearest page, a PAGE event with its index."
  (let ((scroll (%view h)) (width (gethash h *paging-widths*)))
    (when (and scroll width (plusp width))
      (let* ((clip (main scroll "contentView" :pointer))
             (page (round (main clip "bounds" :doubles) width)))
        (%animate 200 (lambda () (main (main clip "animator" :pointer) "scrollToPoint:" :void (%d (* page width)) 0d0)))
        (main scroll "reflectScrolledClipView:" :void clip)
        (%deliver :page h page)))))

(defui "ui_paging_new" (pages x y w h)
  (let* ((scroll (%new-frame "NSScrollView" x y w h))
         (document (%flipped 0 0 (* w pages) h)))
    (main scroll "setHasHorizontalScroller:" :void 1)
    (main scroll "setAutohidesScrollers:" :void 1)
    (main scroll "setDrawsBackground:" :void 0)
    (main scroll "setDocumentView:" :void document)
    (let ((handle (%adopt scroll :paging)))
      (%keep handle document)
      (%container handle document :subview)                            ; ui_add: a page's content, at its own x
      (setf (gethash handle *paging-widths*) w)
      (%observe (%recorder handle) "scrollEnded:" "NSScrollViewDidEndLiveScrollNotification" scroll)
      handle)))

(defui "ui_zoom_scroll_new" (x y w h)
  (let ((scroll (%new-frame "NSScrollView" x y w h))
        (content (%flipped 0 0 w h)))
    (main scroll "setAllowsMagnification:" :void 1)
    (main scroll "setMinMagnification:" :void 1d0)
    (main scroll "setMaxMagnification:" :void 4d0)
    (main scroll "setHasVerticalScroller:" :void 1)
    (main scroll "setHasHorizontalScroller:" :void 1)
    (main scroll "setAutohidesScrollers:" :void 1)
    (%layer-color content #x333333)
    (main scroll "setDocumentView:" :void content)
    (let ((handle (%adopt scroll :zoom)))
      (setf (gethash handle *zoom-contents*) (%register content :view))
      (%observe (%recorder handle) "zoomEnded:" "NSScrollViewDidEndLiveMagnifyNotification" scroll)
      handle)))

(defui "ui_zoom_content" (h) (or (gethash h *zoom-contents*) 0))

;;; ---- images and labels ----------------------------------------------------------------------------------------------

(defun %shape-cgimage (kind rgb size)
  "A CGImage (+1) of a shape SIZE points square at the screen's scale: an oval (KIND 0) or a rounded square (corners a
   quarter of it), filled in RGB -- drawn here, in a bitmap of its own, not by a handler AppKit calls as it draws."
  (let* ((scale (max 1 (kiln-mac-host::s%-scale kiln-mac-host::*screen*)))
         (px (max 1 (round (* size scale))))
         (s (%d px))
         (space (kiln-c:c-call "CGColorSpaceCreateWithName" :pointer (kiln-c:c-variable "kCGColorSpaceSRGB")))
         (ctx (kiln-c:c-call "CGBitmapContextCreate" :pointer 0 px px 8 0 space 1))   ; premultiplied, alpha last
         (path (if (zerop kind)
                   (kiln-c:c-call "CGPathCreateWithEllipseInRect" :pointer 0d0 0d0 s s 0)
                   (kiln-c:c-call "CGPathCreateWithRoundedRect" :pointer 0d0 0d0 s s (/ s 4) (/ s 4) 0))))
    (kiln-c:c-call "CGColorSpaceRelease" :void space)
    (kiln-c:c-call "CGContextSetRGBFillColor" :void ctx (/ (ldb (byte 8 16) rgb) 255d0) (/ (ldb (byte 8 8) rgb) 255d0)
                   (/ (ldb (byte 8 0) rgb) 255d0) 1d0)
    (kiln-c:c-call "CGContextAddPath" :void ctx path)
    (kiln-c:c-call "CGContextFillPath" :void ctx)
    (kiln-c:c-call "CGPathRelease" :void path)
    (prog1 (kiln-c:c-call "CGBitmapContextCreateImage" :pointer ctx)
      (kiln-c:c-call "CGContextRelease" :void ctx))))

(defun %image-view (image x y size)
  "An image view of IMAGE (an NSImage) at X Y, SIZE square, on the window: its handle."
  (let ((v (%new-frame "NSImageView" x y size size)))
    (main v "setImage:" :void image)
    (main v "setImageScaling:" :void 3)                                ; proportionally up or down
    (%adopt v :image)))

(defui "ui_drawn_image_new" (kind rgb size x y)
  (let* ((cg (%shape-cgimage kind rgb size))
         (image (%new "NSImage" "initWithCGImage:size:" cg (%d size) (%d size))))
    (kiln-c:c-call "CGImageRelease" :void cg)
    (prog1 (%image-view image x y size) (kiln-c:objc-release image))))

(defui "ui_file_image_new" (kind rgb size x y)
  ;; the shape saved as a PNG in the temporary folder, then shown from the file
  (let* ((path (format nil "~astorybook-shape.png"
                      (kiln-c:with-autorelease-pool () (%lisp-text (kiln-c:c-call "NSTemporaryDirectory" :pointer)))))
         (cg (%shape-cgimage kind rgb size))
         (rep (%new "NSBitmapImageRep" "initWithCGImage:" cg)))
    (kiln-c:c-call "CGImageRelease" :void cg)
    (main rep "setSize:" :void (%d size) (%d size))                    ; points: the pixels at the screen's scale
    (with-objects ((file (%string path))
                   (props (main (%cls "NSDictionary") "dictionary" :retained)))
      (with-objects ((png (main rep "representationUsingType:properties:" :retained 4 props)))   ; PNG
        (unless (zerop png) (main png "writeToFile:atomically:" :bool file 1)))
      (kiln-c:objc-release rep)
      (let ((image (%new "NSImage" "initWithContentsOfFile:" file)))
        (prog1 (%image-view image x y size) (kiln-c:objc-release image))))))

(defui "ui_attributed_label_new" (p n x y w h)
  (let ((v (%label "" x y w h :wrap t)))
    (with-objects ((s (%string (%text p n)))
                   (teal (%named-color "systemTealColor"))
                   (font (%font 18d0))
                   (one (main (%cls "NSNumber") "numberWithInteger:" :retained 1))   ; underlined, single
                   (attrs (main (%cls "NSMutableDictionary") "dictionary" :retained)))
      (main attrs "setObject:forKey:" :void one (kiln-c:c-variable "NSUnderlineStyleAttributeName"))
      (main attrs "setObject:forKey:" :void teal (kiln-c:c-variable "NSForegroundColorAttributeName"))
      (main attrs "setObject:forKey:" :void font (kiln-c:c-variable "NSFontAttributeName"))
      (with-objects ((styled (%new "NSAttributedString" "initWithString:attributes:" s attrs)))
        (main v "setAttributedStringValue:" :void styled)))
    (%adopt v :label)))

(defui "ui_dynamic_label_new" (p n x y w h)
  (let ((v (%label (%text p n) x y w h :wrap t)))
    (with-objects ((font (main (%cls "NSFont") "preferredFontForTextStyle:options:" :retained
                               (kiln-c:c-variable "NSFontTextStyleTitle1") 0)))
      (main v "setFont:" :void font))
    (%adopt v :label)))

(defui "ui_collection_new" (p n x y w h)
  ;; tiles in three columns under a header per section (the rows as list_set_data's); a click on a tile is a SELECT
  ;; with its index among all the rows
  (let* ((rows (%rows-of (%term p n)))
         (groups (let ((out '()))
                   (dolist (row rows (nreverse (mapcar (lambda (g) (cons (car g) (reverse (cdr g)))) out)))
                     (if (and out (equal (car (first out)) (fourth row)))
                         (push row (cdr (first out)))
                         (push (list (fourth row) row) out)))))
         (scroll (%new-frame "NSScrollView" x y w h))
         (document (%flipped 0 0 w 0))
         (tile-width (/ (- w 32) 3d0))
         (top 4))
    (main scroll "setHasVerticalScroller:" :void 1)
    (main scroll "setDrawsBackground:" :void 0)
    (let ((handle (%adopt scroll :collection)))
      (%keep handle document)
      (dolist (group groups)
        (when (car group)
          (let ((header (%label (car group) 8 top (- w 16) 22 :size 14d0 :rgb #xaaaaaa)))
            (%set-font header 14d0 0.4d0)
            (main document "addSubview:" :void header)
            (kiln-c:objc-release header)
            (incf top 28)))
        (loop for row in (cdr group) for k from 0
              do (let ((tile (%button (second row) 10)) (index (first row)))
                   (%frame tile (+ 8 (* (mod k 3) (+ tile-width 8))) (+ top (* 68 (floor k 3))) tile-width 60)
                   (%on-action tile (lambda (s) (declare (ignore s)) (%deliver :select handle index)))
                   (main document "addSubview:" :void tile)
                   (kiln-c:objc-release tile)))
        (incf top (+ 16 (* 68 (floor (+ 2 (length (cdr group))) 3)))))
      (%frame document 0 0 w top)
      (main scroll "setDocumentView:" :void document)
      handle)))

;;; ---- the phone's own calls ------------------------------------------------------------------------------------------

;;; PARALLAX: the mouse's moves seen as the app dispatches them (a local monitor, as the Swift's: its block must give
;;; each event back, so a Lisp block answers it -- from the event loop, never inside layout -- noting where the pointer
;;; is and no more); the views leaned at the frame's poll.  The monitor goes when the last leaning view has.

(defun %lean ()
  "The parallaxed views leaned towards the pointer (*POINTER*, in the window), and those gone let go."
  (setf *parallaxed* (remove-if (lambda (item)
                                  (when (zerop (main (first item) "superview" :pointer))
                                    (kiln-c:objc-release (first item))
                                    t))
                                *parallaxed*))
  (let ((root (%root)) (at (svref *pointer* 0)))
    (setf (svref *pointer* 0) nil)
    (cond ((null *parallaxed*)
           (unless (zerop (svref *pointer* 1))
             (main (%cls "NSEvent") "removeMonitor:" :void (svref *pointer* 1))
             (kiln-c:objc-release (svref *pointer* 1))
             (setf (svref *pointer* 1) 0)))
          ((and at (plusp root))
           (multiple-value-bind (bx by bw bh) (main root "bounds" :doubles)
             (declare (ignore bx by))
             (when (and (plusp bw) (plusp bh))
               (multiple-value-bind (x y) (main root "convertPoint:fromView:" :doubles (car at) (cdr at) 0)
                 (let ((dx (* 2 (- (/ x bw) 0.5d0))) (dy (* 2 (- (/ y bh) 0.5d0))))
                   (dolist (item *parallaxed*)
                     (destructuring-bind (v ox oy amount) item
                       (main v "setFrameOrigin:" :void (%d (+ ox (* dx amount))) (%d (+ oy (* dy amount))))))))))))))

(defun %pointer-block ()
  "The monitor's block: where the event has the pointer noted, the event given back."
  (or (svref *pointer* 2)
      (setf (svref *pointer* 2)
            (kiln-c:c-callback-block
             (lambda (xs ds) (declare (ignore ds))
               (let ((event (second xs)))
                 (unless (zerop event)
                   (multiple-value-bind (x y) (kiln-c:objc-send event "locationInWindow" :doubles)
                     (when (= (kiln-c:objc-send event "window" :pointer) (kiln-mac-host::s%-window kiln-mac-host::*screen*))
                       (setf (svref *pointer* 0) (cons x y)))))
                 event))))))

(defui "ui_parallax_on" (h amount)
  (let ((v (%view h)))
    (if (or (null v) (zerop (%root)))
        0
        (progn
          (multiple-value-bind (x y) (main v "frame" :doubles)
            (push (list (kiln-c:objc-retain v) x y amount) *parallaxed*))
          (main (%window) "setAcceptsMouseMovedEvents:" :void 1)
          (when (zerop (svref *pointer* 1))
            (setf (svref *pointer* 1)
                  (main (%cls "NSEvent") "addLocalMonitorForEventsMatchingMask:handler:" :retained
                        (ash 1 5) (%pointer-block))))                 ; NSEventMaskMouseMoved
          (%target)
          1))))

(defun %animate-with (seconds changes &optional timing)
  "CHANGES (a function, on the main thread) animated over SECONDS, TIMING a CAMediaTimingFunction's name."
  (main (%cls "NSAnimationContext") "runAnimationGroup:completionHandler:" :void
        (kiln-c:c-closure-block (lambda (xs ds) (declare (ignore ds))
                                  (let ((context (second xs)))
                                    (main context "setDuration:" :void (%d seconds))
                                    (when timing
                                      (with-objects ((f (main (%cls "CAMediaTimingFunction") "functionWithName:" :retained
                                                              (kiln-c:c-variable timing))))
                                        (main context "setTimingFunction:" :void f)))
                                    (funcall changes))
                                  0)
                                :once t)
        0))

(defui "ui_gravity_drop" (h)
  (let* ((v (%view h)) (container (if v (main v "superview" :pointer) 0)))
    (if (zerop container)
        0
        (multiple-value-bind (x y w vh) (main v "frame" :doubles)
          (declare (ignore w))
          (let* ((rest-y (if (main container "isFlipped" :bool)
                            (- (fourth (multiple-value-list (main container "bounds" :doubles))) vh)
                            0d0))
                 (distance (abs (- rest-y y))))
            (%animate-with (max 0.2d0 (sqrt (/ (* 2 distance) 2500d0)))      ; g: 2500 points per second squared
                           (lambda () (main (main v "animator" :pointer) "setFrameOrigin:" :void (%d x) (%d rest-y)))
                           "kCAMediaTimingFunctionEaseIn")
            1)))))

(defun %move-frame (v frame)
  (destructuring-bind (x y w h) frame
    (%animate-with 0.25d0 (lambda () (main (main v "animator" :pointer) "setFrame:" :void (%d x) (%d y) (%d w) (%d h))))))

(defun %keyboard (height)
  "A keyboard HEIGHT high (0: none) at the bottom of the window: the avoiding views lifted clear of it, or put back."
  (let ((root (%root)))
    (unless (zerop root)
      (let ((bottom (fourth (multiple-value-list (main root "bounds" :doubles)))))
        (loop for h being the hash-keys of *keyboard-avoiders* using (hash-value original)
              do (let ((v (%view h)))
                   (cond ((null v) (remhash h *keyboard-avoiders*))
                         ((plusp height)
                          (when (eq original :rest)
                            (setf original (multiple-value-list (main v "frame" :doubles))
                                  (gethash h *keyboard-avoiders*) original))
                          (destructuring-bind (x y w hh) original
                            (let ((lift (max 0d0 (+ (- (+ y hh) (- bottom height)) 16))))
                              (%move-frame v (list x (- y lift) w hh)))))
                         ((listp original)
                          (%move-frame v original)
                          (setf (gethash h *keyboard-avoiders*) :rest)))))))))

(defui "ui_keyboard_avoid_on" (h)
  (if (%view h) (progn (setf (gethash h *keyboard-avoiders*) :rest) 1) 0))

(defui "ui_keyboard_post" (height)
  ;; the news, as the Swift posted it (ModusKeyboardWillShow, ModusKeyboardWillHide, the height in its user info),
  ;; and the avoiding views moved here
  (with-objects ((name (%string (if (plusp height) "ModusKeyboardWillShow" "ModusKeyboardWillHide")))
                 (key (%string "height"))
                 (value (main (%cls "NSNumber") "numberWithDouble:" :retained (%d height)))
                 (info (main (%cls "NSMutableDictionary") "dictionary" :retained)))
    (main info "setObject:forKey:" :void value key)
    (main (main (%cls "NSNotificationCenter") "defaultCenter" :pointer) "postNotificationName:object:userInfo:" :void
          name 0 info))
  (%keyboard height)
  1)

(defui "ui_input_keys_on" (h p n)
  (let* ((field (%view h)) (parent (if (and field (eq (%kind h) :field)) (main field "superview" :pointer) 0)))
    (if (zerop parent)
        0
        (multiple-value-bind (fx fy fw fh) (main field "frame" :doubles)
          (let ((row (%new-frame "NSStackView" fx (if (main parent "isFlipped" :bool) (+ fy fh 8) (- fy 40)) fw 32)))
            (main row "setOrientation:" :void 0)                       ; a row
            (main row "setDistribution:" :void 1)                      ; fill equally
            (main row "setSpacing:" :void 8d0)
            (dolist (title (%titles p n))
              (let ((key (%button title 1)) (title title))
                (%on-action key (lambda (s) (declare (ignore s))
                                  (let ((now (%lisp-text (main field "stringValue" :pointer))))
                                    (with-objects ((ns (%string (concatenate 'string now title))))
                                      (main field "setStringValue:" :void ns)))
                                  (%deliver :text h)))
                (main row "addArrangedSubview:" :void key)
                (kiln-c:objc-release key)))
            (%dark row)
            (main parent "addSubview:" :void row)
            (push row (gethash h *attached*))                            ; taken off with the field (ui_remove)
            1)))))

;;; The system's panels.  The colour panel sends COLOR (0xRRGGBB) as a colour is picked; the font panel FONT.
(defui "ui_color_picker_show" ()
  (let ((h (%mint)) (panel (main (%cls "NSColorPanel") "sharedColorPanel" :pointer)))
    (%on-action panel (lambda (s) (with-objects ((c (main s "color" :retained))) (%deliver :color h (%rgb-of c)))))
    (main panel "orderFront:" :void 0)
    h))

(defui "ui_font_picker_show" ()
  (let ((h (%mint)) (fonts (main (%cls "NSFontManager") "sharedFontManager" :pointer)))
    (%on-action fonts (lambda (s) (declare (ignore s)) (%deliver :font h)))
    (main fonts "orderFrontFontPanel:" :void 0)
    h))

(defun %open-panel (type)
  "An Open panel for TYPE (UTType's constant's name), a sheet on the window; Cancel closes it."
  (let ((window (%window)))
    (if (zerop window)
        0
        (let ((panel (main (%cls "NSOpenPanel") "openPanel" :retained)))
          (with-objects ((types (%array (list (kiln-c:c-variable type)))))
            (main panel "setAllowedContentTypes:" :void types))
          (main panel "beginSheetModalForWindow:completionHandler:" :void window
                (%completion (lambda (&rest args) (declare (ignore args)))))
          (kiln-c:objc-release panel)
          1))))

(defui "ui_document_picker_show" () (%open-panel "UTTypeText"))
(defui "ui_image_picker_show" () (%open-panel "UTTypeImage"))

;;; A long press's menu of choices (edit_menu_on): a choice is an EDIT event with its index.  The menu is opened by
;;; an invocation the main run loop performs, so this thread does not wait inside the menu's tracking.
(defun %pop-up (menu x y view)
  (let* ((sel (kiln-c:objc-sel "popUpMenuPositioningItem:atLocation:inView:"))
         (signature (main menu "methodSignatureForSelector:" :retained sel))
         (inv (main (%cls "NSInvocation") "invocationWithMethodSignature:" :retained signature))
         (args (kiln-c:c-alloc 32)))
    (kiln-c:objc-release signature)
    (kiln-c:c-set args 0 0)                                              ; no item at the point
    (kiln-c:c-set args 8 (kiln-c::%double-bits (%d x)))
    (kiln-c:c-set args 16 (kiln-c::%double-bits (%d y)))
    (kiln-c:c-set args 24 view)
    (main inv "setTarget:" :void menu)
    (main inv "setSelector:" :void sel)
    (main inv "setArgument:atIndex:" :void args 2)
    (main inv "setArgument:atIndex:" :void (+ args 8) 3)
    (main inv "setArgument:atIndex:" :void (+ args 24) 4)
    (main inv "retainArguments" :void)
    (kiln-c:c-free args)
    (main inv "performSelector:withObject:afterDelay:" :void (kiln-c:objc-sel "invoke") 0 0d0)
    (kiln-c:objc-release inv)))

(defui "ui_edit_menu_on" (h p n)
  (let ((v (%view h)))
    (if (null v)
        0
        (let ((menu (%menu-of (%titles p n) (lambda (i) (%deliver :edit h i)))))
          (%keep h menu)
          (setf (gethash h *edit-menus*) menu)
          (%recognize h "NSPressGestureRecognizer"
                      (lambda (r)
                        (when (= 1 (%state r))
                          (multiple-value-bind (x y) (kiln-c:objc-send r "locationInView:" :doubles v)
                            (lambda () (%pop-up menu x y v))))))))))

;;; A drag in from the window's left edge: one that starts within 24 points of it and goes 40 points in is an EDGE
;;; event for each handle edge_pan_on was given (while its view is on).  Seen as the app dispatches the mouse's
;;; events (a local monitor, its block answered by Lisp from the event loop, each event given back untouched -- the
;;; desk's own mouse events go on), whatever view is under the drag: a recognizer on the window's view sees none of
;;; a drag that starts on a view of the storybook's over it.

(defun %edge-block ()
  (or (svref *edge-watch* 1)
      (setf (svref *edge-watch* 1)
            (kiln-c:c-callback-block
             (lambda (xs ds) (declare (ignore ds))
               (let ((event (second xs)))
                 (unless (or (zerop event)
                             (/= (kiln-c:objc-send event "window" :pointer) (kiln-mac-host::s%-window kiln-mac-host::*screen*)))
                   (let ((type (kiln-c:objc-send event "type" :u64))
                         (x (nth-value 0 (kiln-c:objc-send event "locationInWindow" :doubles))))
                     (case type
                       (1 (setf (svref *edge-watch* 2) x))                 ; down: where it starts
                       (2 (let ((from (svref *edge-watch* 2)))             ; up: in from the edge, far enough?
                            (setf (svref *edge-watch* 2) nil)
                            (when (and from (< from 24) (> (- x from) 40))
                              (setf *later* (append *later* (list #'%edge-deliver)))))))))
                 event))))))

(defun %edge-deliver ()
  (dolist (h (svref *edge-watch* 3))
    (if (%view h) (%deliver :edge h) (setf (svref *edge-watch* 3) (remove h (svref *edge-watch* 3)))))
  (when (and (null (svref *edge-watch* 3)) (not (zerop (svref *edge-watch* 0))))
    (main (%cls "NSEvent") "removeMonitor:" :void (svref *edge-watch* 0))
    (kiln-c:objc-release (svref *edge-watch* 0))
    (setf (svref *edge-watch* 0) 0)))

(defui "ui_edge_pan_on" (h)
  (if (or (null (%view h)) (zerop (%root)))
      0
      (progn
        (setf (svref *edge-watch* 3) (cons h (remove-if-not #'%view (remove h (svref *edge-watch* 3)))))
        (when (zerop (svref *edge-watch* 0))
          (setf (svref *edge-watch* 0)
                (main (%cls "NSEvent") "addLocalMonitorForEventsMatchingMask:handler:" :retained
                      (logior (ash 1 1) (ash 1 2) (ash 1 6)) (%edge-block))))   ; left down, up, dragged
        (%target)
        1)))

;;; ---- glass (MacChrome.swift) ----------------------------------------------------------------------------------------

(defui "glass_new" (x y w h radius tint)
  (let ((content (%flipped 0 0 w h)) (glass (plusp (%cls "NSGlassEffectView"))) panel)
    (main content "setAutoresizingMask:" :void 18)
    (if glass
        (progn
          (setf panel (%new-frame "NSGlassEffectView" x y w h))
          (main panel "setCornerRadius:" :void (%d radius))
          (unless (zerop tint)
            (with-objects ((c (main (%cls "NSColor") "colorWithSRGBRed:green:blue:alpha:" :retained
                                    (/ (ldb (byte 8 24) tint) 255d0) (/ (ldb (byte 8 16) tint) 255d0)
                                    (/ (ldb (byte 8 8) tint) 255d0) (/ (ldb (byte 8 0) tint) 255d0))))
              (main panel "setTintColor:" :void c)))
          (main panel "setContentView:" :void content))
        (progn
          (setf panel (%new-frame "NSVisualEffectView" x y w h))
          (main panel "setMaterial:" :void 13)                             ; HUD window
          (main panel "setBlendingMode:" :void 1)                          ; within the window
          (main panel "setState:" :void 1)                                 ; active
          (main panel "setWantsLayer:" :void 1)
          (main (main panel "layer" :pointer) "setCornerRadius:" :void (%d radius))
          (main (main panel "layer" :pointer) "setMasksToBounds:" :void 1)
          (main panel "addSubview:" :void content)))
    (let ((handle (%adopt panel :glass)))
      (%keep handle content)
      (%container handle content :subview)                             ; x and y from the panel's top left
      handle)))

(defui "glass_button" (h on)
  (let ((b (%view h)))
    (if (and b (main b "isKindOfClass:" :bool (%cls "NSButton")))
        (progn (when (plusp (%cls "NSGlassEffectView"))                 ; macOS 26: the glass bezel
                 (main b "setBezelStyle:" :void (if (zerop on) 1 16)))
               1)
        0)))

;;; ---- more windows (MacChrome.swift) ---------------------------------------------------------------------------------

(defui "window_new" (p n w h palette)
  (let* ((ww (max w 100)) (wh (max h 80))
         (window (if (zerop palette)
                     (%new "NSWindow" "initWithContentRect:styleMask:backing:defer:" 0d0 0d0 (%d ww) (%d wh) 15 2 0)
                     (%new "NSPanel" "initWithContentRect:styleMask:backing:defer:" 0d0 0d0 (%d ww) (%d wh)
                           (logior 1 2 8 16) 2 0))))                     ; titled closable resizable utility
    (unless (zerop palette)
      (main window "setFloatingPanel:" :void 1)                        ; over the app's own windows
      (main window "setHidesOnDeactivate:" :void 1)                    ; and gone while another app is in front
      (main window "setBecomesKeyOnlyIfNeeded:" :void 1))              ; the keys stay with the main window
    (with-objects ((title (%string (%text p n)))) (main window "setTitle:" :void title))
    (main window "setReleasedWhenClosed:" :void 0)
    (%dark window)
    (multiple-value-bind (cx cy cw ch) (main window "contentLayoutRect" :doubles)
      (let ((content (%flipped cx cy cw ch)))
        (main content "setAutoresizingMask:" :void 18)
        (main window "setContentView:" :void content)
        (let ((handle (%register content :window window)))
          (%container handle content :fill)                            ; placed from its top left; a filler fills it
          (setf (gethash handle *windows*) window)
          (main window "setDelegate:" :void (%recorder handle))         ; closed: WINCLOSE; resized: WINRESIZE
          (main window "center" :void)
          (main window "makeKeyAndOrderFront:" :void 0)
          handle)))))

(defui "window_show" (h)
  (let ((window (gethash h *windows*))) (if window (progn (main window "makeKeyAndOrderFront:" :void 0) 1) 0)))

(defui "window_hide" (h)
  (let ((window (gethash h *windows*))) (if window (progn (main window "orderOut:" :void 0) 1) 0)))

(defui "window_retitle" (h p n)
  (let ((window (gethash h *windows*)))
    (if window
        (progn (with-objects ((title (%string (%text p n)))) (main window "setTitle:" :void title)) 1)
        0)))

;;; PRINTING: the window's picture -- the desk's framebuffer, as last shown -- to the print panel, fitted to the page.
(defun %snapshot ()
  "The framebuffer as a CGImage (+1), or 0."
  (let ((s kiln-mac-host::*screen*))
    (if (not (and (kiln-mac-host::s%-ready s) (kiln-mac-host::s%-base s)))
        0
        (let* ((space (kiln-c:c-call "CGColorSpaceCreateWithName" :pointer (kiln-c:c-variable "kCGColorSpaceSRGB")))
               (ctx (kiln-c:c-call "CGBitmapContextCreate" :pointer (kiln-mac-host::s%-base s) (kiln-mac-host::s%-w s)
                                   (kiln-mac-host::s%-h s) 8 (* 4 (kiln-mac-host::s%-stride s)) space
                                   (logior 6 8192))))                  ; BGRA: no alpha, first; 32-bit little
          (kiln-c:c-call "CGColorSpaceRelease" :void space)
          (if (zerop ctx)
              0
              (prog1 (kiln-c:c-call "CGBitmapContextCreateImage" :pointer ctx)
                (kiln-c:c-call "CGContextRelease" :void ctx)))))))

(defui "print_window" (p n)
  (let ((cg (%snapshot)) (title (let ((s (%text p n))) (if (plusp (length s)) s "Window"))))
    (if (zerop cg)
        0
        (let* ((pw (kiln-c:c-call "CGImageGetWidth" :u64 cg)) (ph (kiln-c:c-call "CGImageGetHeight" :u64 cg))
               (image (%new "NSImage" "initWithCGImage:size:" cg (%d pw) (%d ph)))
               (view (%new-frame "NSImageView" 0 0 pw ph))
               (info (main (main (%cls "NSPrintInfo") "sharedPrintInfo" :pointer) "copy" :pointer))
               (window (%window)))
          (kiln-c:c-call "CGImageRelease" :void cg)
          (main view "setImage:" :void image)
          (kiln-c:objc-release image)
          (main view "setImageScaling:" :void 3)
          (main info "setHorizontalPagination:" :void 1)                 ; fit
          (main info "setVerticalPagination:" :void 1)
          (main info "setOrientation:" :void (if (> pw ph) 1 0))         ; landscape, portrait
          (main info "setHorizontallyCentered:" :void 1)
          (main info "setVerticallyCentered:" :void 1)
          (let ((op (main (%cls "NSPrintOperation") "printOperationWithView:printInfo:" :retained view info)))
            (kiln-c:objc-release view) (kiln-c:objc-release info)
            (with-objects ((s (%string title))) (main op "setJobTitle:" :void s))
            (if (zerop window)
                (main op "runOperation" :bool)
                (main op "runOperationModalForWindow:delegate:didRunSelector:contextInfo:" :void window 0 0 0))
            (kiln-c:objc-release op))
          1))))

(unless (member '%poll-ui2 *pollers*) (setf *pollers* (append *pollers* (list '%poll-ui2))))

) ; #+kiln-c
