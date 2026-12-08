;;;; android-ui-app.lisp -- the native app layer (ios-native.lisp's kiln-native, Native.swift's app_* calls) on
;;;; Android: a navigation stack with its bar, screens, tables, a compose bar, forms, alerts with fields, a file browser
;;;; with its pane, the status bar, Quick Look, an invoice; files, pictures and the time zone.  What an ordinary phone
;;;; app is built of, on top of android-host.lisp and android-ui-widgets.lisp, as win-ui-app.lisp is on Win32.
;;;;
;;;; THE LAYOUT.  A navigation (app_nav_present, app_nav_new) is a FrameLayout over the whole panel; each of its
;;;; screens fills it -- a column of its bar (back when there is something to go back to, the screen's left bar
;;;; buttons, its title, its right ones), its body, and its compose bar if it has one -- and only the top screen is
;;;; shown.  A table fills its screen's body: its info line, its filter and options button (once it has info or
;;;; options), and the list, or in its place the empty view.  A browser's pages are tables in one screen's body, the
;;;; top page shown; a file opens in a pane over them.  Forms, Quick Look and the invoice are panels over everything.
;;;;
;;;; Events, as Native.swift sends them: a bar button's :tap; a bar menu's (:menu button id); a table row's (:select
;;;; table index); a long press's row actions (:rowaction table (action row)), the table's menu (:menu table (-1
;;;; id)) and Refresh (:refresh table); its options (:options table id); its placeholder's button (:placeholder
;;;; table); the compose bar's (:compose compose text); a form's (:form form (1 value ...)) or (:form form (0)); an
;;;; app alert's (:alert alert (index text ...)); back is (:pop screen), in a browser (:pop table) for its page; the
;;;; pane's Close (:previewed owner), its views (:viewas owner index), its hex dump scrolled near an end (:hexmore
;;;; owner (1 end)) or (:hexmore owner (2 base)); the status bar's Cancel (:statuscancel nav); an invoice's Done
;;;; (:invoice invoice).
;;;;
;;;; Approximated: no slide animations; a row is its title with its subtitle under it in one text; a section's name
;;;; is a row of its own; Refresh, and the table's menu, are in a row's long press; a file in the pane has no Open
;;;; (another app cannot read the app's own files without a provider this app does not have).
;;;;
;;;; FROM ELSEWHERE.  app_pick_file is the system's document picker, asked by the app's Picker activity (an activity's
;;;; result reaches only the one that asked, and NativeActivity's is Java's); the file is copied into the app's Inbox.
;;;; app_resolve is DnsResolver's, answered on the main thread's executor through a listener.

(in-package #:vessel-android)

(defparameter *ap-bar-h* 48)

(defun ap-bar-colour () (if *dark* #x1F1F22 #xF2F2F7))
(defun ap-paper () (if *dark* #x101013 #xFFFFFF))

;;; ---- views, as Android builds them --------------------------------------------------------------------------------

(defun shown (view on) (when view (jcall view "setVisibility" "(I)V" (if on 0 8))))   ; VISIBLE, GONE

(defun lin (vertical)
  (let ((v (view-new "android.widget.LinearLayout")))
    (jcall v "setOrientation" "(I)V" (if vertical 1 0))
    v))

(defun lin-add (parent child &key (w -1) (h -2) (weight 0) (gravity nil) margins)
  "CHILD into the LinearLayout PARENT: W and H in pixels (-1 the parent's, -2 the child's own), WEIGHT the share of
   what is left, MARGINS (left top right bottom) points."
  (let ((lp (jnew "android.widget.LinearLayout$LayoutParams" "(IIF)V" w h (float weight))))
    (when gravity (jset lp "gravity" "I" gravity))
    (when margins
      (destructuring-bind (l tp r b) margins
        (jcall lp "setMargins" "(IIII)V" (px l) (px tp) (px r) (px b))))
    (jcall parent "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" child lp)
    (jfree lp)
    child))

(defun fill-add (parent child &optional (gravity -1) (h -1))
  "CHILD over all of the FrameLayout PARENT (or, H given, H pixels high at GRAVITY)."
  (let ((lp (jnew "android.widget.FrameLayout$LayoutParams" "(III)V" -1 h gravity)))
    (jcall parent "addView" "(Landroid/view/View;Landroid/view/ViewGroup$LayoutParams;)V" child lp)
    (jfree lp)
    child))

(defun ap-label (text size &key (colour (ink)) gravity lines)
  (let ((v (view-new "android.widget.TextView")))
    (set-text v text)
    (set-text-color v colour)
    (text-size v size)
    (when gravity (jcall v "setGravity" "(I)V" gravity))
    (when lines
      (jcall v "setMaxLines" "(I)V" lines)
      (jcall v "setEllipsize" "(Landroid/text/TextUtils$TruncateAt;)V"
             (jget "android.text.TextUtils$TruncateAt" "END" "Landroid/text/TextUtils$TruncateAt;")))
    v))

(defun ap-button (text fn)
  (let ((b (view-new "android.widget.Button")))
    (set-text b text)
    (compact b)
    (jcall b "setBackground" "(Landroid/graphics/drawable/Drawable;)V" nil)        ; a bar's button: its text
    (set-text-color b #x0A84FF)
    (text-size b 17)
    (jcall b "setAutoSizeTextTypeWithDefaults" "(I)V" 0)
    (on-click b fn)
    b))

(defun ap-above (view)
  "VIEW above what the panel already holds: a Material button is raised (its elevation), and would draw and take
   touches over a later sibling that is not."
  (jcall view "setElevation" "(F)V" (float (px 24)))
  view)

(defun ap-cover ()
  "A panel over everything: a vertical column on the paper colour, below the status bar, that keeps its touches."
  (let ((v (lin t)))
    (jcall v "setBackgroundColor" "(I)V" (argb (ap-paper)))
    (jcall v "setClickable" "(Z)V" t)
    (jcall v "setPadding" "(IIII)V" 0 (px *status-top*) 0 0)
    (ap-above v)
    (fill-add *root* v)
    v))

(defun ap-bar-row (left title right)
  "A bar: LEFT views, TITLE in the middle, RIGHT views."
  (let ((bar (lin nil)))
    (jcall bar "setGravity" "(I)V" 16)                                                  ; CENTER_VERTICAL
    (jcall bar "setBackgroundColor" "(I)V" (argb (ap-bar-colour)))
    (jcall bar "setPadding" "(IIII)V" (px 4) 0 (px 4) 0)
    (dolist (v left) (lin-add bar v :w -2 :h (px 40)))
    (lin-add bar title :w 0 :h -2 :weight 1)
    (dolist (v right) (lin-add bar v :w -2 :h (px 40)))
    bar))

(defun ap-glyph (name)
  "An SF Symbol's name as a bar button's text."
  (cond ((string= name "ellipsis") (string (code-char #x22EF)))
        ((string= name "ellipsis.circle") (string (code-char #x22EF)))
        (t (glyph-text name))))

(defun ap-item-titles (items)
  "A menu's ITEMS (plists :title :on) as titles: a check before those that are on."
  (mapcar (lambda (it) (format nil "~:[~;~c ~]~a" (getf it :on) (code-char #x2713) (or (getf it :title) ""))) items))

(defun ap-popup (view items then)
  "ITEMS (plists) as a popup on VIEW; THEN gets the one chosen."
  (when items
    (popup-menu view (ap-item-titles items) (lambda (i) (funcall then (nth i items))))))

;;; ---- rows, the browser's files: as the Windows layers show them ---------------------------------------------------
;;;
;;; (win-ui-xaml-app.lisp's XA-ROWS-SHOWN and its company: they are plain Lisp, but live in vessel-windows.)

(defun ap-row-key (row key)
  (let ((v (getf row (intern key "KEYWORD")))) (if (stringp v) (string-downcase v) v)))

(defun ap-before-p (a b)
  (cond ((and (realp a) (realp b)) (< a b))
        ((realp a) t) ((realp b) nil)
        (t (string-lessp (princ-to-string (or a "")) (princ-to-string (or b ""))))))

(defun ap-rows-shown (rows order text)
  "ROWS as a table shows them, (index . row) each: those the filter TEXT passes, in ORDER (APP-TABLE-ORDER's plist)."
  (let* ((rows (loop for row in rows for i from 0
                     when (or (zerop (length text)) (search text (or (getf row :title) "") :test #'char-equal))
                       collect (cons i row))))
    (if (or order (some (lambda (r) (getf (cdr r) :sort)) rows))
        (let ((key (getf order :key)) (down (getf order :descending)) (groups (getf order :groups-first t)))
          (stable-sort rows
                       (lambda (a b)
                         (let ((ga (getf (cdr a) :group 0)) (gb (getf (cdr b) :group 0)))
                           (cond ((and groups (/= ga gb)) (< ga gb))
                                 (t (let ((ka (if key (ap-row-key (cdr a) key) (getf (cdr a) :sort)))
                                          (kb (if key (ap-row-key (cdr b) key) (getf (cdr b) :sort))))
                                      (cond ((equal ka kb) (ap-before-p (getf (cdr a) :sort) (getf (cdr b) :sort)))
                                            (down (ap-before-p kb ka))
                                            (t (ap-before-p ka kb))))))))))
        rows)))

(defun ap-symbols-plain (text)
  "TEXT without its [[sf.symbol]] marks."
  (let ((out (make-string-output-stream)) (i 0))
    (loop while (< i (length text))
          do (let ((open (search "[[" text :start2 i)))
               (if (null open)
                   (progn (write-string text out :start i) (setf i (length text)))
                   (let ((close (search "]]" text :start2 open)))
                     (write-string text out :start i :end open)
                     (setf i (if close (+ close 2) (length text)))))))
    (string-trim " " (get-output-stream-string out))))

(defun ap-md-plain (text)
  "Markdown as plain lines: headings, emphasis and code marks dropped, a list's items bulleted."
  (with-output-to-string (o)
    (with-input-from-string (in text)
      (loop for line = (read-line in nil) while line
            do (let* ((l (string-left-trim " " line))
                      (l (cond ((and (plusp (length l)) (char= (char l 0) #\#)) (string-left-trim "# " l))
                               ((and (> (length l) 1) (member (char l 0) '(#\- #\* #\+)) (char= (char l 1) #\Space))
                                (concatenate 'string (string (code-char #x2022)) (subseq l 1)))
                               (t l))))
                 (write-string (remove-if (lambda (c) (member c '(#\* #\` #\_))) l) o)
                 (terpri o))))))

(defun ap-path-text (path)
  (format nil (format nil "~~{~~a~~^ ~c ~~}" (code-char #x203A)) (if (listp path) path (list path))))

(defun ap-octets (path &optional (limit 65536) tail)
  "The first (TAIL: the last) LIMIT bytes of PATH (an empty vector if it cannot be read), and its size."
  (or (ignore-errors
       (with-open-file (in path :element-type '(unsigned-byte 8))
         (let* ((size (file-length in)) (v (make-array (min limit size) :element-type '(unsigned-byte 8))))
           (when (and tail (> size limit)) (file-position in (- size limit)))
           (read-sequence v in)
           (values v size))))
      (make-array 0 :element-type '(unsigned-byte 8))))

(defun ap-read (path &key (limit 262144) tail)
  (let ((v (ap-octets path limit tail))) (and (plusp (length v)) (seal:utf8-decode v))))

(defun ap-text-p (path) (not (find 0 (ap-octets path 4096))))

(defun ap-image-p (name)
  (let ((dot (position #\. name :from-end t)))
    (and dot (member (string-downcase (subseq name (1+ dot))) '("png" "jpg" "jpeg" "gif" "bmp" "webp" "heic")
                     :test #'string=))))

(defun ap-hex-dump (v start)
  "The bytes V (a part of the file, from offset START) as lines of offset, hex and text."
  (with-output-to-string (o)
    (loop for line from 0 below (length v) by 16
          do (format o "~8,'0x  " (+ start line))
             (loop for i from line below (+ line 16)
                   do (if (< i (length v)) (format o "~2,'0x " (aref v i)) (write-string "   " o))
                      (when (= i (+ line 7)) (write-char #\Space o)))
             (write-char #\Space o)
             (loop for i from line below (min (length v) (+ line 16))
                   do (let ((c (aref v i))) (write-char (if (<= 32 c 126) (code-char c) #\.) o)))
             (terpri o))))

(defun ap-concat (a b)
  (let ((v (make-array (+ (length a) (length b)) :element-type '(unsigned-byte 8))))
    (replace v a) (replace v b :start1 (length a)) v))

;;; ---- the navigation ------------------------------------------------------------------------------------------------

(defstruct ap-nav handle frame (screens '()) root status)   ; root: its first screen's handle
(defstruct ap-screen handle nav (title "") (subtitle "") view bar back title-view left right body (tabs '())
  compose browser)

(defun ap-nav-of (h) (let ((c (gethash h *ctls*))) (and c (eq (ctl-kind c) :app-nav) (ctl-data c))))
(defun ap-screen-of (h) (let ((c (gethash h *ctls*))) (and c (eq (ctl-kind c) :app-screen) (ctl-data c))))
(defun ap-top (nav) (first (ap-nav-screens nav)))
(defun ap-shown-p (s) (let ((nav (ap-screen-nav s))) (and nav (eq s (ap-top nav)))))
(defun ap-pages (s) (let ((b (ap-screen-browser s))) (and b (ap-browser-pages b))))

(defun ap-relayout-bar (s)
  "S's title (and subtitle) on its bar; back when there is a screen under it, or a page under its browser's top."
  (set-text (ap-screen-title-view s)
            (if (plusp (length (ap-screen-subtitle s)))
                (format nil "~a  ~c  ~a" (ap-screen-title s) (code-char #x00B7) (ap-screen-subtitle s))
                (ap-screen-title s)))
  (let ((nav (ap-screen-nav s)))
    (shown (ap-screen-back s) (or (and nav (rest (member s (ap-nav-screens nav)))) (rest (ap-pages s))))))

(defun ap-screen-make (title)
  "A screen, of no navigation yet: its column (bar, body), not in the panel."
  (let* ((s (make-ap-screen :title title))
         (view (lin t))
         (back (ap-button (format nil "~c Back" (code-char #x2039)) (lambda () (let ((nav (ap-screen-nav s))) (when nav (ap-back nav))))))
         (left (lin nil)) (right (lin nil))
         (title-view (ap-label title 17 :gravity 17 :lines 1))
         (body (view-new "android.widget.FrameLayout")))
    (jcall view "setBackgroundColor" "(I)V" (argb (ap-paper)))
    (jcall view "setClickable" "(Z)V" t)
    (setf (ap-screen-view s) view (ap-screen-back s) back (ap-screen-left s) left (ap-screen-right s) right
          (ap-screen-title-view s) title-view (ap-screen-body s) body
          (ap-screen-bar s) (ap-bar-row (list back left) title-view (list right)))
    (shown back nil)
    (lin-add view (ap-screen-bar s) :h (px *ap-bar-h*))
    (lin-add view body :h 0 :weight 1)
    (setf (ap-screen-handle s) (new-handle (make-ctl :kind :app-screen :view view :data s)))
    s))

(defun ap-screen-show (nav s)
  "S on top of NAV, the one under it hidden: S's handle."
  (let ((under (ap-top nav)))
    (setf (ap-screen-nav s) nav)
    (push s (ap-nav-screens nav))
    (fill-add (ap-nav-frame nav) (ap-screen-view s))
    (when under (shown (ap-screen-view under) nil))
    (ap-relayout-bar s)
    (ap-status-raise nav)
    (ap-screen-handle s)))

(defun ap-screen-new (nav title) (ap-screen-show nav (ap-screen-make title)))

(defun ap-screen-drop (s)
  (dolist (tab (ap-screen-tabs s)) (ap-tab-drop tab))
  (let ((b (ap-screen-browser s))) (when b (ap-pane-drop (ap-browser-pane b))))
  (let ((c (ap-screen-compose s))) (when c (remhash c *ctls*)))
  (detach (ap-screen-view s))
  (remhash (ap-screen-handle s) *ctls*))

(defun ap-pop (nav)
  "The top screen goes, the one under it shows again: (:pop screen)."
  (let ((s (pop (ap-nav-screens nav))))
    (when s
      (ap-screen-drop s)
      (let ((under (ap-top nav)))
        (when under
          (shown (ap-screen-view under) t)
          (ap-relayout-bar under)))
      (ui-event (list :pop (ap-screen-handle s))))))

(defun ap-back (nav)
  "Back: a browser's page goes while there is one under it, else the screen."
  (let ((s (ap-top nav)))
    (cond ((null s))
          ((and (ap-screen-browser s) (ap-pane-preview (ap-browser-pane (ap-screen-browser s))))
           (ap-pane-closed (ap-browser-pane (ap-screen-browser s)) t))
          ((rest (ap-pages s)) (ap-browser-pop-page (ap-screen-browser s)))
          ((rest (ap-nav-screens nav)) (ap-pop nav)))))

(defun ap-nav-present (title)
  (let* ((frame (view-new "android.widget.FrameLayout"))
         (nav (make-ap-nav :frame frame)))
    (jcall frame "setBackgroundColor" "(I)V" (argb (ap-paper)))
    (jcall frame "setClickable" "(Z)V" t)
    (jcall frame "setPadding" "(IIII)V" 0 (px *status-top*) 0 0)
    (ap-above frame)
    (fill-add *root* frame)
    (setf (ap-nav-handle nav) (new-handle (make-ctl :kind :app-nav :view frame :data nav)))
    (setf (ap-nav-root nav) (ap-screen-new nav title))
    (push nav *ap-navs*)
    (ap-nav-handle nav)))

(defvar *ap-navs* '() "The navigations up, the newest first: Android's Back goes to the first's.")

(defun ap-nav-dismiss (h)
  (let ((nav (ap-nav-of h)))
    (when nav
      (loop while (ap-nav-screens nav) do (ap-screen-drop (pop (ap-nav-screens nav))))
      (detach (ap-nav-frame nav))
      (setf *ap-navs* (remove nav *ap-navs*))
      (remhash h *ctls*)))
  0)

(defun ap-set-title (h title)
  (let ((s (ap-screen-of h)))
    (when s (setf (ap-screen-title s) title) (ap-relayout-bar s)))
  0)

(defun ap-subtitle (h text)
  (let ((s (ap-screen-of h)))
    (when s (setf (ap-screen-subtitle s) text) (ap-relayout-bar s)))
  0)

;;; ---- bar buttons and bar menus -------------------------------------------------------------------------------------

(defun ap-bar-button (h text right &optional items)
  "A button on SCREEN's bar: a :tap, or with ITEMS a menu whose choice is (:menu button id)."
  (let ((s (ap-screen-of h)))
    (if (null s)
        0
        (let* ((handle nil)
               (b (ap-button (ap-glyph text)
                             (lambda ()
                               (let ((items (getf (ctl-data (ctl-of handle)) :items)))
                                 (if items
                                     (ap-popup (ctl-view (ctl-of handle)) items
                                               (lambda (it) (ui-event (list :menu handle (getf it :id)))))
                                     (ui-event (list :tap handle))))))))
          (jcall b "setMinWidth" "(I)V" (px 40))
          (setf handle (new-handle (make-ctl :kind :button :view b :data (list :items items))))
          (lin-add (if right (ap-screen-right s) (ap-screen-left s)) b :w -2 :h (px 40))
          handle))))

(defun ap-bar-menu (h spec)
  (ap-bar-button h (or (getf spec :symbol) "ellipsis") (getf spec :right)
                 (let ((items (getf spec :items))) (if (and items (listp items)) items '()))))

(defun ap-bar-menu-set (b items)
  (let ((c (gethash b *ctls*)))
    (when c (setf (getf (ctl-data c) :items) (if (listp items) items '()))))
  0)

(defun ap-bar-button-enable (b on)
  (let ((c (gethash b *ctls*)))
    (when c
      (jcall (ctl-view c) "setEnabled" "(Z)V" (not (eql on 0)))
      (jcall (ctl-view c) "setAlpha" "(F)V" (if (eql on 0) 0.35 1.0))))
  0)

;;; ---- tables --------------------------------------------------------------------------------------------------------

(defstruct ap-tab handle screen root info head filter options list empty empty-text empty-button
  (rows '()) order (filter-text "") (info-text "") (options-items '()) (menu '()) readme loading placeholder
  empty-spec (map (vector)) (actions '()) refresh)

(defvar *ap-tabs* (make-hash-table) "A table's handle -> its AP-TAB.")

(defun ap-tab-of (h) (gethash h *ap-tabs*))

(defmacro with-ap-tab ((tab h) &body body)
  `(let ((,tab (ap-tab-of ,h)))
     (when ,tab ,@body)
     0))

(defun ap-tab-new (s)
  "A table in the screen S's body: its AP-TAB."
  (let* ((root (lin t)) (head (lin nil))
         (info (ap-label "" 13 :colour (ink2)))
         (filter (view-new "android.widget.EditText"))
         (list (view-new "android.widget.ListView"))
         (empty (lin t))
         (empty-text (ap-label "" 17 :colour (ink2) :gravity 17))
         (tab nil)
         (empty-button (ap-button "" (lambda () (ui-event (list :placeholder (ap-tab-handle tab))))))
         (options (ap-button (string (code-char #x22EF))
                             (lambda ()
                               (ap-popup (ap-tab-options tab) (ap-tab-options-items tab)
                                         (lambda (it) (ui-event (list :options (ap-tab-handle tab) (getf it :id))))))))
         (handle (new-handle (make-ctl :kind :list :view list :data (list :rows '())))))
    (setf tab (make-ap-tab :handle handle :screen s :root root :info info :head head :filter filter :options options
                           :list list :empty empty :empty-text empty-text :empty-button empty-button))
    (jcall info "setPadding" "(IIII)V" (px 16) (px 6) (px 16) 0)
    (jcall filter "setHint" "(Ljava/lang/CharSequence;)V" "Filter")
    (jcall filter "setSingleLine" "(Z)V" t)
    (text-size filter 15)
    (jcall filter "addTextChangedListener" "(Landroid/text/TextWatcher;)V"
           (listener "android.text.TextWatcher"
                     (lambda (m args)
                       (declare (ignore args))
                       (when (string= m "afterTextChanged")
                         (setf (ap-tab-filter-text tab)
                               (or (jstring-of (jcall filter "getText" "()Landroid/text/Editable;")) ""))
                         (ap-tab-fill tab)))))
    (lin-add head filter :w 0 :weight 1 :margins '(12 0 4 0))
    (lin-add head options :w -2 :h (px 36))
    (lin-add root info)
    (lin-add root head)
    (lin-add root list :h 0 :weight 1)
    (jcall empty "setGravity" "(I)V" 17)
    (lin-add empty empty-text :margins '(24 0 24 12))
    (lin-add empty empty-button :w -2 :h (px 40))
    (lin-add root empty :h 0 :weight 1)
    (jcall list "setOnItemClickListener" "(Landroid/widget/AdapterView$OnItemClickListener;)V"
           (listener "android.widget.AdapterView$OnItemClickListener"
                     (lambda (m args)
                       (declare (ignore m))
                       (let ((index (ap-tab-index tab (third args))))
                         (when index (ui-event (list :select handle index)))))))
    (jcall list "setOnItemLongClickListener" "(Landroid/widget/AdapterView$OnItemLongClickListener;)V"
           (listener "android.widget.AdapterView$OnItemLongClickListener"
                     (lambda (m args)
                       (declare (ignore m))
                       (ap-tab-long-press tab (second args) (ap-tab-index tab (third args))))
                     t))
    (fill-add (ap-screen-body s) root)
    (setf (gethash handle *ap-tabs*) tab)
    (push tab (ap-screen-tabs s))
    (ap-tab-fill tab)
    tab))

(defun ap-tab-index (tab position)
  (let ((map (ap-tab-map tab))) (and (< -1 position (length map)) (aref map position))))

(defun ap-tab-long-press (tab view index)
  "A long press: on a row, its actions; then the table's menu, and Refresh when it can be."
  (let* ((actions (and index (ap-tab-actions tab)))
         (items (append (loop for a in actions for i from 0 collect (list :title a :kind :action :i i))
                        (loop for it in (ap-tab-menu tab) collect (list* :kind :menu it))
                        (when (ap-tab-refresh tab) (list (list :title "Refresh" :kind :refresh))))))
    (ap-popup view items
              (lambda (it)
                (let ((h (ap-tab-handle tab)))
                  (ecase (getf it :kind)
                    (:action (ui-event (list :rowaction h (list (getf it :i) index))))
                    (:menu (ui-event (list :menu h (list -1 (getf it :id)))))
                    (:refresh (ui-event (list :refresh h)))))))))

(defun ap-tab-drop (tab)
  (detach (ap-tab-root tab))
  (remhash (ap-tab-handle tab) *ap-tabs*)
  (remhash (ap-tab-handle tab) *ctls*))

(defun ap-tab-shown (tab) (ap-rows-shown (ap-tab-rows tab) (ap-tab-order tab) (ap-tab-filter-text tab)))

(defun ap-tab-empty-now (tab)
  "What TAB's empty view says now (a plist :title :message :button :loading), or NIL: its rows show."
  (cond ((ap-tab-shown tab) nil)
        ((and (ap-tab-rows tab) (plusp (length (ap-tab-filter-text tab))))
         (list :title "No Results" :message (format nil "Nothing matches ~s." (ap-tab-filter-text tab))))
        ((ap-tab-placeholder tab))
        ((ap-tab-loading tab) (list :loading t))
        (t (or (ap-tab-empty-spec tab) (list :title "")))))

(defun ap-tab-sync (tab)
  "TAB's parts shown as it is now: info, the filter row, the list or the empty view."
  (let* ((info (ap-tab-info-text tab))
         (empty (ap-tab-empty-now tab)))
    (shown (ap-tab-info tab) (plusp (length info)))
    (shown (ap-tab-head tab) (or (plusp (length info)) (ap-tab-options-items tab)))
    (shown (ap-tab-options tab) (ap-tab-options-items tab))
    (shown (ap-tab-list tab) (not empty))
    (shown (ap-tab-empty tab) empty)
    (when empty
      (set-text (ap-tab-empty-text tab)
                (string-trim '(#\Newline)
                             (format nil "~@[~a~%~%~]~@[~a~%~%~]~@[~a~]" (and (getf empty :loading) "Loading...")
                                     (getf empty :title) (getf empty :message))))
      (when (getf empty :button) (set-text (ap-tab-empty-button tab) (getf empty :button))))
    (shown (ap-tab-empty-button tab) (and empty (getf empty :button)))))

(defun ap-row-text (row)
  "ROW (a plist) as a row's text: its dot, title, detail, a chevron when it opens something; its subtitle under."
  (let ((sub (getf row :subtitle)) (detail (and (getf row :detail) (princ-to-string (getf row :detail)))))
    (with-output-to-string (o)
      (when (integerp (getf row :dot)) (format o "~c " (code-char #x25CF)))
      (write-string (ap-symbols-plain (or (getf row :title) "")) o)
      (when (and detail (plusp (length detail))) (format o "   ~a" detail))
      (when (getf row :chevron) (format o "   ~c" (code-char #x203A)))
      (when (and (stringp sub) (plusp (length sub))) (format o "~%~a" (ap-symbols-plain sub))))))

(defun ap-tab-fill (tab)
  "TAB's list filled again from its rows."
  (let ((lines '()) (map '()) (section nil) (shown (ap-tab-shown tab)))
    (flet ((line (text index) (push text lines) (push index map)))
      (loop for (i . row) in shown
            do (let ((sec (getf row :section)))
                 (when (and sec (not (equal sec section))) (line (string-upcase sec) nil))
                 (setf section sec))
               (line (ap-row-text row) i))
      (when (and (ap-tab-loading tab) (ap-tab-rows tab))
        (line (format nil "~:d so far" (length (ap-tab-rows tab))) nil))
      (let ((rm (ap-tab-readme tab)))
        (when (and rm (plusp (length (second rm))))
          (destructuring-bind (title text markdown) rm
            (line (format nil "~a~%~%~a" (or title "")
                          (string-right-trim '(#\Newline) (if (eql markdown 1) (ap-md-plain text) text)))
                  nil)))))
    (let ((ad (string-adapter (nreverse lines))))
      (jcall (ap-tab-list tab) "setAdapter" "(Landroid/widget/ListAdapter;)V" ad)
      (jfree ad))
    (setf (ap-tab-map tab) (coerce (nreverse map) 'vector)
          (getf (ctl-data (ctl-of (ap-tab-handle tab))) :rows) (mapcar #'cdr shown))
    (ap-tab-sync tab)))

(defun ap-table (h)
  "SCREEN's table (one to a screen; a browser's are its pages')."
  (let ((s (ap-screen-of h)))
    (cond ((null s) 0)
          ((ap-screen-tabs s) (ap-tab-handle (first (ap-screen-tabs s))))
          (t (ap-tab-handle (ap-tab-new s))))))

;;; ---- the compose bar -----------------------------------------------------------------------------------------------

(defun ap-compose (h placeholder)
  (let ((s (ap-screen-of h)))
    (if (null s)
        0
        (let* ((row (lin nil)) (edit (view-new "android.widget.EditText")) (handle nil)
               (send (lambda ()
                       (let ((text (string-trim '(#\Space #\Tab #\Return #\Newline)
                                                (or (jstring-of (jcall edit "getText" "()Landroid/text/Editable;")) ""))))
                         (when (plusp (length text))
                           (ui-event (list :compose handle (substitute #\Space #\Newline text))))
                         (set-text edit "")))))
          (jcall row "setBackgroundColor" "(I)V" (argb (ap-bar-colour)))
          (jcall row "setGravity" "(I)V" 16)
          (jcall edit "setHint" "(Ljava/lang/CharSequence;)V" placeholder)
          (jcall edit "setSingleLine" "(Z)V" t)
          (jcall edit "setImeOptions" "(I)V" 4)                                       ; IME_ACTION_SEND
          (jcall edit "setOnEditorActionListener" "(Landroid/widget/TextView$OnEditorActionListener;)V"
                 (listener "android.widget.TextView$OnEditorActionListener"
                           (lambda (m args) (declare (ignore m args)) (funcall send)) t))
          (text-size edit 16)
          (lin-add row edit :w 0 :weight 1 :margins '(12 4 4 4))
          (lin-add row (ap-button "Send" send) :w -2 :h (px 40))
          (lin-add (ap-screen-view s) row)
          (setf handle (new-handle (make-ctl :kind :field :view edit :data (list :send send)))
                (ap-screen-compose s) handle)
          handle))))

;;; ---- the status bar ------------------------------------------------------------------------------------------------

(defun ap-status (nav text progress cancel)
  "A line along NAV's bottom: TEXT, a progress bar when PROGRESS is given (0 to 1000; 1001 none), Cancel when
   CANCEL (a :statuscancel), else OK to put a result away.  \"\" hides it."
  (let ((st (or (ap-nav-status nav)
                (let* ((row (lin nil)) (tx (ap-label "" 14 :lines 2))
                       (bar (jnew "android.widget.ProgressBar" "(Landroid/content/Context;Landroid/util/AttributeSet;I)V"
                                  *ctx* nil (jget "android.R$attr" "progressBarStyleHorizontal" "I")))
                       (st (list row tx bar nil nil)))
                  (setf (fourth st) (ap-button "" (lambda ()
                                                    (if (fifth st)
                                                        (ui-event (list :statuscancel (ap-nav-handle nav)))
                                                        (ap-status nav "" 1001 0)))))
                  (jcall bar "setMax" "(I)V" 1000)
                  (jcall row "setBackgroundColor" "(I)V" (argb (ap-bar-colour)))
                  (jcall row "setGravity" "(I)V" 16)
                  (jcall row "setPadding" "(IIII)V" (px 12) (px 4) (px 4) (px 4))
                  (lin-add row tx :w 0 :weight 1)
                  (lin-add row bar :w (px 110) :margins '(8 0 8 0))
                  (lin-add row (fourth st) :w -2 :h (px 40))
                  (fill-add (ap-nav-frame nav) row 80 -2)                                  ; BOTTOM
                  (setf (ap-nav-status nav) st)))))
    (destructuring-bind (row tx bar b was) st
      (declare (ignore was))
      (let ((on (plusp (length text))))
        (setf (fifth st) (/= cancel 0))
        (when on
          (set-text tx text)
          (set-text b (if (/= cancel 0) "Cancel" "OK"))
          (when (<= progress 1000) (jcall bar "setProgress" "(I)V" progress))
          (jcall row "bringToFront" "()V"))
        (shown row on)
        (shown bar (and on (<= progress 1000)))
        (shown b (and on (or (/= cancel 0) (> progress 1000))))))))

(defun ap-status-raise (nav)
  (let ((st (ap-nav-status nav))) (when st (jcall (first st) "bringToFront" "()V"))))

;;; ---- the browser and its pane --------------------------------------------------------------------------------------
;;;
;;; ios-native.lisp's APP-BROWSER: one screen whose bar holds still while its pages -- tables -- take each other's
;;; place beneath it, the bar's title the page's path.  Back goes up a page (a :pop for its table), and from the first
;;; leaves (a :pop for the browser).  A file opens in a pane over the pages: its name, the view menu when there are
;;; views to choose (a :viewas), Close (a :previewed).  Text, a log and Markdown are shown as text; an image as a
;;; picture; :hex as a dump paged as the Windows panes page it (:hexmore near either end).

(defstruct ap-browser screen (pages '()) pane)   ; pages: (tab path) each, the top first

(defstruct ap-pane owner cover view name views body scroll text (preview nil) (views-items '()) (views-current 0)
  (hex-total 0) (hex-base 0) (hex-bytes nil) (hex-asked nil))

(defparameter +ap-hex-part+ 65536 "the most bytes of the local file read for a part")
(defparameter +ap-hex-window+ 262144 "the most bytes shown at once")
(defparameter +ap-hex-margin+ 60 "lines from an end at which the part beyond is asked for")

(defun ap-browser-of (h) (let ((s (ap-screen-of h))) (and s (ap-screen-browser s))))

(defun ap-browser-new ()
  (let* ((s (ap-screen-make "")) (b (make-ap-browser :screen s)))
    (setf (ap-screen-browser s) b
          (ap-browser-pane b) (ap-pane-new (ap-screen-handle s) (ap-screen-body s)))
    (ap-screen-handle s)))

(defun ap-browser-show-page (b)
  "B's top page shown, the others hidden, its path the bar's title."
  (let* ((s (ap-browser-screen b)) (pg (first (ap-browser-pages b))))
    (dolist (p (ap-browser-pages b)) (shown (ap-tab-root (first p)) (eq p pg)))
    (when pg (setf (ap-screen-title s) (ap-path-text (second pg))))
    (ap-relayout-bar s)
    (jcall (ap-pane-view (ap-browser-pane b)) "bringToFront" "()V")))

(defun ap-browser-push (h path)
  (let ((b (ap-browser-of h)))
    (if (null b)
        0
        (let ((tab (ap-tab-new (ap-browser-screen b))))
          (push (list tab path) (ap-browser-pages b))
          (ap-browser-show-page b)
          (ap-tab-handle tab)))))

(defun ap-browser-pop-page (b)
  "B's top page goes: (:pop table)."
  (let* ((s (ap-browser-screen b)) (pg (pop (ap-browser-pages b))) (tab (first pg)))
    (setf (ap-screen-tabs s) (remove tab (ap-screen-tabs s)))
    (ap-tab-drop tab)
    (ap-browser-show-page b)
    (ui-event (list :pop (ap-tab-handle tab)))))

(defun ap-browser-pop-to (h table)
  (let ((b (ap-browser-of h)))
    (when (and b (find table (ap-browser-pages b) :key (lambda (pg) (ap-tab-handle (first pg)))))
      (loop until (eql table (ap-tab-handle (first (first (ap-browser-pages b)))))
            do (ap-browser-pop-page b))))
  0)

(defun ap-browser-set-path (h table path)
  (let* ((b (ap-browser-of h))
         (pg (and b (find table (ap-browser-pages b) :key (lambda (pg) (ap-tab-handle (first pg)))))))
    (when pg
      (setf (second pg) path)
      (when (eq pg (first (ap-browser-pages b))) (ap-browser-show-page b))))
  0)

(defun ap-pane-new (owner parent &optional cover)
  "A pane in PARENT (a FrameLayout; COVER: the panel, over everything), hidden till it shows a file."
  (let* ((p (make-ap-pane :owner owner :cover cover))
         (view (lin t)) (head (lin nil))
         (name (ap-label "" 16 :lines 1))
         (views (ap-button (format nil "View ~c" (code-char #x25BE))
                           (lambda ()
                             (ap-popup (ap-pane-views p)
                                       (loop for (title) in (ap-pane-views-items p) for i from 0
                                             collect (list :title title :on (eql i (ap-pane-views-current p)) :id i))
                                       (lambda (it) (ui-event (list :viewas owner (getf it :id))))))))
         (close (ap-button "Close" (lambda () (ap-pane-closed p t))))
         (body (view-new "android.widget.FrameLayout")))
    (jcall view "setBackgroundColor" "(I)V" (argb (ap-paper)))
    (jcall view "setClickable" "(Z)V" t)
    (when cover (jcall view "setPadding" "(IIII)V" 0 (px *status-top*) 0 0) (ap-above view))
    (jcall head "setGravity" "(I)V" 16)
    (jcall head "setBackgroundColor" "(I)V" (argb (ap-bar-colour)))
    (lin-add head name :w 0 :weight 1 :margins '(12 0 4 0))
    (lin-add head views :w -2 :h (px 40))
    (lin-add head close :w -2 :h (px 40))
    (lin-add view head :h (px 44))
    (lin-add view body :h 0 :weight 1)
    (setf (ap-pane-view p) view (ap-pane-name p) name (ap-pane-views p) views (ap-pane-body p) body)
    (shown view nil)
    (fill-add parent view)
    p))

(defun ap-pane-sync (p)
  (shown (ap-pane-view p) (ap-pane-preview p))
  (shown (ap-pane-views p) (> (length (ap-pane-views-items p)) 1))
  (when (ap-pane-preview p) (jcall (ap-pane-view p) "bringToFront" "()V")))

(defun ap-pane-drop (p) (detach (ap-pane-view p)))

(defun ap-mono () (jget "android.graphics.Typeface" "MONOSPACE" "Landroid/graphics/Typeface;"))

(defun ap-pane-show-text (p text mono &optional wrap)
  "P's body: TEXT in a scroll view, MONO in a fixed-width face, across as well unless WRAP."
  (let ((sv (view-new "android.widget.ScrollView")) (tv (ap-label text (if mono 12 15))))
    (jcall tv "setTextIsSelectable" "(Z)V" t)
    (jcall tv "setPadding" "(IIII)V" (px 12) (px 8) (px 12) (px 8))
    (when mono (jcall tv "setTypeface" "(Landroid/graphics/Typeface;)V" (ap-mono)))
    (if (or wrap (not mono))
        (jcall sv "addView" "(Landroid/view/View;)V" tv)
        (let ((hs (view-new "android.widget.HorizontalScrollView")))
          (jcall hs "addView" "(Landroid/view/View;)V" tv)
          (jcall sv "addView" "(Landroid/view/View;)V" hs)))
    (fill-add (ap-pane-body p) sv)
    (setf (ap-pane-scroll p) sv (ap-pane-text p) tv)
    sv))

(defun ap-bitmap (path max-side)
  "PATH's picture decoded, at most about MAX-SIDE pixels on its long side (a power of two down), or NIL."
  (let ((o (jnew "android.graphics.BitmapFactory$Options" "()V")))
    (jset o "inJustDecodeBounds" "Z" t)
    (jcall "android.graphics.BitmapFactory" "decodeFile"
           "(Ljava/lang/String;Landroid/graphics/BitmapFactory$Options;)Landroid/graphics/Bitmap;" path o)
    (let ((side (max (jget o "outWidth" "I") (jget o "outHeight" "I"))) (k 1))
      (prog1 (when (plusp side)
               (loop while (> (floor side (* 2 k)) max-side) do (setf k (* 2 k)))
               (jset o "inJustDecodeBounds" "Z" nil)
               (jset o "inSampleSize" "I" k)
               (jcall "android.graphics.BitmapFactory" "decodeFile"
                      "(Ljava/lang/String;Landroid/graphics/BitmapFactory$Options;)Landroid/graphics/Bitmap;" path o))
        (jfree o)))))

(defun ap-pane-image (p path)
  (let ((bm (ap-bitmap path (max *screen-w* *screen-h*))))
    (if bm
        (let ((iv (view-new "android.widget.ImageView")))
          (jcall iv "setImageBitmap" "(Landroid/graphics/Bitmap;)V" bm)
          (jcall iv "setPadding" "(IIII)V" (px 12) (px 12) (px 12) (px 12))
          (fill-add (ap-pane-body p) iv)
          (jfree bm))
        (ap-pane-show-text p "This picture cannot be shown." nil t))))

(defun ap-pane-show-file (p path name kind)
  "P showing the file PATH as KIND: 1 text, 2 an image, 3 hex, 4 Markdown, 5 a log (its end), else by what it is."
  (jcall (ap-pane-body p) "removeAllViews" "()V")
  (setf (ap-pane-preview p) (list path name kind) (ap-pane-scroll p) nil (ap-pane-text p) nil)
  (set-text (ap-pane-name p) name)
  (case kind
    (1 (ap-pane-show-text p (or (ap-read path) "") t))
    (4 (ap-pane-show-text p (ap-md-plain (or (ap-read path) "")) nil t))
    (5 (let ((sv (ap-pane-show-text p (or (ap-read path :tail t) "") t)))
         (jcall sv "post" "(Ljava/lang/Runnable;)Z" (runnable (lambda () (jcall sv "fullScroll" "(I)Z" 130))))))   ; FOCUS_DOWN
    (2 (ap-pane-image p path))
    (3 (setf (ap-pane-hex-base p) 0 (ap-pane-hex-bytes p) (ap-octets path +ap-hex-part+) (ap-pane-hex-asked p) nil)
       (let ((sv (ap-pane-show-text p "" t)))
         (jcall sv "setOnScrollChangeListener" "(Landroid/view/View$OnScrollChangeListener;)V"
                (listener "android.view.View$OnScrollChangeListener" (lambda (m args) (declare (ignore m args)) (ap-hex-edges p))))
         (ap-hex-render p 0)))
    (t (cond ((ap-image-p name) (ap-pane-image p path))
             ((ap-text-p path) (ap-pane-show-text p (or (ap-read path) "") t))
             (t (let ((size (nth-value 1 (ap-octets path 0))))
                  (ap-pane-show-text p (format nil "~%~a~%~@[~:d bytes~]" name size) nil t))))))
  (ap-pane-sync p))

(defun ap-pane-closed (p event)
  "P's file put away; EVENT: a :previewed event.  Quick Look's pane goes altogether."
  (when (ap-pane-preview p)
    (setf (ap-pane-preview p) nil)
    (jcall (ap-pane-body p) "removeAllViews" "()V")
    (if (ap-pane-cover p)
        (progn (ap-pane-drop p) (remhash (ap-pane-owner p) *ctls*))
        (ap-pane-sync p))
    (when event (ui-event (list :previewed (ap-pane-owner p))))))

(defun ap-browser-preview (h path name kind)
  (let ((b (ap-browser-of h))) (when b (ap-pane-show-file (ap-browser-pane b) path name kind)))
  0)

(defun ap-browser-preview-views (h spec)
  (let ((b (ap-browser-of h)))
    (when b
      (let ((p (ap-browser-pane b)))
        (setf (ap-pane-views-items p) (butlast spec) (ap-pane-views-current p) (car (last spec)))
        (ap-pane-sync p))))
  0)

;;; the :hex window: as the Windows panes', in lines of the text view

(defun ap-line-h (p) (max 1 (jcall (ap-pane-text p) "getLineHeight" "()I")))

(defun ap-hex-first (p) (floor (jcall (ap-pane-scroll p) "getScrollY" "()I") (ap-line-h p)))

(defun ap-hex-render (p &optional top)
  "P's window of bytes as its dump; TOP a line put at the top, else the line that was."
  (let ((first (or top (ap-hex-first p))) (sv (ap-pane-scroll p)))
    (set-text (ap-pane-text p) (ap-hex-dump (ap-pane-hex-bytes p) (ap-pane-hex-base p)))
    (jcall sv "post" "(Ljava/lang/Runnable;)Z"
           (runnable (lambda () (jcall sv "scrollTo" "(II)V" 0 (* (max 0 first) (ap-line-h p))))))))

(defun ap-hex-edges (p)
  "Near either end of the window, the part beyond it asked for."
  (let ((lines (ceiling (length (ap-pane-hex-bytes p)) 16)))
    (unless (or (ap-pane-hex-asked p) (zerop lines) (null (ap-pane-scroll p)))
      (let* ((first (ap-hex-first p))
             (last (+ first (floor (jcall (ap-pane-scroll p) "getHeight" "()I") (ap-line-h p))))
             (end (+ (ap-pane-hex-base p) (length (ap-pane-hex-bytes p)))))
        (cond ((and (>= last (- lines +ap-hex-margin+)) (< end (ap-pane-hex-total p)))
               (setf (ap-pane-hex-asked p) t)
               (ui-event (list :hexmore (ap-pane-owner p) (list 1 end))))
              ((and (< first +ap-hex-margin+) (plusp (ap-pane-hex-base p)))
               (setf (ap-pane-hex-asked p) t)
               (ui-event (list :hexmore (ap-pane-owner p) (list 2 (ap-pane-hex-base p))))))))))

(defun ap-hex-received (p mode start target data)
  (let* ((base (ap-pane-hex-base p)) (bytes (ap-pane-hex-bytes p)) (end (+ base (length bytes)))
         (first (ap-hex-first p)))
    (case mode
      (0 (setf (ap-pane-hex-asked p) nil (ap-pane-hex-base p) start (ap-pane-hex-bytes p) data)
         (when (and (zerop (length data)) (< start (ap-pane-hex-total p))) (setf (ap-pane-hex-total p) start))
         (ap-hex-render p (max 0 (floor (- (min target (+ start (length data) -1)) start) 16))))
      (1 (when (= start end)
           (setf (ap-pane-hex-asked p) nil)
           (if (zerop (length data))
               (setf (ap-pane-hex-total p) start)
               (let ((all (ap-concat bytes data)) (drop 0))
                 (when (> (length all) +ap-hex-window+)
                   (setq drop (* +ap-hex-part+ (ceiling (- (length all) +ap-hex-window+) +ap-hex-part+)))
                   (setq all (subseq all drop)))
                 (setf (ap-pane-hex-bytes p) all (ap-pane-hex-base p) (+ base drop))
                 (ap-hex-render p (- first (floor drop 16)))))))
      (2 (when (= (+ start (length data)) base)
           (setf (ap-pane-hex-asked p) nil)
           (let ((all (ap-concat data bytes)))
             (when (> (length all) +ap-hex-window+)
               (setq all (subseq all 0 (* +ap-hex-part+ (floor +ap-hex-window+ +ap-hex-part+)))))
             (setf (ap-pane-hex-bytes p) all (ap-pane-hex-base p) start)
             (ap-hex-render p (+ first (floor (length data) 16))))))
      (3 (let ((from (max start base)) (to (min (+ start (length data)) end)))
           (when (< from to)
             (replace bytes data :start1 (- from base) :end1 (- to base) :start2 (- from start))
             (ap-hex-render p first)))))))

(defun ap-octets-at (path start limit)
  (or (ignore-errors
       (with-open-file (in path :element-type '(unsigned-byte 8))
         (let ((v (make-array (max 0 (min limit (- (file-length in) start))) :element-type '(unsigned-byte 8))))
           (file-position in start)
           (read-sequence v in)
           v)))
      (make-array 0 :element-type '(unsigned-byte 8))))

(defun ap-browser-hex-part (h mode start target)
  "The part of the local file the browser shows as :hex from START (as Native.swift's: the file is its own)."
  (let* ((b (ap-browser-of h)) (p (and b (ap-browser-pane b))))
    (when (and p (ap-pane-preview p) (eql 3 (third (ap-pane-preview p))) (ap-pane-text p))
      (ap-hex-received p mode start target (ap-octets-at (first (ap-pane-preview p)) start +ap-hex-part+))))
  0)

;;; ---- Quick Look ------------------------------------------------------------------------------------------------------

(defun ap-quick-look (path)
  "PATH over the app, as the browser's pane shows a file by what it is; Close is a :previewed event."
  (let* ((h (new-handle (make-ctl :kind :app-preview)))
         (p (ap-pane-new h *root* t))
         (slash (position #\/ path :from-end t)))
    (setf (ctl-data (ctl-of h)) p)
    (ap-pane-show-file p path (if slash (subseq path (1+ slash)) path) 0)
    h))

;;; ---- a Lightning invoice ---------------------------------------------------------------------------------------------

(defun ap-qr-bitmap (text side)
  "TEXT's QR code as a Bitmap about SIDE pixels square (four modules of quiet zone), whole pixels a module; or NIL."
  (let* ((qr (find-symbol "QR-MATRIX" "VESSEL-QR"))
         (m (and qr (plusp (length text)) (funcall qr text :ecc :m))))
    (when m
      (let* ((n (array-dimension m 0)) (s (+ n 8))
             (px (make-array (* s s) :element-type 'fixnum))
             (white (argb #xFFFFFF)) (black (argb 0)))
        (dotimes (y s)
          (dotimes (x s)
            (let ((my (- y 4)) (mx (- x 4)))
              (setf (aref px (+ (* y s) x)) (if (and (< -1 my n) (< -1 mx n) (= 1 (aref m my mx))) black white)))))
        (let* ((config (jget "android.graphics.Bitmap$Config" "ARGB_8888" "Landroid/graphics/Bitmap$Config;"))
               (small (jcall "android.graphics.Bitmap" "createBitmap"
                             "([IIILandroid/graphics/Bitmap$Config;)Landroid/graphics/Bitmap;" px s s config))
               (k (max 1 (floor side s)))
               (big (jcall "android.graphics.Bitmap" "createScaledBitmap"
                           "(Landroid/graphics/Bitmap;IIZ)Landroid/graphics/Bitmap;" small (* k s) (* k s) nil)))
          (jfree small config)
          big)))))

(defun clipboard-set (text)
  (let* ((cm (jcall +activity+ "getSystemService" "(Ljava/lang/String;)Ljava/lang/Object;" "clipboard"))
         (clip (jcall "android.content.ClipData" "newPlainText"
                      "(Ljava/lang/CharSequence;Ljava/lang/CharSequence;)Landroid/content/ClipData;" "text" text)))
    (jcall cm "setPrimaryClip" "(Landroid/content/ClipData;)V" clip)
    (jfree cm clip)
    0))

(defun ap-invoice (spec)
  (let* ((hd (new-handle (make-ctl :kind :app-invoice)))
         (bolt11 (or (getf spec :bolt11) ""))
         (cover (ap-cover))
         (status (ap-label "Waiting for payment..." 15 :colour (ink2) :gravity 17))
         (done (ap-button "Done" (lambda ()
                                   (detach cover)
                                   (remhash hd *ctls*)
                                   (ui-event (list :invoice hd)))))
         (title (ap-label (or (getf spec :title) "Invoice") 17 :gravity 17 :lines 1))
         (amount (ap-label (or (getf spec :amount) "") 28 :gravity 17))
         (qr (view-new "android.widget.ImageView"))
         (bm (ap-qr-bitmap (string-upcase bolt11) (px 260)))
         (text (ap-label bolt11 10 :colour (ink2) :lines 3))
         (buttons (lin nil)))
    (when bm (jcall qr "setImageBitmap" "(Landroid/graphics/Bitmap;)V" bm) (jfree bm))
    (jcall text "setTypeface" "(Landroid/graphics/Typeface;)V" (ap-mono))
    (jcall text "setTextIsSelectable" "(Z)V" t)
    (jcall buttons "setGravity" "(I)V" 17)
    (lin-add buttons (ap-button "Copy" (lambda () (clipboard-set bolt11) (set-text status "Copied"))) :w -2 :h (px 40))
    (lin-add buttons (ap-button "Open in Wallet"
                                (lambda ()
                                  (let* ((uri (jcall "android.net.Uri" "parse" "(Ljava/lang/String;)Landroid/net/Uri;"
                                                     (concatenate 'string "lightning:" bolt11)))
                                         (i (jnew "android.content.Intent" "(Ljava/lang/String;Landroid/net/Uri;)V"
                                                  "android.intent.action.VIEW" uri)))
                                    (start-intent i)
                                    (jfree uri i))))
             :w -2 :h (px 40))
    (lin-add cover (ap-bar-row (list (ap-label "" 1)) title (list done)) :h (px *ap-bar-h*))
    (lin-add cover amount :margins '(16 16 16 8))
    (lin-add cover qr :w (px 260) :h (px 260) :gravity 1)
    (lin-add cover text :margins '(24 8 24 8))
    (lin-add cover buttons)
    (lin-add cover status :margins '(16 12 16 0))
    (setf (ctl-data (ctl-of hd)) (list :status status :view cover))
    hd))

(defun ap-invoice-status (hd spec)
  (let ((c (gethash hd *ctls*)))
    (when (and c (eq (ctl-kind c) :app-invoice))
      (set-text (getf (ctl-data c) :status) (or (getf spec :text) ""))))
  0)

;;; ---- forms -----------------------------------------------------------------------------------------------------------

(defstruct ap-form title save (fields '()) (notes '()) handle view (controls '()) (buttons '()))

(defun ap-form-of (h) (let ((c (gethash h *ctls*))) (and c (eq (ctl-kind c) :app-form) (ctl-data c))))

(defun ap-form-new (title save)
  (let ((f (make-ap-form :title title :save save)))
    (setf (ap-form-handle f) (new-handle (make-ctl :kind :app-form :data f)))))

(defun ap-form-field (h spec)
  (let ((f (ap-form-of h)))
    (if f (progn (setf (ap-form-fields f) (append (ap-form-fields f) (list spec))) (1- (length (ap-form-fields f)))) 0)))

(defun ap-form-note (h text)
  (let ((f (ap-form-of h))) (when f (setf (ap-form-notes f) (append (ap-form-notes f) (list text))))) 0)

(defun ap-form-button (h title)
  (let ((f (ap-form-of h)))
    (if f
        (let ((hd (new-handle (make-ctl :kind :app-form-button))))
          (setf (ap-form-buttons f) (append (ap-form-buttons f) (list (cons title hd))))
          hd)
        0)))

(defun ap-form-control (spec)
  "SPEC's control: a switch (4), a pop-up of its choices (5), else a field -- a number's, a password's, a URL's."
  (case (getf spec :kind 0)
    (4 (let ((v (view-new "android.widget.Switch")))
         (jcall v "setChecked" "(Z)V" (equal (getf spec :value) "1"))
         v))
    (5 (let ((v (view-new "android.widget.Spinner"))
             (ad (string-adapter (getf spec :choices) "simple_spinner_dropdown_item")))
         (jcall v "setAdapter" "(Landroid/widget/SpinnerAdapter;)V" ad)
         (jcall v "setSelection" "(I)V" (or (ignore-errors (parse-integer (getf spec :value))) 0))
         (jfree ad)
         v))
    (t (let ((v (view-new "android.widget.EditText")))
         (set-text v (or (getf spec :value) ""))
         (jcall v "setHint" "(Ljava/lang/CharSequence;)V" (or (getf spec :placeholder) ""))
         (jcall v "setSingleLine" "(Z)V" t)
         (jcall v "setInputType" "(I)V" (case (getf spec :kind 0)
                                          (1 #x3002)                                  ; NUMBER | DECIMAL | SIGNED
                                          (2 #x81)                                    ; TEXT | PASSWORD
                                          (3 #x11)                                    ; TEXT | URI
                                          (t 1)))
         (text-size v 16)
         v))))

(defun ap-form-value (kind v)
  (case kind
    (4 (if (jcall v "isChecked" "()Z") "1" "0"))
    (5 (princ-to-string (jcall v "getSelectedItemPosition" "()I")))
    (t (or (jstring-of (jcall v "getText" "()Landroid/text/Editable;")) ""))))

(defun ap-form-show (h)
  "The form over everything: a bar (Cancel, its title, Save), a row per field, its buttons, its notes under them."
  (let ((f (ap-form-of h)))
    (when f
      (let* ((cover (ap-cover))
             (scroll (view-new "android.widget.ScrollView"))
             (col (lin t)))
        (setf (ap-form-view f) cover)
        (lin-add cover (ap-bar-row (list (ap-button "Cancel" (lambda () (ap-form-close f nil))))
                                   (ap-label (ap-form-title f) 17 :gravity 17 :lines 1)
                                   (list (ap-button (ap-form-save f) (lambda () (ap-form-close f t)))))
                 :h (px *ap-bar-h*))
        (jcall col "setPadding" "(IIII)V" (px 16) (px 12) (px 16) (px 12))
        (dolist (spec (ap-form-fields f))
          (let ((row (lin nil)) (control (ap-form-control spec)))
            (jcall row "setGravity" "(I)V" 16)
            (lin-add row (ap-label (or (getf spec :label) "") 16) :w (px 110))
            (lin-add row control :w 0 :weight 1)
            (lin-add col row :margins '(0 4 0 4))
            (setf (ap-form-controls f) (append (ap-form-controls f) (list (cons (getf spec :kind 0) control))))))
        (loop for (title . hd) in (ap-form-buttons f)
              do (let ((hd hd)) (lin-add col (ap-button title (lambda () (ui-event (list :tap hd)))) :w -2 :h (px 40))))
        (dolist (note (ap-form-notes f)) (lin-add col (ap-label note 13 :colour (ink2)) :margins '(0 12 0 0)))
        (jcall scroll "addView" "(Landroid/view/View;)V" col)
        (lin-add cover scroll :h 0 :weight 1))))
  0)

(defun ap-form-close (f saved)
  "(:form form (1 value ...)) for Save, (:form form (0)) for Cancel; the form's views go."
  (let ((values (when saved (mapcar (lambda (kc) (ap-form-value (car kc) (cdr kc))) (ap-form-controls f)))))
    (when (ap-form-view f) (detach (ap-form-view f)))
    (setf (ap-form-view f) nil (ap-form-controls f) '())
    (resign)
    (ui-event (list :form (ap-form-handle f) (if saved (cons 1 values) (list 0))))))

;;; ---- alerts with fields ----------------------------------------------------------------------------------------------
;;;
;;; An AlertDialog: its fields in a column, Android's three buttons (the cancel the negative one) or, for more, or a
;;; sheet, a list of them.  A choice is (:alert alert (index text ...)), the fields' texts as they are then.

(defun ap-alert-show (h)
  (destructuring-bind (title message actions sheet fields) (ctl-data (ctl-of h))
    (let* ((b (jnew "android.app.AlertDialog$Builder" "(Landroid/content/Context;)V" *ctx*))
           (edits (loop for (placeholder text secure) in fields
                        collect (let ((e (view-new "android.widget.EditText")))
                                  (jcall e "setHint" "(Ljava/lang/CharSequence;)V" placeholder)
                                  (set-text e text)
                                  (jcall e "setSingleLine" "(Z)V" t)
                                  (when secure (jcall e "setInputType" "(I)V" #x81))
                                  e)))
           (actions (or actions (list (cons "OK" 0)))))
      (flet ((answer (index)
               (ui-event (list :alert h (cons index (mapcar (lambda (e) (or (jstring-of (jcall e "getText" "()Landroid/text/Editable;")) ""))
                                                            edits)))))
             (chain (&rest call) (jfree (apply #'jcall b call))))
        (when (plusp (length title)) (chain "setTitle" "(Ljava/lang/CharSequence;)Landroid/app/AlertDialog$Builder;" title))
        (when edits
          (let ((col (lin t)))
            (jcall col "setPadding" "(IIII)V" (px 20) (px 4) (px 20) 0)
            (dolist (e edits) (lin-add col e))
            (chain "setView" "(Landroid/view/View;)Landroid/app/AlertDialog$Builder;" col)))
        (if (or (and sheet (null edits)) (> (length actions) 3))
            (progn
              (when (plusp (length message))
                (chain "setTitle" "(Ljava/lang/CharSequence;)Landroid/app/AlertDialog$Builder;"
                       (if (plusp (length title)) (format nil "~A~%~A" title message) message)))
              (chain "setItems" "([Ljava/lang/CharSequence;Landroid/content/DialogInterface$OnClickListener;)Landroid/app/AlertDialog$Builder;"
                     (coerce (mapcar #'car actions) 'vector)
                     (listener "android.content.DialogInterface$OnClickListener"
                               (lambda (m args) (declare (ignore m)) (answer (second args))))))
            (progn
              (when (plusp (length message))
                (chain "setMessage" "(Ljava/lang/CharSequence;)Landroid/app/AlertDialog$Builder;" message))
              ;; the cancel, if there is one, is the negative button; the others positive, then neutral
              (let ((others (remove-if (lambda (a) (eql (cdr a) 1)) actions)))
                (loop for a in actions for i from 0
                      do (let ((index i)
                               (setter (if (eql (cdr a) 1)
                                           "setNegativeButton"
                                           (case (position a others)
                                             (0 "setPositiveButton") (1 "setNeutralButton") (t "setNegativeButton")))))
                           (chain setter "(Ljava/lang/CharSequence;Landroid/content/DialogInterface$OnClickListener;)Landroid/app/AlertDialog$Builder;"
                                  (car a) (listener "android.content.DialogInterface$OnClickListener"
                                                    (lambda (m args) (declare (ignore m args)) (answer index)))))))))
        (chain "setCancelable" "(Z)Landroid/app/AlertDialog$Builder;" nil))
      (jfree *alert-dialog*)
      (setf *alert-dialog* (jcall b "show" "()Landroid/app/AlertDialog;"))
      (jfree b)
      1)))

;;; ---- files, pictures, the time zone ----------------------------------------------------------------------------------

(defun ap-file (path) (jnew "java.io.File" "(Ljava/lang/String;)V" path))

(defun ap-documents ()
  "The app's Documents: Documents in its files directory (so a Library beside it is an app's)."
  (let* ((dir (jcall +activity+ "getFilesDir" "()Ljava/io/File;"))
         (path (concatenate 'string (jcall dir "getAbsolutePath" "()Ljava/lang/String;") "/Documents"))
         (f (ap-file path)))
    (jcall f "mkdirs" "()Z")
    (jfree dir f)
    path))

;;; ---- answers from elsewhere: a file picked in another app, a name the system resolved ---------------------------------

(defun ap-ask (intent fn)
  "Ask another app with INTENT (an activity's result): FN gets its result code and its data (an Intent, or NIL) when
   the answer is in.  The app's own activity cannot take a result, so its Picker activity asks (app-dex.py)."
  (let ((id nil))
    (setf id (listener-id (lambda (method args)
                            (when (string= method "onActivityResult")
                              (remhash id *listeners*)
                              ;; the picker stays until FN is done: what it was granted (a document's read) goes with it
                              (unwind-protect (funcall fn (second args) (third args))
                                (when (fourth args) (jcall (fourth args) "finish" "()V")))))))
    (picker-start id "modus.intent" "Landroid/os/Parcelable;" intent)
    id))

(defun picker-start (id key type value)
  "Start the Picker activity with its listener ID and the extra KEY, VALUE (of JNI TYPE): what it is to ask for."
  (let ((pk (jnew "android.content.Intent" "()V"))
        (pkg (jcall +activity+ "getPackageName" "()Ljava/lang/String;")))
    (jfree (jcall pk "setClassName" "(Ljava/lang/String;Ljava/lang/String;)Landroid/content/Intent;"
                  pkg "org.modus_lisp.Picker")
           (jcall pk "putExtra" (format nil "(Ljava/lang/String;~A)Landroid/content/Intent;" type) key value)
           (jcall pk "putExtra" "(Ljava/lang/String;I)Landroid/content/Intent;" "modus.id" id))
    (jcall +activity+ "startActivity" "(Landroid/content/Intent;)V" pk)
    (jfree pk)))

(defun ap-free-name (name dir)
  "A path in DIR for a file NAME that is not there yet: NAME, else \"stem 2.ext\" and on."
  (let* ((dot (position #\. name :from-end t))
         (stem (if (and dot (plusp dot)) (subseq name 0 dot) name))
         (ext (if (and dot (plusp dot)) (subseq name dot) "")))
    (loop for k from 1
          for path = (format nil "~A/~A" dir (if (= k 1) name (format nil "~A ~D~A" stem k ext)))
          unless (probe-file path) return path)))

(defun ap-copy-picked (data)
  "The document DATA (an Intent's Uri) names, copied into the app's Inbox (its cache): the copy's path, or \"\"."
  (let* ((uri (jcall data "getData" "()Landroid/net/Uri;"))
         (cr (jcall +activity+ "getContentResolver" "()Landroid/content/ContentResolver;"))
         (name "picked")
         (cache (jcall +activity+ "getCacheDir" "()Ljava/io/File;"))
         (inbox (concatenate 'string (jcall cache "getAbsolutePath" "()Ljava/lang/String;") "/Inbox")))
    (jfree cache)
    (unwind-protect
         (handler-case
             (let ((c (jcall cr "query" "(Landroid/net/Uri;[Ljava/lang/String;Ljava/lang/String;[Ljava/lang/String;Ljava/lang/String;)Landroid/database/Cursor;"
                             uri (vector "_display_name") nil nil nil)))
               (when c
                 (when (jcall c "moveToFirst" "()Z")
                   (let ((n (jcall c "getString" "(I)Ljava/lang/String;" 0)))
                     (when (and (stringp n) (plusp (length n)))
                       (setf name (substitute #\_ #\/ n)))))
                 (jcall c "close" "()V")
                 (jfree c))
               (let ((d (ap-file inbox))) (jcall d "mkdirs" "()Z") (jfree d))
               (let* ((dest (ap-free-name name inbox))
                      (in (jcall cr "openInputStream" "(Landroid/net/Uri;)Ljava/io/InputStream;" uri))
                      (out (jnew "java.io.FileOutputStream" "(Ljava/lang/String;)V" dest)))
                 (unwind-protect (jcall "android.os.FileUtils" "copy" "(Ljava/io/InputStream;Ljava/io/OutputStream;)J" in out)
                   (jcall in "close" "()V") (jcall out "close" "()V")
                   (jfree in out))
                 dest))
           (error (e) (format t "~&app_pick_file: not copied: ~A~%" e) ""))
      (jfree uri cr))))

(defun ap-pick-file ()
  "The system's document picker for a file: its :picked event has the copy's path, or \"\" when none was picked."
  (let ((h (new-handle (make-ctl :kind :picker)))
        (open (jnew "android.content.Intent" "(Ljava/lang/String;)V" "android.intent.action.OPEN_DOCUMENT")))
    (jfree (jcall open "addCategory" "(Ljava/lang/String;)Landroid/content/Intent;" "android.intent.category.OPENABLE")
           (jcall open "setType" "(Ljava/lang/String;)Landroid/content/Intent;" "*/*"))
    (ap-ask open (lambda (result data)
                   (ui-event (list :picked h (if (and (eql result -1) data) (ap-copy-picked data) "")))))   ; RESULT_OK
    (jfree open)
    h))

(defun ap-first-address (list)
  "The first address of a java.util.List of InetAddress, dotted, or \"\"."
  (if (and list (plusp (jcall list "size" "()I")))
      (let* ((a (jcall list "get" "(I)Ljava/lang/Object;" 0))
             (text (jcall a "getHostAddress" "()Ljava/lang/String;")))
        (jfree a)
        (if (stringp text) text ""))
      ""))

(defun ap-resolve (name)
  "NAME's IPv4 address from the system's resolver (DnsResolver: the VPN's DNS, private DNS), asked without waiting;
   the answer is a :resolved event with the handle returned: the dotted address, or \"\"."
  (let* ((h (new-handle (make-ctl :kind :resolve)))
         (cb (listener "android.net.DnsResolver$Callback"
                       (lambda (method args)
                         (cond ((string= method "onAnswer") (ui-event (list :resolved h (ap-first-address (first args)))))
                               ((string= method "onError") (ui-event (list :resolved h "")))))))
         (resolver (jcall "android.net.DnsResolver" "getInstance" "()Landroid/net/DnsResolver;"))
         (executor (jcall +activity+ "getMainExecutor" "()Ljava/util/concurrent/Executor;")))
    (handler-case
        (jcall resolver "query" "(Landroid/net/Network;Ljava/lang/String;IILjava/util/concurrent/Executor;Landroid/os/CancellationSignal;Landroid/net/DnsResolver$Callback;)V"
               nil name 1 0 executor nil cb)                       ; TYPE_A, no flags
      (error (e) (format t "~&app_resolve: ~A~%" e) (ui-event (list :resolved h ""))))
    (jfree resolver executor cb)
    h))

(defun ap-utc-offset ()
  "Seconds east of UTC now."
  (let ((tz (jcall "java.util.TimeZone" "getDefault" "()Ljava/util/TimeZone;")))
    (prog1 (floor (jcall tz "getOffset" "(J)I" (jcall "java.lang.System" "currentTimeMillis" "()J")) 1000)
      (jfree tz))))

(defun ap-file-stamp (path)
  "PATH's (values size seconds-since-1970), or NIL."
  (let ((f (ap-file path)))
    (prog1 (when (jcall f "isFile" "()Z")
             (values (jcall f "length" "()J") (max 1 (floor (jcall f "lastModified" "()J") 1000))))
      (jfree f))))

(defun ap-set-mtime (path seconds)
  (let ((f (ap-file path)))
    (prog1 (if (jcall f "setLastModified" "(J)Z" (* seconds 1000)) 1 0) (jfree f))))

(defun ap-scaled (path max-side)
  "PATH's picture fit in MAX-SIDE pixels (never up): a Bitmap, or NIL."
  (let ((bm (ap-bitmap path max-side)))
    (when bm
      (let* ((w0 (jcall bm "getWidth" "()I")) (h0 (jcall bm "getHeight" "()I"))
             (k (min 1 (/ max-side (max 1 w0 h0)))))
        (if (= k 1)
            bm
            (prog1 (jcall "android.graphics.Bitmap" "createScaledBitmap" "(Landroid/graphics/Bitmap;IIZ)Landroid/graphics/Bitmap;"
                          bm (max 1 (round (* w0 k))) (max 1 (round (* h0 k))) t)
              (jfree bm)))))))

(defun ap-thumbnail (path max-side buf cap bg)
  "PATH's picture fit in MAX-SIDE over BG (#xRRGGBB), into BUF as B G R x bytes: (w << 16) | h, or 0."
  (let ((bm (ap-scaled path max-side)) (arr (token-array buf)))
    (if (null bm)
        0
        (let* ((w (jcall bm "getWidth" "()I")) (h (jcall bm "getHeight" "()I")) (n (* 4 w h)))
          (prog1
              (if (or (> n cap) (null arr))
                  0
                  (let* ((bb (jcall "java.nio.ByteBuffer" "allocate" "(I)Ljava/nio/ByteBuffer;" n))
                         (rgba (progn (jcall bm "copyPixelsToBuffer" "(Ljava/nio/Buffer;)V" bb)
                                      (jcall bb "array" "()[B")))
                         (br (ldb (byte 8 16) bg)) (bgg (ldb (byte 8 8) bg)) (bb* (ldb (byte 8 0) bg)))
                    (jfree bb)
                    ;; premultiplied R G B A over the background, as B G R x
                    (dotimes (i (* w h))
                      (let* ((j (* 4 i)) (rest (- 255 (aref rgba (+ j 3)))))
                        (setf (aref arr j) (min 255 (+ (aref rgba (+ j 2)) (round (* bb* rest) 255)))
                              (aref arr (+ j 1)) (min 255 (+ (aref rgba (+ j 1)) (round (* bgg rest) 255)))
                              (aref arr (+ j 2)) (min 255 (+ (aref rgba j) (round (* br rest) 255)))
                              (aref arr (+ j 3)) 255)))
                    (logior (ash w 16) h)))
            (jfree bm))))))

(defun ap-image-jpeg (path max-side out quality)
  "PATH's picture fit in MAX-SIDE, written to OUT as a JPEG: the bytes written, or 0."
  (let ((bm (ap-scaled path max-side)))
    (if (null bm)
        0
        (let ((os (jnew "java.io.FileOutputStream" "(Ljava/lang/String;)V" out)))
          (jcall bm "compress" "(Landroid/graphics/Bitmap$CompressFormat;ILjava/io/OutputStream;)Z"
                 (jget "android.graphics.Bitmap$CompressFormat" "JPEG" "Landroid/graphics/Bitmap$CompressFormat;")
                 (max 1 (min 100 quality)) os)
          (jcall os "close" "()V")
          (jfree os bm)
          (or (ap-file-stamp out) 0)))))

(defun ap-share-file (path)
  "PATH shared as its text (another app cannot open the app's own files): a :share; 0 when it is not text."
  (if (and (ap-file-stamp path) (ap-text-p path))
      (share-present (or (ap-read path) ""))
      0))

;;; ---- Android's Back ---------------------------------------------------------------------------------------------------

(defun ap-back-key ()
  "Back on the phone: the top pane, form or page, as the bar's Back would.  True when it was the app's."
  (let ((nav (first *ap-navs*)))
    (when (and nav (ap-top nav)
               (let ((s (ap-top nav)))
                 (or (rest (ap-nav-screens nav)) (rest (ap-pages s))
                     (and (ap-screen-browser s) (ap-pane-preview (ap-browser-pane (ap-screen-browser s)))))))
      (ap-back nav)
      t)))

(pushnew 'ap-back-key *back-hooks*)

;;; ---- the calls -----------------------------------------------------------------------------------------------------

(defswift "app_nav_present" (a n) (ap-nav-present (utf8-text a n)))
(defswift "app_nav_new" (a n quiet) (declare (ignore quiet)) (ap-nav-present (utf8-text a n)))
(defswift "app_nav_root" (nav) (let ((v (ap-nav-of nav))) (if v (ap-nav-root v) 0)))
(defswift "app_nav_dismiss" (nav) (ap-nav-dismiss nav))
(defswift "app_push" (nav a n) (let ((v (ap-nav-of nav))) (if v (ap-screen-new v (utf8-text a n)) 0)))
(defswift "app_screen" (a n) (ap-screen-handle (ap-screen-make (utf8-text a n))))
(defswift "app_show" (nav screen)
  (let ((v (ap-nav-of nav)) (s (ap-screen-of screen)))
    (when (and v s (null (ap-screen-nav s))) (ap-screen-show v s))
    0))
(defswift "app_pop" (nav) (let ((v (ap-nav-of nav))) (when v (ap-pop v)) 0))
(defswift "app_set_title" (h a n) (ap-set-title h (utf8-text a n)))
(defswift "app_path_title" (h a n) (ap-set-title h (ap-path-text (term-arg a n))))
(defswift "app_bar_button" (h a n right) (ap-bar-button h (utf8-text a n) (eql right 1)))
(defswift "app_bar_menu" (h a n) (ap-bar-menu h (term-arg a n)))
(defswift "app_bar_menu_set" (h a n) (ap-bar-menu-set h (term-arg a n)))
(defswift "app_bar_button_enable" (h on) (ap-bar-button-enable h on))
(defswift "app_table" (h plain) (declare (ignore plain)) (ap-table h))
(defswift "app_table_set" (table a n)
  (with-ap-tab (tab table)
    (let ((rows (term-arg a n))) (setf (ap-tab-rows tab) (if (listp rows) rows '()) (ap-tab-loading tab) nil))
    (ap-tab-fill tab)))
(defswift "app_table_append" (table a n)
  (with-ap-tab (tab table)
    (let ((rows (term-arg a n))) (setf (ap-tab-rows tab) (append (ap-tab-rows tab) (if (listp rows) rows '()))))
    (ap-tab-fill tab)))
(defswift "app_table_empty" (table a n)
  (with-ap-tab (tab table) (setf (ap-tab-empty-spec tab) (term-arg a n)) (ap-tab-sync tab)))
(defswift "app_table_info" (table a n)
  (with-ap-tab (tab table)
    (let ((text (ap-symbols-plain (utf8-text a n))))
      (setf (ap-tab-info-text tab) text)
      (set-text (ap-tab-info tab) text))
    (ap-tab-sync tab)))
(defswift "app_table_options" (table a n)
  (with-ap-tab (tab table)
    (let ((items (term-arg a n))) (setf (ap-tab-options-items tab) (if (listp items) items '())))
    (ap-tab-sync tab)))
(defswift "app_table_menu" (table a n)
  (with-ap-tab (tab table) (let ((items (term-arg a n))) (setf (ap-tab-menu tab) (if (listp items) items '())))))
(defswift "app_table_order" (table a n)
  (with-ap-tab (tab table) (let ((spec (term-arg a n))) (setf (ap-tab-order tab) (if (listp spec) spec '()))) (ap-tab-fill tab)))
(defswift "app_table_readme" (table a n)
  (with-ap-tab (tab table) (setf (ap-tab-readme tab) (term-arg a n)) (ap-tab-fill tab)))
(defswift "app_table_loading" (table on)
  (with-ap-tab (tab table) (setf (ap-tab-loading tab) (/= on 0)) (ap-tab-fill tab)))
(defswift "app_table_placeholder" (table a n)
  (with-ap-tab (tab table)
    (let ((spec (term-arg a n))) (setf (ap-tab-placeholder tab) (and (listp spec) spec)))
    (ap-tab-sync tab)))
(defswift "app_table_actions" (table a n)
  (with-ap-tab (tab table)
    (let ((actions (term-arg a n)))
      (setf (ap-tab-actions tab) (mapcar (lambda (it) (or (getf it :title) "")) (if (listp actions) actions '()))))))
(defswift "app_table_refresh" (table) (with-ap-tab (tab table) (setf (ap-tab-refresh tab) t)))
(defswift "app_table_refresh_end" (table) (declare (ignore table)) 0)
(defswift "app_table_scroll_end" (table animated)
  (declare (ignore animated))
  (with-ap-tab (tab table)
    (let ((n (jcall (ap-tab-list tab) "getCount" "()I")))
      (when (plusp n) (jcall (ap-tab-list tab) "setSelection" "(I)V" (1- n))))))
(defswift "app_status" (nav a n progress cancel)
  (let ((v (ap-nav-of nav))) (when v (ap-status v (utf8-text a n) progress cancel)) 0))
(defswift "app_preview" (a n) (ap-quick-look (utf8-text a n)))
(defswift "app_invoice" (zero a n) (declare (ignore zero)) (ap-invoice (term-arg a n)))
(defswift "app_invoice_status" (h a n) (ap-invoice-status h (term-arg a n)))
(defswift "app_browser" () (ap-browser-new))
(defswift "app_browser_push" (h a n plain) (declare (ignore plain)) (ap-browser-push h (term-arg a n)))
(defswift "app_browser_pop_to" (h table) (ap-browser-pop-to h table))
(defswift "app_browser_set_path" (h table a n) (ap-browser-set-path h table (term-arg a n)))
(defswift "app_browser_subtitle" (h a n) (ap-subtitle h (utf8-text a n)))
(defswift "app_browser_preview" (h pa pn na nn kind) (ap-browser-preview h (utf8-text pa pn) (utf8-text na nn) kind))
(defswift "app_browser_preview_close" (h)
  (let ((b (ap-browser-of h))) (when b (ap-pane-closed (ap-browser-pane b) nil)) 0))
(defswift "app_browser_preview_views" (h a n) (ap-browser-preview-views h (term-arg a n)))
(defswift "app_browser_hex_total" (h size)
  (let ((b (ap-browser-of h))) (when b (setf (ap-pane-hex-total (ap-browser-pane b)) size)) 0))
(defswift "app_browser_hex_part" (h mode start target) (ap-browser-hex-part h mode start target))
(defswift "app_compose" (h a n) (ap-compose h (utf8-text a n)))
(defswift "app_form" (ta tn sa sn) (ap-form-new (utf8-text ta tn) (utf8-text sa sn)))
(defswift "app_form_field" (f a n) (ap-form-field f (term-arg a n)))
(defswift "app_form_note" (f a n) (ap-form-note f (utf8-text a n)))
(defswift "app_form_show" (f) (ap-form-show f))
(defswift "app_form_button" (f a n) (ap-form-button f (utf8-text a n)))
(defswift "app_alert" (ta tn ma mn sheet)
  (new-handle (make-ctl :kind :app-alert :data (list (utf8-text ta tn) (utf8-text ma mn) '() (not (eql sheet 0)) '()))))
(defswift "app_alert_action" (h a n style)
  (let ((d (ctl-data (ctl-of h))))
    (setf (third d) (append (third d) (list (cons (utf8-text a n) style))))
    (1- (length (third d)))))
(defswift "app_alert_field" (h pa pn ta tn secure)
  (let ((d (ctl-data (ctl-of h))))
    (setf (fifth d) (append (fifth d) (list (list (utf8-text pa pn) (utf8-text ta tn) (not (eql secure 0))))))
    1))
(defswift "app_alert_show" (h) (ap-alert-show h))
(defswift "app_documents" (buf cap) (answer-text (ap-documents) buf cap))
(defswift "app_utc_offset" () (+ 86400 (ap-utc-offset)))
(defswift "app_pick_file" () (ap-pick-file))
(defswift "app_resolve" (a n) (ap-resolve (utf8-text a n)))
(defswift "app_copy" (a n) (clipboard-set (utf8-text a n)))
(defswift "app_file_stamp" (a n) (or (nth-value 1 (ap-file-stamp (utf8-text a n))) 0))
(defswift "app_file_size" (a n) (or (ap-file-stamp (utf8-text a n)) 0))
(defswift "app_set_mtime" (a n seconds) (ap-set-mtime (utf8-text a n) seconds))
(defswift "app_thumbnail" (a n max-side buf cap bg) (ap-thumbnail (utf8-text a n) max-side buf cap bg))
(defswift "app_image_jpeg" (a n max-side oa on quality) (ap-image-jpeg (utf8-text a n) max-side (utf8-text oa on) quality))
(defswift "app_share_file" (a n) (ap-share-file (utf8-text a n)))
(defswift "app_theme" (theme) (declare (ignore theme)) 0)
(defswift "app_orientation" (which)
  ;; iOS's 0 portrait, 1 landscape: ActivityInfo's SCREEN_ORIENTATION_PORTRAIT 1, _LANDSCAPE 0 (the manifest takes
  ;; the turn itself: configChanges)
  (jcall +activity+ "setRequestedOrientation" "(I)V" (if (eql which 1) 0 1))
  0)
