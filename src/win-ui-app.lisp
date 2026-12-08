;;;; win-ui-app.lisp -- the native app layer (ios-native.lisp's kiln-native, Native.swift's app_* calls) on Windows: a
;;;; navigation stack with its bar, screens, tables, a compose bar, forms, a file browser with its pane, the status
;;;; bar, Quick Look, an invoice.  What an ordinary phone app is built of (chirp's chat, kiln's file browser), on top
;;;; of win-host.lisp and the widget files (the list is win-ui-choices' ListView, the menus its popup).  Loaded by
;;;; (vessel-windows:load-widgets).  Where XAML islands can be had, win-ui-xaml-app.lisp takes these calls over; this
;;;; is the fallback (VESSEL_WIN_UI=win32, or a Windows without them).
;;;;
;;;; THE LAYOUT.  A navigation (app_nav_present) fills the window: a bar along the top -- the back button when a
;;;; screen is pushed, the screen's bar buttons left and right, its title between -- and the screens under it, one
;;;; shown at a time.  Every view is a child of the main window, placed absolutely; a screen is the views it made, and
;;;; pushing hides the one under it.  A table fills its screen (less the compose bar, if it has one).
;;;;
;;;; Events, as Native.swift sends them: a bar button's :tap; a bar menu's (:menu button id); a table row's
;;;; (:select table index); its row actions' (:rowaction table (action row)); the compose bar's (:compose compose
;;;; text); a form's (:form form (1 value ...)) on Save, (:form form (0)) on Cancel; back is (:pop screen), or in a
;;;; browser (:pop table) for its page.  The rest as win-ui-xaml-app.lisp's.
;;;;
;;;; Approximated: no slide animations; a table row shows "title -- subtitle" on one line, a section's name a line
;;;; of its own; a pull to refresh is Refresh in the right-click menu; the compose bar has no
;;;; placeholder (a multi-line edit, so Enter sends, takes none); SF Symbols in bar buttons are a few glyphs or the
;;;; name.

(in-package #:vessel-windows)

(defvar *ap-get-window-rect* (modus-int::w32-proc "user32.dll" "GetWindowRect"))
(defvar *ap-get-time-zone* (modus-int::w32-proc "kernel32.dll" "GetTimeZoneInformation"))
(defvar *ap-enable-window* (modus-int::w32-proc "user32.dll" "EnableWindow"))

(defparameter *ap-background* #x16181c)
(defparameter *ap-bar-colour* #x1f2a38)
(defparameter *ap-bar-h* 48)
(defparameter *ap-compose-h* 48)

(defstruct ap-nav bg bar title back (screens '()) root handle status)
(defstruct ap-screen nav handle (title "") (subtitle "") (views '()) (left '()) (right '()) (tabs '()) compose browser)

(defun ap-points (pixels) (round (* pixels 96) *dpi*))
(defun ap-size () (multiple-value-bind (w h) (hwnd-size *hwnd*) (values (ap-points w) (ap-points h))))

(defun ap-view (class text style x y w h)
  "A child of the main window at X Y W H points, above what is there."
  (let ((hw (child class text style x y w h)))
    (raise hw)
    hw))

(defun ap-show (hwnds on) (dolist (hw hwnds) (when hw (u *show-window* hw (if on 5 0)))))

(defun ap-place (hw x y w h)
  "HW moved to X Y, W by H points (SWP_NOZORDER | SWP_NOACTIVATE)."
  (when hw (c *set-window-pos* hw 0 (px x) (px y) (px (max 0 w)) (px (max 0 h)) #x14)))

(defvar *ap-texts* (make-hash-table) "A view's text as last set by AP-TEXT.")

(defun ap-text (hw text)
  "HW's text TEXT (WM_SETTEXT, from memory of its own: a hex dump is far longer than the call frame's), unless it
   has it already."
  (unless (equal text (gethash hw *ap-texts*))
    (setf (gethash hw *ap-texts*) text)
    (let* ((size (* 4 (+ 2 (length text)))) (buf (modus-int::w32-alloc size)))
      (wide-at buf text)
      (u *send-message* hw #x0C 0 buf)
      (modus-int::w32-free buf size))))

(defun ap-crlf (text)
  "TEXT with its lines ended as an edit control shows them: CR LF."
  (with-output-to-string (o)
    (loop for ch across text
          do (cond ((char= ch #\Return))
                   ((char= ch #\Newline) (write-char #\Return o) (write-char #\Newline o))
                   (t (write-char ch o))))))

(defun ap-drop (hwnd)
  (when hwnd
    (let ((h (gethash hwnd *by-hwnd*)))
      (when h (remhash h *ctls*) (remhash h *on-remove*))
      (remhash hwnd *by-hwnd*)
      (remhash hwnd *ap-texts*)
      (u *destroy-window* hwnd))))

(defun ap-drop-panel (p)
  "The panel P (a ui_panel_new handle) gone."
  (when p (ap-drop (ctl-hwnd (ctl-of p))) (remhash p *ctls*)))

(defun ap-glyph (name)
  "An SF Symbol's name as a bar button's text: a glyph for the common ones, else the name."
  (cond ((string= name "xmark") (string (code-char #x2715)))
        ((string= name "ellipsis") (string (code-char #x22EF)))
        ((string= name "plus") "+")
        ((string= name "chevron.left") (string (code-char #x2039)))
        ((search "gear" name) (string (code-char #x2699)))
        (t name)))

(defun ap-item-titles (items)
  "A menu's ITEMS (plists :title :on) as a popup's titles: a check before those that are on."
  (mapcar (lambda (it) (format nil "~:[~;~c ~]~a" (getf it :on) (code-char #x2713) (or (getf it :title) ""))) items))

(defun ap-popup-at (hw items then)
  "ITEMS as a popup under the view HW; THEN gets the item chosen."
  (let ((r (area 6)))
    (c *ap-get-window-rect* hw r)
    (choice-popup (ap-item-titles items) (s32 (peek32 r)) (s32 (peek32 (+ r 12)))
                  (lambda (index) (when index (funcall then (nth index items)))))))

;;; ---- the navigation ------------------------------------------------------------------------------------------------

(defun ap-top (nav) (first (ap-nav-screens nav)))

(defun ap-shown-p (s) (let ((nav (ap-screen-nav s))) (and nav (eq s (ap-top nav)))))

(defun ap-pages (s) (let ((b (ap-screen-browser s))) (and b (ap-browser-pages b))))

(defun ap-relayout-bar (nav)
  "The top screen's title (and subtitle), and its bar buttons, on the bar; back when there is a screen under it or a
   page under a browser's."
  (let ((s (ap-top nav)))
    (when s
      (let ((title (if (plusp (length (ap-screen-subtitle s)))
                       (format nil "~a  ~c  ~a" (ap-screen-title s) (code-char #x00B7) (ap-screen-subtitle s))
                       (ap-screen-title s))))
        (ap-text (ap-nav-title nav) title))
      (u *show-window* (ap-nav-back nav) (if (or (rest (ap-nav-screens nav)) (rest (ap-pages s))) 5 0)))))

(defun ap-screen-make (title)
  "A screen not shown yet, of no navigation yet: its handle is given one by AP-SCREEN-SHOW."
  (let ((s (make-ap-screen :title title)))
    (setf (ap-screen-handle s) (new-handle (make-ctl :kind :app-screen :data s)))
    s))

(defun ap-screen-show (nav s)
  "S on NAV, shown, the one under it hidden: S's handle."
  (let ((under (ap-top nav)))
    (setf (ap-screen-nav s) nav)
    (push s (ap-nav-screens nav))
    (when under (ap-sync under))
    (ap-sync s)
    (ap-relayout-bar nav)
    (ap-screen-handle s)))

(defun ap-screen-new (nav title) (ap-screen-show nav (ap-screen-make title)))

(defun ap-sync (s)
  "Each of S's views shown or hidden, and placed, as S is now: all hidden unless it is its navigation's top screen;
   a browser's tables but the top page's hidden; its pane while it shows a file."
  (let ((on (ap-shown-p s)) (b (ap-screen-browser s)))
    (ap-show (append (ap-screen-left s) (ap-screen-right s) (ap-screen-views s)) on)
    (dolist (tab (ap-screen-tabs s))
      (ap-tab-sync tab (and on (or (null b) (eq tab (first (first (ap-browser-pages b))))))))
    (when b (ap-pane-sync (ap-browser-pane b) on))))

(defun ap-screen-drop (s)
  "S's views gone, its tables, its pane, its handle."
  (dolist (hw (append (ap-screen-views s) (ap-screen-left s) (ap-screen-right s))) (ap-drop hw))
  (dolist (tab (ap-screen-tabs s)) (ap-tab-drop tab))
  (let ((b (ap-screen-browser s))) (when b (ap-pane-drop (ap-browser-pane b))))
  (remhash (ap-screen-handle s) *ctls*))

(defun ap-reveal (s)
  "S shown again from under one that went: no row of its tables selected, so the row tapped before is a choice
   again."
  (dolist (tab (ap-screen-tabs s)) (list-select-none (ap-tab-handle tab))))

(defun ap-pop (nav)
  "The top screen goes, and the one under it shows again: (:pop screen)."
  (let ((s (pop (ap-nav-screens nav))))
    (when s
      (ap-screen-drop s)
      (let ((under (ap-top nav))) (when under (ap-sync under) (ap-reveal under)))
      (ap-relayout-bar nav)
      (ui-event (list :pop (ap-screen-handle s))))))

(defun ap-back (nav)
  "Back: a browser's page goes while there is one under it, else the screen."
  (let ((s (ap-top nav)))
    (if (and s (rest (ap-pages s))) (ap-browser-pop-page (ap-screen-browser s)) (ap-pop nav))))

(defun ap-nav-present (title)
  (multiple-value-bind (w h) (ap-size)
    (let* ((bg (funcall (gethash "ui_panel_new" *swift*) 0 0 w h *ap-background*))
           (bar (funcall (gethash "ui_panel_new" *swift*) 0 0 w *ap-bar-h* *ap-bar-colour*))
           (title-hw (ap-view "STATIC" "" #x4281 80 0 (- w 160) *ap-bar-h*))  ; SS_CENTER|NOPREFIX|CENTERIMAGE|ENDELLIPSIS
           (back (ap-view "BUTTON" (format nil "~A Back" (code-char #x2039)) 0 8 8 72 32))
           (nav (make-ap-nav :bg bg :bar bar :title title-hw :back back)))
      (u *show-window* back 0)
      ;; no window of its own: registering one raises it, and the background would cover the bar
      (setf (ap-nav-handle nav) (new-handle (make-ctl :kind :app-nav :data nav)))
      (setf (gethash back *ap-backs*) nav)
      (setf (ap-nav-root nav) (ap-screen-new nav title))
      (ap-nav-handle nav))))

(defvar *ap-backs* (make-hash-table) "A navigation's back button -> the navigation.")

(defun ap-nav-of (h) (let ((ctl (gethash h *ctls*))) (and ctl (eq (ctl-kind ctl) :app-nav) (ctl-data ctl))))
(defun ap-screen-of (h) (let ((ctl (gethash h *ctls*))) (and ctl (eq (ctl-kind ctl) :app-screen) (ctl-data ctl))))

(defun ap-nav-dismiss (h)
  (let ((nav (ap-nav-of h)))
    (when nav
      (loop while (ap-nav-screens nav) do (ap-screen-drop (pop (ap-nav-screens nav))))
      (let ((st (ap-nav-status nav)))
        (when st
          (remhash (fourth st) *ap-status-buttons*)
          (ap-drop-panel (first st))
          (dolist (hw (list (second st) (third st) (fourth st))) (ap-drop hw))))
      (remhash (ap-nav-back nav) *ap-backs*)
      (dolist (hw (list (ap-nav-back nav) (ap-nav-title nav))) (ap-drop hw))
      (ap-drop-panel (ap-nav-bar nav)) (ap-drop-panel (ap-nav-bg nav))
      (remhash h *ctls*)))
  0)

(defun ap-set-title (h title)
  (let ((s (ap-screen-of h)))
    (when s
      (setf (ap-screen-title s) title)
      (when (ap-shown-p s) (ap-relayout-bar (ap-screen-nav s)))))
  0)

;;; ---- bar buttons and bar menus ----------------------------------------------------------------------------------------

(defvar *ap-menus* (make-hash-table) "A bar menu's button hwnd -> (handle items).")

(defun ap-bar-slot (s right)
  "Where SCREEN's next bar button goes: (x y), from the left after back, or from the right edge.  A screen not shown
   yet will be shown over another: back is there."
  (multiple-value-bind (w h) (ap-size)
    (declare (ignore h))
    (let ((k (length (if right (ap-screen-right s) (ap-screen-left s))))
          (nav (ap-screen-nav s)))
      (if right
          (list (- w 8 (* 48 (1+ k))) 8)
          (list (+ (if (or (null nav) (rest (ap-nav-screens nav))) 88 8) (* 48 k)) 8)))))

(defun ap-bar-button (h text right)
  (let ((s (ap-screen-of h)))
    (if (null s)
        0
        (destructuring-bind (x y) (ap-bar-slot s right)
          (let ((hw (ap-view "BUTTON" (ap-glyph text) 0 x y 40 32)))
            (if right (push hw (ap-screen-right s)) (push hw (ap-screen-left s)))
            (unless (ap-shown-p s) (u *show-window* hw 0))
            (new-handle (make-ctl :kind :button :hwnd hw)))))))

(defun ap-bar-menu (h spec)
  (let* ((s (ap-screen-of h))
         (b (and s (ap-bar-button h (or (getf spec :symbol) "ellipsis") (getf spec :right)))))
    (when (and b (plusp b))
      (setf (gethash (ctl-hwnd (ctl-of b)) *ap-menus*) (list b (getf spec :items))))
    (or b 0)))

(defun ap-bar-menu-set (b items)
  (let* ((ctl (gethash b *ctls*)) (hw (and ctl (ctl-hwnd ctl))))
    (when (and hw (gethash hw *ap-menus*))
      (setf (gethash hw *ap-menus*) (list b (if (listp items) items '())))))
  0)

(defun ap-bar-button-enable (b on)
  (let ((ctl (gethash b *ctls*)))
    (when (and ctl (ctl-hwnd ctl)) (u *ap-enable-window* (ctl-hwnd ctl) (if (eql on 0) 0 1))))
  0)

(defun ap-menu-click (hw)
  "A bar menu's button: its items as a popup under it; the one chosen is (:menu button id)."
  (destructuring-bind (b items) (gethash hw *ap-menus*)
    (ap-popup-at hw items (lambda (it) (ui-event (list :menu b (getf it :id)))))))

;;; ---- tables --------------------------------------------------------------------------------------------------------
;;;
;;; A table is a list (win-ui-choices' ListView) and what goes with it: over it, its info line, a filter and its
;;; options button (once it has info or options); in its place while no row shows, the empty view -- the
;;; placeholder's text and button, the empty message, "Loading".  Its rows are kept here: shown filtered and ordered
;;; (XA-ROWS-SHOWN, the XAML table's), a section's name before its rows, while more are coming the count so far,
;;; then the README's lines; the list's map gives each line shown the app's index for its row.

(defstruct ap-tab handle screen info filter options empty empty-button
  (rows '()) order (filter-text "") (info-text "") (options-items '()) (menu '()) readme loading placeholder
  empty-spec)

(defvar *ap-tabs* (make-hash-table) "A table's handle -> its AP-TAB.")
(defvar *ap-tab-views* (make-hash-table) "A table's filter, options or placeholder button hwnd -> (tab . role).")
(defvar *ap-rows* (make-hash-table) "A table's handle -> how many rows it shows.")

(defun ap-tab-of (h) (gethash h *ap-tabs*))
(defun ap-tab-list (tab) (ctl-hwnd (ctl-of (ap-tab-handle tab))))

(defun ap-tab-new (s)
  "A table on the screen S: its handle."
  (destructuring-bind (x y w h) (list 0 *ap-bar-h* 100 100)
    (let* ((handle (list-new x y w h))
           (tab (make-ap-tab :handle handle :screen s
                             :info (ap-view "STATIC" "" #x80 x y w 18)                          ; SS_NOPREFIX
                             :filter (ap-view "EDIT" "" #x800080 x y w 28)                      ; WS_BORDER|ES_AUTOHSCROLL
                             :options (ap-view "BUTTON" (format nil "~c" (code-char #x22EF)) 0 x y 48 28)
                             :empty (ap-view "STATIC" "" #x81 x y w 90)                         ; SS_CENTER|SS_NOPREFIX
                             :empty-button (ap-view "BUTTON" "" 0 x y 120 32)))
           (st (ctl-data (ctl-of handle))))
      (raise (ap-tab-list tab))
      (u *send-message* (ap-tab-filter tab) #x1501 1 (wide1 "Filter"))                         ; EM_SETCUEBANNER
      (setf (choice-list-map st) (vector)
            (choice-list-no-row-menu st) (lambda (sx sy) (ap-tab-no-row-menu tab sx sy))
            (gethash handle *ap-tabs*) tab
            (gethash (ap-tab-filter tab) *ap-tab-views*) (cons tab :filter)
            (gethash (ap-tab-options tab) *ap-tab-views*) (cons tab :options)
            (gethash (ap-tab-empty-button tab) *ap-tab-views*) (cons tab :placeholder))
      (push tab (ap-screen-tabs s))
      (ap-tab-fill tab)
      tab)))

(defun ap-tab-drop (tab)
  (let ((hw (ap-tab-list tab)))
    (remhash hw *choice-hwnds*)
    (dolist (v (list (ap-tab-filter tab) (ap-tab-options tab) (ap-tab-empty-button tab))) (remhash v *ap-tab-views*))
    (dolist (v (list (ap-tab-info tab) (ap-tab-filter tab) (ap-tab-options tab) (ap-tab-empty tab)
                     (ap-tab-empty-button tab) hw))
      (ap-drop v))
    (remhash (ap-tab-handle tab) *ap-tabs*) (remhash (ap-tab-handle tab) *ap-rows*)
    (remhash (ap-tab-handle tab) *ctls*)))

(defparameter +ap-pane-w+ 380 "a browser's pane's width beside its list, when the window is wide enough for both")

(defun ap-pane-beside-p (w) (>= w 700))

(defun ap-tab-rect (tab)
  "Where TAB goes: (x y w h) points, under the bar, above its screen's compose bar, left of its browser's pane."
  (let* ((s (ap-tab-screen tab)) (b (ap-screen-browser s)))
    (multiple-value-bind (w h) (ap-size)
      (let ((bottom (- h (if (ap-screen-compose s) *ap-compose-h* 0))))
        (list 0 *ap-bar-h*
              (if (and b (ap-pane-preview (ap-browser-pane b)) (ap-pane-beside-p w)) (- w +ap-pane-w+) w)
              (- bottom *ap-bar-h*))))))

(defun ap-tab-shown (tab) (xa-rows-shown (ap-tab-rows tab) (ap-tab-order tab) (ap-tab-filter-text tab)))

(defun ap-tab-empty-now (tab)
  "What TAB's empty view says now (a plist :title :message :button :loading), or NIL: its rows show."
  (cond ((ap-tab-shown tab) nil)
        ((and (ap-tab-rows tab) (plusp (length (ap-tab-filter-text tab))))
         (list :title "No Results" :message (format nil "Nothing matches ~s." (ap-tab-filter-text tab))))
        ((ap-tab-placeholder tab))
        ((ap-tab-loading tab) (list :loading t))
        (t (ap-tab-empty-spec tab))))

(defun ap-tab-sync (tab on)
  "TAB's views placed, and shown when ON."
  (destructuring-bind (x y w h) (ap-tab-rect tab)
    (let* ((info (ap-tab-info-text tab))
           (lines (if (plusp (length info)) (1+ (count #\Newline info)) 0))
           (head (or (plusp lines) (ap-tab-options-items tab)))
           (hh (if head (+ (* 18 lines) 40) 0))
           (empty (ap-tab-empty-now tab)))
      (ap-place (ap-tab-info tab) (+ x 12) (+ y 4) (- w 24) (* 18 lines))
      (ap-place (ap-tab-filter tab) (+ x 8) (+ y 6 (* 18 lines)) (- w (if (ap-tab-options-items tab) 72 16)) 28)
      (ap-place (ap-tab-options tab) (+ x w -60) (+ y 6 (* 18 lines)) 52 28)
      (ap-place (ap-tab-list tab) x (+ y hh) w (- h hh))
      (ap-place (ap-tab-empty tab) (+ x 24) (+ y hh 80) (- w 48) 110)
      (ap-place (ap-tab-empty-button tab) (+ x (floor (- w 140) 2)) (+ y hh 200) 140 32)
      (when empty
        (ap-text (ap-tab-empty tab)
                 (string-trim '(#\Newline)
                              (format nil "~@[~a~%~%~]~@[~a~%~%~]~@[~a~]" (and (getf empty :loading) "Loading...")
                                      (getf empty :title) (getf empty :message))))
        (when (getf empty :button) (ap-text (ap-tab-empty-button tab) (getf empty :button))))
      (ap-show (list (ap-tab-info tab)) (and on (plusp lines)))
      (ap-show (list (ap-tab-filter tab)) (and on head))
      (ap-show (list (ap-tab-options tab)) (and on (ap-tab-options-items tab)))
      (ap-show (list (ap-tab-list tab)) (and on (not empty)))
      (ap-show (list (ap-tab-empty tab)) (and on empty))
      (ap-show (list (ap-tab-empty-button tab)) (and on empty (getf empty :button))))))

(defun ap-row-text (row)
  "ROW (a plist) as one line: its dot, title, subtitle, detail, and a chevron when it opens something."
  (let ((sub (getf row :subtitle)) (detail (and (getf row :detail) (princ-to-string (getf row :detail)))))
    (with-output-to-string (o)
      (when (integerp (getf row :dot)) (format o "~c " (code-char #x25CF)))
      (write-string (xa-symbols-plain (or (getf row :title) "")) o)
      (when (and (stringp sub) (plusp (length sub))) (format o " ~c ~a" (code-char #x2014) sub))
      (when (and detail (plusp (length detail))) (format o "   ~a" detail))
      (when (getf row :chevron) (format o "   ~c" (code-char #x203A))))))

(defun ap-tab-fill (tab)
  "TAB's list filled again from its rows."
  (let ((lines '()) (map '()) (section nil) (shown (ap-tab-shown tab)))
    (flet ((line (text index) (push (list :title text) lines) (push index map)))
      (loop for (i . row) in shown
            do (let ((sec (getf row :section)))
                 (when (and sec (not (equal sec section))) (line sec nil))
                 (setf section sec))
               (line (ap-row-text row) i))
      (when (and (ap-tab-loading tab) (ap-tab-rows tab))
        (line (format nil "~:d so far" (length (ap-tab-rows tab))) nil))
      (let ((rm (ap-tab-readme tab)))
        (when (and rm (plusp (length (second rm))))
          (destructuring-bind (title text markdown) rm
            (line "" nil) (line (or title "") nil)
            (with-input-from-string (in (string-right-trim '(#\Newline) (if (eql markdown 1) (xa-md-plain text) text)))
              (loop for l = (read-line in nil) while l do (line l nil)))))))
    (let ((h (ap-tab-handle tab)))
      (list-set-data h (token (vector (nreverse lines))) 1)
      (setf (choice-list-map (ctl-data (ctl-of h))) (coerce (nreverse map) 'vector)
            (gethash h *ap-rows*) (length shown)))
    (ap-sync (ap-tab-screen tab))))

(defmacro with-ap-tab ((tab h) &body body)
  `(let ((,tab (ap-tab-of ,h)))
     (when ,tab ,@body)
     0))

(defun ap-table (h)
  "SCREEN's table (one to a screen; a browser's are its pages')."
  (let ((s (ap-screen-of h)))
    (cond ((null s) 0)
          ((ap-screen-tabs s) (ap-tab-handle (first (ap-screen-tabs s))))
          (t (ap-tab-handle (ap-tab-new s))))))

(defun ap-tab-no-row-menu (tab sx sy)
  "A right click on TAB where there is no row: its menu -- (:menu table (-1 id)) -- and Refresh when it can be."
  (let* ((items (ap-tab-menu tab))
         (refresh (choice-list-refresh (ctl-data (ctl-of (ap-tab-handle tab)))))
         (titles (append (ap-item-titles items) (when refresh (list "Refresh")))))
    (when titles
      (choice-popup titles sx sy
                    (lambda (index)
                      (cond ((null index))
                            ((< index (length items))
                             (ui-event (list :menu (ap-tab-handle tab) (list -1 (getf (nth index items) :id)))))
                            (t (ui-event (list :refresh (ap-tab-handle tab))))))))))

(defun ap-tab-changed (tab role hw code)
  "A table's filter typed in, its options button or its placeholder's button pressed."
  (case role
    (:filter (when (= code #x300)                                                               ; EN_CHANGE
               (setf (ap-tab-filter-text tab) (window-text hw))
               (ap-tab-fill tab)))
    (:options (when (zerop code)
                (ap-popup-at hw (ap-tab-options-items tab)
                             (lambda (it) (ui-event (list :options (ap-tab-handle tab) (getf it :id)))))))
    (:placeholder (when (zerop code) (ui-event (list :placeholder (ap-tab-handle tab)))))))

(defun ap-table-scroll-end (table)
  (let* ((hw (ctl-hwnd (ctl-of table)))
         (n (logand (c *send-message* hw #x1004 0 0) #xFFFFFFFF)))                        ; LVM_GETITEMCOUNT
    (when (plusp n) (c *send-message* hw #x1013 (1- n) 0)))                              ; LVM_ENSUREVISIBLE
  0)

;;; ---- the compose bar -------------------------------------------------------------------------------------------------

(defvar *ap-composes* (make-hash-table) "A compose bar's edit or Send button hwnd -> its handle.")

(defun ap-compose (h)
  (let ((s (ap-screen-of h)))
    (if (null s)
        0
        (multiple-value-bind (w hh) (ap-size)
          (let* ((y (- hh *ap-compose-h*))
                 (edit (ap-view "EDIT" "" #x801044 8 (+ y 8) (- w 96) 32))        ; WS_BORDER|ES_MULTILINE|ES_WANTRETURN|ES_AUTOVSCROLL
                 (send (ap-view "BUTTON" "Send" 0 (- w 80) (+ y 8) 72 32))
                 (handle (new-handle (make-ctl :kind :app-compose :hwnd edit :data send))))
            (setf (gethash edit *ap-composes*) handle (gethash send *ap-composes*) handle)
            (push edit (ap-screen-views s)) (push send (ap-screen-views s))
            (setf (ap-screen-compose s) handle)
            (ap-sync s)                                         ; the table, if made first, gives up the bottom
            handle)))))

(defun ap-compose-send (handle)
  "What the compose bar holds, sent (:compose handle text) and cleared -- unless it is only blank."
  (let* ((edit (ctl-hwnd (ctl-of handle)))
         (text (string-trim '(#\Space #\Tab #\Return #\Newline) (window-text edit))))
    (when (plusp (length text))
      (ui-event (list :compose handle (remove #\Return (substitute #\Space #\Newline text)))))
    (ui-post *set-window-text* (list edit (lambda (mem) (wide-at mem ""))) (lambda (r mem) r mem) 8)))

;;; ---- the browser -------------------------------------------------------------------------------------------------
;;;
;;; ios-native.lisp's APP-BROWSER, as win-ui-xaml-app.lisp's: one screen whose bar holds still while its pages --
;;; tables -- take each other's place beneath it, the bar's title the page's path.  Back goes up a page (a :pop for
;;; its table), and from the first leaves (a :pop for the browser).  A file opens in a pane on the right (all of the
;;; window under the bar, in a narrow one): its name, the view menu when there are views to choose (a :viewas),
;;; Open (its own app, Windows' choice), Close (a :previewed).  Text, a log and Markdown are shown as text; an image
;;; as a picture (WIC's, scaled to fit); :hex as a dump paged as the XAML pane pages it (:hexmore near either end);
;;; Quick Look by what the file is.

(defstruct ap-browser screen (pages '()) pane)   ; pages: (tab path) each, the top first

(defun ap-browser-new ()
  (let* ((s (ap-screen-make "")) (b (make-ap-browser :screen s)))
    (setf (ap-screen-browser s) b
          (ap-browser-pane b) (ap-pane-new (ap-screen-handle s) nil))
    (ap-sync s)
    (ap-screen-handle s)))

(defun ap-browser-of (h) (let ((s (ap-screen-of h))) (and s (ap-screen-browser s))))

(defun ap-browser-show-page (b)
  "B's top page shown, its path the bar's title."
  (let* ((s (ap-browser-screen b)) (pg (first (ap-browser-pages b))))
    (when pg (setf (ap-screen-title s) (xb-path-text (second pg))))
    (ap-sync s)
    (when (ap-shown-p s) (ap-relayout-bar (ap-screen-nav s)))))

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
    (let ((top (first (ap-browser-pages b)))) (when top (list-select-none (ap-tab-handle (first top)))))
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

(defun ap-subtitle (h text)
  (let ((s (ap-screen-of h)))
    (when s
      (setf (ap-screen-subtitle s) text)
      (when (ap-shown-p s) (ap-relayout-bar (ap-screen-nav s)))))
  0)

;;; the pane: a browser's, or Quick Look's over the whole window (COVER, with a background of its own)

(defstruct ap-pane owner cover bg name views open close body (bitmap 0) preview (views-items '()) (views-current 0)
  (hex-total 0) (hex-base 0) (hex-bytes nil) (hex-asked nil))

(defvar *ap-pane-views* (make-hash-table) "A pane's button or body hwnd -> (pane . role).")

(defun ap-pane-new (owner cover)
  (let ((p (make-ap-pane :owner owner :cover cover)))
    ;; a background of its own: over the list in a narrow window, and under its buttons' gaps
    (multiple-value-bind (w h) (ap-size)
      (setf (ap-pane-bg p) (funcall (gethash "ui_panel_new" *swift*) 0 0 w h *ap-background*)))
    (setf (ap-pane-name p) (ap-view "STATIC" "" #x4280 0 0 100 32)                  ; SS_NOPREFIX|CENTERIMAGE|ENDELLIPSIS
          (ap-pane-views p) (ap-view "BUTTON" (format nil "View ~c" (code-char #x25BE)) 0 0 0 72 32)
          (ap-pane-open p) (ap-view "BUTTON" "Open" 0 0 0 64 32)
          (ap-pane-close p) (ap-view "BUTTON" "Close" 0 0 0 64 32))
    (loop for (hw . role) in (list (cons (ap-pane-views p) :views) (cons (ap-pane-open p) :open)
                                   (cons (ap-pane-close p) :close))
          do (setf (gethash hw *ap-pane-views*) (cons p role)))
    p))

(defun ap-pane-hwnds (p)
  (remove nil (list (ap-pane-name p) (ap-pane-views p) (ap-pane-open p) (ap-pane-close p) (ap-pane-body p))))

(defun ap-pane-rect (p)
  (multiple-value-bind (w h) (ap-size)
    (cond ((ap-pane-cover p) (list 0 0 w h))
          ((ap-pane-beside-p w) (list (- w +ap-pane-w+) *ap-bar-h* +ap-pane-w+ (- h *ap-bar-h*)))
          (t (list 0 *ap-bar-h* w (- h *ap-bar-h*))))))

(defun ap-pane-sync (p on)
  "P's views placed, and shown while ON and it shows a file."
  (destructuring-bind (x y w h) (ap-pane-rect p)
    (let ((on (and on (ap-pane-preview p) t))
          (views (> (length (ap-pane-views-items p)) 1)))
      (ap-place (ap-pane-name p) (+ x 12) (+ y 6) (- w 12 (if views 232 152)) 32)
      (ap-place (ap-pane-views p) (+ x w -224) (+ y 6) 72 32)
      (ap-place (ap-pane-open p) (+ x w -144) (+ y 6) 64 32)
      (ap-place (ap-pane-close p) (+ x w -72) (+ y 6) 64 32)
      (ap-place (ap-pane-body p) (+ x 1) (+ y 44) (- w 1) (- h 44))
      (ap-place (ctl-hwnd (ctl-of (ap-pane-bg p))) x y w h)
      (ap-show (list (ctl-hwnd (ctl-of (ap-pane-bg p))) (ap-pane-name p) (ap-pane-open p) (ap-pane-close p) (ap-pane-body p)) on)
      (ap-show (list (ap-pane-views p)) (and on views)))))

(defun ap-pane-raise (p)
  (raise (ctl-hwnd (ctl-of (ap-pane-bg p))))
  (dolist (hw (ap-pane-hwnds p)) (raise hw)))

(defun ap-pane-body-drop (p)
  (when (ap-pane-body p)
    (remhash (ap-pane-body p) *ap-pane-views*)
    (ap-drop (ap-pane-body p))
    (setf (ap-pane-body p) nil))
  (unless (zerop (ap-pane-bitmap p))
    (c (modus-int::w32-proc "gdi32.dll" "DeleteObject") (ap-pane-bitmap p))
    (setf (ap-pane-bitmap p) 0)))

(defun ap-pane-drop (p)
  (ap-pane-body-drop p)
  (dolist (hw (ap-pane-hwnds p)) (remhash hw *ap-pane-views*) (ap-drop hw))
  (ap-drop-panel (ap-pane-bg p)))

(defun ap-dib (w h fill)
  "A W x H 32-bit top-down DIB section, FILL called with its pixels' address: the HBITMAP, or 0."
  (when (zerop *create-dib-section*)
    (setf *create-dib-section* (modus-int::w32-proc "gdi32.dll" "CreateDIBSection")))
  (let ((bmi (modus-int::w32-alloc 64)) (screen (c *get-dc* 0)))
    (zero bmi 40)
    (poke32 bmi 40) (poke32 (+ bmi 4) w) (poke32 (+ bmi 8) (- h)) (poke16 (+ bmi 12) 1) (poke16 (+ bmi 14) 32)
    (poke64 (cell 0) 0)
    (let* ((dib (c *create-dib-section* screen bmi 0 (cell 0) 0 0)) (bits (peek64 (cell 0))))
      (c *release-dc* 0 screen)
      (modus-int::w32-free bmi 64)
      (if (or (zerop dib) (zerop bits)) 0 (progn (funcall fill bits) dib)))))

(defun ap-picture-bitmap (path max-side)
  "PATH's picture, WIC's, fit in MAX-SIDE pixels, as an HBITMAP (0 when it does not decode)."
  (or (ap-picture path max-side
                  (lambda (wic src w h) (declare (ignore wic)) (ap-dib w h (lambda (bits) (m src 7 0 (* 4 w) (* 4 w h) bits)))))
      0))

(defun ap-bitmap-view (x y w h bitmap)
  "A view at X Y W H points showing BITMAP, centred."
  (let ((hw (ap-view "STATIC" "" #x20E x y w h)))                                         ; SS_BITMAP|SS_CENTERIMAGE
    (u *send-message* hw #x172 0 bitmap)                                                   ; STM_SETIMAGE, IMAGE_BITMAP
    hw))

(defun ap-pane-text-view (p text mono wrap)
  (destructuring-bind (x y w h) (ap-pane-rect p)
    (let ((hw (ap-view "EDIT" "" (logior #x200844 (if wrap 0 #x100080)) x y w h)))
      ;; WS_VSCROLL|ES_READONLY|ES_AUTOVSCROLL|ES_MULTILINE, and WS_HSCROLL|ES_AUTOHSCROLL when it does not wrap
      (ct-set-font hw (if mono (ct-font 13 400 0 "Consolas") (ct-font 14 400 0 "Segoe UI")))
      (u *send-message* hw #xC5 0 0)                                                       ; EM_SETLIMITTEXT: no limit
      (ap-text hw (ap-crlf text))
      hw)))

(defun ap-pane-view (p path name kind)
  "P's body for PATH shown as KIND (as XB-VIEW's)."
  (flet ((text (s mono &optional wrap) (ap-pane-text-view p s mono wrap))
         (image ()
           (destructuring-bind (x y w h) (ap-pane-rect p)
             (let ((bm (ap-picture-bitmap path (px (- (min w h) 56)))))
               (setf (ap-pane-bitmap p) bm)
               (if (zerop bm) (ap-view "STATIC" "This picture cannot be shown." #x81 x y w h) (ap-bitmap-view x y w h bm)))))
         (card ()
           (let ((size (ignore-errors (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in)))))
             (text (format nil "~%~%~a~%~@[~:d bytes~]~%~%Open shows it in its own app." name size) nil t))))
    (case kind
      (1 (text (or (xb-read path) "") t))
      (4 (text (or (xb-read path) "") nil t))
      (5 (let ((hw (text (or (xb-read path :tail t) "") t)))
           (u *send-message* hw #xB6 0 #xFFFFFF)                                          ; EM_LINESCROLL: its end
           hw))
      (2 (image))
      (3 (setf (ap-pane-hex-base p) 0 (ap-pane-hex-bytes p) (xb-octets path +xb-hex-part+) (ap-pane-hex-asked p) nil)
         (let ((hw (text "" t)))
           (setf (gethash hw *ap-pane-views*) (cons p :body) (ap-pane-body p) hw)
           (ap-hex-render p 0)
           hw))
      (t (cond ((xb-image-p name) (image))
               ((xb-text-p path) (text (or (xb-read path) "") t))
               (t (card)))))))

(defun ap-pane-show-file (p path name kind)
  (ap-pane-body-drop p)
  (setf (ap-pane-preview p) (list path name kind))
  (ap-text (ap-pane-name p) name)
  (setf (ap-pane-body p) (ap-pane-view p path name kind))
  (ap-pane-raise p))

(defun ap-pane-closed (p event)
  "P's file put away; EVENT: a :previewed event.  Quick Look's goes altogether."
  (when (ap-pane-preview p)
    (setf (ap-pane-preview p) nil)
    (ap-pane-body-drop p)
    (if (ap-pane-cover p)
        (progn (ap-pane-drop p) (remhash (ap-pane-owner p) *ctls*))
        (let ((s (ap-screen-of (ap-pane-owner p)))) (when s (ap-sync s))))
    (when event (ui-event (list :previewed (ap-pane-owner p))))))

(defun ap-pane-pressed (p role hw code)
  (case role
    (:open (when (zerop code) (let ((pv (ap-pane-preview p))) (when pv (xb-shell-open (first pv))))))
    (:close (when (zerop code) (ap-pane-closed p t)))
    (:views (when (zerop code)
              (let ((items (loop for (title) in (ap-pane-views-items p) for i from 0
                                 collect (list :title title :on (eql i (ap-pane-views-current p)) :id i))))
                (ap-popup-at hw items (lambda (it) (ui-event (list :viewas (ap-pane-owner p) (getf it :id))))))))
    (:body (when (= code #x602) (ap-hex-edges p)))))                                        ; EN_VSCROLL

(defun ap-browser-preview (h path name kind)
  (let ((b (ap-browser-of h)))
    (when b
      (let ((p (ap-browser-pane b)))
        (ap-pane-show-file p path name kind)
        (ap-sync (ap-browser-screen b)))))
  0)

(defun ap-browser-preview-views (h spec)
  (let ((b (ap-browser-of h)))
    (when b
      (let ((p (ap-browser-pane b)))
        (setf (ap-pane-views-items p) (butlast spec) (ap-pane-views-current p) (car (last spec)))
        (ap-sync (ap-browser-screen b)))))
  0)

;;; the :hex window, as the XAML pane's (XB-HEX-RECEIVED): lines, not points, an edit control's first line shown

(defun ap-hex-render (p &optional top)
  "P's window of bytes as its dump; TOP a line put at the top, else the line that was."
  (let* ((hw (ap-pane-body p)) (first (or top (send-to hw #xCE))))                         ; EM_GETFIRSTVISIBLELINE
    (ap-text hw (ap-crlf (xb-hex-dump (ap-pane-hex-bytes p) (ap-pane-hex-base p))))
    (u *send-message* hw #xB6 0 (max 0 first))))                                          ; EM_LINESCROLL

(defun ap-hex-edges (p)
  "Near either end of the window, the part beyond it asked for."
  (let* ((hw (ap-pane-body p)) (lines (ceiling (length (ap-pane-hex-bytes p)) 16)))
    (unless (or (ap-pane-hex-asked p) (zerop lines))
      (let* ((first (send-to hw #xCE))
             (last (+ first (floor (nth-value 1 (hwnd-size hw)) (px 16))))
             (end (+ (ap-pane-hex-base p) (length (ap-pane-hex-bytes p)))))
        (cond ((and (>= last (- lines +xb-hex-margin+)) (< end (ap-pane-hex-total p)))
               (setf (ap-pane-hex-asked p) t)
               (ui-event (list :hexmore (ap-pane-owner p) (list 1 end))))
              ((and (< first +xb-hex-margin+) (plusp (ap-pane-hex-base p)))
               (setf (ap-pane-hex-asked p) t)
               (ui-event (list :hexmore (ap-pane-owner p) (list 2 (ap-pane-hex-base p))))))))))

(defun ap-hex-received (p mode start target data)
  (let* ((base (ap-pane-hex-base p)) (bytes (ap-pane-hex-bytes p)) (end (+ base (length bytes)))
         (first (send-to (ap-pane-body p) #xCE)))
    (case mode
      (0 (setf (ap-pane-hex-asked p) nil (ap-pane-hex-base p) start (ap-pane-hex-bytes p) data)
         (when (and (zerop (length data)) (< start (ap-pane-hex-total p))) (setf (ap-pane-hex-total p) start))
         (ap-hex-render p (max 0 (floor (- (min target (+ start (length data) -1)) start) 16))))
      (1 (when (= start end)
           (setf (ap-pane-hex-asked p) nil)
           (if (zerop (length data))
               (setf (ap-pane-hex-total p) start)
               (let ((all (xb-concat bytes data)) (drop 0))
                 (when (> (length all) +xb-hex-window+)
                   (setq drop (* +xb-hex-part+ (ceiling (- (length all) +xb-hex-window+) +xb-hex-part+)))
                   (setq all (subseq all drop)))
                 (setf (ap-pane-hex-bytes p) all (ap-pane-hex-base p) (+ base drop))
                 (ap-hex-render p (- first (floor drop 16)))))))
      (2 (when (= (+ start (length data)) base)
           (setf (ap-pane-hex-asked p) nil)
           (let ((all (xb-concat data bytes)))
             (when (> (length all) +xb-hex-window+)
               (setq all (subseq all 0 (* +xb-hex-part+ (floor +xb-hex-window+ +xb-hex-part+)))))
             (setf (ap-pane-hex-bytes p) all (ap-pane-hex-base p) start)
             (ap-hex-render p (+ first (floor (length data) 16))))))
      (3 (let ((from (max start base)) (to (min (+ start (length data)) end)))
           (when (< from to)
             (replace bytes data :start1 (- from base) :end1 (- to base) :start2 (- from start))
             (ap-hex-render p first)))))))

(defun ap-browser-hex-part (h mode start target)
  (let* ((b (ap-browser-of h)) (p (and b (ap-browser-pane b))))
    (when (and p (ap-pane-preview p) (eql 3 (third (ap-pane-preview p))) (ap-pane-body p))
      (ap-hex-received p mode start target (xb-octets (first (ap-pane-preview p)) +xb-hex-part+))))
  0)

;;; ---- the status bar ------------------------------------------------------------------------------------------------
;;;
;;; APP-STATUS, as the XAML one: a line along the navigation's bottom -- TEXT, a progress bar when PROGRESS is given
;;; (0 to 1000; 1001 none), Cancel when CANCEL (a :statuscancel event), else OK to put a result away.  "" hides it.

(defvar *ap-status-buttons* (make-hash-table) "A status bar's button hwnd -> its navigation.")

(defun ap-status (nav text progress cancel)
  (multiple-value-bind (w h) (ap-size)
    (let ((st (or (ap-nav-status nav)
                  (let* ((bg (funcall (gethash "ui_panel_new" *swift*) 0 (- h 40) w 40 *ap-bar-colour*))
                         (tx (ap-view "STATIC" "" #x4280 12 (- h 36) (- w 260) 32))
                         (bar (ap-view "msctls_progress32" "" 0 (- w 240) (- h 28) 140 16))
                         (b (ap-view "BUTTON" "" 0 (- w 88) (- h 36) 80 32)))
                    (u *send-message* bar #x406 0 1000)                                    ; PBM_SETRANGE32
                    (setf (gethash b *ap-status-buttons*) nav)
                    (setf (ap-nav-status nav) (list bg tx bar b nil))))))
      (destructuring-bind (bg tx bar b was) st
        (declare (ignore was))
        (let ((on (plusp (length text))) (bgw (ctl-hwnd (ctl-of bg))))
          (setf (fifth st) (/= cancel 0))
          (when on
            (ap-text tx text)
            (ap-text b (if (/= cancel 0) "Cancel" "OK"))
            (when (<= progress 1000) (u *send-message* bar #x402 progress 0))             ; PBM_SETPOS
            (dolist (hw (list bgw tx bar b)) (raise hw)))
          (ap-show (list bgw tx) on)
          (ap-show (list bar) (and on (<= progress 1000)))
          (ap-show (list b) (and on (or (/= cancel 0) (> progress 1000)))))))))

(defun ap-status-pressed (nav)
  (if (fifth (ap-nav-status nav))
      (ui-event (list :statuscancel (ap-nav-handle nav)))
      (ap-status nav "" 1001 0)))

;;; ---- Quick Look ------------------------------------------------------------------------------------------------------

(defun ap-quick-look (path)
  "PATH over the app, as the browser's pane shows a file by what it is; Close is a :previewed event."
  (let* ((h (new-handle (make-ctl :kind :app-preview)))
         (p (ap-pane-new h t))
         (name (let ((slash (position-if (lambda (c) (member c '(#\/ #\\))) path :from-end t)))
                 (if slash (subseq path (1+ slash)) path))))
    (setf (ctl-data (ctl-of h)) p)
    (ap-pane-show-file p path name 0)
    (ap-pane-sync p t)
    h))

;;; ---- a Lightning invoice ---------------------------------------------------------------------------------------------
;;;
;;; APP-INVOICE, as the XAML one: over the app, the amount, the QR code (qr.lisp's, a bitmap of whole pixels per
;;; module), the invoice's text (selectable), Copy and Open in Wallet, a status line (APP-INVOICE-STATUS); Done closes
;;; it, an :invoice event.

(defvar *ap-invoice-buttons* (make-hash-table) "An invoice's button hwnd -> (handle . role).")

(defun ap-qr-bitmap (text side)
  "TEXT's QR code as an HBITMAP at most SIDE pixels square (four modules of quiet zone), and its side; 0 if none."
  (let ((m (and (plusp (length text)) (vessel-qr:qr-matrix text :ecc :m))))
    (if (null m)
        (values 0 0)
        (let* ((n (array-dimension m 0)) (k (max 1 (floor side (+ n 8)))) (s (* k (+ n 8))))
          (values (ap-dib s s (lambda (bits)
                                (dotimes (y s)
                                  (dotimes (x s)
                                    (let ((my (- (floor y k) 4)) (mx (- (floor x k) 4)))
                                      (poke32 (+ bits (* 4 (+ (* y s) x)))
                                              (if (and (< -1 my n) (< -1 mx n) (= 1 (aref m my mx))) 0 #xFFFFFF)))))))
                  s)))))

(defun ap-invoice (spec)
  (multiple-value-bind (w h) (ap-size)
    (let* ((hd (new-handle (make-ctl :kind :app-invoice)))
           (bolt11 (or (getf spec :bolt11) ""))
           (cw (min 460 (- w 32))) (x (floor (- w cw) 2)) (y 16)
           (bg (funcall (gethash "ui_panel_new" *swift*) 0 0 w h *ap-background*))
           (title (ap-view "STATIC" (or (getf spec :title) "Invoice") #x4280 x y (- cw 88) 32))
           (done (ap-view "BUTTON" "Done" 0 (+ x cw -80) y 80 32))
           (amount (ap-view "STATIC" (or (getf spec :amount) "") #x81 x (+ y 40) cw 44))
           (bitmap (ap-qr-bitmap (string-upcase bolt11) (px 260)))
           (qr (ap-bitmap-view (+ x (floor (- cw 260) 2)) (+ y 92) 260 260 bitmap))
           (text (ap-view "EDIT" "" #x804 x (+ y 360) cw 52))                                  ; ES_MULTILINE|ES_READONLY
           (copy (ap-view "BUTTON" "Copy" 0 (+ x (floor cw 2) -136) (+ y 420) 128 32))
           (wallet (ap-view "BUTTON" "Open in Wallet" 0 (+ x (floor cw 2) 8) (+ y 420) 128 32))
           (status (ap-view "STATIC" "Waiting for payment..." #x81 x (+ y 464) cw 40)))
      (ct-set-font amount (ct-font 28 400 0 "Segoe UI"))
      (ct-set-font text (ct-font 11 400 0 "Consolas"))
      (ap-text text bolt11)
      (loop for (b . role) in (list (cons done :done) (cons copy :copy) (cons wallet :wallet))
            do (setf (gethash b *ap-invoice-buttons*) (cons hd role)))
      (setf (ctl-data (ctl-of hd)) (list :bg bg :status status :bolt11 bolt11 :bitmap bitmap
                                         :views (list title done amount qr text copy wallet status)))
      hd)))

(defun ap-invoice-pressed (hd role)
  (let ((d (ctl-data (ctl-of hd))))
    (case role
      (:copy (clipboard-set (getf d :bolt11)) (ap-text (getf d :status) "Copied"))
      (:wallet (xb-shell-open (concatenate 'string "lightning:" (getf d :bolt11))))
      (:done (dolist (hw (getf d :views)) (remhash hw *ap-invoice-buttons*) (ap-drop hw))
             (ap-drop-panel (getf d :bg))
             (unless (zerop (getf d :bitmap)) (c (modus-int::w32-proc "gdi32.dll" "DeleteObject") (getf d :bitmap)))
             (remhash hd *ctls*)
             (ui-event (list :invoice hd))))))

(defun ap-invoice-status (hd spec)
  (let ((ctl (gethash hd *ctls*)))
    (when (and ctl (eq (ctl-kind ctl) :app-invoice))
      (ap-text (getf (ctl-data ctl) :status) (or (getf spec :text) ""))))
  0)

;;; ---- forms -----------------------------------------------------------------------------------------------------------

(defstruct ap-form title save (fields '()) (notes '()) handle (views '()) (controls '()) (buttons '()))

(defun ap-form-new (title save)
  (let ((f (make-ap-form :title title :save save)))
    (setf (ap-form-handle f) (new-handle (make-ctl :kind :app-form :data f)))))

(defun ap-form-of (h) (let ((ctl (gethash h *ctls*))) (and ctl (eq (ctl-kind ctl) :app-form) (ctl-data ctl))))

(defun ap-form-field (h spec)
  (let ((f (ap-form-of h)))
    (if f (progn (setf (ap-form-fields f) (append (ap-form-fields f) (list spec))) (1- (length (ap-form-fields f)))) 0)))

(defun ap-form-note (h text)
  (let ((f (ap-form-of h))) (when f (setf (ap-form-notes f) (append (ap-form-notes f) (list text))))) 0)

(defvar *ap-form-buttons* (make-hash-table) "A form's Save or Cancel hwnd -> (form . saved-p).")

(defun ap-form-show (h)
  "The form over the window: a bar (Cancel, its title, Save), and a row per field, its notes under them."
  (let ((f (ap-form-of h)))
    (when f
      (multiple-value-bind (w hh) (ap-size)
        (let* ((bg (funcall (gethash "ui_panel_new" *swift*) 0 0 w hh *ap-background*))
               (bar (funcall (gethash "ui_panel_new" *swift*) 0 0 w *ap-bar-h* *ap-bar-colour*))
               (cancel (ap-view "BUTTON" "Cancel" 0 8 8 72 32))
               (title (ap-view "STATIC" (ap-form-title f) #x201 88 0 (- w 176) *ap-bar-h*))
               (save (ap-view "BUTTON" (ap-form-save f) 0 (- w 80) 8 72 32))
               (y (+ *ap-bar-h* 16)))
          (setf (ap-form-views f) (list (ctl-hwnd (ctl-of bg)) (ctl-hwnd (ctl-of bar)) cancel title save))
          (setf (gethash cancel *ap-form-buttons*) (cons f nil) (gethash save *ap-form-buttons*) (cons f t))
          (dolist (spec (ap-form-fields f))
            (let ((label (ap-view "STATIC" (or (getf spec :label) "") 0 16 y 110 28))
                  (control
                    (case (getf spec :kind 0)
                      (4 (let ((b (ap-view "BUTTON" "" #x3 132 y 28 28)))                       ; BS_AUTOCHECKBOX
                           (when (equal (getf spec :value) "1") (c *send-message* b #xF1 1 0))   ; BM_SETCHECK
                           b))
                      (5 (let ((cb (ap-view "COMBOBOX" "" #x203 132 y (- w 148) 200)))          ; CBS_DROPDOWNLIST
                           (dolist (ch (getf spec :choices)) (c *send-message* cb #x143 0 (wide1 ch)))   ; CB_ADDSTRING
                           (c *send-message* cb #x14E (or (ignore-errors (parse-integer (getf spec :value))) 0) 0)
                           cb))
                      (t (let ((e (ap-view "EDIT" (or (getf spec :value) "")
                                           (logior #x800080 (if (eql (getf spec :kind) 2) #x20 0))   ; ES_PASSWORD
                                           132 y (- w 148) 28)))
                           (c *send-message* e #x1501 1 (wide1 (or (getf spec :placeholder) "")))     ; EM_SETCUEBANNER
                           e)))))
              (push label (ap-form-views f))
              (push control (ap-form-views f))
              (setf (ap-form-controls f) (append (ap-form-controls f) (list (cons (getf spec :kind 0) control))))
              (incf y 40)))
          (dolist (note (ap-form-notes f))
            (push (ap-view "STATIC" note 0 16 (+ y 8) (- w 32) 60) (ap-form-views f))
            (incf y 68))))))
  0)

(defun ap-form-close (f saved)
  "(:form form (1 value ...)) for Save, (:form form (0)) for Cancel; the form's views go."
  (let ((values (when saved
                  (mapcar (lambda (kc)
                            (destructuring-bind (kind . hw) kc
                              (case kind
                                (4 (if (= 1 (logand (c *send-message* hw #xF0 0 0) #xFFFFFFFF)) "1" "0"))   ; BM_GETCHECK
                                (5 (princ-to-string (logand (c *send-message* hw #x147 0 0) #xFFFFFFFF)))   ; CB_GETCURSEL
                                (t (window-text hw)))))
                          (ap-form-controls f)))))
    (dolist (hw (ap-form-views f))
      (remhash hw *ap-form-buttons*)
      (let ((h (gethash hw *by-hwnd*))) (when h (remhash h *ctls*)))
      (remhash hw *by-hwnd*)
      (u *destroy-window* hw))
    (setf (ap-form-views f) '() (ap-form-controls f) '())
    (ui-event (list :form (ap-form-handle f) (if saved (cons 1 values) (list 0))))))

;;; ---- clicks and typing -------------------------------------------------------------------------------------------

(defun ap-message-hook (msg hwnd wp lp)
  "Back, a bar menu, a compose bar's Send (or Enter in it), a form's Save and Cancel; a table's filter, options and
   placeholder; a pane's buttons and its hex dump scrolled; the status bar's button; an invoice's."
  (declare (ignore hwnd))
  (when (and (= msg #x111) (plusp lp))
    (let ((code (hi16 wp)))
      (cond ((and (zerop code) (gethash lp *ap-backs*)) (ap-back (gethash lp *ap-backs*)) t)
            ((gethash lp *ap-tab-views*)
             (destructuring-bind (tab . role) (gethash lp *ap-tab-views*) (ap-tab-changed tab role lp code)) t)
            ((gethash lp *ap-pane-views*)
             (destructuring-bind (p . role) (gethash lp *ap-pane-views*) (ap-pane-pressed p role lp code)) t)
            ((and (zerop code) (gethash lp *ap-status-buttons*)) (ap-status-pressed (gethash lp *ap-status-buttons*)) t)
            ((and (zerop code) (gethash lp *ap-invoice-buttons*))
             (destructuring-bind (hd . role) (gethash lp *ap-invoice-buttons*) (ap-invoice-pressed hd role)) t)
            ((and (zerop code) (gethash lp *ap-menus*)) (ap-menu-click lp) t)
            ((and (zerop code) (gethash lp *ap-form-buttons*))
             (destructuring-bind (f . saved) (gethash lp *ap-form-buttons*) (ap-form-close f saved)) t)
            ((gethash lp *ap-composes*)
             (let ((handle (gethash lp *ap-composes*)))
               (cond ((zerop code) (ap-compose-send handle) t)                                 ; Send
                     ((= code #x300)                                                          ; EN_CHANGE: Enter?
                      (when (find #\Newline (window-text lp)) (ap-compose-send handle))
                      t))))))))

(pushnew 'ap-message-hook *message-hooks*)

;;; ---- the app's folder and the time zone --------------------------------------------------------------------------

(defun ap-documents ()
  "The app's Documents: app-folder\\Documents (so a Library beside it, as an app's, is app-folder\\Library)."
  (let ((dir (concatenate 'string (app-folder) "\\Documents")))
    (c *create-directory* (wide1 dir) 0)
    (substitute #\/ #\\ dir)))

(defun ap-utc-offset ()
  "Seconds east of UTC now (GetTimeZoneInformation: UTC = local + Bias, and the standard or daylight bias)."
  (let* ((tz (modus-int::w32-alloc 172)) (kind (logand (c *ap-get-time-zone* tz) #xFFFFFFFF))
         (bias (+ (s32 (peek32 tz)) (s32 (peek32 (+ tz (if (= kind 2) 168 84)))))))
    (modus-int::w32-free tz 172)
    (* -60 bias)))

;;; ---- the calls -----------------------------------------------------------------------------------------------------

(defswift "app_nav_present" (a n) (ap-nav-present (utf8-text a n)))
;; the window's root navigation: on a desktop window, the same as one over it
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
(defswift "app_path_title" (h a n) (ap-set-title h (xb-path-text (term-arg a n))))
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
  (with-ap-tab (tab table) (setf (ap-tab-empty-spec tab) (term-arg a n)) (ap-sync (ap-tab-screen tab))))
(defswift "app_table_info" (table a n)
  (with-ap-tab (tab table)
    (let ((text (xa-symbols-plain (utf8-text a n))))
      (setf (ap-tab-info-text tab) text)
      (ap-text (ap-tab-info tab) text))
    (ap-sync (ap-tab-screen tab))))
(defswift "app_table_options" (table a n)
  (with-ap-tab (tab table)
    (let ((items (term-arg a n))) (setf (ap-tab-options-items tab) (if (listp items) items '())))
    (ap-sync (ap-tab-screen tab))))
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
    (ap-sync (ap-tab-screen tab))))
(defswift "app_table_actions" (table a n)
  ;; a row's right-click menu; a choice is (:rowaction table (action row))
  (with-ap-tab (tab table)
    (let ((actions (term-arg a n)))
      (setf (choice-list-actions (ctl-data (ctl-of table)))
            (mapcar (lambda (it) (or (getf it :title) "")) (if (listp actions) actions '()))))))
(defswift "app_table_refresh" (table)
  ;; Refresh in the table's right-click menus: a (:refresh table)
  (with-ap-tab (tab table) (setf (choice-list-refresh (ctl-data (ctl-of table))) t)))
(defswift "app_table_refresh_end" (table) (declare (ignore table)) 0)
(defswift "app_table_scroll_end" (table animated) (declare (ignore animated)) (ap-table-scroll-end table))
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
(defswift "app_compose" (h a n) (ap-compose h))
(defswift "app_form" (ta tn sa sn) (ap-form-new (utf8-text ta tn) (utf8-text sa sn)))
(defswift "app_form_field" (f a n) (ap-form-field f (term-arg a n)))
(defswift "app_form_note" (f a n) (ap-form-note f (utf8-text a n)))
(defswift "app_form_show" (f) (ap-form-show f))
(defswift "app_form_button" (f a n)
  ;; a button in the form (XAML's, win-ui-xaml-app.lisp); its tap a :tap.  The Win32 form does not show it yet.
  (let ((form (ap-form-of f)))
    (if form
        (let ((hd (new-handle (make-ctl :kind :app-form-button))))
          (setf (ap-form-buttons form) (append (ap-form-buttons form) (list (cons (utf8-text a n) hd))))
          hd)
        0)))
;; alerts with fields: XAML's dialog (win-ui-xaml.lisp) where Windows hosts it, else a message box -- OK the first
;; choice that is not the cancel, Cancel the cancel, the fields as they were
(defswift "app_alert" (ta tn ma mn sheet)
  (new-handle (make-ctl :kind :alert :data (list (utf8-text ta tn) (utf8-text ma mn) '() (not (eql sheet 0)) '() t))))
(defswift "app_alert_action" (h a n style)
  (let ((d (ctl-data (ctl-of h))))
    (setf (third d) (append (third d) (list (cons (utf8-text a n) style))))
    (1- (length (third d)))))
(defswift "app_alert_field" (h pa pn ta tn secure)
  (let ((d (ctl-data (ctl-of h))))
    (setf (fifth d) (append (fifth d) (list (list (utf8-text pa pn) (utf8-text ta tn) (not (eql secure 0))))))
    1))
(defswift "app_alert_show" (h)
  (if *xaml*
      (funcall 'xaml-alert-present h)
      (destructuring-bind (title message actions sheet fields app) (ctl-data (ctl-of h))
        (declare (ignore sheet app))
        (let* ((cancel (position 1 actions :key #'cdr))
               (choice (position-if-not (lambda (style) (eql style 1)) actions :key #'cdr))
               (texts (mapcar #'second fields)))
          (unlock-pointer)
          (ui-post *message-box* (list *hwnd*
                                       (lambda (mem) (wide-at mem message))
                                       (lambda (mem) (wide-at (+ mem #x1000) title))
                                       (if (and cancel choice) #x41 #x40))     ; ICONINFORMATION | OKCANCEL / OK
                   (lambda (r mem)
                     (declare (ignore mem))
                     (ui-event (list :alert h (cons (or (if (= (logand r #xFFFFFFFF) 1) choice cancel) choice 0)
                                                    texts))))
                   #x1F00)
          1))))
(defswift "app_documents" (buf cap) (answer-text (ap-documents) buf cap))
(defswift "app_utc_offset" () (+ 86400 (ap-utc-offset)))

;;; ---- files, pictures, names: the calls a phone's app makes beside its screens --------------------------------------
;;;
;;; A file's size and time (GetFileAttributesExW; the time in seconds since 1970), its time set (SetFileTime); a
;;; picture decoded and scaled by WIC -- what ImageIO is on Apple's -- as pixels or a JPEG; a name resolved
;;; (getaddrinfo); sharing a file (below, after printing).  WIC's IWICImagingFactory: 3
;;; CreateDecoderFromFilename, 8 CreateEncoder, 10 CreateFormatConverter, 11 CreateBitmapScaler, 14 CreateStream;
;;; IWICBitmapDecoder 13 GetFrame; IWICBitmapSource 3 GetSize, 7 CopyPixels; the scaler's and the converter's 8
;;; Initialize.

(defconstant +unix-epoch-ft+ 116444736000000000 "1970-01-01 as a FILETIME (100 ns since 1601).")

(defun ap-file-stamp (path)
  "PATH's (values size seconds-since-1970), or NIL."
  (let ((d (area 5)))
    (zero d 40)
    (unless (zerop (c (modus-int::w32-proc "kernel32.dll" "GetFileAttributesExW") (wide1 (substitute #\\ #\/ path)) 0 d))
      (let ((ft (+ (peek32 (+ d 20)) (ash (peek32 (+ d 24)) 32))))
        (values (+ (peek32 (+ d 32)) (ash (peek32 (+ d 28)) 32))
                (max 1 (floor (- ft +unix-epoch-ft+) 10000000)))))))

(defun ap-set-mtime (path seconds)
  (let ((h (c (modus-int::w32-proc "kernel32.dll" "CreateFileW") (wide1 (substitute #\\ #\/ path))
              #x100 7 0 3 #x02000000 0)))                    ; FILE_WRITE_ATTRIBUTES, share all, OPEN_EXISTING
    (if (member (logand h #xFFFFFFFFFFFFFFFF) '(0 #xFFFFFFFFFFFFFFFF))
        0
        (let ((ft (cell 2)))
          (poke64 ft (+ +unix-epoch-ft+ (* seconds 10000000)))
          (prog1 (if (zerop (c (modus-int::w32-proc "kernel32.dll" "SetFileTime") h 0 0 ft)) 0 1)
            (c (modus-int::w32-proc "kernel32.dll" "CloseHandle") h))))))

(defun ap-picture (path max-side f)
  "The picture at PATH decoded by WIC and scaled to fit MAX-SIDE (never up): (F wic source w h), source an
   IWICBitmapSource of premultiplied BGRA; NIL when it does not decode."
  (let ((wic (co-make "CACAF262-9370-4615-A13B-9F5539DA4C0A" "EC5EC8A9-C395-4314-9C77-54D7A935FF70"))
        (dec 0) (frame 0) (scaler 0) (conv 0))
    (unwind-protect
         (when (and (plusp wic)
                    (not (failed-p (m wic 3 (wide1 (substitute #\\ #\/ path)) 0 #x80000000 0 (out0))))
                    (plusp (setf dec (peek64 (cell 0))))
                    (not (failed-p (m dec 13 0 (out0)))) (plusp (setf frame (peek64 (cell 0)))))
           (m frame 3 (cell 1) (cell 2))
           (let* ((w0 (peek32 (cell 1))) (h0 (peek32 (cell 2)))
                  (k (min 1 (/ max-side (max 1 w0 h0))))
                  (w (max 1 (round (* w0 k)))) (h (max 1 (round (* h0 k)))))
             (when (and (not (failed-p (m wic 11 (out0)))) (plusp (setf scaler (peek64 (cell 0))))
                        (not (failed-p (m scaler 8 frame w h 3)))                         ; Fant
                        (not (failed-p (m wic 10 (out0)))) (plusp (setf conv (peek64 (cell 0))))
                        (not (failed-p (m conv 8 scaler (guid-at (area 3) "6FDDC324-4E03-4BFE-B185-3D77768DC910")
                                          0 0 0 0))))                                    ; 32bppPBGRA
               (funcall f wic conv w h))))
      (dolist (o (list conv scaler frame dec wic)) (release o)))))

(defun ap-thumbnail (path max-side buf cap bg)
  "PATH's picture fit in MAX-SIDE over BG (#xRRGGBB), into BUF as B G R x bytes: (w << 16) | h, or 0."
  (or (ap-picture path max-side
                  (lambda (wic src w h)
                    (declare (ignore wic))
                    (when (<= (* 4 w h) cap)
                      (let ((px (modus-int::w32-alloc (* 4 w h)))
                            (out (make-array (* 4 w h) :element-type '(unsigned-byte 8))))
                        (unwind-protect
                             (unless (failed-p (m src 7 0 (* 4 w) (* 4 w h) px))
                               (let ((br (ldb (byte 8 16) bg)) (bgg (ldb (byte 8 8) bg)) (bb (ldb (byte 8 0) bg)))
                                 (dotimes (i (* w h))
                                   (let* ((a (+ px (* 4 i))) (alpha (peek8 (+ a 3))) (rest (- 255 alpha)))
                                     ;; premultiplied over the background
                                     (setf (aref out (* 4 i)) (min 255 (+ (peek8 a) (round (* bb rest) 255)))
                                           (aref out (+ (* 4 i) 1)) (min 255 (+ (peek8 (+ a 1)) (round (* bgg rest) 255)))
                                           (aref out (+ (* 4 i) 2)) (min 255 (+ (peek8 (+ a 2)) (round (* br rest) 255)))
                                           (aref out (+ (* 4 i) 3)) 255))))
                               (put-bytes buf out)
                               (logior (ash w 16) h))
                          (modus-int::w32-free px (* 4 w h)))))))
      0))

(defun ap-image-jpeg (path max-side out)
  "PATH's picture fit in MAX-SIDE, written to OUT as a JPEG (WIC's default quality): the bytes written, or 0."
  (or (ap-picture path max-side
                  (lambda (wic src w h)
                    (let ((stream 0) (enc 0) (frame 0) (ok nil))
                      (when (and (not (failed-p (m wic 14 (out0)))) (plusp (setf stream (peek64 (cell 0))))
                                 (not (failed-p (m stream 15 (wide1 (substitute #\\ #\/ out)) #x40000000)))
                                 (not (failed-p (m wic 8 (guid-at (area 2) "19E4A5AA-5662-4FC5-A0C0-1758028E1057") 0 (out0))))
                                 (plusp (setf enc (peek64 (cell 0))))
                                 (not (failed-p (m enc 3 stream 2)))
                                 (progn (poke64 (cell 1) 0) (not (failed-p (m enc 10 (out0) (cell 1)))))
                                 (plusp (setf frame (peek64 (cell 0)))))
                        (let ((props (peek64 (cell 1))))
                          (setf ok (and (not (failed-p (m frame 3 props)))
                                        (not (failed-p (m frame 4 w h)))
                                        (progn (guid-at (area 3) "6FDDC324-4E03-4BFE-B185-3D77768DC90F") (m frame 6 (area 3)) t)
                                        (not (failed-p (m frame 11 src 0)))
                                        (not (failed-p (m frame 12)))
                                        (not (failed-p (m enc 11)))))
                          (release props)))
                      (dolist (o (list frame enc stream)) (release o))
                      (and ok (or (ap-file-stamp out) 0)))))
      0))

(defun ap-resolve (name)
  "NAME's IPv4 address (getaddrinfo), dotted, or \"\"."
  (let ((hints (area 6)) (res (cell 3)))
    (zero hints 48) (poke32 (+ hints 4) 2) (poke32 (+ hints 8) 1)              ; AF_INET, SOCK_STREAM
    (poke64 res 0)
    (let ((ascii (ascii1 name)))
      (if (/= 0 (logand (c (modus-int::w32-proc "ws2_32.dll" "getaddrinfo") ascii 0 hints res) #xFFFFFFFF))
          ""
          (let* ((ai (peek64 res)) (sa (peek64 (+ ai 32))))
            (prog1 (format nil "~D.~D.~D.~D" (peek8 (+ sa 4)) (peek8 (+ sa 5)) (peek8 (+ sa 6)) (peek8 (+ sa 7)))
              (c (modus-int::w32-proc "ws2_32.dll" "freeaddrinfo") ai)))))))

(defswift "app_file_stamp" (a n) (or (nth-value 1 (ap-file-stamp (utf8-text a n))) 0))
(defswift "app_file_size" (a n) (or (ap-file-stamp (utf8-text a n)) 0))
(defswift "app_set_mtime" (a n seconds) (ap-set-mtime (utf8-text a n) seconds))
(defswift "app_thumbnail" (a n max-side buf cap bg) (ap-thumbnail (utf8-text a n) max-side buf cap bg))
(defswift "app_image_jpeg" (a n max-side oa on quality)
  (declare (ignore quality))
  (ap-image-jpeg (utf8-text a n) max-side (utf8-text oa on)))
(defswift "app_resolve" (a n)
  ;; answered at once (the resolver's wait is short), the event after the handle is back
  (let ((h (new-handle (make-ctl :kind :resolve))))
    (ui-event (list :resolved h (ap-resolve (utf8-text a n))))
    h))
(defswift "app_share_file" (a n) (share-file (utf8-text a n)))
(defswift "app_quit" () (sb-ext:exit :code 0))
(defswift "app_orientation" (which) (declare (ignore which)) 0)         ; a window turns with its screen
(defswift "print_window" (a n) (if (print-window-picture (utf8-text a n)) 1 0))
;; a watch's heart rate: no sensor here; the state says so (0, unavailable)
(defswift "heart_rate" () 0)
(defswift "heart_start" () 0)
(defswift "heart_state" () 0)

;;; ---- printing the window ---------------------------------------------------------------------------------------------
;;;
;;; PRINT_WINDOW: the window's picture, as it looks (CALL-WITH-WINDOW-PIXELS), through Windows' Print dialog, fitted to
;;; the page and centred -- landscape when the window is wider than tall, as the Mac's print panel is set.  The
;;; dialog starts from the default printer with that orientation (a first PrintDlg, no dialog, for its settings).
;;; VESSEL_PRINT_TO=FILE (or *PRINT-TO*) prints to the default printer into FILE with no dialog (Microsoft Print to
;;; PDF writes a PDF there): for a test.

(defvar *print-to* nil "A file the window is printed into, by the default printer and with no dialog; NIL: ask.")

(defun %w32 (fn &rest args) (values (apply #'modus-int::w32-call* :u64 fn args)))
(defun %w32-int (fn &rest args) (values (apply #'modus-int::w32-call* :s32 fn args)))

(defun print-window-picture (title)
  "The window's picture printed, titled TITLE (\"\": Window).  T if it was sent to a printer."
  (let ((to (or *print-to* (modus-int::%cli-getenv "VESSEL_PRINT_TO"))) (pd (modus-int::w32-alloc 120)) (dc 0) (ok nil))
    (when (and to (zerop (length to))) (setq to nil))
    (unwind-protect
         (multiple-value-bind (w h) (hwnd-size *hwnd*)
           (when (and (plusp w) (plusp h))
             ;; the default printer's settings, landscape for a wide window
             (poke32 pd 120) (poke64 (+ pd 8) *hwnd*) (poke32 (+ pd 40) #x400)          ; PD_RETURNDEFAULT
             (when (/= 0 (%w32-int "comdlg32.dll!PrintDlgW" pd))
               (let ((mode (peek64 (+ pd 16))))
                 (unless (zerop mode)
                   (let ((dm (%w32 "kernel32.dll!GlobalLock" mode)))
                     (poke32 (+ dm 72) (logior (peek32 (+ dm 72)) 1))                  ; DM_ORIENTATION
                     (poke16 (+ dm 76) (if (> w h) 2 1))                               ; landscape, portrait
                     (%w32 "kernel32.dll!GlobalUnlock" mode))))
               (setq dc (if to
                            (print-dc-of pd)
                            (progn (poke32 (+ pd 40) (logior #x100 #x8 #x4))          ; RETURNDC NOPAGENUMS NOSELECTION
                                   (poke16 (+ pd 52) 1)                                ; one copy
                                   (if (/= 0 (%w32-int "comdlg32.dll!PrintDlgW" pd)) (peek64 (+ pd 32)) 0))))
               (unless (zerop dc)
                 (setq ok (print-picture dc (if (plusp (length title)) title "Window") to))))))
      (unless (zerop dc) (%w32 "gdi32.dll!DeleteDC" dc))
      (dolist (off '(16 24)) (let ((g (peek64 (+ pd off)))) (unless (zerop g) (%w32 "kernel32.dll!GlobalFree" g))))
      (modus-int::w32-free pd 120))
    ok))

(defun print-dc-of (pd)
  "A DC for the printer PD's DEVNAMES and DEVMODE name, made without a dialog."
  (let ((names (peek64 (+ pd 24))) (mode (peek64 (+ pd 16))))
    (if (zerop names)
        0
        (let* ((dn (%w32 "kernel32.dll!GlobalLock" names))
               (dm (if (zerop mode) 0 (%w32 "kernel32.dll!GlobalLock" mode)))
               (dc (%w32 "gdi32.dll!CreateDCW" (+ dn (* 2 (peek16 dn))) (+ dn (* 2 (peek16 (+ dn 2)))) 0 dm)))
          (%w32 "kernel32.dll!GlobalUnlock" names)
          (unless (zerop mode) (%w32 "kernel32.dll!GlobalUnlock" mode))
          dc))))

(defun print-picture (dc title to)
  "The window's picture on one page of DC, fitted and centred; the document TITLE, into the file TO if given."
  (call-with-window-pixels
   *hwnd*
   (lambda (bits w h)
     (let ((di (modus-int::w32-alloc 40)) (bmi (modus-int::w32-alloc 64))
           (name (modus-int::w32-alloc (* 2 (1+ (length title)))))
           (out (and to (modus-int::w32-alloc (* 2 (1+ (length to)))))))
       (unwind-protect
            (progn
              (wide-at name title) (when out (wide-at out (substitute #\\ #\/ to)))
              (poke32 di 40) (poke64 (+ di 8) name) (poke64 (+ di 16) (or out 0))
              (poke32 bmi 40) (poke32 (+ bmi 4) w) (poke32 (+ bmi 8) (- h)) (poke16 (+ bmi 12) 1) (poke16 (+ bmi 14) 32)
              (let* ((pw (%w32-int "gdi32.dll!GetDeviceCaps" dc 8)) (ph (%w32-int "gdi32.dll!GetDeviceCaps" dc 10))
                     (scale (min (/ pw w) (/ ph h))) (dw (floor (* w scale))) (dh (floor (* h scale))))
                (and (plusp (%w32-int "gdi32.dll!StartDocW" dc di))
                     (plusp (%w32-int "gdi32.dll!StartPage" dc))
                     (progn (%w32 "gdi32.dll!SetStretchBltMode" dc 4)                    ; HALFTONE
                            (%w32 "gdi32.dll!StretchDIBits" dc (floor (- pw dw) 2) (floor (- ph dh) 2) dw dh
                                  0 0 w h bits bmi 0 #xCC0020)
                            t)
                     (plusp (%w32-int "gdi32.dll!EndPage" dc))
                     (plusp (%w32-int "gdi32.dll!EndDoc" dc)))))
         (modus-int::w32-free di 40) (modus-int::w32-free bmi 64)
         (modus-int::w32-free name (* 2 (1+ (length title))))
         (when out (modus-int::w32-free out (* 2 (1+ (length to))))))))))

;;; ---- sharing a file ----------------------------------------------------------------------------------------------------
;;;
;;; APP_SHARE_FILE: Windows' share sheet (DataTransferManager, for this window through IDataTransferManagerInterop) with
;;; the file in it, then (:share h 1) once an app is chosen to take it.  The sheet wants the file as a list of storage
;;; items, which WinRT makes only by listing a folder: so the file gets a folder of its own (a hard link to it, or a
;;; copy) and the folder's items are what is shared.  Where Windows has no share sheet (Server: the call succeeds and
;;; nothing asks for the data), Explorer is opened with the file selected, after 1.5 s, and (:share h 0).

(defparameter +dtm+ "Windows.ApplicationModel.DataTransfer.DataTransferManager")
(defparameter +dtm-interop-iid+ "3A3DCD6C-3EAB-43DC-BCDE-45671CE800C8")
(defvar *dtm* nil "this window's DataTransferManager (its handlers on), once there is one")
(defvar *dtm-interop* nil "IDataTransferManagerInterop, once asked for")
(defvar *share* nil "the share being asked for: (handle items name asked-p)")

(defun share-explorer (path)
  "Explorer, PATH selected in its folder: to send on from there."
  (c (modus-int::w32-proc "shell32.dll" "ShellExecuteW") 0 (wide1 "open") (wide2 "explorer.exe")
     (wide-at (+ *cb* #x4800) (format nil "/select,\"~A\"" (substitute #\\ #\/ path))) 0 1))

(defun share-dtm ()
  "The window's DataTransferManager, its DataRequested and TargetApplicationChosen handled (once); 0 if none."
  (or *dtm*
      (let ((interop (setf *dtm-interop* (or *dtm-interop* (ignore-errors (modus-int::%wrt-factory +dtm+ +dtm-interop-iid+))))))
        (if (null interop)
            0
            (multiple-value-bind (hr err dtm)
                (modus-int::w32-com-call interop 3 *hwnd* (list :guid (modus-int::wrt-iid "Windows.ApplicationModel.DataTransfer.IDataTransferManager"))
                                         '(:out :ptr))
              (declare (ignore err))
              (if (or (not (modus-int::w32-succeeded-p hr)) (zerop dtm))
                  0
                  (progn
                    (modus-int::wrt-declare dtm "Windows.ApplicationModel.DataTransfer.IDataTransferManager")
                    (modus-int::wrt-on dtm "DataRequested" (list :fn 0 (lambda (args d) (declare (ignore d)) (share-requested args)) nil))
                    (modus-int::wrt-on dtm "TargetApplicationChosen"
                                       (list :fn 0 (lambda (args d) (declare (ignore args d))
                                                     (when *share* (ui-event (list :share (first *share*) 1)) (setf *share* nil)))
                                             nil))
                    (setf *dtm* dtm))))))))

(defun share-requested (args)
  "The sheet asks for the data: the file's name as the title, the file as the one storage item."
  (when *share*
    (destructuring-bind (h items name asked) *share*
      (declare (ignore h asked))
      (setf (fourth *share*) t)
      (let* ((req (modus-int::wrt-get args "Request")) (data (modus-int::wrt-get req "Data"))
             (props (modus-int::wrt-get data "Properties")))
        (modus-int::wrt-set props "Title" name)
        (modus-int::wrt-send data "SetStorageItems" items)
        (mapc #'modus-int::wrt-unref (list props data req))))))

(defun share-folder (path h)
  "A new folder holding PATH (a hard link, else a copy): its path, or NIL."
  (let* ((name (let ((k (position-if (lambda (c) (member c '(#\/ #\\))) path :from-end t))) (if k (subseq path (1+ k)) path)))
         (temp (or (modus-int::%cli-getenv "TEMP") "C:/Windows/Temp"))
         (dir (format nil "~a\\vessel-share-~d" (substitute #\\ #\/ temp) h))
         (to (format nil "~a\\~a" dir name)) (from (substitute #\\ #\/ path)))
    (modus-int::w32-call* :s32 "kernel32.dll!CreateDirectoryW" dir 0)
    (modus-int::w32-call* :s32 "kernel32.dll!DeleteFileW" to)                  ; an earlier share's, with this handle
    (when (or (/= 0 (modus-int::w32-call* :s32 "kernel32.dll!CreateHardLinkW" to from 0))
              (/= 0 (modus-int::w32-call* :s32 "kernel32.dll!CopyFileW" from to 0)))
      (values dir name))))

(defun share-items (path h fn)
  "FN with the storage items of a folder holding only PATH (an IVectorView of one) and its name; NIL if it fails."
  (multiple-value-bind (dir name) (share-folder path h)
    (if (null dir)
        (funcall fn nil name)
        (let ((op (ignore-errors (modus-int::wrt-static "Windows.Storage.StorageFolder" "GetFolderFromPathAsync" dir))))
          (if (null op)
              (funcall fn nil name)
              (when-done op (lambda (ok folder)
                              (if (or (not ok) (zerop folder))
                                  (funcall fn nil name)
                                  (let ((op2 (modus-int::wrt-send folder "GetItemsAsync")))
                                    (modus-int::wrt-unref folder)
                                    (when-done op2 (lambda (ok items)
                                                    (funcall fn (and ok (/= items 0)
                                                                     (modus-int::wrt-declare
                                                                      items "Windows.Foundation.Collections.IVectorView`1<Windows.Storage.IStorageItem>"))
                                                             name))))))))))))

(defun share-file (path)
  (let ((h (new-handle (make-ctl :kind :share))))
    (share-items path h
                 (lambda (items name)
                   (let ((dtm (if items (share-dtm) 0)))
                     (if (zerop dtm)
                         (progn (share-explorer path) (ui-event (list :share h 0)))
                         (progn
                           (setf *share* (list h items name nil))
                           (modus-int::w32-com-call *dtm-interop* 4 *hwnd*)          ; ShowShareUIForWindow
                           (after 1.5 (lambda ()
                                        (when (and *share* (eql (first *share*) h) (not (fourth *share*)))
                                          (setf *share* nil)
                                          (share-explorer path)
                                          (ui-event (list :share h 0))))))))))
    h))
