;;;; win-ui-app.lisp -- the native app layer (ios-native.lisp's kiln-native, Native.swift's app_* calls) on Windows: a
;;;; navigation stack with its bar, screens, tables, a compose bar, forms.  What an ordinary phone app is built of
;;;; (chirp's chat), on top of win-host.lisp and the widget files (the list is win-ui-choices' ListView, the menus its
;;;; popup).  Loaded by (vessel-windows:load-widgets).
;;;;
;;;; THE LAYOUT.  A navigation (app_nav_present) fills the window: a bar along the top -- the back button when a
;;;; screen is pushed, the screen's bar buttons left and right, its title between -- and the screens under it, one
;;;; shown at a time.  Every view is a child of the main window, placed absolutely; a screen is the views it made, and
;;;; pushing hides the one under it.  A table fills its screen (less the compose bar, if it has one).
;;;;
;;;; Events, as Native.swift sends them: a bar button's :tap; a bar menu's (:menu button id); a table row's
;;;; (:select table index); the compose bar's (:compose compose text); a form's (:form form (1 value ...)) on Save,
;;;; (:form form (0)) on Cancel; back is (:pop screen).
;;;;
;;;; Approximated: no slide animations; a table row shows "title -- subtitle" on one line; the compose bar has no
;;;; placeholder (a multi-line edit, so Enter sends, takes none); SF Symbols in bar buttons are a few glyphs or the
;;;; name.

(in-package #:vessel-windows)

(defvar *ap-get-window-rect* (modus-int::w32-proc "user32.dll" "GetWindowRect"))
(defvar *ap-get-time-zone* (modus-int::w32-proc "kernel32.dll" "GetTimeZoneInformation"))

(defparameter *ap-background* #x16181c)
(defparameter *ap-bar-colour* #x1f2a38)
(defparameter *ap-bar-h* 48)
(defparameter *ap-compose-h* 48)

(defstruct ap-nav bg bar title back (screens '()) root handle)
(defstruct ap-screen nav handle (title "") (views '()) (left '()) (right '()) table compose empty (empty-text nil))

(defun ap-points (pixels) (round (* pixels 96) *dpi*))
(defun ap-size () (multiple-value-bind (w h) (hwnd-size *hwnd*) (values (ap-points w) (ap-points h))))

(defun ap-view (class text style x y w h)
  "A child of the main window at X Y W H points, above what is there."
  (let ((hw (child class text style x y w h)))
    (raise hw)
    hw))

(defun ap-show (hwnds on) (dolist (hw hwnds) (u *show-window* hw (if on 5 0))))

(defun ap-drop (hwnd)
  (let ((h (gethash hwnd *by-hwnd*)))
    (when h (remhash h *ctls*) (remhash h *on-remove*))
    (remhash hwnd *by-hwnd*)
    (u *destroy-window* hwnd)))

(defun ap-glyph (name)
  "An SF Symbol's name as a bar button's text: a glyph for the common ones, else the name."
  (cond ((string= name "xmark") (string (code-char #x2715)))
        ((string= name "ellipsis") (string (code-char #x22EF)))
        ((string= name "plus") "+")
        ((string= name "chevron.left") (string (code-char #x2039)))
        ((search "gear" name) (string (code-char #x2699)))
        (t name)))

;;; ---- the navigation ------------------------------------------------------------------------------------------------

(defun ap-top (nav) (first (ap-nav-screens nav)))

(defun ap-relayout-bar (nav)
  "The top screen's title, and its bar buttons, on the bar; back when there is a screen under it."
  (let ((s (ap-top nav)))
    (when s
      (ui-post *set-window-text* (list (ap-nav-title nav) (lambda (mem) (wide-at mem (ap-screen-title s))))
               (lambda (r mem) r mem) (* 4 (+ 1 (length (ap-screen-title s)))))
      (u *show-window* (ap-nav-back nav) (if (rest (ap-nav-screens nav)) 5 0)))))

(defun ap-screen-new (nav title)
  "A screen on NAV, shown, the one under it hidden: its handle."
  (let ((under (ap-top nav))
        (s (make-ap-screen :nav nav :title title)))
    (when under
      (ap-show (append (ap-screen-views under) (ap-screen-left under) (ap-screen-right under)) nil))
    (push s (ap-nav-screens nav))
    (setf (ap-screen-handle s) (new-handle (make-ctl :kind :app-screen :data s)))
    (ap-relayout-bar nav)
    (ap-screen-handle s)))

(defun ap-pop (nav)
  "The top screen goes, and the one under it shows again: (:pop screen)."
  (let ((s (pop (ap-nav-screens nav))))
    (when s
      (dolist (hw (append (ap-screen-views s) (ap-screen-left s) (ap-screen-right s))) (ap-drop hw))
      (remhash (ap-screen-handle s) *ctls*)
      (let ((under (ap-top nav)))
        (when under (ap-show (append (ap-screen-views under) (ap-screen-left under) (ap-screen-right under)) t)
              (ap-table-refresh-empty under)))
      (ap-relayout-bar nav)
      (ui-event (list :pop (ap-screen-handle s))))))

(defun ap-nav-present (title)
  (multiple-value-bind (w h) (ap-size)
    (let* ((bg (funcall (gethash "ui_panel_new" *swift*) 0 0 w h *ap-background*))
           (bar (funcall (gethash "ui_panel_new" *swift*) 0 0 w *ap-bar-h* *ap-bar-colour*))
           (title-hw (ap-view "STATIC" "" #x201 80 0 (- w 160) *ap-bar-h*))           ; SS_CENTER|SS_CENTERIMAGE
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
      (loop while (ap-nav-screens nav)
            do (let ((s (pop (ap-nav-screens nav))))
                 (dolist (hw (append (ap-screen-views s) (ap-screen-left s) (ap-screen-right s))) (ap-drop hw))
                 (remhash (ap-screen-handle s) *ctls*)))
      (remhash (ap-nav-back nav) *ap-backs*)
      (dolist (hw (list (ap-nav-back nav) (ap-nav-title nav))) (ap-drop hw))
      (dolist (p (list (ap-nav-bar nav) (ap-nav-bg nav))) (ap-drop (ctl-hwnd (ctl-of p))) (remhash p *ctls*))
      (remhash h *ctls*)))
  0)

(defun ap-set-title (h title)
  (let ((s (ap-screen-of h)))
    (when s
      (setf (ap-screen-title s) title)
      (when (eq s (ap-top (ap-screen-nav s))) (ap-relayout-bar (ap-screen-nav s)))))
  0)

;;; ---- bar buttons and bar menus ----------------------------------------------------------------------------------------

(defvar *ap-menus* (make-hash-table) "A bar menu's button hwnd -> (handle items).")

(defun ap-bar-slot (s right)
  "Where SCREEN's next bar button goes: (x y), from the left after back, or from the right edge."
  (multiple-value-bind (w h) (ap-size)
    (declare (ignore h))
    (let ((k (length (if right (ap-screen-right s) (ap-screen-left s)))))
      (if right
          (list (- w 8 (* 48 (1+ k))) 8)
          (list (+ (if (rest (ap-nav-screens (ap-screen-nav s))) 88 8) (* 48 k)) 8)))))

(defun ap-bar-button (h text right)
  (let ((s (ap-screen-of h)))
    (if (null s)
        0
        (destructuring-bind (x y) (ap-bar-slot s right)
          (let ((hw (ap-view "BUTTON" (ap-glyph text) 0 x y 40 32)))
            (if right (push hw (ap-screen-right s)) (push hw (ap-screen-left s)))
            (new-handle (make-ctl :kind :button :hwnd hw)))))))

(defun ap-bar-menu (h spec)
  (let* ((s (ap-screen-of h))
         (b (and s (ap-bar-button h (or (getf spec :symbol) "ellipsis") (getf spec :right)))))
    (when (and b (plusp b))
      (setf (gethash (ctl-hwnd (ctl-of b)) *ap-menus*) (list b (getf spec :items))))
    (or b 0)))

(defun ap-menu-click (hw)
  "A bar menu's button: its items as a popup under it; the one chosen is (:menu button id)."
  (destructuring-bind (b items) (gethash hw *ap-menus*)
    (let ((r (area 6)))
      (c *ap-get-window-rect* hw r)
      (choice-popup (mapcar (lambda (it) (or (getf it :title) "")) items)
                    (s32 (peek32 r)) (s32 (peek32 (+ r 12)))
                    (lambda (index)
                      (when index (ui-event (list :menu b (getf (nth index items) :id)))))))))

;;; ---- tables --------------------------------------------------------------------------------------------------------

(defun ap-content (s)
  "SCREEN's content area, (x y w h) in points: under the bar, above its compose bar."
  (declare (ignore s))
  (multiple-value-bind (w h) (ap-size)
    (list 0 *ap-bar-h* w (- h *ap-bar-h*))))

(defun ap-table (h plain)
  (declare (ignore plain))
  (let ((s (ap-screen-of h)))
    (if (null s)
        0
        (destructuring-bind (x y w hh) (ap-content s)
          (let* ((table (list-new x y w (- hh (if (ap-screen-compose s) *ap-compose-h* 0))))
                 (hw (ctl-hwnd (ctl-of table))))
            (raise hw)
            (push hw (ap-screen-views s))
            (setf (ap-screen-table s) table
                  (gethash table *ap-table-screens*) s)
            table)))))

(defvar *ap-table-screens* (make-hash-table) "A table's handle -> its screen.")
(defvar *ap-rows* (make-hash-table) "A table's handle -> how many rows it has.")

(defun ap-table-set (table rows)
  (list-set-data table (token (vector rows)) 1)
  (setf (gethash table *ap-rows*) (length rows))
  (let ((s (gethash table *ap-table-screens*))) (when s (ap-table-refresh-empty s)))
  0)

(defun ap-table-refresh-empty (s)
  "The empty-state text over SCREEN's table while it has no rows."
  (let ((table (ap-screen-table s)) (empty (ap-screen-empty s)))
    (when (and table empty)
      (u *show-window* empty (if (zerop (gethash table *ap-rows* 0)) 5 0)))))

(defun ap-table-empty (table spec)
  (let ((s (gethash table *ap-table-screens*)))
    (when s
      (let ((text (format nil "~A~%~%~A" (or (getf spec :title) "") (or (getf spec :message) ""))))
        (if (ap-screen-empty s)
            (ui-post *set-window-text* (list (ap-screen-empty s) (lambda (mem) (wide-at mem text)))
                     (lambda (r mem) r mem) (* 4 (+ 1 (length text))))
            (destructuring-bind (x y w hh) (ap-content s)
              (declare (ignore hh))
              (let ((hw (ap-view "STATIC" text #x1 (+ x 24) (+ y 120) (- w 48) 90)))     ; SS_CENTER
                (push hw (ap-screen-views s))
                (setf (ap-screen-empty s) hw))))
        (ap-table-refresh-empty s))))
  0)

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
            ;; the table, if made first, gives up the bottom
            (when (ap-screen-table s)
              (destructuring-bind (x yy cw ch) (ap-content s)
                (c *set-window-pos* (ctl-hwnd (ctl-of (ap-screen-table s))) 0 (px x) (px yy) (px cw)
                   (px (- ch *ap-compose-h*)) #x14)))
            handle)))))

(defun ap-compose-send (handle)
  "What the compose bar holds, sent (:compose handle text) and cleared -- unless it is only blank."
  (let* ((edit (ctl-hwnd (ctl-of handle)))
         (text (string-trim '(#\Space #\Tab #\Return #\Newline) (window-text edit))))
    (when (plusp (length text))
      (ui-event (list :compose handle (remove #\Return (substitute #\Space #\Newline text)))))
    (ui-post *set-window-text* (list edit (lambda (mem) (wide-at mem ""))) (lambda (r mem) r mem) 8)))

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
  "Back, a bar menu, a compose bar's Send (or Enter in it), a form's Save and Cancel."
  (declare (ignore hwnd))
  (when (and (= msg #x111) (plusp lp))
    (let ((code (hi16 wp)))
      (cond ((and (zerop code) (gethash lp *ap-backs*)) (ap-pop (gethash lp *ap-backs*)) t)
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
(defswift "app_nav_root" (nav) (let ((v (ap-nav-of nav))) (if v (ap-nav-root v) 0)))
(defswift "app_nav_dismiss" (nav) (ap-nav-dismiss nav))
(defswift "app_push" (nav a n) (let ((v (ap-nav-of nav))) (if v (ap-screen-new v (utf8-text a n)) 0)))
(defswift "app_pop" (nav) (let ((v (ap-nav-of nav))) (when v (ap-pop v)) 0))
(defswift "app_set_title" (h a n) (ap-set-title h (utf8-text a n)))
(defswift "app_bar_button" (h a n right) (ap-bar-button h (utf8-text a n) (eql right 1)))
(defswift "app_bar_menu" (h a n) (ap-bar-menu h (term-arg a n)))
(defswift "app_table" (h plain) (ap-table h (eql plain 1)))
(defswift "app_table_set" (table a n) (ap-table-set table (let ((v (term-arg a n))) (if (listp v) v '()))))
(defswift "app_table_empty" (table a n) (ap-table-empty table (term-arg a n)))
(defswift "app_table_scroll_end" (table animated) (ap-table-scroll-end table))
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
;; not here in Win32 yet (XAML's are win-ui-xaml-app.lisp's): no-ops, so an app's handler goes on past them
(defswift "app_table_actions" (table a n) 0)
(defswift "app_status" () 0)
(defswift "app_screen" (a n) 0)
(defswift "app_show" (nav screen) 0)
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
