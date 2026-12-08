;;;; win-ui-xaml.lisp -- the basic controls as Windows' own (XAML), where Windows will host them.
;;;;
;;;; On a Mac the controls are AppKit's; here they were Win32's common controls, which look like Windows of 2009.
;;;; Windows' current controls are XAML.  modus-winrt (modus/net/win32-winrt-bridge.lisp) calls any of them by name,
;;;; and this file makes the Swift calls' label, button, slider, switch, text field, text view, search bar, progress
;;;; bar, spinner, segmented control, picker, menu button, list, toolbar, grid, collection, tab bar, stepper, date
;;;; picker, calendar, colour well and page control XAML ones, and its alerts ContentDialogs: the same handles, frames
;;;; and events (:tap, :slider, :switch, :text, :select, :menu, :rowaction, :delete, :refresh, :step, :date, :color,
;;;; :page, :alert), so ios-swift.lisp and the apps above it do not change.  The other kinds stay Win32.  Loaded last by LOAD-WIDGETS; VESSEL_WIN_UI=win32
;;;; keeps everything Win32, and so does a Windows (or an exe without a manifest saying maxversiontested) that cannot
;;;; host XAML.
;;;;
;;;; ONE ISLAND A CONTROL.  A control is still a child window, so ui_add, ui_set_frame and ui_remove, panels, Win32
;;;; neighbours and GPU views work as before: its window is a host of this file's (DefWindowProcW its window procedure),
;;;; and in it a XAML island (DesktopWindowXamlSource) holding a Grid, painted the colour behind it, and the control.
;;;; Thirty of them cost 222 ms and 3 MB (Server 2022).
;;;;
;;;; THE THREAD.  vessel's windows belong to its windows' thread, where no Lisp runs; XAML must be made and driven on a
;;;; thread that runs Lisp, and attaches only to a window of that thread.  So the host is made here, on the app's
;;;; thread, as a child of a window of the other: PUMP already runs this thread's messages each frame, and U answers
;;;; what Windows sends this thread's windows while it waits (a minimize, say, which would otherwise hang both).

(in-package #:vessel-windows)

(defvar *xaml-host-class* nil)
(defvar *xaml-window-rgb* #x16181c "What is behind a control in the window itself: the apps' paper colour.")

(defun xaml-try ()
  "XAML for this thread, if this Windows and this exe can host it: T, or NIL (and why, with VESSEL_DEBUG)."
  (let ((env (modus-int::%cli-getenv "VESSEL_WIN_UI")))
    (when (and env (string-equal env "win32")) (return-from xaml-try nil)))
  (handler-case
      (progn
        (unless (find-package "MODUS-INT") (error "no MODUS-INT"))
        (unless (fboundp 'modus-int::wrt-new)          ; not read as ASDF:LOAD-SYSTEM: an image may have no ASDF
          (let ((load (and (find-package "ASDF") (find-symbol "LOAD-SYSTEM" "ASDF"))))
            (unless load (error "no modus-winrt, and no ASDF to load it"))
            (funcall load "modus-winrt")))
        (modus-int::wrt-ui-open)
        (modus-int::wrt-static "Windows.UI.Xaml.Hosting.WindowsXamlManager" "InitializeForCurrentThread")
        (let ((wc (area 0)) (name (modus-int::w32-alloc 64 t)))
          (zero wc 80)
          (modus-int::w32-put-wstr name "VesselXamlHost")
          (poke32 wc 80) (poke64 (+ wc 8) *def-window-proc*) (poke64 (+ wc 24) *hinst*) (poke64 (+ wc 64) name)
          (c *register-class* wc)
          (setf *xaml-host-class* name))
        t)
    (error (e)
      (when *debug* (format t "~&vessel-windows: no XAML here (~A); the controls stay Win32~%" e))
      nil)))

;;; ---- an island ------------------------------------------------------------------------------------------------------

(defun xaml-color (rgb) (list 255 (ldb (byte 8 16) rgb) (ldb (byte 8 8) rgb) (ldb (byte 8 0) rgb)))

(defun xaml-dark-p (rgb)
  (< (+ (* 299 (ldb (byte 8 16) rgb)) (* 587 (ldb (byte 8 8) rgb)) (* 114 (ldb (byte 8 0) rgb))) 128000))

(defun xaml-paint (grid rgb &optional element)
  "GRID painted RGB, its controls in the theme that reads on it -- ELEMENT's too, set on it for the popups it opens
   (a ComboBox's list, a flyout), which are not in the Grid's tree."
  (let ((brush (modus-int::wrt-new "Windows.UI.Xaml.Media.SolidColorBrush" (xaml-color rgb))))
    (modus-int::wrt-set grid "Background" brush)
    (modus-int::wrt-unref brush))
  (modus-int::wrt-set grid "RequestedTheme" (if (xaml-dark-p rgb) :dark :light))
  (when element (modus-int::wrt-set element "RequestedTheme" (if (xaml-dark-p rgb) :dark :light))))

(defun xaml-popups-theme (el)
  "The popups open over EL's island in EL's theme.  In an island a popup's content takes the application's theme
   (Windows' own setting), whatever the element that opened it asks for: so it is set on that content, as it opens
   (a ComboBox's DropDownOpened, a flyout's Opened)."
  (let ((root (modus-int::wrt-get el "XamlRoot")) (theme (modus-int::wrt-get el "RequestedTheme")))
    (unless (eql root 0)
      (let ((pops (modus-int::wrt-static "Windows.UI.Xaml.Media.VisualTreeHelper" "GetOpenPopupsForXamlRoot" root)))
        (dotimes (i (modus-int::wrt-get pops "Size"))
          (let* ((p (modus-int::wrt-send pops "GetAt" i)) (c (modus-int::wrt-get p "Child")))
            (unless (eql c 0)
              (modus-int::wrt-set c "RequestedTheme" theme)
              (modus-int::wrt-unref c))
            (modus-int::wrt-unref p)))
        (modus-int::wrt-unref pops))
      (modus-int::wrt-unref root))))

(defun xaml-island (element x y w h)
  "A host window at X Y W H (points) in the main window, holding ELEMENT; (values HOST DATA)."
  (let* ((host (c *create-window* 0 *xaml-host-class* 0 #x56000000                ; CHILD VISIBLE CLIP*
                  (px x) (px y) (px w) (px h) *hwnd* 0 *hinst* 0))
         (src (modus-int::wrt-new "Windows.UI.Xaml.Hosting.DesktopWindowXamlSource"))
         (native (modus-int::w32-com-query src "3cbcf1bf-2f76-4e9c-96ab-e84b37972554"))
         (grid (modus-int::wrt-new "Windows.UI.Xaml.Controls.Grid")))
    (when (zerop host) (error "vessel-windows: no XAML host window"))
    (modus-int::w32-com-call native 3 host)                                            ; AttachToWindow
    (let ((island (nth-value 2 (modus-int::w32-com-call native 4 '(:out :ptr)))))       ; get_WindowHandle
      (xaml-paint grid *xaml-window-rgb* element)
      (modus-int::wrt-send (modus-int::wrt-get grid "Children") "Append" element)
      (modus-int::wrt-set src "Content" grid)
      (c *set-window-pos* island 0 0 0 (px w) (px h) #x54)                             ; NOZORDER NOACTIVATE SHOW
      (values host (list :element element :source src :native native :grid grid :island island
                         ;; IDesktopWindowXamlSourceNative2, for PreTranslateMessage
                         :native2 (modus-int::w32-com-query src "e3dcd8c7-3057-4692-99c3-7b7720afda31"))))))

(defun xaml-new (kind element x y w h &optional value)
  (multiple-value-bind (host data) (xaml-island element x y w h)
    (let ((hd (new-handle (make-ctl :kind :xaml :hwnd host :value value :data (list* :kind kind data)))))
      ;; Tab past its last element: the island asks to give focus away (XAML-PASS-FOCUS)
      (modus-int::wrt-on (getf data :source) "TakeFocusRequested" (list :take-focus hd))
      hd)))

;;; ---- Tab from island to island -------------------------------------------------------------------------------------
;;;
;;; Each control is an island of its own, and Tab stays inside one: at its edge XAML raises TakeFocusRequested, its
;;; request saying First (Tab: the next one's first element) or Last (Shift+Tab: the one before's last).  The request
;;; goes to the next island along, in the order the controls were made, of those on show.

(defvar *is-window-visible* (modus-int::w32-proc "user32.dll" "IsWindowVisible"))

(defun xaml-pretranslated-p (msg)
  "True when an island took the key message at MSG (PreTranslateMessage: slot 5)."
  (maphash (lambda (h ctl)
             (declare (ignore h))
             (when (and (eq (ctl-kind ctl) :xaml) (/= 0 (ctl-hwnd ctl)))
               (let ((n2 (getf (ctl-data ctl) :native2)))
                 (when (and n2 (/= n2 0)
                            (/= 0 (logand (nth-value 2 (modus-int::w32-com-call n2 5 msg '(:out :ptr))) #xFFFFFFFF)))
                   (return-from xaml-pretranslated-p t)))))
           *ctls*)
  nil)

(defun xaml-focus-order ()
  (let ((hs nil))
    (maphash (lambda (h ctl)
               (when (and (eq (ctl-kind ctl) :xaml) (/= 0 (ctl-hwnd ctl))
                          (not (member (getf (ctl-data ctl) :kind) '(:label :progress :spinner :alert-dialog :app-nav :app-form)))  ; nothing to focus
                          (/= 0 (logand (c *is-window-visible* (ctl-hwnd ctl)) #xFFFFFFFF)))
                 (push h hs)))
             *ctls*)
    (sort hs #'<)))

(defun xaml-pass-focus (h args)
  (let* ((request (modus-int::wrt-get args "Request"))
         (reason (modus-int::wrt-get request "Reason"))
         (back (member reason '(4 :last)))                                  ; XamlSourceFocusNavigationReason.Last
         (order (xaml-focus-order))
         (at (position h order)))
    (when (and at (> (length order) 1))
      (let ((next (nth (mod (+ at (if back -1 1)) (length order)) order)))
        (ignore-errors (modus-int::wrt-unref (modus-int::wrt-send (xd next :source) "NavigateFocus" request)))))
    (modus-int::wrt-unref request)))

(defun xd (h key) (getf (ctl-data (ctl-of h)) key))
(defun xel (h) (xd h :element))

(defun xaml-stretch (el)
  (modus-int::wrt-set el "HorizontalAlignment" :stretch)
  (modus-int::wrt-set el "VerticalAlignment" :stretch)
  el)

(defun xaml-text (s) (modus-int::xaml-box s))

;;; ---- the controls ---------------------------------------------------------------------------------------------------

(defun xaml-label-new (a n x y w h)
  (let ((tb (modus-int::wrt-new "Windows.UI.Xaml.Controls.TextBlock")))
    (modus-int::wrt-set tb "Text" (utf8-text a n))
    (modus-int::wrt-set tb "TextWrapping" :wrap)
    (modus-int::wrt-set tb "VerticalAlignment" :center)
    (xaml-new :label tb x y w h)))

(defun xaml-button-new (a n x y w h)
  (let ((b (xaml-stretch (modus-int::wrt-new "Windows.UI.Xaml.Controls.Button"))))
    (modus-int::wrt-set b "Content" (xaml-text (utf8-text a n)))
    (modus-int::wrt-set b "Padding" '(4d0 2d0 4d0 2d0))          ; XAML's 8 a side clips a title an iPhone's fits
    (let ((hd (xaml-new :button b x y w h)))
      (modus-int::wrt-on b "Click" (list :tap hd))
      hd)))

(defun xaml-slider-new (value x y w h)
  (let ((s (modus-int::wrt-new "Windows.UI.Xaml.Controls.Slider")))
    (modus-int::wrt-set s "Maximum" 100d0)
    (modus-int::wrt-set s "Value" (float value 1d0))
    (modus-int::wrt-set s "VerticalAlignment" :center)
    (let ((hd (xaml-new :slider s x y w h value)))
      (modus-int::wrt-on s "ValueChanged" (list :slider hd))
      hd)))

(defun xaml-switch-new (on x y)
  ;; an iPhone's switch is 51 x 31 points; XAML's toggle without its On/Off words is about as big
  (let ((s (modus-int::wrt-new "Windows.UI.Xaml.Controls.ToggleSwitch")) (v (if (and on (/= on 0)) 1 0)))
    (modus-int::wrt-set s "OnContent" (xaml-text ""))
    (modus-int::wrt-set s "OffContent" (xaml-text ""))
    (modus-int::wrt-set s "MinWidth" 0d0)
    (modus-int::wrt-set s "IsOn" (= v 1))
    (let ((hd (xaml-new :switch s x y 52 32 v)))
      (modus-int::wrt-on s "Toggled" (list :switch hd))
      hd)))

(defun xaml-text-box (placeholder text multi)
  (let ((tb (xaml-stretch (modus-int::wrt-new "Windows.UI.Xaml.Controls.TextBox"))))
    (when placeholder (modus-int::wrt-set tb "PlaceholderText" placeholder))
    (when text (modus-int::wrt-set tb "Text" text))
    (when multi
      (modus-int::wrt-set tb "AcceptsReturn" t)
      (modus-int::wrt-set tb "TextWrapping" :wrap))
    tb))

(defun xaml-text-field-new (a n x y w h kind)
  (let* ((tb (xaml-text-box (utf8-text a n) nil nil)) (hd (xaml-new kind tb x y w h)))
    (modus-int::wrt-on tb "TextChanged" (list :text hd))
    hd))

(defun xaml-text-view-new (a n x y w h)
  (let* ((tb (xaml-text-box nil (utf8-text a n) t)) (hd (xaml-new :text-view tb x y w h)))
    (modus-int::wrt-on tb "TextChanged" (list :text hd))
    hd))

(defun xaml-progress-new (percent x y w h)
  (let ((p (modus-int::wrt-new "Windows.UI.Xaml.Controls.ProgressBar")) (v (clamp-percent percent)))
    (modus-int::wrt-set p "Maximum" 100d0)
    (modus-int::wrt-set p "Value" (float v 1d0))
    (modus-int::wrt-set p "VerticalAlignment" :center)
    (xaml-new :progress p x y w h v)))

(defun xaml-spinner-new (x y w h)
  (let ((r (modus-int::wrt-new "Windows.UI.Xaml.Controls.ProgressRing")))
    (modus-int::wrt-set r "IsActive" t)
    (xaml-new :spinner r x y w h 1)))

;;; ---- choices: segmented control, picker, menu button ---------------------------------------------------------------
;;;
;;; A Mac's are an NSSegmentedControl, a pop-up button and a pull-down one; here a row of toggle buttons, one chosen,
;;; a ComboBox, and a button whose flyout menu holds the choices.  Each says (:select h index) or (:menu h index), as
;;; the Win32 ones do -- and only for a person's choice: CTL-VALUE holds the index set from Lisp, which XAML's
;;; SelectionChanged reports too.

(defun xaml-new-of (class) (modus-int::wrt-new (concatenate 'string "Windows.UI.Xaml.Controls." class)))

(defun xaml-menu (titles id-of)
  "A MenuFlyout of TITLES; a click on the Ith is the event (FUNCALL ID-OF I)."
  (let ((fly (xaml-new-of "MenuFlyout")))
    (let ((items (modus-int::wrt-get fly "Items")))
      (loop for title in titles for i from 0
            do (let ((it (xaml-new-of "MenuFlyoutItem")))
                 (modus-int::wrt-set it "Text" title)
                 (modus-int::wrt-on it "Click" (funcall id-of i))
                 (modus-int::wrt-send items "Append" it)
                 (modus-int::wrt-unref it)))
      (modus-int::wrt-unref items))
    fly))

(defun xaml-segmented-new (a n x y w h)
  (let* ((titles (term-titles a n))
         (row (xaml-new-of "StackPanel"))
         (kids (modus-int::wrt-get row "Children"))
         (bw (/ w (max 1 (length titles))))
         (buttons (loop for title in titles
                        collect (let ((b (xaml-new-of "Primitives.ToggleButton")))
                                  (modus-int::wrt-set b "Content" (xaml-text title))
                                  (modus-int::wrt-set b "Width" (float bw 1d0))
                                  (modus-int::wrt-set b "VerticalAlignment" :stretch)
                                  (modus-int::wrt-send kids "Append" b)
                                  b))))
    (modus-int::wrt-unref kids)
    (modus-int::wrt-set row "Orientation" :horizontal)
    (xaml-stretch row)
    (let ((hd (xaml-new :segmented row x y w h)))
      (setf (getf (ctl-data (ctl-of hd)) :buttons) buttons)
      (loop for b in buttons for i from 0 do (modus-int::wrt-on b "Click" (list :segment hd i)))
      (when buttons (xaml-segment-check hd 0))                    ; the first chosen, as AppKit's and UIKit's
      hd)))

(defun xaml-segment-check (h index)
  "The segment INDEX of H the chosen one (NIL: none)."
  (setf (ctl-value (ctl-of h)) index)
  (loop for b in (xd h :buttons) for i from 0
        do (modus-int::wrt-set b "IsChecked" (modus-int::xaml-box (eql i index)))))

(defun xaml-picker-new (a n x y w h)
  (let ((cb (xaml-new-of "ComboBox")))
    (let ((items (modus-int::wrt-get cb "Items")))
      (dolist (title (term-titles a n)) (modus-int::wrt-send items "Append" (xaml-text title)))
      (modus-int::wrt-unref items))
    (modus-int::wrt-set cb "Width" (float (min w 240) 1d0))
    (modus-int::wrt-set cb "VerticalAlignment" :top)
    (let ((hd (xaml-new :picker cb x y w h (if (term-titles a n) 0 -1))))
      (when (term-titles a n) (modus-int::wrt-set cb "SelectedIndex" 0))     ; the first, as a pop-up button's
      (modus-int::wrt-on cb "SelectionChanged" (list :select hd))
      (modus-int::wrt-on cb "DropDownOpened" (list :fn 0 (lambda (args cb) (declare (ignore args)) (xaml-popups-theme cb)) cb))
      hd)))

(defun xaml-menu-button-new (a n x y w h)
  (let* ((b (xaml-stretch (xaml-new-of "Button")))
         (hd (xaml-new :menu-button b x y w h)))
    (modus-int::wrt-set b "Content" (xaml-text "options"))
    (modus-int::wrt-set b "Padding" '(4d0 2d0 4d0 2d0))
    (let ((fly (xaml-menu (term-titles a n) (lambda (i) (list :menu hd i)))))
      (modus-int::wrt-set fly "Placement" :bottom)                 ; under the button, as a pull-down's
      (modus-int::wrt-set b "Flyout" fly)
      (modus-int::wrt-unref fly))
    hd))

;;; ---- tiles: toolbar, grid, collection ------------------------------------------------------------------------------
;;;
;;; Buttons placed where the Win32 ones were (win-ui-choices.lisp's arithmetic), in one Grid, each at its margin; a
;;; collection's section headers are text.  A tile's click is (:select h index).

(defun xaml-tiles (kind tiles headers x y w h)
  "TILES ((TITLE TX TY TW TH INDEX) ...), HEADERS ((TEXT TX TY) ...), points from the frame's corner."
  (let* ((grid (xaml-new-of "Grid"))
         (kids (modus-int::wrt-get grid "Children"))
         (buttons nil))
    (flet ((place (el tx ty)
             (modus-int::wrt-set el "HorizontalAlignment" :left)
             (modus-int::wrt-set el "VerticalAlignment" :top)
             (modus-int::wrt-set el "Margin" (list (float tx 1d0) (float ty 1d0) 0d0 0d0))
             (modus-int::wrt-send kids "Append" el)))
      (dolist (hd headers)
        (let ((tb (xaml-new-of "TextBlock")))
          (modus-int::wrt-set tb "Text" (first hd))
          (modus-int::wrt-set tb "Opacity" 0.7d0)
          (place tb (second hd) (third hd))
          (modus-int::wrt-unref tb)))
      (dolist (tile tiles)
        (destructuring-bind (title tx ty tw th index) tile
          (let ((b (xaml-new-of "Button")))
            (modus-int::wrt-set b "Content" (xaml-text title))
            (modus-int::wrt-set b "Width" (float tw 1d0))
            (modus-int::wrt-set b "Height" (float th 1d0))
            (modus-int::wrt-set b "Padding" '(4d0 2d0 4d0 2d0))
            (place b tx ty)
            (push (cons b index) buttons)))))
    (modus-int::wrt-unref kids)
    (xaml-stretch grid)
    (let ((hd (xaml-new kind grid x y w h)))
      (dolist (b buttons) (modus-int::wrt-on (car b) "Click" (list :tile hd (cdr b))))
      hd)))

(defun xaml-toolbar-new (a n x y w h)
  (let* ((titles (term-titles a n)) (bw (/ w (max 1 (length titles)))))
    (xaml-tiles :toolbar (loop for title in titles for i from 0 collect (list title (* i bw) 0 (- bw 2) h i))
                nil x y w h)))

(defun xaml-grid-new (a n x y w h)
  (let* ((titles (term-titles a n))
         (cols (max 1 (floor w *grid-tile-min*)))
         (tw (/ (- w (* (1- cols) *tile-gap*)) cols)))
    (xaml-tiles :grid (loop for title in titles for i from 0
                            collect (list title (* (mod i cols) (+ tw *tile-gap*))
                                          (* (floor i cols) (+ *tile-height* *tile-gap*)) tw *tile-height* i))
                nil x y w h)))

(defun xaml-collection-new (a n x y w h)
  "Three to a row, under a header per section, as the Win32 collection: a row's index is among all the rows."
  (let* ((rows (let ((v (term-arg a n))) (if (listp v) v '())))
         (tw (/ (- w (* 2 *tile-gap*)) 3)) (th *tile-height*) (gap *tile-gap*)
         (y0 0) (ry 0) (col 0) (prev :none) (tiles nil) (headers nil))
    (loop for row in rows for i from 0
          do (let ((sec (row-field row :section)))
               (unless (equal sec prev)
                 (when (plusp col) (setf y0 (+ ry th gap) col 0))
                 (unless (eq prev :none) (incf y0 gap))
                 (push (list sec 0 y0) headers)
                 (incf y0 28)
                 (setf prev sec))
               (when (zerop col) (setf ry y0))
               (push (list (row-title row) (* col (+ tw gap)) ry tw th i) tiles)
               (incf col)
               (when (= col 3) (setf y0 (+ ry th gap) col 0))))
    (xaml-tiles :collection (nreverse tiles) (nreverse headers) x y w h)))

;;; ---- tab bar: a Pivot's headers -------------------------------------------------------------------------------------

(defun xaml-tab-bar-new (a n x y w h)
  (let* ((pv (xaml-stretch (xaml-new-of "Pivot")))
         (items (modus-int::wrt-get pv "Items")))
    (dolist (title (term-titles a n))
      (let ((it (xaml-new-of "PivotItem")))
        (modus-int::wrt-set it "Header" (xaml-text title))
        (modus-int::wrt-send items "Append" it)
        (modus-int::wrt-unref it)))
    (modus-int::wrt-unref items)
    (let ((hd (xaml-new :tab-bar pv x y w h 0)))
      (modus-int::wrt-on pv "SelectionChanged" (list :select hd))
      hd)))

;;; ---- stepper: its value between - and +, as an iPhone's --------------------------------------------------------------

(defun xaml-stepper-new (value x y)
  (let* ((v (clamp-percent value))
         (row (xaml-new-of "StackPanel"))
         (kids (modus-int::wrt-get row "Children"))
         (label (xaml-new-of "TextBlock")))
    (modus-int::wrt-set row "Orientation" :horizontal)
    (modus-int::wrt-set label "Text" (format nil "~D" v))
    (modus-int::wrt-set label "Width" 40d0)
    (modus-int::wrt-set label "TextAlignment" :center)
    (modus-int::wrt-set label "VerticalAlignment" :center)
    (modus-int::wrt-send kids "Append" label)
    (let ((buttons (loop for text in (list (string (code-char #x2212)) "+")
                         collect (let ((b (xaml-new-of "Primitives.RepeatButton")))
                                   (modus-int::wrt-set b "Content" (xaml-text text))
                                   (modus-int::wrt-set b "Width" 44d0)
                                   (modus-int::wrt-set b "Height" 32d0)
                                   (modus-int::wrt-set b "Padding" '(0d0 0d0 0d0 0d0))
                                   (modus-int::wrt-send kids "Append" b)
                                   b))))
      (modus-int::wrt-unref kids)
      (let ((hd (xaml-new :stepper row x y 130 32 v)))
        (setf (getf (ctl-data (ctl-of hd)) :label) label)
        (modus-int::wrt-on (first buttons) "Click" (list :step hd -1))
        (modus-int::wrt-on (second buttons) "Click" (list :step hd 1))
        (dolist (b buttons) (modus-int::wrt-unref b))
        hd))))

(defun xaml-stepper-show (h v)
  (setf (ctl-value (ctl-of h)) v)
  (modus-int::wrt-set (xd h :label) "Text" (format nil "~D" v)))

;;; ---- date picker and calendar ----------------------------------------------------------------------------------------
;;;
;;; Their dates are seconds since 1970 to vessel, a DateTime (100 ns since 1601, UTC) to XAML.

(defun xaml-datetime (seconds) (list (* (+ (or seconds 0) 11644473600) 10000000)))
(defun xaml-seconds (datetime) (- (floor (first datetime) 10000000) 11644473600))

(defun xaml-date-new (seconds x y)
  (let ((dp (xaml-new-of "DatePicker")))
    (modus-int::wrt-set dp "Date" (xaml-datetime seconds))
    (let ((hd (xaml-new :date dp x y 300 32 seconds)))
      (modus-int::wrt-on dp "DateChanged" (list :date hd))
      hd)))

(defun xaml-calendar-new (seconds x y w h)
  (let ((cv (xaml-stretch (xaml-new-of "CalendarView"))))
    (modus-int::wrt-set cv "SelectionMode" :single)
    (let ((hd (xaml-new :calendar cv x y w h)))
      (xaml-calendar-set hd seconds)
      (modus-int::wrt-on cv "SelectedDatesChanged" (list :date hd))
      hd)))

(defun xaml-calendar-set (h seconds)
  (let ((cv (xel h)))
    (setf (ctl-value (ctl-of h)) seconds)
    (let ((dates (modus-int::wrt-get cv "SelectedDates")))
      (modus-int::wrt-send dates "Clear")
      (when seconds (modus-int::wrt-send dates "Append" (xaml-datetime seconds)))
      (modus-int::wrt-unref dates))
    (when seconds (modus-int::wrt-send cv "SetDisplayDate" (xaml-datetime seconds)))))

(defun xaml-date-of (h)
  "The date the picker or calendar H holds, in seconds, or NIL."
  (let ((el (xel h)))
    (if (eq (xd h :kind) :date)
        (xaml-seconds (modus-int::wrt-get el "Date"))
        (let ((dates (modus-int::wrt-get el "SelectedDates")))
          ;; CalendarView's day carries the time of day it was picked at; the Win32 calendar's is the day's start
          (prog1 (and (plusp (modus-int::wrt-get dates "Size"))
                      (* 86400 (floor (xaml-seconds (modus-int::wrt-send dates "GetAt" 0)) 86400)))
            (modus-int::wrt-unref dates))))))

;;; ---- colour well: a swatch whose flyout is Windows' colour picker ------------------------------------------------------

(defun xaml-swatch (button rgb)
  (let ((brush (modus-int::wrt-new "Windows.UI.Xaml.Media.SolidColorBrush" (xaml-color rgb))))
    (modus-int::wrt-set button "Background" brush)
    (modus-int::wrt-unref brush)))

(defun xaml-color-well-new (rgb x y w h)
  (let* ((v (logand rgb #xFFFFFF))
         (b (xaml-stretch (xaml-new-of "Button")))
         (fly (xaml-new-of "Flyout"))
         (picker (xaml-new-of "ColorPicker")))
    (xaml-swatch b v)
    (modus-int::wrt-set picker "Color" (xaml-color v))
    (modus-int::wrt-set fly "Content" picker)
    ;; a Flyout stays inside its island unless told not to (a MenuFlyout and a ComboBox's list do not)
    (modus-int::wrt-set fly "ShouldConstrainToRootBounds" nil)
    (modus-int::wrt-set b "Flyout" fly)
    (modus-int::wrt-unref fly)
    (let ((hd (xaml-new :color-well b x y w h v)))
      (setf (getf (ctl-data (ctl-of hd)) :picker) picker)
      (modus-int::wrt-on picker "ColorChanged" (list :color hd))
      hd)))

(defun xaml-color-well-set (h rgb)
  (let ((v (logand rgb #xFFFFFF)))
    (setf (ctl-value (ctl-of h)) v)
    (xaml-swatch (xel h) v)
    (modus-int::wrt-set (xd h :picker) "Color" (xaml-color v))))

;;; ---- page control: a row of dots, the current one solid, the rest faint --------------------------------------------

(defun xaml-page-new (pages current x y)
  (let* ((n (max 1 pages))
         (row (xaml-new-of "StackPanel"))
         (kids (modus-int::wrt-get row "Children"))
         (clear (modus-int::wrt-new "Windows.UI.Xaml.Media.SolidColorBrush" '(0 0 0 0)))
         (dots (loop repeat n
                     collect (let ((b (xaml-new-of "Button")))
                               (modus-int::wrt-set b "Background" clear)
                               (modus-int::wrt-set b "BorderThickness" '(0d0 0d0 0d0 0d0))
                               (modus-int::wrt-set b "Padding" '(0d0 0d0 0d0 0d0))
                               (modus-int::wrt-set b "Width" 20d0)
                               (modus-int::wrt-set b "Height" 22d0)
                               ;; a dot drawn, not a character: the font's filled circle is smaller than its empty
                               ;; one.  Filled with the theme's text brush, looked up once it is on screen.
                               (let ((dot (modus-int::xaml-load
                                           "<Ellipse xmlns='http://schemas.microsoft.com/winfx/2006/xaml/presentation' Width='8' Height='8' Fill='{ThemeResource SystemControlForegroundBaseHighBrush}'/>")))
                                 (modus-int::wrt-set b "Content" dot)
                                 (modus-int::wrt-unref dot))
                               (modus-int::wrt-send kids "Append" b)
                               b))))
    (modus-int::wrt-unref clear)
    (modus-int::wrt-unref kids)
    (modus-int::wrt-set row "Orientation" :horizontal)
    (let ((hd (xaml-new :page row x y (* 20 n) 22 current)))
      (setf (getf (ctl-data (ctl-of hd)) :dots) dots)
      (xaml-page-light hd current)
      (loop for b in dots for i from 0 do (modus-int::wrt-on b "Click" (list :page hd i)))
      hd)))

(defun xaml-page-light (h i)
  (setf (ctl-value (ctl-of h)) i)
  (loop for b in (xd h :dots) for j from 0
        do (let ((dot (modus-int::wrt-get b "Content")))
             (modus-int::wrt-set dot "Opacity" (if (eql j i) 1d0 0.35d0))
             (modus-int::wrt-unref dot))))

;;; ---- list ---------------------------------------------------------------------------------------------------------
;;;
;;; A ListView: a row is its title over its subtitle.  Its row menu (a right click; a flyout on the list) holds the
;;; app's actions, then Delete when the list is editable, then Refresh when it can be refreshed -- as the Win32 list's.
;;; A right click selects its row first (each row's RightTapped), so an action and Delete are for that row.

(defun xaml-list-new (x y w h)
  (let ((lv (xaml-stretch (xaml-new-of "ListView"))))
    (modus-int::wrt-set lv "SelectionMode" :single)
    (let ((hd (xaml-new :list lv x y w h -1)))
      (setf (getf (ctl-data (ctl-of hd)) :state) (make-choice-list))
      (modus-int::wrt-on lv "SelectionChanged" (list :select hd))
      hd)))

(defun xaml-list-row (h index row)
  "A ListViewItem for ROW (a plist: :title, :subtitle), the INDEXth."
  (let ((item (xaml-new-of "ListViewItem"))
        (box (xaml-new-of "StackPanel"))
        (title (xaml-new-of "TextBlock")))
    (modus-int::wrt-set title "Text" (row-title row))
    (let ((kids (modus-int::wrt-get box "Children")))
      (modus-int::wrt-send kids "Append" title)
      (let ((sub (row-field row :subtitle)))
        (when (plusp (length sub))
          (let ((tb (xaml-new-of "TextBlock")))
            (modus-int::wrt-set tb "Text" sub)
            (modus-int::wrt-set tb "FontSize" 12d0)
            (modus-int::wrt-set tb "Opacity" 0.7d0)
            (modus-int::wrt-send kids "Append" tb)
            (modus-int::wrt-unref tb))))
      (modus-int::wrt-unref kids))
    (modus-int::wrt-unref title)
    (modus-int::wrt-set item "Content" box)
    (modus-int::wrt-unref box)
    (modus-int::wrt-on item "RightTapped" (list :row-right h index))
    item))

(defun xaml-list-set-data (h a n)
  (let* ((rows (let ((v (term-arg a n))) (if (listp v) v '())))
         (st (xd h :state))
         (items (modus-int::wrt-get (xel h) "Items")))
    (setf (choice-list-rows st) rows
          (ctl-value (ctl-of h)) -1)
    (modus-int::wrt-send items "Clear")
    (loop for row in rows for i from 0
          do (let ((item (xaml-list-row h i row)))
               (modus-int::wrt-send items "Append" item)
               (modus-int::wrt-unref item)))
    (modus-int::wrt-unref items)
    0))

(defun xaml-list-menu (h)
  "The list H's row menu, made again from its actions and what it can do."
  (let* ((st (xd h :state))
         (titles (append (choice-list-actions st)
                         (when (choice-list-editing st) (list "Delete"))
                         (when (choice-list-refresh st) (list "Refresh")))))
    (when titles
      (let ((fly (xaml-menu titles (lambda (i) (list :list-menu h i)))))
        (modus-int::wrt-set (xel h) "ContextFlyout" fly)
        (modus-int::wrt-unref fly)))
    0))

(defun xaml-list-selected (h)
  (let ((i (modus-int::wrt-get (xel h) "SelectedIndex"))) (and (integerp i) (>= i 0) i)))

(defun xaml-list-menu-picked (h index)
  (let* ((st (xd h :state)) (actions (length (choice-list-actions st))))
    (cond ((< index actions) (ui-event (list :rowaction h index)))
          ((and (choice-list-editing st) (= index actions))
           (let ((row (xaml-list-selected h)) (rows (choice-list-rows st)))
             (when (and row (< row (length rows)))
               (setf (choice-list-rows st) (append (subseq rows 0 row) (nthcdr (1+ row) rows))
                     (ctl-value (ctl-of h)) -1)
               ;; the rows after it move up: their RightTapped indexes too, so the rows are made again
               (let ((items (modus-int::wrt-get (xel h) "Items")))
                 (modus-int::wrt-send items "Clear")
                 (loop for r in (choice-list-rows st) for i from 0
                       do (let ((item (xaml-list-row h i r)))
                            (modus-int::wrt-send items "Append" item)
                            (modus-int::wrt-unref item)))
                 (modus-int::wrt-unref items))
               (ui-event (list :delete h row)))))
          (t (ui-event (list :refresh h))))))

;;; ---- what the generic calls do to one -----------------------------------------------------------------------------

(defun xaml-set-text (h text)
  (let ((el (xel h)))
    (case (xd h :kind)
      (:label (modus-int::wrt-set el "Text" text))
      (:button (modus-int::wrt-set el "Content" (xaml-text text)))
      ((:text-field :search-bar :text-view) (modus-int::wrt-set el "Text" text)))))

(defun xaml-text-value (h)
  (let ((el (xel h)))
    (case (xd h :kind)
      ((:label :text-field :search-bar :text-view) (modus-int::wrt-get el "Text"))
      (:stepper (format nil "~D" (or (ctl-value (ctl-of h)) 0)))
      (t ""))))

(defun xaml-set-value (h v)
  (let ((el (xel h)) (ctl (ctl-of h)))
    ;; a list's value is its refresh ending (0), not a row: its CTL-VALUE is the row selected
    (unless (eq (xd h :kind) :list) (setf (ctl-value ctl) v))
    (case (xd h :kind)
      (:slider (modus-int::wrt-set el "Value" (float v 1d0)))
      (:switch (modus-int::wrt-set el "IsOn" (and v (/= v 0))))
      (:progress (modus-int::wrt-set el "Value" (float (clamp-percent v) 1d0)))
      (:segmented (xaml-segment-check h (and (integerp v) v)))
      (:picker (setf (ctl-value ctl) (if (integerp v) v -1))
               (modus-int::wrt-set el "SelectedIndex" (if (integerp v) v -1)))
      (:tab-bar (setf (ctl-value ctl) (if (integerp v) v 0))
                (modus-int::wrt-set el "SelectedIndex" (if (integerp v) v 0)))
      (:stepper (xaml-stepper-show h (clamp-percent v)))
      (:date (modus-int::wrt-set el "Date" (xaml-datetime v)))
      (:calendar (xaml-calendar-set h v))
      (:color-well (xaml-color-well-set h v))
      (:page (xaml-page-light h (max 0 (or v 0))))
      (:spinner (modus-int::wrt-set el "IsActive" (and v (/= v 0)))))))

(defun xaml-frame (h x y w hh)
  (let ((ctl (ctl-of h)))
    (case (xd h :kind)
      (:switch (setf w 52 hh 32)) (:stepper (setf w 130 hh 32)) (:date (setf w 300 hh 32))
      (:page (setf w (* 20 (length (xd h :dots))) hh 22)))
    (c *set-window-pos* (ctl-hwnd ctl) 0 (px x) (px y) (px w) (px hh) #x14)            ; NOZORDER NOACTIVATE
    (c *set-window-pos* (xd h :island) 0 0 0 (px w) (px hh) #x14)))

(defun xaml-remove (h)
  "Its island closed and its host destroyed here (a window may be destroyed only by its own thread).  Once: a control
   inside a container that went first is gone already (XAML-REMOVE-INSIDE)."
  (let ((ctl (ctl-of h)))
    (when (zerop (ctl-hwnd ctl)) (return-from xaml-remove nil))
    (ignore-errors (modus-int::wrt-send (xd h :source) "Close"))
    (modus-int::w32-com-release (xd h :native))
    (unless (eql (xd h :native2) 0) (modus-int::w32-com-release (xd h :native2)))
    (modus-int::wrt-unref (xd h :source))
    (remhash (ctl-hwnd ctl) *by-hwnd*)
    (c *destroy-window* (ctl-hwnd ctl))
    (setf (ctl-hwnd ctl) 0)))

(defvar *is-child* (modus-int::w32-proc "user32.dll" "IsChild"))

(defun xaml-remove-inside (hwnd)
  "Close the XAML controls inside the window HWND, which is about to be destroyed (a paging view and the labels in
   it): destroyed with it on the windows' thread, an island left open takes the process down."
  (unless (zerop hwnd)
    (maphash (lambda (h ctl)
               (when (and (eq (ctl-kind ctl) :xaml) (/= 0 (ctl-hwnd ctl))
                          (/= 0 (logand (c *is-child* hwnd (ctl-hwnd ctl)) #xFFFFFFFF)))
                 (xaml-remove h)))
             *ctls*)))

(defun xaml-behind (hwnd)
  "The colour behind a control whose host is now a child of HWND: a panel's, else the window's."
  (loop for w = hwnd then (logand (c *get-parent* w) #xFFFFFFFFFFFF)
        repeat 16
        until (or (zerop w) (= w *hwnd*))
        do (let* ((h (gethash w *by-hwnd*)) (ctl (and h (gethash h *ctls*))))
             (when (and ctl (eq (ctl-kind ctl) :panel)) (return-from xaml-behind *panel-rgb*))))
  *xaml-window-rgb*)

(defvar *xaml-alerts* (make-hash-table) "An alert's handle -> (:island H :dialog D :list-p B :shown B).")
(defvar *xaml-alert-queue* nil "Alerts presented while one is up: shown after it, in order.")

(defvar *xaml-full* '() "Islands over the whole window (alerts, forms, navigations): kept so as the window resizes.")

(defun xaml-poll ()
  "The XAML controls' events since the last frame, as the Win32 ones' (PUMP calls this each frame)."
  (dolist (e (modus-int::wrt-ui-events))
    (destructuring-bind (id sender args) e
      (modus-int::wrt-unref sender)
      (let ((h (second id)))
        (when (and (gethash h *ctls*) (eq (first id) :take-focus))
          (xaml-pass-focus h args))
        (case (first id)
          (:alert-closed (xaml-alert-closed h args))
          (:alert-key (xaml-alert-key h args))
          (:fn (funcall (third id) args (fourth id))))                  ; (:fn 0 FUNCTION DATA): FUNCTION ARGS DATA
        (modus-int::wrt-unref args)
        (when (and (gethash h *ctls*) (not (eq (first id) :take-focus)))
          (ecase (first id)
            (:tap (ui-event (list :tap h)))
            (:text (ui-event (list :text h)))
            (:switch (let ((v (if (modus-int::wrt-get (xel h) "IsOn") 1 0)))
                       (setf (ctl-value (ctl-of h)) v)
                       (ui-event (list :switch h v))))
            (:slider (let ((v (round (modus-int::wrt-get (xel h) "Value"))))
                       (unless (eql v (ctl-value (ctl-of h)))
                         (setf (ctl-value (ctl-of h)) v)
                         (ui-event (list :slider h v)))))
            ;; a picker's or a list's selection: news only if it is not the one Lisp set
            (:select (let ((v (modus-int::wrt-get (xel h) "SelectedIndex")))
                       (unless (or (not (integerp v)) (eql v (ctl-value (ctl-of h))))
                         (setf (ctl-value (ctl-of h)) v)
                         (when (>= v 0) (ui-event (list :select h v))))))
            (:segment (xaml-segment-check h (third id))
                      (ui-event (list :select h (third id))))
            (:menu (ui-event (list :menu h (third id))))
            (:tile (ui-event (list :select h (third id))))
            (:page (xaml-page-light h (third id))
                   (ui-event (list :page h (third id))))
            (:color (let* ((c (modus-int::wrt-get (xd h :picker) "Color"))
                           (v (logior (ash (second c) 16) (ash (third c) 8) (fourth c))))
                      (unless (eql v (ctl-value (ctl-of h)))
                        (setf (ctl-value (ctl-of h)) v)
                        (xaml-swatch (xel h) v)
                        (ui-event (list :color h v)))))
            (:step (let ((v (clamp-percent (+ (or (ctl-value (ctl-of h)) 0) (third id)))))
                     (unless (eql v (ctl-value (ctl-of h)))
                       (xaml-stepper-show h v)
                       (ui-event (list :step h v)))))
            (:date (let ((secs (xaml-date-of h)))
                     (when (and secs (not (eql secs (ctl-value (ctl-of h)))))
                       (setf (ctl-value (ctl-of h)) secs)
                       (ui-event (list :date h secs)))))
            (:list-menu (xaml-list-menu-picked h (third id)))
            (:row-right (when (< (third id) (length (choice-list-rows (xd h :state))))
                          (setf (ctl-value (ctl-of h)) (third id))         ; the row of a right click is no choice
                          (modus-int::wrt-set (xel h) "SelectedIndex" (third id))))
            (:alert-pick (xaml-alert-pick h (third id)))
            ((:alert-closed :alert-key) nil))))))                                        ; read before ARGS went
  (loop for h being the hash-keys of *xaml-alerts* using (hash-value a)
        unless (getf a :shown) do (xaml-alert-show h))
  (dolist (island *xaml-full*) (xaml-alert-fit island))
  (loop for h being the hash-keys of *xaml-alerts* using (hash-value a)
        when (and (getf a :dialog) (getf a :shown)) do (xaml-dialog-fit h)))

;;; ---- alerts ---------------------------------------------------------------------------------------------------------
;;;
;;; An alert is a ContentDialog, its buttons titled as the app titled them (a MessageBox could say only OK and Cancel).
;;; A dialog shows over the XamlRoot it is given, so it gets an island of its own over the whole window, its Grid
;;; clear.  Its buttons as UIKit's: the last the accent one (Primary), the first the one Esc means (Close), a middle
;;; one Secondary; a sheet, or more than three, a column of buttons in the dialog, and Esc no choice, as on an iPhone.

(defun xaml-alert-present (h)
  (unlock-pointer)
  (if (plusp (hash-table-count *xaml-alerts*))
      (setf *xaml-alert-queue* (append *xaml-alert-queue* (list h)))
      (xaml-alert-make h))
  0)

(defvar *buffer-byte-access* "905a0fef-bc53-11df-8c49-001e4fc686da")

(defun xaml-backdrop ()
  "An Image of the window as it looks now, for under the island that will cover it: an island cannot be clear, so the
   dialog's smoke darkens this picture of the app.  NIL if there is no picture."
  (call-with-window-pixels
   *hwnd*
   (lambda (bits w h)
     (let* ((wb (modus-int::wrt-new "Windows.UI.Xaml.Media.Imaging.WriteableBitmap" w h))
            (buffer (modus-int::wrt-get wb "PixelBuffer"))
            (access (modus-int::w32-com-query buffer *buffer-byte-access*))
            (to (nth-value 2 (modus-int::w32-com-call access 3 '(:out :ptr))))          ; Buffer
            (image (modus-int::wrt-new "Windows.UI.Xaml.Controls.Image")))
       (c *memcpy* to bits (* 4 w h))
       (loop for a from (+ to 3) below (+ to (* 4 w h)) by 4 do (poke8 a 255))          ; GDI left alpha 0
       (modus-int::w32-com-release access)
       (modus-int::wrt-unref buffer)
       (modus-int::wrt-send wb "Invalidate")
       (modus-int::wrt-set image "Source" wb)
       (modus-int::wrt-unref wb)
       ;; pixels, in points; top left, the window's own colour beyond it if the window grows
       (modus-int::wrt-set image "Stretch" :fill)
       (modus-int::wrt-set image "Width" (/ (* w 96d0) *dpi*))
       (modus-int::wrt-set image "Height" (/ (* h 96d0) *dpi*))
       (modus-int::wrt-set image "HorizontalAlignment" :left)
       (modus-int::wrt-set image "VerticalAlignment" :top)
       image))))

(defun xaml-alert-spec (h)
  "Alert H as (values TITLE MESSAGE ACTIONS FIELDS SHEET APP), ACTIONS as (title . style): style 0 default, 1 cancel,
   2 destructive.  APP: kiln-native's (app_alert), whose event carries the fields' text."
  (destructuring-bind (title message actions &optional sheet fields app) (ctl-data (ctl-of h))
    (values (or title "") (or message "") (mapcar (lambda (a) (if (consp a) a (cons a 0))) actions)
            fields sheet app)))

(defun xaml-alert-roles (actions sheet app)
  "Which of ACTIONS are the dialog's buttons: (values PRIMARY SECONDARY CLOSE DEFAULT), indices or NIL; PRIMARY :LIST
   for a column of buttons (every action but CLOSE).  UIKit's alert puts its cancel first and its choice last; an
   app alert says which is the cancel, and, as on a Mac, the cancel is the default where the only other choice
   destroys something."
  (let* ((n (length actions))
         (cancels (if app
                      (loop for (nil . style) in actions for i from 0 when (= style 1) collect i)
                      (and (not sheet) (plusp n) (list 0))))
         (others (loop for i below n unless (member i cancels) collect i)))
    (cond ((or sheet (> (length cancels) 1) (> (length others) 2))
           (values :list nil (and app (first cancels)) nil))
          ((null others) (values nil nil (first cancels) nil))
          ((and (null cancels) (= (length others) 1)) (values nil nil (first others) nil))
          (t (let ((others (if app others (reverse others))))      ; UIKit's: the last is the choice
               (values (first others) (second others) (first cancels)
                       (if (and cancels (every (lambda (i) (= 2 (cdr (nth i actions)))) others)) :close :primary)))))))

(defun xaml-cover (kind smoke-p &optional (element (xaml-stretch (modus-int::wrt-new "Windows.UI.Xaml.Controls.Border"))))
  "An island of KIND over the whole window, holding ELEMENT: with SMOKE-P, under it a picture of the window as it was,
   darkened as a dialog's smoke darkens what is under it (an island cannot be clear)."
  (let* ((backdrop (and smoke-p (xaml-backdrop)))                     ; before the island covers the window
         (island (multiple-value-bind (w hh) (hwnd-size *hwnd*)
                   (xaml-new kind element 0 0 (round (* w 96) *dpi*) (round (* hh 96) *dpi*)))))
    (when smoke-p
      (when backdrop
        (modus-int::wrt-send (modus-int::wrt-get (xd island :grid) "Children") "InsertAt" 0 backdrop)
        (modus-int::wrt-unref backdrop))
      ;; the dialog's smoke (SystemControlPageBackgroundMediumAltMediumBrush), which it does not draw over an island
      (let ((brush (modus-int::wrt-new "Windows.UI.Xaml.Media.SolidColorBrush"
                                       (if (xaml-dark-p *xaml-window-rgb*) '(153 0 0 0) '(153 255 255 255)))))
        (modus-int::wrt-set element "Background" brush)
        (modus-int::wrt-unref brush)))
    (push island *xaml-full*)
    island))

(defun xaml-uncover (island)
  (setf *xaml-full* (remove island *xaml-full*))
  (xaml-remove island)
  (remhash island *ctls*))

(defun xaml-alert-make (h)
  (multiple-value-bind (title message actions fields sheet app) (xaml-alert-spec h)
    (multiple-value-bind (primary secondary close default) (xaml-alert-roles actions sheet app)
      (let* ((island (xaml-cover :alert-dialog t))
             (dark (xaml-dark-p *xaml-window-rgb*)))
        (when (string= title "") (rotatef title message))               ; the message alone: as a title
        (setf (gethash h *xaml-alerts*)
              (list* :island island :shown nil :app app :list-p (eq primary :list)
                     :roles (list primary secondary close) :default default
                     (if fields
                         (xaml-alert-panel h island title message actions fields primary secondary close default dark)
                         (xaml-alert-dialog h title message actions primary secondary close default dark))))
        (xaml-alert-show h)))))

(defun xaml-alert-dialog (h title message actions primary secondary close default dark)
  "A ContentDialog for alert H: (:dialog D)."
  (let ((dialog (xaml-new-of "ContentDialog")))
    (modus-int::wrt-set dialog "RequestedTheme" (if dark :dark :light))
    (modus-int::wrt-set dialog "Title" (xaml-text title))
    (if (eq primary :list)
        (let ((stack (xaml-new-of "StackPanel")))
          (modus-int::wrt-set stack "Spacing" 8d0)
          (flet ((add (el) (modus-int::wrt-send (modus-int::wrt-get stack "Children") "Append" el)
                   (modus-int::wrt-unref el)))
            (unless (string= message "")
              (let ((tb (xaml-new-of "TextBlock")))
                (modus-int::wrt-set tb "Text" message)
                (modus-int::wrt-set tb "TextWrapping" :wrap)
                (add tb)))
            (loop for (a) in actions for i from 0
                  unless (eql i close)
                    do (let ((b (xaml-new-of "Button")))
                         (modus-int::wrt-set b "Content" (xaml-text a))
                         (modus-int::wrt-set b "HorizontalAlignment" :stretch)
                         (modus-int::wrt-on b "Click" (list :alert-pick h i))
                         (add b))))
          (modus-int::wrt-set dialog "Content" stack)
          (modus-int::wrt-unref stack))
        (modus-int::wrt-set dialog "Content" (xaml-text message)))
    (flet ((label (i) (car (nth i actions))))
      (when (integerp primary) (modus-int::wrt-set dialog "PrimaryButtonText" (label primary)))
      (when secondary (modus-int::wrt-set dialog "SecondaryButtonText" (label secondary)))
      (cond (close (modus-int::wrt-set dialog "CloseButtonText" (label close)))
            ((null actions) (modus-int::wrt-set dialog "CloseButtonText" "OK")))
      (when default (modus-int::wrt-set dialog "DefaultButton" default)))
    (modus-int::wrt-on dialog "Closed" (list :alert-closed h))
    (list :dialog dialog)))

;;; A dialog with fields is drawn here, in the island, as ContentDialog draws itself (its size, padding, colours,
;;; title and buttons): a TextBox in ContentDialog's popup takes no typing in an island (Server 2022, 20348).

(defun xaml-esc (s)
  (with-output-to-string (o)
    (loop for ch across s
          do (case ch (#\& (write-string "&amp;" o)) (#\< (write-string "&lt;" o)) (#\> (write-string "&gt;" o))
                      (#\" (write-string "&quot;" o)) (t (write-char ch o))))))

(defun xaml-alert-panel (h island title message actions fields primary secondary close default dark)
  "Alert H's dialog drawn in ISLAND: (:panel P :fields ((box . secure) ...))."
  (let* ((buttons (if (eq primary :list)
                      (loop for i below (length actions) unless (eql i close) collect i)
                      (remove nil (list primary secondary close))))
         (accent (case default (:primary primary) (:close close)))
         (k (length buttons))
         (text (with-output-to-string (o)
                 (format o "<Border xmlns='http://schemas.microsoft.com/winfx/2006/xaml/presentation' ~
                             xmlns:x='http://schemas.microsoft.com/winfx/2006/xaml' RequestedTheme='~a' ~
                             HorizontalAlignment='Center' VerticalAlignment='Center' MinWidth='320' MaxWidth='548' ~
                             Background='~a' BorderBrush='~a' BorderThickness='1' Padding='24'><StackPanel>"
                         (if dark "Dark" "Light") (if dark "#FF000000" "#FFFFFFFF") (if dark "#FF3A3B3C" "#FFCCCCCC"))
                 (format o "<TextBlock Text=\"~a\" FontSize='20' TextWrapping='Wrap' Margin='0,0,0,12'/>" (xaml-esc title))
                 (unless (string= message "")
                   (format o "<TextBlock Text=\"~a\" TextWrapping='Wrap' Margin='0,0,0,8'/>" (xaml-esc message)))
                 (loop for (placeholder value secure) in fields for i from 0
                       do (format o "<~a x:Name='f~d' PlaceholderText=\"~a\" ~a=\"~a\" Margin='0,0,0,8'/>"
                                  (if secure "PasswordBox" "TextBox") i (xaml-esc placeholder)
                                  (if secure "Password" "Text") (xaml-esc value)))
                 (if (eq primary :list)
                     (format o "<StackPanel Spacing='8' Margin='0,16,0,0'>")
                     (format o "<Grid Margin='0,16,0,0'><Grid.ColumnDefinitions>~{~a~}</Grid.ColumnDefinitions>"
                             (make-list (max 1 k) :initial-element "<ColumnDefinition/>")))
                 (loop for i in buttons for c from 0
                       do (format o "<Button x:Name='b~d' Content=\"~a\" HorizontalAlignment='Stretch'~@[ Grid.Column='~d'~]~
                                     ~@[ Margin='~a'~]~:[~; Style='{StaticResource AccentButtonStyle}'~]/>"
                                  i (xaml-esc (car (nth i actions)))
                                  (and (not (eq primary :list)) c)
                                  (and (not (eq primary :list)) (> k 1)
                                       (cond ((= c 0) "0,0,2,0") ((= c (1- k)) "2,0,0,0") (t "2,0,2,0")))
                                  (eql i accent)))
                 (format o (if (eq primary :list) "</StackPanel>" "</Grid>"))
                 (format o "</StackPanel></Border>")))
         (panel (modus-int::xaml-load text)))
    (dolist (i buttons)
      (let ((b (modus-int::xaml-find panel (format nil "b~d" i))))
        (modus-int::wrt-on b "Click" (list :alert-pick h i))
        (modus-int::wrt-unref b)))
    (modus-int::wrt-on panel "KeyDown" (list :alert-key h))
    (modus-int::wrt-send (modus-int::wrt-get (xd island :grid) "Children") "Append" panel)
    (list :panel panel
          :fields (loop for f in fields for i from 0
                        collect (cons (modus-int::xaml-find panel (format nil "f~d" i)) (third f))))))

(defun xaml-alert-show (h)
  "Once the island's tree has a XamlRoot (XAML-POLL tries again each frame): the dialog shown over it, or the panel's
   first field focused."
  (let* ((a (gethash h *xaml-alerts*))
         (island (getf a :island))
         (root (modus-int::wrt-get (xd island :grid) "XamlRoot")))
    (when (and root (not (eql root 0)))
      (c *set-focus* (xd island :island))
      (if (getf a :dialog)
          (progn (modus-int::wrt-set (getf a :dialog) "XamlRoot" root)
                 (ignore-errors (modus-int::wrt-unref (modus-int::wrt-send (getf a :dialog) "ShowAsync"))))
          (let ((first (car (first (getf a :fields)))))
            (ignore-errors (modus-int::wrt-send first "Focus" :programmatic)
                           (modus-int::wrt-send first "SelectAll"))))            ; typing replaces it, as a Mac's
      (modus-int::wrt-unref root)
      (setf (getf (gethash h *xaml-alerts*) :shown) t))))

(defun xaml-alert-fit (island)
  "The alert's island over the whole window still, the window resized or not."
  (multiple-value-bind (w hh) (hwnd-size *hwnd*)
    (multiple-value-bind (iw ih) (hwnd-size (ctl-hwnd (ctl-of island)))
      (unless (and (= w iw) (= hh ih))
        (c *set-window-pos* (ctl-hwnd (ctl-of island)) 0 0 0 w hh #x14)              ; NOZORDER NOACTIVATE
        (c *set-window-pos* (xd island :island) 0 0 0 w hh #x14)))))

(defun xaml-dialog-fit (h)
  "A ContentDialog sizes its popup to the XamlRoot only as it opens: once alert H's root has another size (the window
   resized), the dialog takes it (it is its popup's child, as wide as the root), and it is centered again."
  (let* ((a (gethash h *xaml-alerts*))
         (root (modus-int::wrt-get (xd (getf a :island) :grid) "XamlRoot")))
    (when (and root (not (eql root 0)))
      (let ((size (modus-int::wrt-get root "Size")))                               ; (width height) in points
        (unless (equal size (getf a :root-size))
          (when (getf a :root-size)                         ; the size it opened at needs none
            (modus-int::wrt-set (getf a :dialog) "Width" (float (first size) 1d0))     ; it is its popup's child
            (modus-int::wrt-set (getf a :dialog) "Height" (float (second size) 1d0)))
          (setf (getf (gethash h *xaml-alerts*) :root-size) size)))
      (modus-int::wrt-unref root))))

(defun xaml-alert-send (h a index)
  "Alert H's :alert event: INDEX, or for an app alert (INDEX text ...), its fields' text."
  (ui-event (list :alert h (if (getf a :app)
                               (cons index (mapcar (lambda (f)
                                                     (or (modus-int::wrt-get (car f) (if (cdr f) "Password" "Text")) ""))
                                                   (getf a :fields)))
                               index))))

(defun xaml-alert-done (h)
  "Alert H's island gone, and the next alert up."
  (let ((a (gethash h *xaml-alerts*)))
    (when a
      (remhash h *xaml-alerts*)
      (dolist (f (getf a :fields)) (modus-int::wrt-unref (car f)))
      (when (getf a :dialog) (modus-int::wrt-unref (getf a :dialog)))
      (when (getf a :panel) (modus-int::wrt-unref (getf a :panel)))
      (xaml-uncover (getf a :island))
      (let ((next (pop *xaml-alert-queue*)))
        (when next (xaml-alert-make next))))))

(defun xaml-alert-closed (h args)
  "The ContentDialog of alert H closed: its choice an :alert event (a column's was sent as picked)."
  (let ((a (gethash h *xaml-alerts*)))
    (when a
      (destructuring-bind (primary secondary close) (getf a :roles)
        (let* ((r (modus-int::wrt-get args "Result"))                ; ContentDialogResult: None 0, Primary 1, Secondary 2
               (index (case r
                        ((1 :primary) primary)
                        ((2 :secondary) secondary)
                        (t (or close (and (not (getf a :list-p)) 0))))))  ; Esc: the cancel; a column's, nothing
          (when (and (integerp index) (not (getf a :picked)))
            (xaml-alert-send h a index))))
      (xaml-alert-done h))))

(defun xaml-alert-pick (h i)
  (let ((a (gethash h *xaml-alerts*)))
    (when (and a (not (getf a :picked)))
      (xaml-alert-send h a i)
      (setf (getf (gethash h *xaml-alerts*) :picked) t)
      (if (getf a :dialog)
          (ignore-errors (modus-int::wrt-send (getf a :dialog) "Hide"))     ; then Closed
          (xaml-alert-done h)))))

(defun xaml-alert-key (h args)
  "A key in alert H's panel: Enter its default button, Esc its cancel, as ContentDialog's."
  (let ((a (gethash h *xaml-alerts*)) (key (modus-int::wrt-get args "Key")))
    (when a
      (destructuring-bind (primary secondary close) (getf a :roles)
        (declare (ignore secondary))
        (let ((i (cond ((member key '(13 :enter)) (case (getf a :default) (:primary primary) (:close close)
                                                    (t (and (not (getf a :list-p)) close))))
                       ((member key '(27 :escape)) close))))
          (when (integerp i)
            (modus-int::wrt-set args "Handled" t)
            (xaml-alert-pick h i)))))))

;;; ---- taking over --------------------------------------------------------------------------------------------------

(when (setf *xaml* (xaml-try))
  (defswift "ui_label_new" (a n x y w h) (xaml-label-new a n x y w h))
  (defswift "ui_button_new" (a n x y w h) (xaml-button-new a n x y w h))
  (defswift "ui_slider_new" (v x y w h) (xaml-slider-new v x y w h))
  (defswift "ui_switch_new" (on x y) (xaml-switch-new on x y))
  (defswift "ui_text_field_new" (a n x y w h) (xaml-text-field-new a n x y w h :text-field))
  (defswift "ui_search_bar_new" (a n x y w h) (xaml-text-field-new a n x y w h :search-bar))
  (defswift "ui_text_view_new" (a n x y w h) (xaml-text-view-new a n x y w h))
  (defswift "ui_progress_new" (p x y w h) (xaml-progress-new p x y w h))
  (defswift "ui_spinner_new" (x y w h) (xaml-spinner-new x y w h))
  (defswift "ui_segmented_new" (a n x y w h) (xaml-segmented-new a n x y w h))
  (defswift "ui_picker_new" (a n x y w h) (xaml-picker-new a n x y w h))
  (defswift "ui_menu_button_new" (a n x y w h) (xaml-menu-button-new a n x y w h))
  (defswift "ui_list_new" (x y w h) (xaml-list-new x y w h))
  (defswift "ui_toolbar_new" (a n x y w h) (xaml-toolbar-new a n x y w h))
  (defswift "ui_grid_new" (a n x y w h) (xaml-grid-new a n x y w h))
  (defswift "ui_collection_new" (a n x y w h) (xaml-collection-new a n x y w h))
  (defswift "ui_tab_bar_new" (a n x y w h) (xaml-tab-bar-new a n x y w h))
  (defswift "ui_stepper_new" (value x y) (xaml-stepper-new value x y))
  (defswift "ui_date_new" (seconds x y) (xaml-date-new seconds x y))
  (defswift "ui_calendar_new" (seconds x y w h) (xaml-calendar-new seconds x y w h))
  (defswift "ui_color_well_new" (rgb x y w h) (xaml-color-well-new rgb x y w h))
  (defswift "ui_page_new" (pages current x y) (xaml-page-new pages current x y))
  (defswift "ui_alert_new" (ta tn ma mn sheet)                     ; win-host's, and whether it is a sheet
    (new-handle (make-ctl :kind :alert :data (list (utf8-text ta tn) (utf8-text ma mn) '() (not (eql sheet 0))))))
  (defswift "ui_alert_present" (h) (xaml-alert-present h))
  ;; a list's other calls: a XAML list's, else the Win32 one's as before
  (flet ((also (name xaml)
           (let ((win32 (gethash name *swift*)))
             (setf (gethash name *swift*)
                   (lambda (&optional (h 0) &rest more)
                     (let ((ctl (gethash h *ctls*)))
                       (if (and ctl (eq (ctl-kind ctl) :xaml) (eq (xd h :kind) :list))
                           (apply xaml h more)
                           (apply win32 h more))))))))
    (also "ui_list_set_data" (lambda (h &optional (a 0) (n 0) &rest r) (declare (ignore r)) (xaml-list-set-data h a n)))
    (also "ui_list_actions" (lambda (h &optional (a 0) (n 0) &rest r) (declare (ignore r)) (setf (choice-list-actions (xd h :state)) (term-titles a n))
                              (xaml-list-menu h)))
    (also "ui_list_editing" (lambda (h &optional (on 0) &rest r) (declare (ignore r)) (setf (choice-list-editing (xd h :state)) (not (eql on 0)))
                              (xaml-list-menu h)))
    (also "ui_refresh_on" (lambda (h &rest r) (declare (ignore r)) (setf (choice-list-refresh (xd h :state)) t)
                            (xaml-list-menu h))))
  (setf (gethash :xaml *set-text-handlers*) #'xaml-set-text
        (gethash :xaml *text-value-handlers*) #'xaml-text-value
        (gethash :xaml *set-value-handlers*) #'xaml-set-value
        (gethash :xaml *frame-handlers*) #'xaml-frame
        (gethash :xaml *remove-handlers*) #'xaml-remove)
  ;; the scroll, paging and zoom views stay Win32 windows: their scroll bars in Windows' dark style (1809 and later),
  ;; on the windows' thread, when the paper behind them is dark
  (let ((theme (modus-int::w32-proc "uxtheme.dll" "SetWindowTheme")))
    (dolist (name '("ui_scroll_new" "ui_paging_new" "ui_zoom_scroll_new"))
      (let ((make (gethash name *swift*)))
        (setf (gethash name *swift*)
              (lambda (&rest args)
                (let* ((h (apply make args)) (ctl (gethash h *ctls*)))
                  (when (and ctl (/= 0 (ctl-hwnd ctl)) (/= 0 theme) (xaml-dark-p *xaml-window-rgb*))
                    (u theme (ctl-hwnd ctl) (wide1 "DarkMode_Explorer") 0))
                  h))))))
  ;; a container removed: the XAML controls in it closed first
  (let ((remove (gethash "ui_remove" *swift*)))
    (setf (gethash "ui_remove" *swift*)
          (lambda (&optional (h 0) &rest more)
            (let ((ctl (gethash h *ctls*)))
              (when (and ctl (not (eq (ctl-kind ctl) :xaml))) (xaml-remove-inside (ctl-hwnd ctl))))
            (apply remove h more))))
  ;; after a control moves into a panel, the colour behind it is the panel's
  (let ((add (gethash "ui_add" *swift*)))
    (setf (gethash "ui_add" *swift*)
          (lambda (&optional (parent 0) (child 0) &rest more)
            (prog1 (apply add parent child more)
              (let ((ctl (gethash child *ctls*)))
                (when (and ctl (eq (ctl-kind ctl) :xaml))
                  (xaml-paint (xd child :grid) (xaml-behind (ctl-hwnd (ctl-of parent))) (xd child :element)))))))))
