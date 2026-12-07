;;;; win-ui-xaml.lisp -- the basic controls as Windows' own (XAML), where Windows will host them.
;;;;
;;;; On a Mac the controls are AppKit's; here they were Win32's common controls, which look like Windows of 2009.
;;;; Windows' current controls are XAML.  modus-winrt (modus/net/win32-winrt-bridge.lisp) calls any of them by name,
;;;; and this file makes the Swift calls' label, button, slider, switch, text field, text view, search bar, progress
;;;; bar and spinner XAML ones: the same handles, frames and events (:tap, :slider, :switch, :text), so ios-swift.lisp
;;;; and the apps above it do not change.  The other kinds stay Win32.  Loaded last by LOAD-WIDGETS; VESSEL_WIN_UI=win32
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

(defun xaml-paint (grid rgb)
  "GRID painted RGB, its controls in the theme that reads on it."
  (let ((brush (modus-int::wrt-new "Windows.UI.Xaml.Media.SolidColorBrush" (xaml-color rgb))))
    (modus-int::wrt-set grid "Background" brush)
    (modus-int::wrt-unref brush))
  (modus-int::wrt-set grid "RequestedTheme" (if (xaml-dark-p rgb) :dark :light)))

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
      (xaml-paint grid *xaml-window-rgb*)
      (modus-int::wrt-send (modus-int::wrt-get grid "Children") "Append" element)
      (modus-int::wrt-set src "Content" grid)
      (c *set-window-pos* island 0 0 0 (px w) (px h) #x54)                             ; NOZORDER NOACTIVATE SHOW
      (values host (list :element element :source src :native native :grid grid :island island)))))

(defun xaml-new (kind element x y w h &optional value)
  (multiple-value-bind (host data) (xaml-island element x y w h)
    (new-handle (make-ctl :kind :xaml :hwnd host :value value :data (list* :kind kind data)))))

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
      (t ""))))

(defun xaml-set-value (h v)
  (let ((el (xel h)) (ctl (ctl-of h)))
    (setf (ctl-value ctl) v)
    (case (xd h :kind)
      (:slider (modus-int::wrt-set el "Value" (float v 1d0)))
      (:switch (modus-int::wrt-set el "IsOn" (and v (/= v 0))))
      (:progress (modus-int::wrt-set el "Value" (float (clamp-percent v) 1d0)))
      (:spinner (modus-int::wrt-set el "IsActive" (and v (/= v 0)))))))

(defun xaml-frame (h x y w hh)
  (let ((ctl (ctl-of h)))
    (when (eq (xd h :kind) :switch) (setf w 52 hh 32))
    (c *set-window-pos* (ctl-hwnd ctl) 0 (px x) (px y) (px w) (px hh) #x14)            ; NOZORDER NOACTIVATE
    (c *set-window-pos* (xd h :island) 0 0 0 (px w) (px hh) #x14)))

(defun xaml-remove (h)
  "Its island closed and its host destroyed here (a window may be destroyed only by its own thread)."
  (let ((ctl (ctl-of h)))
    (ignore-errors (modus-int::wrt-send (xd h :source) "Close"))
    (modus-int::w32-com-release (xd h :native))
    (modus-int::wrt-unref (xd h :source))
    (remhash (ctl-hwnd ctl) *by-hwnd*)
    (c *destroy-window* (ctl-hwnd ctl))
    (setf (ctl-hwnd ctl) 0)))

(defun xaml-behind (hwnd)
  "The colour behind a control whose host is now a child of HWND: a panel's, else the window's."
  (loop for w = hwnd then (logand (c *get-parent* w) #xFFFFFFFFFFFF)
        repeat 16
        until (or (zerop w) (= w *hwnd*))
        do (let* ((h (gethash w *by-hwnd*)) (ctl (and h (gethash h *ctls*))))
             (when (and ctl (eq (ctl-kind ctl) :panel)) (return-from xaml-behind *panel-rgb*))))
  *xaml-window-rgb*)

(defun xaml-poll ()
  "The XAML controls' events since the last frame, as the Win32 ones' (PUMP calls this each frame)."
  (dolist (e (modus-int::wrt-ui-events))
    (destructuring-bind (id sender args) e
      (declare (ignore args))
      (modus-int::wrt-unref sender)
      (let ((h (second id)))
        (when (gethash h *ctls*)
          (ecase (first id)
            (:tap (ui-event (list :tap h)))
            (:text (ui-event (list :text h)))
            (:switch (let ((v (if (modus-int::wrt-get (xel h) "IsOn") 1 0)))
                       (setf (ctl-value (ctl-of h)) v)
                       (ui-event (list :switch h v))))
            (:slider (let ((v (round (modus-int::wrt-get (xel h) "Value"))))
                       (unless (eql v (ctl-value (ctl-of h)))
                         (setf (ctl-value (ctl-of h)) v)
                         (ui-event (list :slider h v)))))))))))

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
  (setf (gethash :xaml *set-text-handlers*) #'xaml-set-text
        (gethash :xaml *text-value-handlers*) #'xaml-text-value
        (gethash :xaml *set-value-handlers*) #'xaml-set-value
        (gethash :xaml *frame-handlers*) #'xaml-frame
        (gethash :xaml *remove-handlers*) #'xaml-remove)
  ;; after a control moves into a panel, the colour behind it is the panel's
  (let ((add (gethash "ui_add" *swift*)))
    (setf (gethash "ui_add" *swift*)
          (lambda (&optional (parent 0) (child 0) &rest more)
            (prog1 (apply add parent child more)
              (let ((ctl (gethash child *ctls*)))
                (when (and ctl (eq (ctl-kind ctl) :xaml))
                  (xaml-paint (xd child :grid) (xaml-behind (ctl-hwnd (ctl-of parent)))))))))))
