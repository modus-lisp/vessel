;;;; win-ui-xaml-app.lisp -- kiln-native's app layer (win-ui-app.lisp's calls) as Windows' own XAML, where Windows
;;;; hosts it: a navigation is one island over the window, its bar (back, the screen's buttons, its title) and its
;;;; screens XAML; a table a ListView of rows as Windows lists them (an icon, a title and a line under it, a detail,
;;;; a chevron), its sections headed; a row's actions its context menu (a right click, a long press); the compose bar
;;;; a TextBox and an accent Send; a form a dialog over the app, as an alert's.  The events are win-ui-app's (and
;;;; Native.swift's), so the apps do not change.  Loaded by LOAD-WIDGETS after win-ui-xaml.lisp; without XAML,
;;;; win-ui-app.lisp's Win32 ones stay.

(in-package #:vessel-windows)

;;; ---- a little XAML ---------------------------------------------------------------------------------------------------

(defparameter +xa-ns+ "xmlns='http://schemas.microsoft.com/winfx/2006/xaml/presentation' xmlns:x='http://schemas.microsoft.com/winfx/2006/xaml'")

(defun xs (obj prop value) (modus-int::wrt-set obj prop value))
(defun xg (obj prop) (modus-int::wrt-get obj prop))
(defun xc (obj method &rest args) (apply #'modus-int::wrt-send obj method args))
(defun xu (obj) (unless (or (null obj) (eql obj 0)) (modus-int::wrt-unref obj)))
(defun xf (root name) (modus-int::xaml-find root name))
(defun xload (fmt &rest args) (modus-int::xaml-load (apply #'format nil fmt args)))

(defun xkids (panel f)
  (let ((kids (xg panel "Children"))) (unwind-protect (funcall f kids) (xu kids))))
(defun xadd (panel el) (xkids panel (lambda (k) (xc k "Append" el))))
(defun xclear (panel) (xkids panel (lambda (k) (xc k "Clear"))))
(defun xshow (el on) (xs el "Visibility" (if on :visible :collapsed)))

(defun xon (obj event f &optional data)
  "F called with the event's args and DATA (from XAML-POLL, before the args go)."
  (modus-int::wrt-on obj event (list :fn 0 f data)))

(defun xa-part (kind data)
  "A handle without a window: a bar button, a compose bar, a table -- what events name."
  (new-handle (make-ctl :kind kind :data data)))

(defun xa-hex (rgb) (format nil "#FF~6,'0x" (logand rgb #xFFFFFF)))

(defun xa-glyph (name)
  "An SF Symbol's name as a Segoe MDL2 Assets glyph (a string), or NIL."
  (let ((code (cond ((null name) nil)
                    ((string= name "xmark") #xE711)
                    ((string= name "ellipsis") #xE712)
                    ((string= name "plus") #xE710)
                    ((search "chevron.left" name) #xE72B)
                    ((search "gear" name) #xE713)
                    ((search "tray" name) #xE715)
                    ((search "archivebox" name) #xE7B8)
                    ((search "folder" name) #xE8B7)
                    ((search "doc" name) #xE8A5)
                    ((search "bubble" name) #xE8BD)
                    ((search "person" name) #xE77B)
                    ((search "trash" name) #xE74D)
                    ((search "pencil" name) #xE70F)
                    ((search "square.and.arrow.up" name) #xE72D)
                    ((search "magnifyingglass" name) #xE721)
                    ((search "star" name) #xE734)
                    ((search "flag" name) #xE7C1)
                    ((search "bell" name) #xEA8F)
                    ((search "textformat" name) #xE8D2)
                    ((search "arrow.clockwise" name) #xE72C)
                    ((search "info" name) #xE946)
                    ((search "lock" name) #xE72E)
                    ((search "key" name) #xE8D7)
                    ((search "photo" name) #xEB9F)
                    ((search "circle" name) #xEA3A))))
    (and code (string (code-char code)))))

(defun xa-glyph-xml (name) (let ((g (xa-glyph name))) (and g (format nil "&#x~x;" (char-code (char g 0))))))

;;; ---- the navigation -------------------------------------------------------------------------------------------------

(defstruct xnav handle island root back left right title content (screens '()) home)
(defstruct xscreen nav handle (title "") root (left '()) (right '()) table compose)
(defstruct xtable handle screen list empty (rows '()) (actions '()) flyout empty-spec (right-row nil))

(defvar *xa-navs* '())

(defun xa-of (h kind) (let ((ctl (gethash h *ctls*))) (and ctl (eq (ctl-kind ctl) kind) (ctl-data ctl))))

(defun xa-nav-present (title)
  (let* ((root (xload "<Grid ~a><Grid.RowDefinitions><RowDefinition Height='48'/><RowDefinition/></Grid.RowDefinitions>
  <Grid Padding='4,0,4,0' BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='0,0,0,1'>
    <Grid.ColumnDefinitions><ColumnDefinition Width='Auto'/><ColumnDefinition Width='Auto'/><ColumnDefinition/><ColumnDefinition Width='Auto'/></Grid.ColumnDefinitions>
    <Button x:Name='back' Style='{StaticResource NavigationBackButtonNormalStyle}' Visibility='Collapsed' VerticalAlignment='Center'/>
    <StackPanel x:Name='left' Grid.Column='1' Orientation='Horizontal' VerticalAlignment='Center'/>
    <TextBlock x:Name='title' Grid.Column='2' VerticalAlignment='Center' Margin='8,0' FontSize='18' TextTrimming='CharacterEllipsis'/>
    <StackPanel x:Name='right' Grid.Column='3' Orientation='Horizontal' VerticalAlignment='Center'/>
  </Grid>
  <Grid x:Name='content' Grid.Row='1'/></Grid>" +xa-ns+))
         (island (xaml-cover :app-nav nil root))
         (nav (make-xnav :island island :root root :back (xf root "back") :left (xf root "left")
                         :right (xf root "right") :title (xf root "title") :content (xf root "content"))))
    (setf (xnav-handle nav) (xa-part :xa-nav nav))
    (xon (xnav-back nav) "Click" (lambda (args nav) (declare (ignore args)) (xa-pop nav)) nav)
    (push nav *xa-navs*)
    (c *set-focus* (xd island :island))
    (setf (xnav-home nav) (xa-screen-new nav title))
    (xa-show nav (xnav-home nav))
    (xnav-handle nav)))

(defun xa-top (nav) (first (xnav-screens nav)))

(defun xa-bar (nav)
  "The top screen on the bar: its title, its buttons, back when there is a screen under it."
  (let ((s (xa-top nav)))
    (xclear (xnav-left nav)) (xclear (xnav-right nav))
    (when s
      (xs (xnav-title nav) "Text" (xscreen-title s))
      (dolist (b (reverse (xscreen-left s))) (xadd (xnav-left nav) b))
      (dolist (b (xscreen-right s)) (xadd (xnav-right nav) b))
      (xshow (xnav-back nav) (rest (xnav-screens nav)))
      (xclear (xnav-content nav))
      (xadd (xnav-content nav) (xscreen-root s)))))

(defun xa-screen-new (nav title)
  "A screen of NAV, not shown yet: its handle."
  (let* ((root (xload "<Grid ~a><Grid.RowDefinitions><RowDefinition/><RowDefinition Height='Auto'/></Grid.RowDefinitions></Grid>"
                      +xa-ns+))
         (s (make-xscreen :nav nav :title title :root root)))
    (setf (xscreen-handle s) (xa-part :xa-screen s))))

(defun xa-show (nav h)
  "Screen H pushed on NAV, shown."
  (let ((s (xa-of h :xa-screen)))
    (when (and s (not (member s (xnav-screens nav))))
      (push s (xnav-screens nav))
      (xa-bar nav)))
  0)

(defun xa-pop (nav)
  "The top screen goes, the one under it shows: (:pop screen)."
  (when (rest (xnav-screens nav))
    (let ((s (pop (xnav-screens nav))))
      (xa-bar nav)
      (xa-screen-drop s)
      (ui-event (list :pop (xscreen-handle s)))))
  0)

(defun xa-screen-drop (s)
  (let ((tb (xscreen-table s)))
    (when tb (remhash (xtable-handle tb) *ctls*) (xu (xtable-list tb)) (xu (xtable-empty tb)) (xu (xtable-flyout tb))))
  (dolist (b (append (xscreen-left s) (xscreen-right s))) (xu b))
  (when (xscreen-compose s) (remhash (xscreen-compose s) *ctls*))
  (xu (xscreen-root s))
  (remhash (xscreen-handle s) *ctls*))

(defun xa-nav-dismiss (h)
  (let ((nav (xa-of h :xa-nav)))
    (when nav
      (setf *xa-navs* (remove nav *xa-navs*))
      (dolist (s (xnav-screens nav)) (xa-screen-drop s))
      (xaml-uncover (xnav-island nav))
      (dolist (o (list (xnav-back nav) (xnav-left nav) (xnav-right nav) (xnav-title nav) (xnav-content nav)
                       (xnav-root nav)))
        (xu o))
      (remhash h *ctls*)))
  0)

(defun xa-set-title (h title)
  (let ((s (xa-of h :xa-screen)))
    (when s
      (setf (xscreen-title s) title)
      (when (eq s (xa-top (xscreen-nav s))) (xs (xnav-title (xscreen-nav s)) "Text" title))))
  0)

;;; ---- bar buttons and menus ------------------------------------------------------------------------------------------

(defun xa-bar-button-element (text)
  (let ((g (xa-glyph-xml text)))
    (xload "<Button ~a Background='Transparent' BorderThickness='0' MinWidth='40' Height='40' Padding='8,0' ~
            VerticalAlignment='Center'>~:[~a~;<FontIcon FontFamily='Segoe MDL2 Assets' FontSize='16' Glyph='~a'/>~]</Button>"
           +xa-ns+ g (or g (xaml-esc text)))))

(defun xa-bar-button (h text right)
  (let ((s (xa-of h :xa-screen)))
    (if (null s)
        0
        (let* ((b (xa-bar-button-element text))
               (hd (xa-part :xa-button b)))
          (xon b "Click" (lambda (args hd) (declare (ignore args)) (ui-event (list :tap hd))) hd)
          (if right (push b (xscreen-right s)) (push b (xscreen-left s)))
          (when (eq s (xa-top (xscreen-nav s))) (xa-bar (xscreen-nav s)))
          hd))))

(defun xa-menu-items (flyout hd items)
  "FLYOUT's items: ITEMS (plists :id :title :on :group), a separator between groups; a choice (:menu HD id)."
  (xkids-items flyout (lambda (k) (xc k "Clear")))
  (let ((group nil))
    (dolist (it items)
      (when (and group (not (eql group (getf it :group))))
        (let ((sep (modus-int::wrt-new "Windows.UI.Xaml.Controls.MenuFlyoutSeparator")))
          (xkids-items flyout (lambda (k) (xc k "Append" sep))) (xu sep)))
      (setf group (getf it :group))
      (let ((mi (modus-int::wrt-new (if (member :on it) "Windows.UI.Xaml.Controls.ToggleMenuFlyoutItem"
                                        "Windows.UI.Xaml.Controls.MenuFlyoutItem"))))
        (xs mi "Text" (or (getf it :title) ""))
        (when (member :on it) (xs mi "IsChecked" (and (getf it :on) t)))
        (xon mi "Click" (lambda (args d) (declare (ignore args)) (ui-event (list :menu (car d) (cdr d))))
             (cons hd (getf it :id)))
        (xkids-items flyout (lambda (k) (xc k "Append" mi)))
        (xu mi)))))

(defun xkids-items (flyout f)
  (let ((items (xg flyout "Items"))) (unwind-protect (funcall f items) (xu items))))

(defun xa-bar-menu (h spec)
  (let ((s (xa-of h :xa-screen)))
    (if (null s)
        0
        (let* ((b (xa-bar-button-element (or (getf spec :symbol) "ellipsis")))
               (flyout (modus-int::wrt-new "Windows.UI.Xaml.Controls.MenuFlyout"))
               (hd (xa-part :xa-button b)))
          (setf (ctl-value (ctl-of hd)) flyout)
          (xa-menu-items flyout hd (getf spec :items))
          (xs b "Flyout" flyout)
          (if (getf spec :right) (push b (xscreen-right s)) (push b (xscreen-left s)))
          (when (eq s (xa-top (xscreen-nav s))) (xa-bar (xscreen-nav s)))
          hd))))

(defun xa-bar-menu-set (hd items)
  (let ((flyout (and (gethash hd *ctls*) (ctl-value (ctl-of hd)))))
    (when flyout (xa-menu-items flyout hd items)))
  0)

(defun xa-bar-button-enable (hd on)
  (let ((ctl (gethash hd *ctls*)))
    (when (and ctl (eq (ctl-kind ctl) :xa-button)) (xs (ctl-data ctl) "IsEnabled" (not (eql on 0)))))
  0)

;;; ---- tables ---------------------------------------------------------------------------------------------------------

(defun xa-table (h)
  (let ((s (xa-of h :xa-screen)))
    (if (or (null s) (xscreen-table s))
        (if s (xtable-handle (xscreen-table s)) 0)
        (let* ((list (xload "<ListView ~a SelectionMode='None' IsItemClickEnabled='True'>
  <ListView.ItemContainerStyle><Style TargetType='ListViewItem'><Setter Property='HorizontalContentAlignment' Value='Stretch'/></Style></ListView.ItemContainerStyle></ListView>" +xa-ns+))
               (empty (xload "<StackPanel ~a VerticalAlignment='Center' HorizontalAlignment='Center' Margin='24' Visibility='Collapsed'>
  <FontIcon x:Name='icon' FontFamily='Segoe MDL2 Assets' FontSize='40' Opacity='0.5' Margin='0,0,0,12'/>
  <TextBlock x:Name='title' FontSize='20' TextAlignment='Center' TextWrapping='Wrap'/>
  <TextBlock x:Name='message' Opacity='0.7' TextAlignment='Center' TextWrapping='Wrap' Margin='0,4,0,0'/></StackPanel>" +xa-ns+))
               (tb (make-xtable :screen s :list list :empty empty)))
          (xadd (xscreen-root s) list)
          (xadd (xscreen-root s) empty)
          (setf (xscreen-table s) tb
                (xtable-handle tb) (xa-part :xa-table tb))))))

(defun xa-row-element (tb row index)
  "ROW (a plist) as a ListView row."
  (let* ((glyph (xa-glyph-xml (getf row :image)))
         (sub (getf row :subtitle)) (detail (getf row :detail)) (dot (getf row :dot))
         (el (xload "<Grid ~a Background='Transparent' MinHeight='44' Padding='0,6'>
  <Grid.ColumnDefinitions><ColumnDefinition Width='Auto'/><ColumnDefinition/><ColumnDefinition Width='Auto'/><ColumnDefinition Width='Auto'/></Grid.ColumnDefinitions>
  ~@[<FontIcon FontFamily='Segoe MDL2 Assets' FontSize='18' Width='24' Margin='0,0,12,0' VerticalAlignment='Center' Glyph='~a'/>~]
  <StackPanel Grid.Column='1' VerticalAlignment='Center'>
    <TextBlock Text=\"~a\" TextTrimming='CharacterEllipsis'/>
    ~@[<TextBlock Text=\"~a\" FontSize='12' Opacity='0.7' TextTrimming='CharacterEllipsis'/>~]
  </StackPanel>
  <StackPanel Grid.Column='2' Orientation='Horizontal' VerticalAlignment='Center' Margin='8,0,0,0'>
    ~@[<Ellipse Width='8' Height='8' Fill='~a' Margin='0,0,8,0' VerticalAlignment='Center'/>~]
    ~@[<TextBlock Text=\"~a\" Opacity='0.7' VerticalAlignment='Center'/>~]
  </StackPanel>
  ~:[~;<FontIcon Grid.Column='3' FontFamily='Segoe MDL2 Assets' FontSize='12' Opacity='0.6' Margin='8,0,0,0' VerticalAlignment='Center' Glyph='&#xE76C;'/>~]
</Grid>" +xa-ns+ glyph (xaml-esc (or (getf row :title) ""))
                    (and sub (plusp (length sub)) (xaml-esc sub))
                    (and (integerp dot) (xa-hex dot))
                    (and detail (plusp (length (princ-to-string detail))) (xaml-esc (princ-to-string detail)))
                    (getf row :chevron))))
    (xon el "Tapped" (lambda (args d) (declare (ignore args)) (ui-event (list :select (car d) (cdr d))))
         (cons (xtable-handle tb) index))
    (when (xtable-flyout tb)
      (xs el "ContextFlyout" (xtable-flyout tb))
      (xon el "RightTapped" (lambda (args d) (declare (ignore args)) (setf (xtable-right-row (car d)) (cdr d)))
           (cons tb index)))
    el))

(defun xa-table-fill (tb)
  "TB's ListView: its rows, a header where the section changes; the empty view while there are none."
  (let ((items (xg (xtable-list tb) "Items")) (section nil))
    (xc items "Clear")
    (loop for row in (xtable-rows tb) for i from 0
          do (let ((sec (getf row :section)))
               (when (and sec (not (equal sec section)))
                 (let ((head (xload "<TextBlock ~a Text=\"~a\" FontWeight='SemiBold' Opacity='0.7' Margin='0,12,0,4' IsHitTestVisible='False'/>"
                                    +xa-ns+ (xaml-esc sec))))
                   (xc items "Append" head) (xu head)))
               (setf section sec))
             (let ((el (xa-row-element tb row i)))
               (xc items "Append" el) (xu el)))
    (xu items))
  (xa-table-empty-show tb))

(defun xa-table-empty-show (tb)
  (let ((none (and (null (xtable-rows tb)) (xtable-empty-spec tb))))
    (xshow (xtable-empty tb) none)
    (xshow (xtable-list tb) (not none))))

(defun xa-table-set (h rows)
  (let ((tb (xa-of h :xa-table)))
    (when tb (setf (xtable-rows tb) (if (listp rows) rows '())) (xa-table-fill tb)))
  0)

(defun xa-table-empty (h spec)
  (let ((tb (xa-of h :xa-table)))
    (when tb
      (setf (xtable-empty-spec tb) spec)
      (let ((e (xtable-empty tb)))
        (let ((icon (xf e "icon")) (title (xf e "title")) (message (xf e "message")))
          (xs icon "Glyph" (or (xa-glyph (getf spec :image)) ""))
          (xs title "Text" (or (getf spec :title) ""))
          (xs message "Text" (or (getf spec :message) ""))
          (xu icon) (xu title) (xu message)))
      (xa-table-empty-show tb)))
  0)

(defun xa-table-actions (h actions)
  "A row's actions (plists :title :destructive): its context menu; a choice is (:rowaction table (action row))."
  (let ((tb (xa-of h :xa-table)))
    (when tb
      (setf (xtable-actions tb) (if (listp actions) actions '()))
      (xu (xtable-flyout tb))
      (setf (xtable-flyout tb) nil)
      (when (xtable-actions tb)
        (let ((flyout (modus-int::wrt-new "Windows.UI.Xaml.Controls.MenuFlyout")))
          (loop for a in (xtable-actions tb) for i from 0
                do (let ((mi (modus-int::wrt-new "Windows.UI.Xaml.Controls.MenuFlyoutItem")))
                     (xs mi "Text" (or (getf a :title) ""))
                     (when (getf a :destructive)
                       (let ((red (modus-int::wrt-new "Windows.UI.Xaml.Media.SolidColorBrush" '(255 232 17 35))))
                         (xs mi "Foreground" red) (xu red)))
                     (xon mi "Click" (lambda (args d) (declare (ignore args))
                                       (let ((row (xtable-right-row (car d))))
                                         (when row (ui-event (list :rowaction (xtable-handle (car d)) (list (cdr d) row))))))
                          (cons tb i))
                     (xkids-items flyout (lambda (k) (xc k "Append" mi)))
                     (xu mi)))
          (setf (xtable-flyout tb) flyout)))
      (xa-table-fill tb)))
  0)

(defun xa-table-scroll-end (h)
  (let ((tb (xa-of h :xa-table)))
    (when tb
      (let* ((items (xg (xtable-list tb) "Items")) (n (xg items "Size")))
        (when (and (integerp n) (plusp n))
          (let ((last (xc items "GetAt" (1- n))))
            (ignore-errors (xc (xtable-list tb) "ScrollIntoView" last))
            (xu last)))
        (xu items))))
  0)

;;; ---- the compose bar ------------------------------------------------------------------------------------------------

(defun xa-compose (h placeholder)
  (let ((s (xa-of h :xa-screen)))
    (if (null s)
        0
        (let* ((bar (xload "<Grid ~a Grid.Row='1' Padding='8' BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='0,1,0,0'>
  <Grid.ColumnDefinitions><ColumnDefinition/><ColumnDefinition Width='Auto'/></Grid.ColumnDefinitions>
  <TextBox x:Name='text' PlaceholderText=\"~a\" VerticalAlignment='Center'/>
  <Button x:Name='send' Grid.Column='1' Content='Send' Margin='8,0,0,0' Style='{StaticResource AccentButtonStyle}'/></Grid>"
                           +xa-ns+ (xaml-esc placeholder)))
               (text (xf bar "text")) (send (xf bar "send"))
               (hd (xa-part :xa-compose text)))
          (xon send "Click" (lambda (args hd) (declare (ignore args)) (xa-compose-send hd)) hd)
          (xon text "KeyDown" (lambda (args hd)
                                (when (member (xg args "Key") '(13 :enter))
                                  (xs args "Handled" t)
                                  (xa-compose-send hd)))
               hd)
          (xu send)
          (xadd (xscreen-root s) bar)
          (xu bar)
          (setf (xscreen-compose s) hd)))))

(defun xa-compose-send (hd)
  "What the compose bar holds, sent (:compose handle text) and cleared -- unless it is only blank."
  (let* ((text-box (ctl-data (ctl-of hd)))
         (text (string-trim '(#\Space #\Tab #\Return #\Newline) (or (xg text-box "Text") ""))))
    (when (plusp (length text))
      (ui-event (list :compose hd text)))
    (xs text-box "Text" "")))

;;; ---- forms ----------------------------------------------------------------------------------------------------------
;;;
;;; A form is a dialog over the app, as an alert with fields is (win-ui-xaml.lisp): its title, a row per field (the
;;; label over the control), its buttons, its notes, then Cancel and Save (the accent).  Enter is Save, Esc Cancel.

(defun xa-form-show (h)
  (let ((f (ap-form-of h)))
    (when f
      (let* ((fields (ap-form-fields f))
             (text (with-output-to-string (o)
                     (format o "<Border ~a HorizontalAlignment='Center' VerticalAlignment='Center' MinWidth='320' MaxWidth='548' ~
                                Background='~a' BorderBrush='~a' BorderThickness='1' Padding='24'><StackPanel>"
                             +xa-ns+ (if (xaml-dark-p *xaml-window-rgb*) "#FF000000" "#FFFFFFFF")
                             (if (xaml-dark-p *xaml-window-rgb*) "#FF3A3B3C" "#FFCCCCCC"))
                     (format o "<TextBlock Text=\"~a\" FontSize='20' TextWrapping='Wrap' Margin='0,0,0,16'/>" (xaml-esc (ap-form-title f)))
                     (loop for spec in fields for i from 0
                           do (let ((label (xaml-esc (or (getf spec :label) "")))
                                    (value (or (getf spec :value) ""))
                                    (placeholder (xaml-esc (or (getf spec :placeholder) ""))))
                                (case (getf spec :kind 0)
                                  (4 (format o "<ToggleSwitch x:Name='f~d' Header=\"~a\" IsOn='~:[False~;True~]' Margin='0,0,0,12'/>"
                                             i label (equal value "1")))
                                  (5 (format o "<ComboBox x:Name='f~d' Header=\"~a\" HorizontalAlignment='Stretch' Margin='0,0,0,12'>~{<x:String>~a</x:String>~}</ComboBox>"
                                             i label (mapcar #'xaml-esc (getf spec :choices))))
                                  (2 (format o "<PasswordBox x:Name='f~d' Header=\"~a\" PlaceholderText=\"~a\" Password=\"~a\" Margin='0,0,0,12'/>"
                                             i label placeholder (xaml-esc value)))
                                  (t (format o "<TextBox x:Name='f~d' Header=\"~a\" PlaceholderText=\"~a\" Text=\"~a\"~a Margin='0,0,0,12'/>"
                                             i label placeholder (xaml-esc value)
                                             (case (getf spec :kind) (1 " InputScope='Number'") (3 " InputScope='Url'") (t "")))))))
                     (loop for (title) in (ap-form-buttons f) for i from 0
                           do (format o "<Button x:Name='b~d' Content=\"~a\" HorizontalAlignment='Stretch' Margin='0,0,0,12'/>" i (xaml-esc title)))
                     (dolist (note (ap-form-notes f))
                       (format o "<TextBlock Text=\"~a\" Opacity='0.7' TextWrapping='Wrap' Margin='0,0,0,12'/>" (xaml-esc note)))
                     (format o "<Grid Margin='0,12,0,0'><Grid.ColumnDefinitions><ColumnDefinition/><ColumnDefinition/></Grid.ColumnDefinitions>
  <Button x:Name='save' Content=\"~a\" HorizontalAlignment='Stretch' Margin='0,0,2,0' Style='{StaticResource AccentButtonStyle}'/>
  <Button x:Name='cancel' Grid.Column='1' Content='Cancel' HorizontalAlignment='Stretch' Margin='2,0,0,0'/></Grid>"
                             (xaml-esc (ap-form-save f)))
                     (format o "</StackPanel></Border>")))
             (panel (modus-int::xaml-load text))
             (island (xaml-cover :app-form t)))
        (xadd (xd island :grid) panel)
        (loop for spec in fields for i from 0
              do (let ((ctl (xf panel (format nil "f~d" i))))
                   (when (eql (getf spec :kind) 5)
                     (xs ctl "SelectedIndex" (or (ignore-errors (parse-integer (getf spec :value))) 0)))
                   (setf (ap-form-controls f) (append (ap-form-controls f) (list (cons (getf spec :kind 0) ctl))))))
        (loop for (nil . hd) in (ap-form-buttons f) for i from 0
              do (let ((b (xf panel (format nil "b~d" i))))
                   (xon b "Click" (lambda (args hd) (declare (ignore args)) (ui-event (list :tap hd))) hd)
                   (xu b)))
        (let ((save (xf panel "save")) (cancel (xf panel "cancel")))
          (xon save "Click" (lambda (args f) (declare (ignore args)) (xa-form-close f t)) f)
          (xon cancel "Click" (lambda (args f) (declare (ignore args)) (xa-form-close f nil)) f)
          (xu save) (xu cancel))
        (xon panel "KeyDown" (lambda (args f)
                               (let ((key (xg args "Key")))
                                 (cond ((member key '(13 :enter)) (xs args "Handled" t) (xa-form-close f t))
                                       ((member key '(27 :escape)) (xs args "Handled" t) (xa-form-close f nil)))))
             f)
        (setf (ap-form-views f) (list island panel))
        (c *set-focus* (xd island :island))
        (let ((first (cdr (first (ap-form-controls f)))))
          (when first (ignore-errors (xc first "Focus" :programmatic)))))))
  0)

(defun xa-form-close (f saved)
  "(:form form (1 value ...)) for Save, (:form form (0)) for Cancel; the dialog goes."
  (when (ap-form-views f)
    (destructuring-bind (island panel) (ap-form-views f)
      (let ((values (when saved
                      (mapcar (lambda (kc)
                                (destructuring-bind (kind . el) kc
                                  (case kind
                                    (4 (if (xg el "IsOn") "1" "0"))
                                    (5 (princ-to-string (max 0 (or (xg el "SelectedIndex") 0))))
                                    (2 (or (xg el "Password") ""))
                                    (t (or (xg el "Text") "")))))
                              (ap-form-controls f)))))
        (dolist (kc (ap-form-controls f)) (xu (cdr kc)))
        (setf (ap-form-views f) '() (ap-form-controls f) '())
        (xu panel)
        (xaml-uncover island)
        (ui-event (list :form (ap-form-handle f) (if saved (cons 1 values) (list 0))))))))

;;; ---- taking over ----------------------------------------------------------------------------------------------------

(when *xaml*
  (defswift "app_nav_present" (a n) (xa-nav-present (utf8-text a n)))
  (defswift "app_nav_root" (nav) (let ((v (xa-of nav :xa-nav))) (if v (xnav-home v) 0)))
  (defswift "app_nav_dismiss" (nav) (xa-nav-dismiss nav))
  (defswift "app_push" (nav a n)
    (let ((v (xa-of nav :xa-nav))) (if v (let ((s (xa-screen-new v (utf8-text a n)))) (xa-show v s) s) 0)))
  (defswift "app_screen" (a n)
    ;; not shown yet, and not of a navigation yet: APP_SHOW gives it one
    (let ((s (make-xscreen :title (utf8-text a n)
                           :root (xload "<Grid ~a><Grid.RowDefinitions><RowDefinition/><RowDefinition Height='Auto'/></Grid.RowDefinitions></Grid>" +xa-ns+))))
      (setf (xscreen-handle s) (xa-part :xa-screen s))))
  (defswift "app_show" (nav screen)
    (let ((v (xa-of nav :xa-nav)) (s (xa-of screen :xa-screen)))
      (when (and v s) (setf (xscreen-nav s) v) (xa-show v screen))
      0))
  (defswift "app_pop" (nav) (let ((v (xa-of nav :xa-nav))) (when v (xa-pop v)) 0))
  (defswift "app_set_title" (h a n) (xa-set-title h (utf8-text a n)))
  (defswift "app_bar_button" (h a n right) (xa-bar-button h (utf8-text a n) (eql right 1)))
  (defswift "app_bar_menu" (h a n) (xa-bar-menu h (term-arg a n)))
  (defswift "app_bar_menu_set" (h a n) (xa-bar-menu-set h (term-arg a n)))
  (defswift "app_bar_button_enable" (h on) (xa-bar-button-enable h on))
  (defswift "app_table" (h plain) (declare (ignore plain)) (xa-table h))
  (defswift "app_table_set" (table a n) (xa-table-set table (term-arg a n)))
  (defswift "app_table_empty" (table a n) (xa-table-empty table (term-arg a n)))
  (defswift "app_table_actions" (table a n) (xa-table-actions table (term-arg a n)))
  (defswift "app_table_scroll_end" (table animated) (declare (ignore animated)) (xa-table-scroll-end table))
  (defswift "app_compose" (h a n) (xa-compose h (utf8-text a n)))
  (defswift "app_form_show" (f) (xa-form-show f)))
