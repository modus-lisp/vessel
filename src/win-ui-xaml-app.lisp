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
                    ((search "folder" name) #xF12B)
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

(defstruct xnav handle island root back left right title subtitle content (screens '()) home status (status-cancel nil))
(defstruct xscreen nav handle (title "") (subtitle "") root (left '()) (right '()) table compose browser)
(defstruct xtable handle screen list empty (rows '()) (actions '()) flyout empty-spec (right-row nil)
  grid header info filter options options-flyout menu-flyout footer
  (filter-text "") order placeholder readme (loading nil) (refresh nil))

(defvar *xa-navs* '())

(defun xa-of (h kind) (let ((ctl (gethash h *ctls*))) (and ctl (eq (ctl-kind ctl) kind) (ctl-data ctl))))

(defun xa-nav-present (title)
  (let* ((root (xload "<Grid ~a><Grid.RowDefinitions><RowDefinition Height='48'/><RowDefinition/><RowDefinition Height='Auto'/></Grid.RowDefinitions>
  <Grid Padding='4,0,4,0' BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='0,0,0,1'>
    <Grid.ColumnDefinitions><ColumnDefinition Width='Auto'/><ColumnDefinition Width='Auto'/><ColumnDefinition/><ColumnDefinition Width='Auto'/></Grid.ColumnDefinitions>
    <Button x:Name='back' Style='{StaticResource NavigationBackButtonNormalStyle}' Visibility='Collapsed' VerticalAlignment='Center'/>
    <StackPanel x:Name='left' Grid.Column='1' Orientation='Horizontal' VerticalAlignment='Center'/>
    <StackPanel Grid.Column='2' VerticalAlignment='Center' Margin='8,0'>
      <TextBlock x:Name='title' FontSize='18' TextTrimming='CharacterEllipsis'/>
      <TextBlock x:Name='subtitle' FontSize='12' Opacity='0.7' TextTrimming='CharacterEllipsis' Visibility='Collapsed'/>
    </StackPanel>
    <StackPanel x:Name='right' Grid.Column='3' Orientation='Horizontal' VerticalAlignment='Center'/>
  </Grid>
  <Grid x:Name='content' Grid.Row='1'/>
  <Grid x:Name='status' Grid.Row='2' Padding='12,6' Visibility='Collapsed'
        BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='0,1,0,0'>
    <Grid.ColumnDefinitions><ColumnDefinition/><ColumnDefinition Width='Auto'/></Grid.ColumnDefinitions>
    <StackPanel VerticalAlignment='Center'>
      <TextBlock x:Name='status-text' TextTrimming='CharacterEllipsis'/>
      <ProgressBar x:Name='status-bar' Maximum='1000' Margin='0,4,0,0' Visibility='Collapsed'/>
    </StackPanel>
    <Button x:Name='status-button' Grid.Column='1' Margin='12,0,0,0' Visibility='Collapsed'/>
  </Grid></Grid>" +xa-ns+))
         (island (xaml-cover :app-nav nil root))
         (nav (make-xnav :island island :root root :back (xf root "back") :left (xf root "left")
                         :right (xf root "right") :title (xf root "title") :subtitle (xf root "subtitle")
                         :content (xf root "content") :status (xf root "status"))))
    (setf (xnav-handle nav) (xa-part :xa-nav nav))
    (xon (xnav-back nav) "Click" (lambda (args nav) (declare (ignore args)) (xa-pop nav)) nav)
    (let ((b (xf root "status-button")))
      (xon b "Click" (lambda (args nav) (declare (ignore args))
                       (if (xnav-status-cancel nav)
                           (ui-event (list :statuscancel (xnav-handle nav)))
                           (xshow (xnav-status nav) nil)))
           nav)
      (xu b))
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
      (xs (xnav-subtitle nav) "Text" (xscreen-subtitle s))
      (xshow (xnav-subtitle nav) (plusp (length (xscreen-subtitle s))))
      (dolist (b (reverse (xscreen-left s))) (xadd (xnav-left nav) b))
      (dolist (b (xscreen-right s)) (xadd (xnav-right nav) b))
      (xshow (xnav-back nav) (or (rest (xnav-screens nav))
                                 (and (xscreen-browser s) (rest (xbrowser-pages (xscreen-browser s))))))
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
  "The top screen goes, the one under it shows: (:pop screen).  A browser's page goes first: (:pop table)."
  (let ((b (xscreen-browser (xa-top nav))))
    (when (and b (rest (xbrowser-pages b)))
      (xb-pop-page b)
      (return-from xa-pop 0)))
  (when (rest (xnav-screens nav))
    (let ((s (pop (xnav-screens nav))))
      (xa-bar nav)
      (xa-screen-drop s)
      (ui-event (list :pop (xscreen-handle s)))))
  0)

(defun xa-table-drop (tb)
  (remhash (xtable-handle tb) *ctls*)
  (mapc #'xu (list (xtable-list tb) (xtable-empty tb) (xtable-flyout tb) (xtable-header tb) (xtable-info tb)
                   (xtable-filter tb) (xtable-options tb) (xtable-options-flyout tb) (xtable-menu-flyout tb)
                   (xtable-footer tb) (xtable-grid tb))))

(defun xa-screen-drop (s)
  (let ((tb (xscreen-table s)))
    (when tb (xa-table-drop tb)))
  (let ((b (xscreen-browser s)))
    (when b
      (dolist (pg (xbrowser-pages b)) (xa-table-drop (first pg)) (xu (third pg)))
      (xb-preview-close b nil)
      (dolist (o (list (xbrowser-list-host b) (xbrowser-pane b) (xbrowser-pane-title b) (xbrowser-pane-body b)
                       (xbrowser-pane-views b)))
        (xu o))))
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
      (dolist (o (list (xnav-back nav) (xnav-left nav) (xnav-right nav) (xnav-title nav) (xnav-subtitle nav)
                       (xnav-content nav) (xnav-status nav) (xnav-root nav)))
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

(defun xa-menu-items (flyout hd items &optional (kind :menu) (value #'identity))
  "FLYOUT's items: ITEMS (plists :id :title :on :group), a separator between groups; a choice (KIND HD (VALUE id))."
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
        (xon mi "Click" (lambda (args d) (declare (ignore args)) (ui-event (list (first d) (second d) (third d))))
             (list kind hd (funcall value (getf it :id))))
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

(defun xa-table-make (s parent)
  "A table on screen S in the panel PARENT: its info lines, filter and options (out of sight until set), its list
   (a readme and a loading line under the rows), and its empty view."
  (let* ((grid (xload "<Grid ~a><Grid.RowDefinitions><RowDefinition Height='Auto'/><RowDefinition/></Grid.RowDefinitions>
  <StackPanel x:Name='header' Padding='12,8,12,4' Visibility='Collapsed'>
    <TextBlock x:Name='info' FontSize='12' Opacity='0.7' TextWrapping='Wrap' Visibility='Collapsed' Margin='0,0,0,6'/>
    <Grid><Grid.ColumnDefinitions><ColumnDefinition/><ColumnDefinition Width='Auto'/></Grid.ColumnDefinitions>
      <TextBox x:Name='filter' PlaceholderText='Filter'/>
      <Button x:Name='options' Grid.Column='1' Margin='6,0,0,0' Background='Transparent' BorderThickness='0' MinWidth='36' Height='32'
              Visibility='Collapsed' ToolTipService.ToolTip='Sort and View'><FontIcon FontFamily='Segoe MDL2 Assets' FontSize='14' Glyph='&#xE8CB;'/></Button>
    </Grid>
  </StackPanel>
  <ListView x:Name='list' Grid.Row='1' SelectionMode='None' IsItemClickEnabled='True'>
    <ListView.ItemContainerStyle><Style TargetType='ListViewItem'><Setter Property='HorizontalContentAlignment' Value='Stretch'/></Style></ListView.ItemContainerStyle>
    <ListView.Footer><StackPanel x:Name='footer' Padding='12,8'/></ListView.Footer>
  </ListView>
  <StackPanel x:Name='empty' Grid.Row='1' VerticalAlignment='Center' HorizontalAlignment='Center' Margin='24' Visibility='Collapsed'>
    <ProgressRing x:Name='ring' Width='32' Height='32' Margin='0,0,0,12' Visibility='Collapsed'/>
    <FontIcon x:Name='icon' FontFamily='Segoe MDL2 Assets' FontSize='40' Opacity='0.5' Margin='0,0,0,12'/>
    <TextBlock x:Name='title' FontSize='20' TextAlignment='Center' TextWrapping='Wrap'/>
    <TextBlock x:Name='message' Opacity='0.7' TextAlignment='Center' TextWrapping='Wrap' Margin='0,4,0,0'/>
    <Button x:Name='button' HorizontalAlignment='Center' Margin='0,16,0,0' Style='{StaticResource AccentButtonStyle}' Visibility='Collapsed'/>
  </StackPanel></Grid>" +xa-ns+))
         (tb (make-xtable :screen s :grid grid :list (xf grid "list") :empty (xf grid "empty") :header (xf grid "header")
                          :info (xf grid "info") :filter (xf grid "filter") :options (xf grid "options")
                          :footer (xf grid "footer"))))
    (xadd parent grid)
    (setf (xtable-handle tb) (xa-part :xa-table tb))
    (xon (xtable-filter tb) "TextChanged"
         (lambda (args tb) (declare (ignore args))
           (setf (xtable-filter-text tb) (or (xg (xtable-filter tb) "Text") ""))
           (xa-table-fill tb))
         tb)
    (let ((button (xf (xtable-empty tb) "button")))
      (xon button "Click" (lambda (args tb) (declare (ignore args)) (ui-event (list :placeholder (xtable-handle tb)))) tb)
      (xu button))
    (xon (xtable-list tb) "KeyDown"
         (lambda (args tb)
           (when (and (xtable-refresh tb) (member (xg args "Key") '(116 :f5)))
             (xs args "Handled" t)
             (ui-event (list :refresh (xtable-handle tb)))))
         tb)
    tb))

(defun xa-table (h)
  (let ((s (xa-of h :xa-screen)))
    (cond ((null s) 0)
          ((xscreen-table s) (xtable-handle (xscreen-table s)))
          (t (setf (xscreen-table s) (xa-table-make s (xscreen-root s)))
             (xtable-handle (xscreen-table s))))))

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

(defun xa-row-key (row key)
  (let ((keys (getf row :keys)))
    (loop for (k v) on keys by #'cddr when (string-equal (string k) key) return v)))

(defun xa-before-p (a b)
  "Whether A goes before B, as the Finder orders: numbers, then text, case aside."
  (cond ((and (realp a) (realp b)) (< a b))
        ((realp a) t) ((realp b) nil)
        (t (string-lessp (princ-to-string (or a "")) (princ-to-string (or b ""))))))

(defun xa-table-shown (tb)
  "TB's rows as shown, (index . row) each: those the filter passes, in its order."
  (xa-rows-shown (xtable-rows tb) (xtable-order tb) (xtable-filter-text tb)))

(defun xa-rows-shown (rows order text)
  "ROWS as a table shows them, (index . row) each: those the filter TEXT passes, in ORDER (APP-TABLE-ORDER's plist)
   -- the XAML table's and the Win32 one's (win-ui-app.lisp)."
  (let* ((rows (loop for row in rows for i from 0
                     when (or (zerop (length text)) (search text (or (getf row :title) "") :test #'char-equal))
                       collect (cons i row))))
    (if (or order (some (lambda (r) (getf (cdr r) :sort)) rows))
        (let ((key (getf order :key)) (down (getf order :descending)) (groups (getf order :groups-first t)))
          (stable-sort rows
                       (lambda (a b)
                         (let ((ga (getf (cdr a) :group 0)) (gb (getf (cdr b) :group 0)))
                           (cond ((and groups (/= ga gb)) (< ga gb))
                                 (t (let ((ka (if key (xa-row-key (cdr a) key) (getf (cdr a) :sort)))
                                          (kb (if key (xa-row-key (cdr b) key) (getf (cdr b) :sort))))
                                      (cond ((equal ka kb) (xa-before-p (getf (cdr a) :sort) (getf (cdr b) :sort)))
                                            (down (xa-before-p kb ka))
                                            (t (xa-before-p ka kb))))))))))
        rows)))

(defun xa-md-plain (text)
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

(defun xa-table-footer (tb)
  "Under the rows: the count while more are coming, then the readme."
  (xclear (xtable-footer tb))
  (when (and (xtable-loading tb) (xtable-rows tb))
    (let ((el (xload "<StackPanel ~a Orientation='Horizontal' HorizontalAlignment='Center' Margin='0,4'>
  <ProgressRing IsActive='True' Width='16' Height='16' Margin='0,0,8,0'/>
  <TextBlock Text=\"~:d so far\" FontSize='12' Opacity='0.7'/></StackPanel>" +xa-ns+ (length (xtable-rows tb)))))
      (xadd (xtable-footer tb) el) (xu el)))
  (let ((rm (xtable-readme tb)))
    (when (and rm (plusp (length (second rm))))
      (destructuring-bind (title text markdown) rm
        (let ((el (xload "<StackPanel ~a Margin='0,12,0,0' Padding='12' BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='1' CornerRadius='4'>
  <TextBlock Text=\"~a\" FontWeight='SemiBold' Margin='0,0,0,8'/><TextBlock x:Name='text' TextWrapping='Wrap' IsTextSelectionEnabled='True'/></StackPanel>"
                         +xa-ns+ (xaml-esc (or title "")))))
          (let ((tx (xf el "text")))
            (xs tx "Text" (string-right-trim '(#\Newline) (if (eql markdown 1) (xa-md-plain text) text)))
            (xu tx))
          (xadd (xtable-footer tb) el) (xu el))))))

(defun xa-table-fill (tb)
  "TB's ListView: its rows, a header where the section changes; the empty view while there are none."
  (let ((items (xg (xtable-list tb) "Items")) (section nil) (shown (xa-table-shown tb)))
    (xc items "Clear")
    (loop for (i . row) in shown
          do (let ((sec (getf row :section)))
               (when (and sec (not (equal sec section)))
                 (let ((head (xload "<TextBlock ~a Text=\"~a\" FontWeight='SemiBold' Opacity='0.7' Margin='0,12,0,4' IsHitTestVisible='False'/>"
                                    +xa-ns+ (xaml-esc sec))))
                   (xc items "Append" head) (xu head)))
               (setf section sec))
             (let ((el (xa-row-element tb row i)))
               (xc items "Append" el) (xu el)))
    (xu items)
    (xa-table-footer tb)
    (xa-table-empty-show tb (null shown))))

(defun xa-table-empty-show (tb &optional (none (null (xtable-rows tb))))
  "The empty view while no row shows: what the placeholder says, the spinner while loading, No Results when the
   filter passes none, else the table's empty message."
  (let* ((e (xtable-empty tb))
         (spec (cond ((not none) nil)
                     ((and (xtable-rows tb) (plusp (length (xtable-filter-text tb))))
                      (list :title "No Results" :message (format nil "Nothing matches ~s." (xtable-filter-text tb))
                            :image "magnifyingglass"))
                     ((xtable-placeholder tb))
                     ((xtable-loading tb) (list :loading t))
                     (t (xtable-empty-spec tb)))))
    (when spec
      (let ((ring (xf e "ring")) (icon (xf e "icon")) (title (xf e "title")) (message (xf e "message"))
            (button (xf e "button")))
        (xshow ring (getf spec :loading)) (xs ring "IsActive" (and (getf spec :loading) t))
        (xs icon "Glyph" (or (xa-glyph (getf spec :image)) "")) (xshow icon (getf spec :image))
        (xs title "Text" (or (getf spec :title) ""))
        (xs message "Text" (or (getf spec :message) ""))
        (xs button "Content" (xaml-text (or (getf spec :button) ""))) (xshow button (getf spec :button))
        (mapc #'xu (list ring icon title message button))))
    (xshow e spec)
    (xshow (xtable-list tb) (not spec))))

(defun xa-table-set (h rows)
  (let ((tb (xa-of h :xa-table)))
    (when tb (setf (xtable-rows tb) (if (listp rows) rows '()) (xtable-loading tb) nil) (xa-table-fill tb)))
  0)

(defun xa-table-empty (h spec)
  (let ((tb (xa-of h :xa-table)))
    (when tb
      (setf (xtable-empty-spec tb) spec)
      (xa-table-empty-show tb)))
  0)

(defmacro with-xtable ((tb h) &body body)
  `(let ((,tb (xa-of ,h :xa-table)))
     (when ,tb ,@body)
     0))

(defun xa-symbols-plain (text)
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

(defun xa-table-info (h text)
  (with-xtable (tb h)
    (xs (xtable-info tb) "Text" (xa-symbols-plain text))
    (xshow (xtable-info tb) (plusp (length text)))
    (xshow (xtable-header tb) t)))

(defun xa-table-options (h items)
  (with-xtable (tb h)
    (let ((flyout (or (xtable-options-flyout tb)
                      (setf (xtable-options-flyout tb) (modus-int::wrt-new "Windows.UI.Xaml.Controls.MenuFlyout")))))
      (xa-menu-items flyout (xtable-handle tb) (if (listp items) items '()) :options)
      (xs (xtable-options tb) "Flyout" flyout)
      (xshow (xtable-options tb) (and (listp items) items))
      (xshow (xtable-header tb) t))))

(defun xa-table-menu (h items)
  "The menu of a right click where there is no row: (:menu table (-1 id))."
  (with-xtable (tb h)
    (let ((flyout (or (xtable-menu-flyout tb)
                      (setf (xtable-menu-flyout tb) (modus-int::wrt-new "Windows.UI.Xaml.Controls.MenuFlyout")))))
      (xa-menu-items flyout (xtable-handle tb) (if (listp items) items '()) :menu (lambda (id) (list -1 id)))
      (xs (xtable-list tb) "ContextFlyout" flyout))))

(defun xa-table-order (h spec)
  (with-xtable (tb h) (setf (xtable-order tb) (if (listp spec) spec '())) (xa-table-fill tb)))

(defun xa-table-readme (h spec)
  (with-xtable (tb h) (setf (xtable-readme tb) spec) (xa-table-footer tb)))

(defun xa-table-append (h rows)
  (with-xtable (tb h)
    (setf (xtable-rows tb) (append (xtable-rows tb) (if (listp rows) rows '())))
    (xa-table-fill tb)))

(defun xa-table-loading (h on)
  (with-xtable (tb h)
    (setf (xtable-loading tb) (/= on 0))
    (xa-table-footer tb)
    (xa-table-empty-show tb)))

(defun xa-table-placeholder (h spec)
  (with-xtable (tb h)
    (setf (xtable-placeholder tb) (and (listp spec) spec))
    (xa-table-empty-show tb)))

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

;;; ---- the browser ------------------------------------------------------------------------------------------------------
;;;
;;; ios-native.lisp's APP-BROWSER: one screen whose bar holds still while its pages -- tables, a file browser's
;;; folders -- take each other's place beneath it, the bar's title the page's path.  Back goes up a page (a :pop for
;;; its table), and from the first leaves (a :pop for the browser).  A file opens in a pane over the list's right
;;; side (all of it, in a narrow window), headed by its name, with Open (its own app, Windows' choice), the view
;;; menu when there are views to choose, and Close (a :previewed event).  Text, a log and Markdown are shown as text
;;; (a log's end); an image as an image; :hex as a dump of the part the app wrote to the local file; Quick Look by
;;; what the file is: a picture, text, or else its name and size and Open.

(defstruct xbrowser screen (pages '()) list-host pane pane-title pane-body pane-views views-flyout
  (preview nil)                                            ; (path name kind)
  (hex-total 0) (hex-base 0) (hex-bytes nil) (hex-asked nil) hex-scroll hex-text)   ; the :hex window, below

(defparameter +xb-path-sep+ (format nil " ~a " (code-char #x203A)))

(defun xb-path-text (path)
  (format nil (concatenate 'string "~{~a~^" +xb-path-sep+ "~}") (if (listp path) path (list path))))

(defun xa-browser-new ()
  (let* ((root (xload "<Grid ~a><Grid.RowDefinitions><RowDefinition/><RowDefinition Height='Auto'/></Grid.RowDefinitions>
  <Grid>
    <Grid x:Name='list'/>
    <Grid x:Name='pane' HorizontalAlignment='Right' MinWidth='320' MaxWidth='440' Visibility='Collapsed'
          Background='~a'
          BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='1,0,0,0'>
      <Grid.RowDefinitions><RowDefinition Height='Auto'/><RowDefinition/></Grid.RowDefinitions>
      <Grid Padding='12,4,4,4' BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='0,0,0,1'>
        <Grid.ColumnDefinitions><ColumnDefinition/><ColumnDefinition Width='Auto'/><ColumnDefinition Width='Auto'/><ColumnDefinition Width='Auto'/></Grid.ColumnDefinitions>
        <TextBlock x:Name='name' VerticalAlignment='Center' FontWeight='SemiBold' TextTrimming='CharacterEllipsis'/>
        <Button x:Name='views' Grid.Column='1' Background='Transparent' BorderThickness='0' Height='36' MinWidth='36' Visibility='Collapsed'
                ToolTipService.ToolTip='View as'><FontIcon FontFamily='Segoe MDL2 Assets' FontSize='14' Glyph='&#xE8A9;'/></Button>
        <Button x:Name='open' Grid.Column='2' Background='Transparent' BorderThickness='0' Height='36' MinWidth='36'
                ToolTipService.ToolTip='Open'><FontIcon FontFamily='Segoe MDL2 Assets' FontSize='14' Glyph='&#xE8A7;'/></Button>
        <Button x:Name='close' Grid.Column='3' Background='Transparent' BorderThickness='0' Height='36' MinWidth='36'
                ToolTipService.ToolTip='Close'><FontIcon FontFamily='Segoe MDL2 Assets' FontSize='14' Glyph='&#xE711;'/></Button>
      </Grid>
      <Border x:Name='body' Grid.Row='1'/>
    </Grid>
  </Grid></Grid>" +xa-ns+ (xa-hex *xaml-window-rgb*)))
         (s (make-xscreen :root root))
         (b (make-xbrowser :screen s :list-host (xf root "list") :pane (xf root "pane")
                           :pane-title (xf root "name") :pane-body (xf root "body") :pane-views (xf root "views"))))
    (setf (xscreen-browser s) b
          (xscreen-handle s) (xa-part :xa-screen s))
    (let ((open (xf root "open")) (close (xf root "close")) (h (xscreen-handle s)))
      (xon open "Click" (lambda (args b) (declare (ignore args))
                          (let ((p (xbrowser-preview b))) (when p (xb-shell-open (first p)))))
           b)
      (xon close "Click" (lambda (args b) (declare (ignore args)) (xb-preview-close b t)) b)
      (xu open) (xu close)
      h)))

(defun xb-of (h) (let ((s (xa-of h :xa-screen))) (and s (xscreen-browser s))))

(defun xb-show-page (b)
  "B's top page in its list, its path the bar's title."
  (let ((s (xbrowser-screen b)) (pg (first (xbrowser-pages b))))
    (xclear (xbrowser-list-host b))
    (when pg
      (xadd (xbrowser-list-host b) (third pg))
      (setf (xscreen-title s) (xb-path-text (second pg))))
    (when (and (xscreen-nav s) (eq s (xa-top (xscreen-nav s))))
      (xa-bar (xscreen-nav s)))))

(defun xa-browser-push (h path)
  (let ((b (xb-of h)))
    (if (null b)
        0
        (let* ((page (xload "<Grid ~a/>" +xa-ns+))
               (tb (xa-table-make (xbrowser-screen b) page)))
          (push (list tb path page) (xbrowser-pages b))
          (xb-show-page b)
          (xtable-handle tb)))))

(defun xb-pop-page (b)
  "B's top page goes: (:pop table)."
  (let ((pg (pop (xbrowser-pages b))))
    (xb-show-page b)
    (let ((h (xtable-handle (first pg))))
      (xa-table-drop (first pg)) (xu (third pg))
      (ui-event (list :pop h)))))

(defun xa-browser-pop-to (h table)
  (let ((b (xb-of h)))
    (when (and b (find table (xbrowser-pages b) :key (lambda (pg) (xtable-handle (first pg)))))
      (loop until (eql table (xtable-handle (first (first (xbrowser-pages b)))))
            do (xb-pop-page b))))
  0)

(defun xa-browser-set-path (h table path)
  (let* ((b (xb-of h))
         (pg (and b (find table (xbrowser-pages b) :key (lambda (pg) (xtable-handle (first pg)))))))
    (when pg
      (setf (second pg) path)
      (when (eq pg (first (xbrowser-pages b))) (xb-show-page b))))
  0)

(defun xa-subtitle (h text)
  (let ((s (xa-of h :xa-screen)))
    (when s
      (setf (xscreen-subtitle s) text)
      (when (and (xscreen-nav s) (eq s (xa-top (xscreen-nav s)))) (xa-bar (xscreen-nav s)))))
  0)

(defun xa-path-title (h parts) (xa-set-title h (xb-path-text parts)))

;;; the pane

(defun xb-shell-open (path)
  "PATH opened by its own app, as Explorer opens it."
  (c (modus-int::w32-proc "shell32.dll" "ShellExecuteW") 0 (wide1 "open") (wide2 (substitute #\\ #\/ path)) 0 0 1))

(defun xb-read (path &key (limit 262144) tail)
  "The first (or, TAIL, the last) LIMIT bytes of PATH as text; NIL if it cannot be read."
  (ignore-errors
   (with-open-file (in path :element-type '(unsigned-byte 8))
     (let* ((size (file-length in))
            (n (min size limit))
            (v (make-array n :element-type '(unsigned-byte 8))))
       (when (and tail (> size n)) (file-position in (- size n)))
       (read-sequence v in)
       (values (seal:utf8-decode v :replacement #\?) size)))))

(defun xb-text-p (path)
  "Whether PATH reads as text: no NUL in its first 4 KB."
  (ignore-errors
   (with-open-file (in path :element-type '(unsigned-byte 8))
     (let ((v (make-array (min 4096 (file-length in)) :element-type '(unsigned-byte 8))))
       (read-sequence v in)
       (not (find 0 v))))))

(defun xb-image-p (name)
  (let ((dot (position #\. name :from-end t)))
    (and dot (member (string-downcase (subseq name (1+ dot))) '("png" "jpg" "jpeg" "gif" "bmp" "tif" "tiff" "ico" "heic" "webp")
                     :test #'string=))))

(defun xb-octets (path &optional (limit 65536))
  "The first LIMIT bytes of PATH (an empty vector if it cannot be read)."
  (or (ignore-errors (with-open-file (in path :element-type '(unsigned-byte 8))
                       (let ((v (make-array (min limit (file-length in)) :element-type '(unsigned-byte 8))))
                         (read-sequence v in) v)))
      (make-array 0 :element-type '(unsigned-byte 8))))

(defun xb-hex-dump (v start)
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

(defun xb-text-view (text mono)
  (let ((el (xload "<ScrollViewer ~a HorizontalScrollBarVisibility='Auto' Padding='12'>
  <TextBlock x:Name='t' IsTextSelectionEnabled='True' TextWrapping='~:[Wrap~;NoWrap~]' FontFamily='~:[Segoe UI~;Consolas~]' FontSize='~:[14~;13~]'/></ScrollViewer>"
                   +xa-ns+ mono mono mono)))
    (let ((tb (xf el "t"))) (xs tb "Text" text) (xu tb))
    el))

(defun xb-image-view (path)
  (xload "<ScrollViewer ~a ZoomMode='Enabled' HorizontalScrollBarVisibility='Auto' VerticalScrollBarVisibility='Auto' MinZoomFactor='0.25' MaxZoomFactor='8'>
  <Image Source=\"file:///~a\" Stretch='Uniform' Margin='12'/></ScrollViewer>" +xa-ns+ (xaml-esc (substitute #\/ #\\ path))))

(defun xb-card-view (path name)
  (let ((size (ignore-errors (with-open-file (in path :element-type '(unsigned-byte 8)) (file-length in)))))
    (xload "<StackPanel ~a VerticalAlignment='Center' HorizontalAlignment='Center' Margin='24'>
  <FontIcon FontFamily='Segoe MDL2 Assets' FontSize='48' Opacity='0.6' Glyph='&#xE8A5;' Margin='0,0,0,12'/>
  <TextBlock Text=\"~a\" FontSize='16' TextAlignment='Center' TextWrapping='Wrap'/>
  ~@[<TextBlock Text=\"~a\" Opacity='0.7' TextAlignment='Center' Margin='0,4,0,0'/>~]
  <TextBlock Text='Open shows it in its own app.' Opacity='0.7' TextAlignment='Center' Margin='0,12,0,0'/></StackPanel>"
           +xa-ns+ (xaml-esc name) (and size (format nil "~:d bytes" size)))))

(defun xb-view (b path name kind)
  "The pane's body for PATH shown as KIND."
  (case kind
    ((1 4) (xb-text-view (or (xb-read path) "") (= kind 1)))
    (5 (xb-text-view (or (xb-read path :tail t) "") t))
    (2 (xb-image-view path))
    (3 (if b (xb-hex-view b path) (xb-text-view (xb-hex-dump (xb-octets path) 0) t)))
    (t (cond ((xb-image-p name) (xb-image-view path))
             ((xb-text-p path) (xb-text-view (or (xb-read path) "") t))
             (t (xb-card-view path name))))))

(defun xa-browser-preview (h path name kind)
  (let ((b (xb-of h)))
    (when b
      (setf (xbrowser-preview b) (list path name kind))
      (when (= kind 3) (setf (xbrowser-hex-base b) 0 (xbrowser-hex-bytes b) nil (xbrowser-hex-asked b) nil))
      (xs (xbrowser-pane-title b) "Text" name)
      (xb-refresh b)
      (xshow (xbrowser-pane b) t)))
  0)

(defun xb-refresh (b)
  (let ((p (xbrowser-preview b)))
    (setf (xbrowser-hex-text b) nil)
    (when p
      (let ((view (apply #'xb-view b p)))
        (xs (xbrowser-pane-body b) "Child" view)
        (xu view)))))

(defun xb-preview-close (b event)
  "The pane closed; EVENT: a :previewed event for the browser."
  (when (xbrowser-preview b)
    (setf (xbrowser-preview b) nil)
    (ignore-errors (xs (xbrowser-pane-body b) "Child" nil))
    (xshow (xbrowser-pane b) nil)
    (when event (ui-event (list :previewed (xscreen-handle (xbrowser-screen b)))))))

(defun xa-browser-preview-views (h spec)
  "SPEC: (title symbol) each, then the index of the one shown: the view menu (none with fewer than two); a choice is
   (:viewas browser index)."
  (let ((b (xb-of h)))
    (when b
      (let* ((views (butlast spec)) (current (car (last spec)))
             (button (xbrowser-pane-views b)))
        (xu (xbrowser-views-flyout b))
        (setf (xbrowser-views-flyout b) nil)
        (xshow button (> (length views) 1))
        (when (> (length views) 1)
          (let ((flyout (modus-int::wrt-new "Windows.UI.Xaml.Controls.MenuFlyout")))
            (loop for (title) in views for i from 0
                  do (let ((mi (modus-int::wrt-new "Windows.UI.Xaml.Controls.ToggleMenuFlyoutItem")))
                       (xs mi "Text" (or title ""))
                       (xs mi "IsChecked" (eql i current))
                       (xon mi "Click" (lambda (args d) (declare (ignore args)) (ui-event (list :viewas (car d) (cdr d))))
                            (cons h i))
                       (xkids-items flyout (lambda (k) (xc k "Append" mi)))
                       (xu mi)))
            (xs button "Flyout" flyout)
            (setf (xbrowser-views-flyout b) flyout))))))
  0)

(defun xa-browser-hex-part (h mode start target)
  (let ((b (xb-of h)))
    (when (and b (xbrowser-preview b) (xbrowser-hex-text b))
      (xb-hex-received b mode start target (xb-octets (first (xbrowser-preview b)) +xb-hex-part+))))
  0)

;;; The :hex window.  The app writes a part of the file to the local file and the pane shows it; scrolled near
;;; either end, the pane asks for the part beyond with a :hexmore event, (1 offset) for the part from OFFSET on and
;;; (2 offset) for the part before OFFSET; APP-BROWSER-HEX-PART says the local file holds it (mode 1 or 2, START
;;; where it begins), and it goes onto that end -- at most +XB-HEX-WINDOW+ bytes kept, whole parts dropped from the
;;; other end.  Mode 0 is a new window with TARGET's line on top (a jump); mode 3, bytes from START rewritten.

(defparameter +xb-hex-part+ 65536 "the most bytes of the local file read for a part")
(defparameter +xb-hex-window+ 262144 "the most bytes shown at once")
(defparameter +xb-hex-margin+ 60 "lines from an end at which the part beyond is asked for")

(defun xb-hex-view (b path)
  "B's pane body for :hex: the first part, the local file PATH's bytes; its scrolling watched."
  (let ((el (xb-text-view "" t)))
    (setf (xbrowser-hex-scroll b) el (xbrowser-hex-text b) (xf el "t")
          (xbrowser-hex-base b) 0 (xbrowser-hex-bytes b) (xb-octets path +xb-hex-part+) (xbrowser-hex-asked b) nil)
    (xb-hex-render b)
    (xon el "ViewChanged" (lambda (args b) (declare (ignore args)) (xb-hex-edges b)) b)
    el))

(defun xb-hex-lines (b) (ceiling (length (xbrowser-hex-bytes b)) 16))

(defun xb-hex-line-height (b)
  (let ((lines (xb-hex-lines b)) (extent (xg (xbrowser-hex-scroll b) "ExtentHeight")))
    (if (and (plusp lines) (plusp extent)) (/ (- extent 24) lines) 17d0)))       ; 24: the padding, top and bottom

(defun xb-hex-render (b &optional (scroll-to nil))
  "The window's dump shown; SCROLL-TO a line put on top (once it is laid out)."
  (xs (xbrowser-hex-text b) "Text" (xb-hex-dump (xbrowser-hex-bytes b) (xbrowser-hex-base b)))
  (when scroll-to
    (xc (xbrowser-hex-text b) "UpdateLayout")
    (xb-hex-scroll b (* scroll-to (xb-hex-line-height b)))))

(defun xb-hex-scroll (b y)
  (xc (xbrowser-hex-scroll b) "ChangeView" nil (float (max 0 y) 1d0) nil t))

(defun xb-hex-edges (b)
  "Near either end of the window, the part beyond it asked for."
  (let ((lines (xb-hex-lines b)) (sv (xbrowser-hex-scroll b)))
    (unless (or (xbrowser-hex-asked b) (zerop lines))
      (let* ((lh (xb-hex-line-height b)) (y (xg sv "VerticalOffset"))
             (first (floor y lh)) (last (ceiling (+ y (xg sv "ViewportHeight")) lh))
             (end (+ (xbrowser-hex-base b) (length (xbrowser-hex-bytes b))))
             (h (xscreen-handle (xbrowser-screen b))))
        (cond ((and (>= last (- lines +xb-hex-margin+)) (< end (xbrowser-hex-total b)))
               (setf (xbrowser-hex-asked b) t)
               (ui-event (list :hexmore h (list 1 end))))
              ((and (< first +xb-hex-margin+) (plusp (xbrowser-hex-base b)))
               (setf (xbrowser-hex-asked b) t)
               (ui-event (list :hexmore h (list 2 (xbrowser-hex-base b))))))))))

(defun xb-concat (a b)
  (let ((v (make-array (+ (length a) (length b)) :element-type '(unsigned-byte 8))))
    (replace v a) (replace v b :start1 (length a)) v))

(defun xb-hex-received (b mode start target data)
  (let* ((base (xbrowser-hex-base b)) (bytes (xbrowser-hex-bytes b)) (end (+ base (length bytes)))
         (lh (xb-hex-line-height b)) (y (xg (xbrowser-hex-scroll b) "VerticalOffset")))
    (case mode
      (0 (setf (xbrowser-hex-asked b) nil (xbrowser-hex-base b) start (xbrowser-hex-bytes b) data)
         (when (and (zerop (length data)) (< start (xbrowser-hex-total b))) (setf (xbrowser-hex-total b) start))
         (xb-hex-render b (max 0 (floor (- (min target (+ start (length data) -1)) start) 16))))
      (1 (when (= start end)
           (setf (xbrowser-hex-asked b) nil)
           (if (zerop (length data))
               (setf (xbrowser-hex-total b) start)
               (let ((all (xb-concat bytes data)) (drop 0))
                 (when (> (length all) +xb-hex-window+)       ; the start goes, whole parts of it
                   (setq drop (* +xb-hex-part+ (ceiling (- (length all) +xb-hex-window+) +xb-hex-part+)))
                   (setq all (subseq all drop)))
                 (setf (xbrowser-hex-bytes b) all (xbrowser-hex-base b) (+ base drop))
                 (xb-hex-render b)
                 (xc (xbrowser-hex-text b) "UpdateLayout")
                 (xb-hex-scroll b (- y (* (floor drop 16) lh)))))))
      (2 (when (= (+ start (length data)) base)
           (setf (xbrowser-hex-asked b) nil)
           (let ((all (xb-concat data bytes)))
             (when (> (length all) +xb-hex-window+)           ; the end goes
               (setq all (subseq all 0 (* +xb-hex-part+ (floor +xb-hex-window+ +xb-hex-part+)))))
             (setf (xbrowser-hex-bytes b) all (xbrowser-hex-base b) start)
             (xb-hex-render b)
             (xc (xbrowser-hex-text b) "UpdateLayout")
             (xb-hex-scroll b (+ y (* (floor (length data) 16) lh))))))
      (3 (let ((from (max start base)) (to (min (+ start (length data)) end)))
           (when (< from to)
             (replace bytes data :start1 (- from base) :end1 (- to base) :start2 (- from start))
             (xb-hex-render b)
             (xb-hex-scroll b y)))))))

;;; ---- the status bar --------------------------------------------------------------------------------------------------
;;;
;;; APP-STATUS: a line along the navigation's bottom -- TEXT, a progress bar when PROGRESS is given (0 to 1000; 1001
;;; none), Cancel when CANCEL (a :statuscancel event), else OK to put a result away.  "" hides it.

(defun xa-status (h text progress cancel)
  (let ((nav (xa-of h :xa-nav)))
    (when nav
      (let* ((st (xnav-status nav))
             (tx (xf st "status-text")) (bar (xf st "status-bar")) (b (xf st "status-button")))
        (xs tx "Text" text)
        (xshow bar (<= progress 1000))
        (when (<= progress 1000) (xs bar "Value" (float progress 1d0)))
        (setf (xnav-status-cancel nav) (/= cancel 0))
        (xs b "Content" (xaml-text (if (/= cancel 0) "Cancel" "OK")))
        (xshow b (or (/= cancel 0) (> progress 1000)))
        (xshow st (plusp (length text)))
        (mapc #'xu (list tx bar b)))))
  0)

;;; ---- Quick Look ------------------------------------------------------------------------------------------------------
;;;
;;; APP-PREVIEW: a file over the app, as the browser's pane shows one (by what it is), headed by its name, with Open
;;; and Close; Close is a :previewed event.

(defun xa-quick-look (path)
  (let* ((h (xa-part :xa-preview nil))
         (name (let ((slash (position-if (lambda (c) (member c '(#\/ #\\))) path :from-end t)))
                 (if slash (subseq path (1+ slash)) path)))
         (panel (xload "<Grid ~a Background='~a'><Grid.RowDefinitions><RowDefinition Height='Auto'/><RowDefinition/></Grid.RowDefinitions>
  <Grid Padding='12,4,4,4' BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='0,0,0,1'>
    <Grid.ColumnDefinitions><ColumnDefinition/><ColumnDefinition Width='Auto'/><ColumnDefinition Width='Auto'/></Grid.ColumnDefinitions>
    <TextBlock Text=\"~a\" VerticalAlignment='Center' FontWeight='SemiBold' TextTrimming='CharacterEllipsis'/>
    <Button x:Name='open' Grid.Column='1' Background='Transparent' BorderThickness='0' Height='36' MinWidth='36'
            ToolTipService.ToolTip='Open'><FontIcon FontFamily='Segoe MDL2 Assets' FontSize='14' Glyph='&#xE8A7;'/></Button>
    <Button x:Name='close' Grid.Column='2' Background='Transparent' BorderThickness='0' Height='36' MinWidth='36'
            ToolTipService.ToolTip='Close'><FontIcon FontFamily='Segoe MDL2 Assets' FontSize='14' Glyph='&#xE711;'/></Button>
  </Grid><Border x:Name='body' Grid.Row='1'/></Grid>" +xa-ns+ (xa-hex *xaml-window-rgb*) (xaml-esc name)))
         (island (xaml-cover :app-preview nil)))
    (let ((body (xf panel "body")) (view (xb-view nil path name 0)))
      (xs body "Child" view) (xu view) (xu body))
    (xadd (xd island :grid) panel)
    (let ((open (xf panel "open")) (close (xf panel "close")))
      (xon open "Click" (lambda (args path) (declare (ignore args)) (xb-shell-open path)) path)
      (xon close "Click" (lambda (args d) (declare (ignore args))
                           (destructuring-bind (h island panel) d
                             (xu panel) (xaml-uncover island) (remhash h *ctls*)
                             (ui-event (list :previewed h))))
           (list h island panel))
      (xu open) (xu close))
    h))

;;; ---- a Lightning invoice ---------------------------------------------------------------------------------------------
;;;
;;; APP-INVOICE: the amount, its QR code (qr.lisp's), the invoice's text (selectable), Copy and Open in Wallet (its
;;; lightning: link, to whichever wallet Windows has for it), and a status line
;;; (APP-INVOICE-STATUS).  Done closes it: an :invoice event.

(defun xa-qr-xaml (text)
  "TEXT's QR code as XAML: a white square, a quiet zone of four modules, the dark modules one path (a rectangle a
   run of them in a row), scaled to 260 points.  Empty if there is no text or it is too long for a code."
  (let ((m (and (plusp (length text)) (vessel-qr:qr-matrix text :ecc :m))))
    (if (null m)
        ""
        (let ((n (array-dimension m 0)))
          (format nil "<Viewbox Width='260' Height='260' HorizontalAlignment='Center' Margin='0,0,0,12'>~
                       <Canvas Width='~d' Height='~d' Background='White'><Path Fill='Black' Data='~a'/></Canvas></Viewbox>"
                  (+ n 8) (+ n 8)
                  (with-output-to-string (o)
                    (dotimes (y n)
                      (let ((x 0))
                        (loop while (< x n)
                              do (if (zerop (aref m y x))
                                     (incf x)
                                     (let ((x0 x))
                                       (loop while (and (< x n) (= 1 (aref m y x))) do (incf x))
                                       (format o "M~d,~dh~dv1h-~dz" (+ x0 4) (+ y 4) (- x x0) (- x x0)))))))))))))

(defun xa-invoice (spec)
  (let* ((h (xa-part :xa-invoice nil))
         (bolt11 (or (getf spec :bolt11) ""))
         (panel (xload "<Border ~a HorizontalAlignment='Center' VerticalAlignment='Center' MaxWidth='480' Margin='24' Padding='24'
        Background='~a' BorderBrush='{ThemeResource SystemControlForegroundBaseLowBrush}' BorderThickness='1' CornerRadius='8'><StackPanel>
  <Grid Margin='0,0,0,12'><TextBlock Text=\"~a\" FontSize='18' FontWeight='SemiBold'/>
    <Button x:Name='done' Content='Done' HorizontalAlignment='Right' Style='{StaticResource AccentButtonStyle}'/></Grid>
  <TextBlock Text=\"~a\" FontSize='28' TextAlignment='Center' Margin='0,8,0,12'/>
  ~a
  <TextBlock Text=\"~a\" FontFamily='Consolas' FontSize='11' Opacity='0.7' TextWrapping='Wrap' IsTextSelectionEnabled='True'/>
  <StackPanel Orientation='Horizontal' HorizontalAlignment='Center' Margin='0,16,0,0'>
    <Button x:Name='copy' Content='Copy' Margin='0,0,8,0'/>
    <Button x:Name='wallet' Content='Open in Wallet' Style='{StaticResource AccentButtonStyle}'/></StackPanel>
  <TextBlock x:Name='status' Text='Waiting for payment...' Opacity='0.7' TextAlignment='Center' TextWrapping='Wrap' Margin='0,12,0,0'/>
</StackPanel></Border>" +xa-ns+ (xa-hex *xaml-window-rgb*) (xaml-esc (or (getf spec :title) "Invoice"))
                       (xaml-esc (or (getf spec :amount) "")) (xa-qr-xaml (string-upcase bolt11)) (xaml-esc bolt11)))
         (island (xaml-cover :app-invoice t))
         (status (xf panel "status")))
    (xadd (xd island :grid) panel)
    (setf (ctl-data (ctl-of h)) (list island panel status))
    (let ((done (xf panel "done")) (copy (xf panel "copy")) (wallet (xf panel "wallet")))
      (xon done "Click" (lambda (args h) (declare (ignore args)) (xa-invoice-close h)) h)
      (xon copy "Click" (lambda (args d) (declare (ignore args))
                          (clipboard-set (cdr d)) (xs (third (ctl-data (ctl-of (car d)))) "Text" "Copied"))
           (cons h bolt11))
      (xon wallet "Click" (lambda (args b) (declare (ignore args)) (xb-shell-open (concatenate 'string "lightning:" b)))
           bolt11)
      (mapc #'xu (list done copy wallet)))
    h))

(defun xa-invoice-close (h)
  (let ((d (and (gethash h *ctls*) (ctl-data (ctl-of h)))))
    (when d
      (destructuring-bind (island panel status) d
        (xu status) (xu panel) (xaml-uncover island))
      (setf (ctl-data (ctl-of h)) nil)
      (ui-event (list :invoice h)))))

(defun xa-invoice-status (h spec)
  (let ((d (and (gethash h *ctls*) (ctl-data (ctl-of h)))))
    (when d (xs (third d) "Text" (or (getf spec :text) ""))))
  0)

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
  ;; the window's root navigation: on a desktop window, the same as one over it
  (defswift "app_nav_new" (a n quiet) (declare (ignore quiet)) (xa-nav-present (utf8-text a n)))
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
  (defswift "app_form_show" (f) (xa-form-show f))
  (defswift "app_table_info" (table a n) (xa-table-info table (utf8-text a n)))
  (defswift "app_table_options" (table a n) (xa-table-options table (term-arg a n)))
  (defswift "app_table_menu" (table a n) (xa-table-menu table (term-arg a n)))
  (defswift "app_table_order" (table a n) (xa-table-order table (term-arg a n)))
  (defswift "app_table_readme" (table a n) (xa-table-readme table (term-arg a n)))
  (defswift "app_table_append" (table a n) (xa-table-append table (term-arg a n)))
  (defswift "app_table_loading" (table on) (xa-table-loading table on))
  (defswift "app_table_placeholder" (table a n) (xa-table-placeholder table (term-arg a n)))
  (defswift "app_table_refresh" (table) (with-xtable (tb table) (setf (xtable-refresh tb) t)))
  (defswift "app_table_refresh_end" (table) (declare (ignore table)) 0)
  (defswift "app_status" (nav a n progress cancel) (xa-status nav (utf8-text a n) progress cancel))
  (defswift "app_preview" (a n) (xa-quick-look (utf8-text a n)))
  (defswift "app_invoice" (zero a n) (declare (ignore zero)) (xa-invoice (term-arg a n)))
  (defswift "app_invoice_status" (h a n) (xa-invoice-status h (term-arg a n)))
  (defswift "app_browser" () (xa-browser-new))
  (defswift "app_browser_push" (h a n plain) (declare (ignore plain)) (xa-browser-push h (term-arg a n)))
  (defswift "app_browser_pop_to" (h table) (xa-browser-pop-to h table))
  (defswift "app_browser_set_path" (h table a n) (xa-browser-set-path h table (term-arg a n)))
  (defswift "app_browser_subtitle" (h a n) (xa-subtitle h (utf8-text a n)))
  (defswift "app_browser_preview" (h pa pn na nn kind) (xa-browser-preview h (utf8-text pa pn) (utf8-text na nn) kind))
  (defswift "app_browser_preview_close" (h) (let ((b (xb-of h))) (when b (xb-preview-close b nil)) 0))
  (defswift "app_browser_preview_views" (h a n) (xa-browser-preview-views h (term-arg a n)))
  (defswift "app_browser_hex_total" (h size) (let ((b (xb-of h))) (when b (setf (xbrowser-hex-total b) size)) 0))
  (defswift "app_browser_hex_part" (h mode start target) (xa-browser-hex-part h mode start target))
  (defswift "app_path_title" (h a n) (xa-path-title h (term-arg a n))))
