;;;; darwin-table.lisp -- the app-grade tables (ios-native.lisp's app_table_* calls), made from Lisp in place of
;;;; Native.swift's NativeTable: the system's inset-grouped (or plain) table in the system's colours, a row an
;;;; icon, a title, a subtitle, a detail and a disclosure; swipe actions; a long press's menu, on a row or off them;
;;;; pull to refresh; an empty state, a placeholder, a spinner while it loads; a filter above the first row, with a
;;;; few lines about the folder and an options menu beside it; a scrubber to drag through a long list; a README
;;;; under the rows.  The table asks its source as it draws: the source is ModusTableSource, answered here as it
;;;; asks (KILN-C:OBJC-DEFINE-CLASS).  Load after darwin-nav.lisp.

(in-package :kiln-ui)

#+kiln-c
(progn

(defstruct nrow title subtitle detail image tint chevron section index sort group keys bar button italic strong trim
  actions dot menu)

(defstruct ntable handle table source
  (groups #())                   ; #((title-nsstring-or-0 . #(nrow ...)) ...), as shown
  (all (make-array 0 :adjustable t :fill-pointer 0))   ; every row, in the order they came (an index is a place here)
  (actions '())                  ; the swipe actions: plists (:TITLE :DESTRUCTIVE :TINT)
  (empty 0) (placeholder 0)      ; UIContentUnavailableConfigurations (retained), or 0
  loading (loading-since 0)
  order-key descending (groups-first t)
  (filter "") search-bar search-tucked tucked-at header info-label options-button (header-width 0d0)
  (info-parts '())               ; NSAttributedStrings (retained)
  (cover 0d0) (tuck-room 0d0)
  scrubber (scrubbable t) fade
  readme readme-text (readme-width 0d0)
  last-selected                  ; (section . row)
  (space-menu '()) space-interaction space-anchor
  (cells '()))                   ; cells it has configured: their state, let go with it

(defvar *native-tables* (make-hash-table) "a table's handle: its NTABLE")
(defvar *cell-state* (make-hash-table) "a cell of ours (its address): (trim-head . trim-path), or NIL")
(defvar *cuts* (make-hash-table :test 'equal) "how many folders came off a path's front, by subtitle, width, size")

(defun %table-of (h) (gethash h *native-tables*))

;;; ---- comparing as the Finder does: "file 2" before "file 10", case aside -------------------------------------------

(defun %natural-compare (a b)
  "-1, 0 or 1: A against B, runs of digits by their value, letters without regard to case."
  (let ((i 0) (j 0) (na (length a)) (nb (length b)))
    (loop
      (cond ((and (>= i na) (>= j nb)) (return 0))
            ((>= i na) (return -1))
            ((>= j nb) (return 1)))
      (let ((ca (char a i)) (cb (char b j)))
        (if (and (digit-char-p ca) (digit-char-p cb))
            (let ((ei (or (position-if-not #'digit-char-p a :start i) na))
                  (ej (or (position-if-not #'digit-char-p b :start j) nb)))
              (let ((va (parse-integer a :start i :end ei)) (vb (parse-integer b :start j :end ej)))
                (cond ((< va vb) (return -1)) ((> va vb) (return 1)))
                (setf i ei j ej)))
            (let ((ua (char-downcase ca)) (ub (char-downcase cb)))
              (cond ((char< ua ub) (return -1)) ((char> ua ub) (return 1)))
              (incf i) (incf j)))))))

(defun %contains-p (text part) (search part text :test #'char-equal))

;;; ---- rows -------------------------------------------------------------------------------------------------------------

(defun %row-of (item index)
  (flet ((g (k) (%pget item k)))
    (make-nrow :title (or (%str (g "TITLE")) "") :subtitle (%str (g "SUBTITLE")) :detail (%str (g "DETAIL"))
               :image (%str (g "IMAGE")) :tint (g "TINT") :chevron (%flag (g "CHEVRON")) :section (%str (g "SECTION"))
               :index index :sort (%str (g "SORT")) :group (%int (g "GROUP")) :keys (g "KEYS")
               :bar (let ((b (%int (g "BAR")))) (and b (/ (min 1000 (max 0 b)) 1000d0)))
               :button (%str (g "BUTTON")) :italic (%flag (g "ITALIC")) :strong (%str (g "STRONG"))
               :trim (%str (g "TRIM")) :actions (let ((a (g "ACTIONS"))) (and (listp a) a))
               :dot (g "DOT") :menu (remove-if-not (lambda (m) (%int (%pget m "ID"))) (let ((m (g "MENU"))) (if (listp m) m '()))))))

(defun %looks-like (a b)
  "A and B show the same: a cell need not be drawn again."
  (and (equal (nrow-title a) (nrow-title b)) (equal (nrow-subtitle a) (nrow-subtitle b))
       (equal (nrow-detail a) (nrow-detail b)) (equal (nrow-image a) (nrow-image b)) (equal (nrow-tint a) (nrow-tint b))
       (eq (nrow-chevron a) (nrow-chevron b)) (equal (nrow-dot a) (nrow-dot b)) (eql (nrow-bar a) (nrow-bar b))
       (equal (nrow-button a) (nrow-button b)) (eq (nrow-italic a) (nrow-italic b)) (equal (nrow-strong a) (nrow-strong b))
       (equal (nrow-trim a) (nrow-trim b))
       (equal (mapcar (lambda (m) (%pget m "TITLE")) (nrow-menu a)) (mapcar (lambda (m) (%pget m "TITLE")) (nrow-menu b)))))

(defun %key-compare (a b)
  (cond ((and (integerp a) (integerp b)) (cond ((< a b) -1) ((> a b) 1) (t 0)))
        ((and (stringp a) (stringp b)) (%natural-compare a b))
        ((and (null a) (null b)) 0)
        ((null a) -1)                                    ; nothing to go by (a folder's size): first, A to Z
        ((null b) 1)
        (t 0)))

(defun %ordered (tb rows)
  "ROWS in TB's order: by one of the rows' :KEYS, or by :SORT (as the Finder sorts names) when there is no key;
   either way round; lower :GROUPs first (folders before files) when GROUPS-FIRST.  A tie goes by :SORT, A to Z."
  (let ((key (ntable-order-key tb)) (descending (ntable-descending tb)) (groups-first (ntable-groups-first tb)))
    (stable-sort (copy-list rows)
                 (lambda (a b)
                   (let ((ga (nrow-group a)) (gb (nrow-group b)))
                     (if (and groups-first ga gb (/= ga gb))
                         (< ga gb)
                         (let ((by-name (%natural-compare (or (nrow-sort a) (nrow-title a)) (or (nrow-sort b) (nrow-title b)))))
                           (if key
                               (let ((c (%key-compare (%pget (nrow-keys a) key) (%pget (nrow-keys b) key))))
                                 (if (/= c 0) (if descending (> c 0) (< c 0)) (< by-name 0)))
                               (if descending (> by-name 0) (< by-name 0))))))))))

(defun %row-at (tb section row)
  (let ((groups (ntable-groups tb)))
    (and (< -1 section (length groups))
         (let ((rows (cdr (aref groups section)))) (and (< -1 row (length rows)) (aref rows row))))))

(defun %ip (ip) (values (kiln-c:objc-send ip "indexAtPosition:" :u64 0) (kiln-c:objc-send ip "indexAtPosition:" :u64 1)))

;;; ---- the source --------------------------------------------------------------------------------------------------------

(defmacro %with-table ((tb self) &body body)
  `(let ((,tb (%obj ,self))) (when ,tb ,@body)))

(defun %source-class-table ()
  (kiln-c:objc-define-class
   "ModusTableSource" "NSObject"
   (list
    (list "numberOfSectionsInTableView:" "q@:@"
          (lambda (xs ds) (declare (ignore ds)) (let ((tb (%obj (first xs)))) (if tb (length (ntable-groups tb)) 0))))
    (list "tableView:numberOfRowsInSection:" "q@:@q"
          (lambda (xs ds) (declare (ignore ds))
            (let* ((tb (%obj (first xs))) (s (fourth xs)))
              (if (and tb (< -1 s (length (ntable-groups tb)))) (length (cdr (aref (ntable-groups tb) s))) 0))))
    (list "tableView:titleForHeaderInSection:" "@@:@q"
          (lambda (xs ds) (declare (ignore ds))
            (let* ((tb (%obj (first xs))) (s (fourth xs)))
              (if (and tb (< -1 s (length (ntable-groups tb)))) (car (aref (ntable-groups tb) s)) 0))))
    (list "tableView:cellForRowAtIndexPath:" "@@:@@"
          (lambda (xs ds) (declare (ignore ds)) (%table-cell (%obj (first xs)) (third xs) (fourth xs))))
    (list "tableView:didSelectRowAtIndexPath:" "v@:@@"
          (lambda (xs ds) (declare (ignore ds))
            (%with-table (tb (first xs))
              (main (third xs) "deselectRowAtIndexPath:animated:" :void (fourth xs) 1)
              (multiple-value-bind (s r) (%ip (fourth xs))
                (setf (ntable-last-selected tb) (cons s r))
                (let ((row (%row-at tb s r))) (when row (%send :select (ntable-handle tb) (nrow-index row))))))
            0))
    (list "tableView:trailingSwipeActionsConfigurationForRowAtIndexPath:" "@@:@@"
          (lambda (xs ds) (declare (ignore ds)) (let ((tb (%obj (first xs)))) (if tb (%swipe-config tb (fourth xs)) 0))))
    (list "tableView:contextMenuConfigurationForRowAtIndexPath:point:" "@@:@@{CGPoint=dd}"
          (lambda (xs ds) (declare (ignore ds)) (let ((tb (%obj (first xs)))) (if tb (%row-menu-config tb (fourth xs)) 0))))
    (list "scrollViewWillBeginDragging:" "v@:@"
          (lambda (xs ds) (declare (ignore ds)) (%with-table (tb (first xs)) (setf (ntable-tucked-at tb) nil)) 0))
    (list "scrollViewDidScroll:" "v@:@"
          (lambda (xs ds) (declare (ignore ds)) (%with-table (tb (first xs)) (%table-scrolled tb)) 0))
    ;; the filter
    (list "searchBar:textDidChange:" "v@:@@"
          (lambda (xs ds) (declare (ignore ds))
            (%with-table (tb (first xs)) (setf (ntable-filter tb) (%ns-text (fourth xs))) (%regroup tb)) 0))
    (list "searchBarTextDidBeginEditing:" "v@:@"
          (lambda (xs ds) (declare (ignore ds)) (main (third xs) "setShowsCancelButton:animated:" :void 1 1) 0))
    (list "searchBarTextDidEndEditing:" "v@:@"
          (lambda (xs ds) (declare (ignore ds))
            (%with-table (tb (first xs))
              (main (third xs) "setShowsCancelButton:animated:" :void (if (plusp (length (ntable-filter tb))) 1 0) 1))
            0))
    (list "searchBarSearchButtonClicked:" "v@:@"
          (lambda (xs ds) (declare (ignore ds)) (main (third xs) "resignFirstResponder" :bool) 0))
    (list "searchBarCancelButtonClicked:" "v@:@"
          (lambda (xs ds) (declare (ignore ds))
            (%with-table (tb (first xs))
              (let ((bar (third xs)))
                (%set-text bar "")
                (setf (ntable-filter tb) "")
                (main bar "resignFirstResponder" :bool)
                (main bar "setShowsCancelButton:animated:" :void 0 1)
                (%regroup tb)))
            0))
    ;; the menu off the rows
    (list "contextMenuInteraction:configurationForMenuAtLocation:" "@@:@{CGPoint=dd}"
          (lambda (xs ds) (let ((tb (%obj (first xs)))) (if tb (%space-menu-config tb (first ds) (second ds)) 0))))
    (list "contextMenuInteraction:configuration:highlightPreviewForItemWithIdentifier:" "@@:@@@"
          (lambda (xs ds) (declare (ignore ds)) (let ((tb (%obj (first xs)))) (if tb (%space-preview tb) 0))))
    (list "contextMenuInteraction:configuration:dismissalPreviewForItemWithIdentifier:" "@@:@@@"
          (lambda (xs ds) (declare (ignore ds)) (let ((tb (%obj (first xs)))) (if tb (%space-preview tb) 0))))
    ;; pull to refresh, and a tap on the info lines
    (list "refreshed:" "v@:@"
          (lambda (xs ds) (declare (ignore ds)) (%with-table (tb (first xs)) (%send :refresh (ntable-handle tb))) 0))
    (list "infoTapped:" "v@:@"
          (lambda (xs ds) (declare (ignore ds)) (%with-table (tb (first xs)) (%send :info (ntable-handle tb))) 0)))
   '("UITableViewDataSource" "UITableViewDelegate" "UISearchBarDelegate" "UIContextMenuInteractionDelegate")))

(defun %autoreleased (o)
  "O (retained here) handed to UIKit, which asked for it: autoreleased on the main thread, inside the call that asked."
  (unless (zerop o) (main o "autorelease" :pointer))
  o)

;;; ---- the cell ---------------------------------------------------------------------------------------------------------
;;; A table's cell keeps a subtitle that ends in a path (:TRIM) on one line: the path loses folders from its front --
;;; "…/claude/modus-mac" -- until the line fits the width the cell has, whatever that is.

(defun %cell-class ()
  (kiln-c:objc-define-class
   "ModusCell" "UITableViewCell"
   (list (list "layoutSubviews" "v@:" (lambda (xs ds) (declare (ignore ds)) (%cell-layout (first xs)) 0)))))

(defun %trim-shown (head path dropped)
  "HEAD and PATH as shown: whole, or \"…/\" and the folders left once DROPPED have come off the front."
  (let ((parts (remove "" (%split-on path #\/) :test #'string=)))
    (if (or (<= dropped 0) (null parts))
        (concatenate 'string head path)
        (format nil "~a…/~{~a~^/~}" head (nthcdr (min dropped (1- (length parts))) parts)))))

(defun %split-on (text ch)
  (loop with start = 0 for at = (position ch text :start start)
        collect (subseq text start at) while at do (setf start (1+ at))))

(defun %table-of-view (v)
  (loop for x = (main v "superview" :pointer) then (main x "superview" :pointer)
        until (zerop x)
        when (main x "isKindOfClass:" :bool (%cls "UITableView")) return x
        finally (return 0)))

(defun %find-label-starting (view head)
  (dolist (v (%items view "subviews") 0)
    (when (main v "isKindOfClass:" :bool (%cls "UILabel"))
      (let ((text (%text-of v "text")))
        (when (and (>= (length text) (length head)) (string= head text :end2 (length head))) (return v))))
    (let ((found (%find-label-starting v head))) (unless (zerop found) (return found)))))

;; CUT AS IT IS LAID OUT -- a label's width is not known until the cell's other parts (a dot, a chevron) have taken
;; theirs: the subtitle given through the cell's configuration, and while it takes more than one line, a folder more
;; off the front, until it fits or only the last is left
(defun %cell-layout (self)
  (kiln-c:objc-send-super self (%cell-class) "layoutSubviews" :void)
  (let ((trim (gethash self *cell-state*)))
    (when trim
      (destructuring-bind (head . path) trim
        (let ((table (%table-of-view self)) (content (main self "contentView" :pointer)))
          (unless (zerop table)
            (let ((label (%find-label-starting content head)))
              (unless (zerop label)
                (let* ((font (main label "font" :pointer)) (size (main font "pointSize" :double))
                       (width (third (multiple-value-list (%bounds table))))
                       (key (list head path (round width) size))
                       (dropped (gethash key *cuts* 0))
                       (text (%trim-shown head path dropped)))
                  (with-objects ((config (main self "contentConfiguration" :retained)))
                    (cond ((string/= text (%text-of config "secondaryText"))
                           (with-objects ((c (main config "copy" :retained)))
                             (%set-text c text "setSecondaryText:")
                             (main self "setContentConfiguration:" :void c))
                           (%cell-resize table))
                          (t
                           (main content "layoutIfNeeded" :void)
                           (let ((folders (length (remove "" (%split-on path #\/) :test #'string=)))
                                 (h (fourth (multiple-value-list (%bounds label)))))
                             (when (and (> h (* (main font "lineHeight" :double) 1.5d0)) (< dropped (1- folders)))
                               (setf (gethash key *cuts*) (1+ dropped))
                               (main self "setNeedsLayout" :void)))))))))))))))

(defvar *resizing* (make-array 1 :initial-element nil))
(defun %cell-resize (table)
  "TABLE's rows measured again, once, after this pass: a subtitle cut to one line makes its row shorter."
  (unless (svref *resizing* 0)
    (setf (svref *resizing* 0) t)
    (%after 0 (lambda ()
                (setf (svref *resizing* 0) nil)
                (%without-animation (lambda () (main table "performBatchUpdates:completion:" :void 0 0)))))))

(defun %share-fill-class ()
  (kiln-c:objc-define-class
   "ModusShareFill" "UIView"
   (list (list "layoutSubviews" "v@:"
               (lambda (xs ds) (declare (ignore ds))
                 (let* ((self (first xs)) (st (%obj self)))
                   (kiln-c:objc-send-super self (%share-fill-class) "layoutSubviews" :void)
                   (when st
                     (multiple-value-bind (x y w h) (%bounds self)
                       (declare (ignore x y))
                       (%frame (cdr st) 0 0 (* w (car st)) h))))
                 0)))))

(defun %share-fill (fraction)
  "The fill behind a row that shows its share: the label's colour, faint, FRACTION of the width (retained)."
  (%share-fill-class)
  (let ((v (%new "ModusShareFill" "initWithFrame:" 0d0 0d0 0d0 0d0)) (fill (%new "UIView")))
    (with-objects ((label (%ui-color "labelColor")))
      (with-objects ((faint (main label "colorWithAlphaComponent:" :retained 0.08d0)))
        (main fill "setBackgroundColor:" :void faint)))
    (main v "addSubview:" :void fill)
    (kiln-c:objc-release fill)
    (setf (gethash v *objects*) (cons fraction fill))
    v))

(defun %attributed (text attrs)
  "An NSAttributedString (retained) of TEXT with ATTRS, a list of (name-variable value)."
  (with-objects ((s (%string text))
                 (d (main (%cls "NSDictionary") "dictionaryWithObjects:forKeys:count:" :retained
                          (%ptrs (mapcar #'second attrs)) (%ptrs (mapcar (lambda (a) (kiln-c:c-variable (first a))) attrs))
                          (length attrs))))
    (%new "NSAttributedString" "initWithString:attributes:" s d)))

(defun %table-cell (tb table ip)
  (multiple-value-bind (s r) (%ip ip)
    (let ((row (and tb (%row-at tb s r)))
          (cell (with-objects ((id (%string "native"))) (main table "dequeueReusableCellWithIdentifier:forIndexPath:" :pointer id ip))))
      (when (and row (plusp cell))
        (pushnew cell (ntable-cells tb))
        (with-objects ((content (main (%cls "UIListContentConfiguration") "subtitleCellConfiguration" :retained)))
          (%set-text content (nrow-title row))
          (let ((text-props (main content "textProperties" :pointer))
                (sub-props (main content "secondaryTextProperties" :pointer)))
            (when (nrow-italic row)
              (with-objects ((body (%style-font "UIFontTextStyleBody")))
                (with-objects ((plain (main body "fontDescriptor" :retained)))
                  (with-objects ((d (main plain "fontDescriptorWithSymbolicTraits:" :retained 1)))   ; italic
                    (unless (zerop d)
                      (with-objects ((italic (main (%cls "UIFont") "fontWithDescriptor:size:" :retained d 0d0)))
                        (main text-props "setFont:" :void italic)))))))
            (let ((strong (nrow-strong row)) (title (nrow-title row)))
              (when (and strong (<= (length strong) (length title)) (string= strong title :end2 (length strong)))
                ;; the name as a title is; what follows it as a subtitle is -- smaller, in the secondary colour
                (with-objects ((secondary (%ui-color "secondaryLabelColor")) (label (%ui-color "labelColor")))
                  (let ((sub-font (main sub-props "font" :pointer)) (font (main text-props "font" :pointer)))
                    (with-objects ((a (%attributed title `(("NSFontAttributeName" ,sub-font)
                                                           ("NSForegroundColorAttributeName" ,secondary)))))
                      (with-objects ((m (main a "mutableCopy" :retained))
                                     (strong-attrs (main (%cls "NSDictionary") "dictionaryWithObjects:forKeys:count:" :retained
                                                         (%ptrs (list font label))
                                                         (%ptrs (list (kiln-c:c-variable "NSFontAttributeName")
                                                                      (kiln-c:c-variable "NSForegroundColorAttributeName")))
                                                         2)))
                        (main m "addAttributes:range:" :void strong-attrs 0 (%utf16-length strong))
                        (main content "setAttributedText:" :void m)
                        (main content "setTextToSecondaryTextVerticalPadding:" :void 5d0)))))))
            (%set-text content (nrow-subtitle row) "setSecondaryText:")
            ;; a path at the subtitle's end: the cell cuts it from the front to keep the line whole
            (let ((trim (nrow-trim row)) (sub (nrow-subtitle row)))
              (if (and trim sub (> (length sub) (length trim)) (string= trim sub :start2 (- (length sub) (length trim))))
                  (let* ((head (subseq sub 0 (- (length sub) (length trim))))
                         (width (third (multiple-value-list (%bounds table))))
                         (size (main (main sub-props "font" :pointer) "pointSize" :double)))
                    (setf (gethash cell *cell-state*) (cons head trim))
                    (%set-text content (%trim-shown head trim (gethash (list head trim (round width) size) *cuts* 0))
                               "setSecondaryText:"))
                  (remhash cell *cell-state*)))
            (with-objects ((secondary (%ui-color "secondaryLabelColor"))) (main sub-props "setColor:" :void secondary))
            (when (nrow-image row)
              (with-objects ((image (%symbol-image (nrow-image row)))
                             (tint (let ((c (%term-color (nrow-tint row)))) (if (zerop c) (%ui-color "tintColor") c))))
                (main content "setImage:" :void image)
                (main (main content "imageProperties" :pointer) "setTintColor:" :void tint))))
          (main cell "setContentConfiguration:" :void content)
          ;; a share of the whole (disk usage): a faint fill behind the row, that much of its width
          (with-objects ((bg (main cell "defaultBackgroundConfiguration" :retained)))
            (when (nrow-bar row)
              (with-objects ((fill (%share-fill (nrow-bar row)))) (main bg "setCustomView:" :void fill)))
            (main cell "setBackgroundConfiguration:" :void bg))
          ;; the detail on the right, as Settings shows a value
          (cond ((nrow-detail row)
                 (if (nrow-chevron row)
                     (progn
                       (main cell "setAccessoryView:" :void 0)
                       (main cell "setAccessoryType:" :void 1)
                       ;; a chevron and a detail: the detail goes into the subtitle's line instead
                       (with-objects ((c (main content "copy" :retained)))
                         (%set-text c (format nil "~{~a~^ · ~}" (remove nil (list (nrow-subtitle row) (nrow-detail row))))
                                    "setSecondaryText:")
                         (main cell "setContentConfiguration:" :void c)))
                     (let ((label (%label (nrow-detail row) :style "UIFontTextStyleSubheadline" :color "secondaryLabelColor")))
                       (main label "sizeToFit" :void)
                       (main cell "setAccessoryView:" :void label)
                       (main cell "setAccessoryType:" :void 0)
                       (kiln-c:objc-release label))))
                (t (main cell "setAccessoryView:" :void 0)
                   (main cell "setAccessoryType:" :void (if (nrow-chevron row) 1 0)))))
        (when (nrow-button row)
          (with-objects ((config (main (%cls "UIButtonConfiguration") "borderedButtonConfiguration" :retained))
                         (action (%action "" :select (ntable-handle tb) (nrow-index row))))
            (%set-text config (nrow-button row) "setTitle:")
            (main config "setButtonSize:" :void 1)                              ; small
            (main config "setCornerStyle:" :void 4)                             ; capsule
            (with-objects ((b (main (%cls "UIButton") "buttonWithConfiguration:primaryAction:" :retained config action)))
              (main b "sizeToFit" :void)
              (main cell "setAccessoryType:" :void 0)
              (main cell "setAccessoryView:" :void b))))
        (when (nrow-dot row)
          ;; a status dot (a server with a connection open), before the chevron if there is one
          (let ((mark (%new "UIView" "initWithFrame:" 0d0 0d0 8d0 8d0)) (parts '()))
            (with-objects ((c (%term-color (nrow-dot row)))) (main mark "setBackgroundColor:" :void c))
            (main (main mark "layer" :pointer) "setCornerRadius:" :void 4d0)
            (push mark parts)
            (when (nrow-chevron row)
              (with-objects ((config (main (%cls "UIImageSymbolConfiguration") "configurationWithTextStyle:scale:" :retained
                                           (kiln-c:c-variable "UIFontTextStyleFootnote") 1)))   ; small
                (with-objects ((image (%symbol-image "chevron.forward" config)) (tertiary (%ui-color "tertiaryLabelColor")))
                  (let ((chevron (%new "UIImageView" "initWithImage:" image)))
                    (main chevron "setTintColor:" :void tertiary)
                    (push chevron parts)))))
            (setf parts (nreverse parts))
            (with-objects ((array (%nsarray parts)))
              (let ((box (%new "UIStackView" "initWithArrangedSubviews:" array)))
                (main box "setSpacing:" :void 10d0)
                (main box "setAlignment:" :void 3)                              ; centre
                (%activate (list (%eq-const (%anchor mark "widthAnchor") 8d0) (%eq-const (%anchor mark "heightAnchor") 8d0)))
                (multiple-value-bind (w h) (main box "systemLayoutSizeFittingSize:" :doubles 0d0 0d0)
                  (%frame box 0 0 w h))
                (main cell "setAccessoryType:" :void 0)
                (main cell "setAccessoryView:" :void box)
                (kiln-c:objc-release box)))
            (mapc #'kiln-c:objc-release parts))))
      cell)))

(defun %utf16-length (text)
  (loop for c across text sum (if (> (char-code c) #xffff) 2 1)))

;;; ---- swipe actions and menus ---------------------------------------------------------------------------------------

(defun %swipe-config (tb ip)
  "The row's own actions, else the table's -- a ROWACTION with the action's place among them (autoreleased)."
  (multiple-value-bind (s r) (%ip ip)
    (let* ((row (%row-at tb s r)) (actions (and row (or (nrow-actions row) (ntable-actions tb)))))
      (if (null actions)
          0
          (let ((items
                  (loop for a in actions for i from 0
                        collect (let ((i i) (index (nrow-index row)) (h (ntable-handle tb)))
                                  (with-objects ((title (%string (or (%str (%pget a "TITLE")) ""))))
                                    (let ((action (main (%cls "UIContextualAction") "contextualActionWithStyle:title:handler:" :retained
                                                        (if (%flag (%pget a "DESTRUCTIVE")) 1 0) title
                                                        (kiln-c:c-closure-block
                                                         (lambda (xs ds) (declare (ignore ds))
                                                           (%send :rowaction h (list i index))
                                                           (let ((done (fourth xs)))       ; (block action view completion)
                                                             (unless (zerop done)
                                                               (kiln-c:c-call-main (kiln-c:c-ref done 16) :void done 1)))
                                                           0)
                                                         :once t))))
                                      (with-objects ((tint (%term-color (%pget a "TINT"))))
                                        (unless (zerop tint) (main action "setBackgroundColor:" :void tint)))
                                      action))))))
            (with-objects ((array (%nsarray items)))
              (mapc #'kiln-c:objc-release items)
              ;; the first at the edge: Delete, as Mail has it
              (let ((config (main (%cls "UISwipeActionsConfiguration") "configurationWithActions:" :retained array)))
                (main config "setPerformsFirstActionWithFullSwipe:" :void 0)
                (%autoreleased config))))))))

(defun %menu-of-items (items event owner index-of)
  "ITEMS (plists of :ID :TITLE :IMAGE :DESTRUCTIVE) as a UIMenu (retained), a choice an (EVENT OWNER (index-of id))."
  (let ((actions (loop for item in items
                       collect (let ((a (%action (or (%str (%pget item "TITLE")) "") event owner
                                                 (funcall index-of (%pget item "ID")))))
                                 (when (%str (%pget item "IMAGE"))
                                   (with-objects ((image (%symbol-image (%pget item "IMAGE")))) (main a "setImage:" :void image)))
                                 (when (%flag (%pget item "DESTRUCTIVE")) (main a "setAttributes:" :void 2))   ; destructive
                                 a))))
    (with-objects ((array (%nsarray actions)) (empty (%string "")))
      (mapc #'kiln-c:objc-release actions)
      (main (%cls "UIMenu") "menuWithTitle:children:" :retained empty array))))

(defun %menu-config (identifier menu-fn)
  "A UIContextMenuConfiguration (autoreleased) whose menu MENU-FN makes (retained) when it is shown."
  (with-objects ((id (if identifier (%string identifier) 0)))
    (%autoreleased
     (main (%cls "UIContextMenuConfiguration") "configurationWithIdentifier:previewProvider:actionProvider:" :retained
           id 0
           (kiln-c:c-closure-block (lambda (xs ds) (declare (ignore xs ds)) (%autoreleased (funcall menu-fn))) :once t)))))

(defun %row-menu-config (tb ip)
  "A long press: the row's own menu (:MENU), its choice a MENU event with (row id)."
  (multiple-value-bind (s r) (%ip ip)
    (let ((row (%row-at tb s r)))
      (if (or (null row) (null (nrow-menu row)))
          0
          (let ((items (nrow-menu row)) (index (nrow-index row)) (h (ntable-handle tb)))
            (%menu-config nil (lambda () (%menu-of-items items :menu h (lambda (id) (list index id))))))))))

;; THE MENU OFF THE ROWS (app_table_menu): a long press on the table where there is no row -- under the last one, or
;; in an empty folder -- for what is done to the table as a whole: a MENU event, (-1 id).  Nothing lifts out for it:
;; the "preview" is a clear point where the finger is, and the menu opens there.
(defun %space-menu-config (tb x y)
  (let ((table (ntable-table tb)))
    (cond ((or (null (ntable-space-menu tb))
               (with-objects ((ip (main table "indexPathForRowAtPoint:" :retained x y))) (plusp ip)))
           0)
          ((let ((header (main table "tableHeaderView" :pointer)))
             (and (plusp header)
                  (multiple-value-bind (hx hy hw hh) (%frame-of header)
                    (and (<= hx x (+ hx hw)) (<= hy y (+ hy hh))))))
           0)                                                              ; the filter
          (t
           (let ((anchor (or (ntable-space-anchor tb)
                             (setf (ntable-space-anchor tb)
                                   (let ((v (%new "UIView")))
                                     (with-objects ((clear (%ui-color "clearColor"))) (main v "setBackgroundColor:" :void clear))
                                     (main v "setUserInteractionEnabled:" :void 0)
                                     v)))))
             (%frame anchor x y 1 1)
             (unless (= (main anchor "superview" :pointer) table) (main table "addSubview:" :void anchor))
             (let ((items (ntable-space-menu tb)) (h (ntable-handle tb)))
               (%menu-config "space" (lambda () (%menu-of-items items :menu h (lambda (id) (list -1 id)))))))))))

(defun %space-preview (tb)
  (let ((anchor (ntable-space-anchor tb)))
    (if (or (null anchor) (zerop (main anchor "window" :pointer)))
        0
        (with-objects ((p (%new "UIPreviewParameters")) (clear (%ui-color "clearColor")))
          (main p "setBackgroundColor:" :void clear)
          (multiple-value-bind (x y w h) (%bounds anchor)
            (with-objects ((path (main (%cls "UIBezierPath") "bezierPathWithRect:" :retained x y w h)))
              (main p "setVisiblePath:" :void path)))
          (%autoreleased (%new "UITargetedPreview" "initWithView:parameters:" anchor p))))))

;;; ---- the rows shown ----------------------------------------------------------------------------------------------------

(defun %regroup (tb)
  "The rows as shown: by their :SORT keys where they have them (as the Finder sorts), then in sections."
  (let* ((filter (ntable-filter tb))
         (all (coerce (ntable-all tb) 'list))
         (shown (if (zerop (length filter)) all (remove-if-not (lambda (r) (%contains-p (nrow-title r) filter)) all)))
         (rows (if (some (lambda (r) (or (nrow-sort r) (nrow-group r))) shown) (%ordered tb shown) shown))
         (out '()))
    (dolist (row rows)
      (if (and out (equal (car (first out)) (nrow-section row)))
          (push row (cdr (first out)))
          (push (cons (nrow-section row) (list row)) out)))
    (let* ((new (map 'vector (lambda (g) (cons (car g) (coerce (reverse (cdr g)) 'vector))) (reverse out)))
           (before (ntable-groups tb))
           (table (ntable-table tb))
           ;; THE SAME ROWS IN THE SAME PLACES, some of them changed (a server's dot): those cells updated where they
           ;; are -- a whole reload under a context menu closing, or a swipe half open, makes a row flash
           (same-shape (and (plusp (length before)) (= (length before) (length new))
                            (every (lambda (b n)
                                     (and (equal (%title-text (car b)) (car n)) (= (length (cdr b)) (length (cdr n)))
                                          (every (lambda (x y) (and (equal (nrow-title x) (nrow-title y))
                                                                    (= (nrow-index x) (nrow-index y))))
                                                 (cdr b) (cdr n))))
                                   before new))))
      (if same-shape
          (let ((changed '()))
            (loop for g across new for s from 0
                  do (loop for row across (cdr g) for r from 0
                           unless (%looks-like row (aref (cdr (aref before s)) r))
                             do (push (main (%cls "NSIndexPath") "indexPathForRow:inSection:" :retained r s) changed)))
            ;; the titles stay the old ones' (the same text), the rows the new
            (setf (ntable-groups tb) (map 'vector (lambda (b n) (cons (car b) (cdr n))) before new))
            (when changed
              (with-objects ((array (%nsarray changed)))
                (mapc #'kiln-c:objc-release changed)
                (%without-animation (lambda () (main table "reconfigureRowsAtIndexPaths:" :void array)))))
            (%show-empty tb))
          (progn
            (setf (ntable-groups tb) (map 'vector (lambda (n) (cons (if (car n) (%string (car n)) 0) (cdr n))) new))
            ;; new rows appear in place: a reload during a push would otherwise slide them in with it
            (%without-animation (lambda ()
                                  (main table "reloadData" :void)
                                  (%show-empty tb)
                                  (main table "layoutIfNeeded" :void)))
            (loop for g across before do (kiln-c:objc-release (car g)))
            (%tuck-search tb)
            (%update-indicator tb))))))

(defun %title-text (ns) (if (or (null ns) (zerop ns)) nil (%ns-text ns)))

(defun %set-rows (tb items)
  (let ((all (make-array (length items) :adjustable t :fill-pointer 0)))
    (loop for item in items for i from 0 do (vector-push-extend (%row-of item i) all))
    (setf (ntable-all tb) all (ntable-loading tb) nil)
    (%regroup tb)))

;;; ---- the header: lines about the folder, then the filter, out of sight above the first row until pulled down to --

(defun %enable-search (tb)
  (let* ((table (ntable-table tb)) (bar (%new "UISearchBar" "initWithFrame:" 0d0 0d0 (third (multiple-value-list (%bounds table))) 56d0))
         (header (%new "UIView")) (info (%new "UILabel")))
    (main bar "setSearchBarStyle:" :void 2)                                ; minimal
    (%set-text bar "Filter" "setPlaceholder:")
    (main bar "setAutocapitalizationType:" :void 0)
    (main bar "setAutocorrectionType:" :void 1)
    (main bar "setDelegate:" :void (ntable-source tb))
    (setf (ntable-search-bar tb) bar (ntable-header tb) header (ntable-info-label tb) info)
    (with-objects ((f (%style-font "UIFontTextStyleFootnote")) (c (%ui-color "secondaryLabelColor")))
      (main info "setFont:" :void f) (main info "setTextColor:" :void c))
    (main info "setNumberOfLines:" :void 0)
    ;; a tap on it is an INFO event (an app shows more about it: a folder's usage, say)
    (main info "setUserInteractionEnabled:" :void 1)
    (with-objects ((tap (%new "UITapGestureRecognizer" "initWithTarget:action:" (ntable-source tb) (kiln-c:objc-sel "infoTapped:"))))
      (main info "addGestureRecognizer:" :void tap))
    (main header "addSubview:" :void info)
    (main header "addSubview:" :void bar)
    (%layout-header tb)
    (main table "setTableHeaderView:" :void header)
    (main table "setKeyboardDismissMode:" :void 1)))                       ; on drag

(defun %set-options (tb items)
  "A button to the left of the filter that opens a menu: how the rows are sorted and what is shown.  Left, not right:
   the right edge is where a finger drags the scroll bar."
  (let ((b (or (ntable-options-button tb)
               (setf (ntable-options-button tb)
                     (with-objects ((config (main (%cls "UIButtonConfiguration") "plainButtonConfiguration" :retained))
                                    (image (%symbol-image "slider.horizontal.3")))
                       (main config "setImage:" :void image)
                       (let ((b (main (%cls "UIButton") "buttonWithConfiguration:primaryAction:" :retained config 0)))
                         (main b "setShowsMenuAsPrimaryAction:" :void 1)
                         (%set-text b "Sort and View" "setAccessibilityLabel:")
                         (when (ntable-header tb) (main (ntable-header tb) "addSubview:" :void b))
                         b))))))
    (with-objects ((menu (%menu-from (ntable-handle tb) items :options))) (main b "setMenu:" :void menu))
    (%layout-header tb)))

;; the info line's parts (the text split at its runs of four spaces), each drawn ready, its [[symbol]]s as SF Symbols
;; in the text's colour and size: wrapped a whole part at a time, so a part never breaks across lines
(defun %set-info (tb text)
  (mapc #'kiln-c:objc-release (ntable-info-parts tb))
  (setf (ntable-info-parts tb)
        (if (zerop (length text))
            '()
            (with-objects ((font (%style-font "UIFontTextStyleFootnote")) (secondary (%ui-color "secondaryLabelColor")))
              (loop for part in (remove "" (%split-runs text "    ") :test #'string=)
                    collect (let ((out (%new "NSMutableAttributedString")) (rest part))
                              (flet ((add (s) (with-objects ((a (%attributed s `(("NSFontAttributeName" ,font)))))
                                                (main out "appendAttributedString:" :void a))))
                                (loop for open = (search "[[" rest)
                                      for close = (and open (search "]]" rest :start2 (+ open 2)))
                                      while close
                                      do (add (subseq rest 0 open))
                                         (with-objects ((config (main (%cls "UIImageSymbolConfiguration") "configurationWithFont:scale:"
                                                                      :retained font 1)))
                                           (with-objects ((image (%symbol-image (subseq rest (+ open 2) close) config)))
                                             (unless (zerop image)
                                               (with-objects ((tinted (main image "imageWithTintColor:renderingMode:" :retained secondary 1)))
                                                 (with-objects ((att (main (%cls "NSTextAttachment") "textAttachmentWithImage:" :retained tinted)))
                                                   (with-objects ((a (main (%cls "NSAttributedString") "attributedStringWithAttachment:"
                                                                           :retained att)))
                                                     (main out "appendAttributedString:" :void a)))))))
                                         (setf rest (subseq rest (+ close 2))))
                                (add rest))
                              (main out "addAttribute:value:range:" :void (kiln-c:c-variable "NSForegroundColorAttributeName")
                                    secondary 0 (main out "length" :u64))
                              out)))))
  (%layout-header tb)
  (%show-empty tb))

(defun %split-runs (text sep)
  (loop with start = 0 for at = (search sep text :start2 start)
        collect (subseq text start at) while at do (setf start (+ at (length sep)))))

(defun %info-text (tb width)
  "The parts on lines WIDTH wide (retained, or 0): the next part goes on the line if it fits, else starts the next."
  (let ((parts (ntable-info-parts tb)))
    (if (null parts)
        0
        (with-objects ((font (%style-font "UIFontTextStyleFootnote")))
          (with-objects ((gap (%attributed "    " `(("NSFontAttributeName" ,font))))
                         (newline (%attributed (string #\Newline) `(("NSFontAttributeName" ,font)))))
            (let ((gap-width (main gap "size" :doubles)) (out (%new "NSMutableAttributedString")) (line 0d0) (first t))
              (dolist (part parts)
                (let ((w (fceiling (main part "size" :doubles))))
                  (cond (first (setf first nil))
                        ((<= (+ line gap-width w) width) (main out "appendAttributedString:" :void gap) (incf line gap-width))
                        (t (main out "appendAttributedString:" :void newline) (setf line 0d0)))
                  (main out "appendAttributedString:" :void part)
                  (incf line w)))
              out))))))

(defun %layout-header (tb)
  (let ((bar (ntable-search-bar tb)))
    (when bar
      (let* ((table (ntable-table tb)) (header (ntable-header tb)) (info (ntable-info-label tb))
             (w (max (third (multiple-value-list (%bounds table))) 1d0))
             (inset (second (multiple-value-list (main table "layoutMargins" :doubles)))))
        (setf (ntable-header-width tb) w)
        (with-objects ((text (%info-text tb (- w (* 2 inset)))))
          (main info "setAttributedText:" :void text))
        (let* ((has-info (plusp (main info "attributedText" :pointer)))
               (info-h (if has-info
                           (+ 14 (second (multiple-value-list (main info "sizeThatFits:" :doubles (- w (* 2 inset)) 1d9))))
                           0d0))
               (room (if (ntable-options-button tb) (+ inset 28) 0d0)))
          (%frame info inset 10 (- w (* 2 inset)) (max 0 (- info-h 14)))
          ;; the options button at the left, its glyph on the margin; the filter takes the rest
          (when (ntable-options-button tb) (%frame (ntable-options-button tb) (- inset 12) (+ info-h 6) 44 44))
          (%frame bar room info-h (- w room) 56)
          (%frame header 0 0 w (+ info-h 56))
          (when (= (main table "tableHeaderView" :pointer) header)
            (main table "setTableHeaderView:" :void header)                  ; its new height taken
            (%fit-tuck-room tb))
          ;; tucked, and still where the tuck left it: tucked again, past the header as it is now
          (let ((at (ntable-tucked-at tb)))
            (when (and at (< (abs (- (%offset-y table) at)) 1))
              (let ((y (+ (- (%inset-top table)) (+ info-h 56))))
                (%set-offset-y table y)
                (setf (ntable-tucked-at tb) y)))))))))

(defun %offset-y (v) (second (multiple-value-list (main v "contentOffset" :doubles))))
(defun %set-offset-y (v y)
  (main v "setContentOffset:" :void (first (multiple-value-list (main v "contentOffset" :doubles))) (float y 1d0)))
(defun %inset-top (v) (first (multiple-value-list (main v "adjustedContentInset" :doubles))))
(defun %inset-bottom (v) (third (multiple-value-list (main v "adjustedContentInset" :doubles))))
(defun %content-height (v) (second (multiple-value-list (main v "contentSize" :doubles))))
(defun %height (v) (fourth (multiple-value-list (%bounds v))))
(defun %width (v) (third (multiple-value-list (%bounds v))))

(defun %tuck-search (tb)
  "The filter out of sight above the first row, once -- when the rows first fill the screen and nobody has scrolled."
  (let ((table (ntable-table tb)))
    (when (and (ntable-search-bar tb) (= (main table "tableHeaderView" :pointer) (ntable-header tb)))
      (%fit-tuck-room tb)
      (when (and (not (ntable-search-tucked tb)) (zerop (length (ntable-filter tb))) (plusp (length (ntable-all tb))))
        (let ((top (- (%inset-top table))))
          (when (< (abs (- (%offset-y table) top)) 1)
            (setf (ntable-search-tucked tb) t)
            (let ((y (+ top (%height (ntable-header tb))))) (%set-offset-y table y) (setf (ntable-tucked-at tb) y))))))))

;; ROOM TO TUCK: a list shorter than the screen cannot scroll its header away, so below its rows there is just enough
;; room for that (as Mail and Files have it); COVER is what the browser's shelf covers of its bottom.
(defun %apply-bottom (tb)
  (let ((table (ntable-table tb)))
    (multiple-value-bind (it il ib ir) (main table "contentInset" :doubles)
      (declare (ignore ib))
      (main table "setContentInset:" :void it il (+ (ntable-cover tb) (ntable-tuck-room tb)) ir))
    (multiple-value-bind (st sl sb sr) (main table "verticalScrollIndicatorInsets" :doubles)
      (declare (ignore sb))
      (main table "setVerticalScrollIndicatorInsets:" :void st sl (float (ntable-cover tb) 1d0) sr))))

(defun %set-cover (tb cover) (setf (ntable-cover tb) cover) (%apply-bottom tb))

(defun %fit-tuck-room (tb)
  (let* ((table (ntable-table tb))
         (safe-top (first (multiple-value-list (main table "safeAreaInsets" :doubles))))
         (visible (- (%height table) safe-top (ntable-cover tb)))
         (room (max 0d0 (- (+ visible (%height (ntable-header tb))) (%content-height table)))))
    (when (> (abs (- room (ntable-tuck-room tb))) 1)
      (setf (ntable-tuck-room tb) room)
      (%apply-bottom tb))))

;;; ---- the footer: a spinner and the count while more rows come, or the README ------------------------------------

(defun %show-footer (tb)
  (let ((table (ntable-table tb)))
    (if (not (and (ntable-loading tb) (plusp (length (ntable-all tb)))
                  (> (- (%now) (ntable-loading-since tb)) 0.4d0)))
        (progn
          (when (and (ntable-readme tb) (> (abs (- (ntable-readme-width tb) (%width table))) 1)) (%layout-readme tb))
          (let ((want (or (ntable-readme tb) 0)))
            (unless (= (main table "tableFooterView" :pointer) want) (main table "setTableFooterView:" :void want))))
        (let ((spinner (%new "UIActivityIndicatorView" "initWithActivityIndicatorStyle:" 100))   ; medium
              (count (%label (format nil "~:d so far" (length (ntable-all tb))) :style "UIFontTextStyleFootnote"
                                                                                 :color "secondaryLabelColor")))
          (main spinner "startAnimating" :void)
          (with-objects ((array (%nsarray (list spinner count))))
            (let ((row (%new "UIStackView" "initWithArrangedSubviews:" array))
                  (footer (%new "UIView" "initWithFrame:" 0d0 0d0 (%width table) 56d0)))
              (main row "setSpacing:" :void 8d0)
              (%tamic row)
              (main footer "addSubview:" :void row)
              (%activate (list (%eq (%anchor row "centerXAnchor") (%anchor footer "centerXAnchor"))
                               (%eq (%anchor row "centerYAnchor") (%anchor footer "centerYAnchor"))))
              (main table "setTableFooterView:" :void footer)
              (kiln-c:objc-release row) (kiln-c:objc-release footer)))
          (kiln-c:objc-release spinner) (kiln-c:objc-release count)))))

(defun %set-readme (tb title text markdown)
  "A README under the rows (what a folder says of itself, as GitHub shows it): TEXT, drawn as Markdown when MARKDOWN."
  (when (ntable-readme tb) (kiln-c:objc-release (ntable-readme tb)))
  (if (zerop (length text))
      (setf (ntable-readme tb) nil (ntable-readme-text tb) nil)
      (let ((view (%new "UIView")) (rule (%new "UIView"))
            (heading (%label title :style "UIFontTextStyleFootnote" :color "secondaryLabelColor"))
            (body (%new "UITextView")))
        (with-objects ((sep (%ui-color "separatorColor")) (clear (%ui-color "clearColor")))
          (main rule "setBackgroundColor:" :void sep)
          (main body "setBackgroundColor:" :void clear))
        (main body "setEditable:" :void 0)
        (main body "setScrollEnabled:" :void 0)
        (main body "setTextContainerInset:" :void 0d0 0d0 0d0 0d0)
        (main (main body "textContainer" :pointer) "setLineFragmentPadding:" :void 0d0)
        (if markdown
            (with-objects ((font (%style-font "UIFontTextStyleBody")))
              (with-objects ((md (%markdown text font))) (main body "setAttributedText:" :void md)))
            (with-objects ((font (main (%cls "UIFont") "monospacedSystemFontOfSize:weight:" :retained 12d0 0d0))
                           (label (%ui-color "labelColor")))
              (%set-text body text)
              (main body "setFont:" :void font)
              (main body "setTextColor:" :void label)))
        (dolist (v (list rule heading body)) (main view "addSubview:" :void v))
        (mapc #'kiln-c:objc-release (list rule heading body))
        (setf (ntable-readme tb) view (ntable-readme-text tb) body)
        (%layout-readme tb)))
  (%show-footer tb))

(defun %layout-readme (tb)
  (let ((view (ntable-readme tb)) (body (ntable-readme-text tb)) (table (ntable-table tb)))
    (when (and view body)
      (let* ((w (max (%width table) 1d0))
             (inset (+ 8 (second (multiple-value-list (main table "layoutMargins" :doubles)))))   ; a page's margins
             (subs (%items view "subviews"))
             (h (second (multiple-value-list (main body "sizeThatFits:" :doubles (- w (* 2 inset)) 1d9))))
             (scale (main (main (%cls "UIScreen") "mainScreen" :pointer) "scale" :double)))
        (setf (ntable-readme-width tb) w)
        (%frame (first subs) inset 12 (- w (* 2 inset)) (/ 1 scale))
        (%frame (second subs) inset 24 (- w (* 2 inset)) 18)
        (%frame body inset 50 (- w (* 2 inset)) h)
        (%frame view 0 0 w (+ 50 h 40))
        (when (= (main table "tableFooterView" :pointer) view) (main table "setTableFooterView:" :void view))))))

(defun %unavailable (kind &key title message image)
  "A UIContentUnavailableConfiguration (retained): KIND \"emptyConfiguration\", \"loadingConfiguration\", ..."
  (let ((c (main (%cls "UIContentUnavailableConfiguration") kind :retained)))
    (when title (%set-text c title))
    (when message (%set-text c message "setSecondaryText:"))
    (when image (with-objects ((i (%symbol-image image))) (main c "setImage:" :void i)))
    c))

(defun %show-empty (tb)
  (%show-footer tb)
  (let ((table (ntable-table tb)))
    ;; the filter only once there is something to filter: not over a placeholder, or an empty folder
    (when (ntable-search-bar tb)
      (when (> (abs (- (ntable-header-width tb) (%width table))) 1) (%layout-header tb))
      (let ((want (if (and (zerop (length (ntable-all tb))) (null (ntable-info-parts tb))) 0 (ntable-header tb))))
        (unless (= (main table "tableHeaderView" :pointer) want) (main table "setTableHeaderView:" :void want))))
    (let ((none (every (lambda (g) (zerop (length (cdr g)))) (ntable-groups tb)))
          (shown (main table "backgroundView" :pointer)))
      (cond ((and none (plusp (length (ntable-filter tb))) (plusp (length (ntable-all tb))))
             (with-objects ((c (%unavailable "searchConfiguration"
                                             :message (format nil "No names here have “~a” in them." (ntable-filter tb)))))
               (with-objects ((v (%new "UIContentUnavailableView" "initWithConfiguration:" c)))
                 (main table "setBackgroundView:" :void v))))
            ((and none (plusp (ntable-placeholder tb)))
             (if (and (plusp shown) (main shown "isKindOfClass:" :bool (%cls "UIContentUnavailableView")))
                 (main shown "setConfiguration:" :void (ntable-placeholder tb))   ; a new step, in place: no flash
                 (with-objects ((v (%new "UIContentUnavailableView" "initWithConfiguration:" (ntable-placeholder tb))))
                   (main table "setBackgroundView:" :void v))))
            ((and none (ntable-loading tb))
             (with-objects ((spinner (%new "UIActivityIndicatorView" "initWithActivityIndicatorStyle:" 101)))   ; large
               (main spinner "startAnimating" :void)
               (main table "setBackgroundView:" :void spinner)))
            ((and none (plusp (ntable-empty tb)))
             (with-objects ((v (%new "UIContentUnavailableView" "initWithConfiguration:" (ntable-empty tb))))
               (main table "setBackgroundView:" :void v)))
            (t (main table "setBackgroundView:" :void 0))))))

;;; ---- the scrubber: a scroll bar to drag, for what is too long to scroll through ----------------------------------
;;; A thumb (it widens under the finger), and beside it, while dragged, where that is -- an offset in a file, a name
;;; in a folder.  ON-SCRUB gets the place as a fraction of the whole, and whether the finger has lifted.

(defstruct scrub view thumb bubble (frac 0d0) dragging on-scrub (thumb-height 44d0))

(defun %scrubber-class ()
  (kiln-c:objc-define-class
   "ModusScrubber" "UIView"
   (list (list "layoutSubviews" "v@:" (lambda (xs ds) (declare (ignore ds)) (%scrub-layout (first xs)) 0))
         ;; only the thumb's own strip takes touches; the bubble draws outside it
         (list "pointInside:withEvent:" "B@:{CGPoint=dd}@"
               (lambda (xs ds)
                 (multiple-value-bind (bx by bw bh) (%bounds (first xs))
                   (declare (ignore bx by))
                   (and (<= 0 (first ds) bw) (<= 0 (second ds) bh)))))
         (list "dragged:" "v@:@" (lambda (xs ds) (declare (ignore ds)) (%scrub-dragged (first xs) (third xs)) 0)))))

(defun %make-scrubber (on-scrub)
  (%scrubber-class)
  (let* ((v (%new "ModusScrubber" "initWithFrame:" 0d0 0d0 0d0 0d0)) (thumb (%new "UIView")) (bubble (%new "UILabel"))
         (s (make-scrub :view v :thumb thumb :bubble bubble :on-scrub on-scrub)))
    (setf (gethash v *objects*) s)
    (with-objects ((c (%ui-color "secondaryLabelColor"))) (main thumb "setBackgroundColor:" :void c))
    (main (main thumb "layer" :pointer) "setCornerCurve:" :void (kiln-c:c-variable "kCACornerCurveContinuous"))
    (main v "addSubview:" :void thumb)
    (with-objects ((font (main (%cls "UIFont") "monospacedDigitSystemFontOfSize:weight:" :retained 13d0 0.23d0))
                   (bg (%ui-color "secondarySystemBackgroundColor")))
      (main bubble "setFont:" :void font)
      (main bubble "setBackgroundColor:" :void bg))
    (main bubble "setTextAlignment:" :void 1)
    (main bubble "setLineBreakMode:" :void 5)
    (let ((layer (main bubble "layer" :pointer)))
      (main layer "setCornerRadius:" :void 10d0)
      (main layer "setCornerCurve:" :void (kiln-c:c-variable "kCACornerCurveContinuous")))
    (main bubble "setClipsToBounds:" :void 1)
    (main bubble "setAlpha:" :void 0d0)
    (main v "addSubview:" :void bubble)
    (with-objects ((press (%new "UILongPressGestureRecognizer" "initWithTarget:action:" v (kiln-c:objc-sel "dragged:"))))
      (main press "setMinimumPressDuration:" :void 0d0)
      (main v "addGestureRecognizer:" :void press))
    s))

(defun %scrub-place (s f)
  (setf (scrub-frac s) (max 0d0 (min 1d0 (float f 1d0))))
  (main (scrub-view s) "setNeedsLayout" :void))

(defun %scrub-label (s text) (%set-text (scrub-bubble s) text))

(defun %scrub-layout (self)
  (kiln-c:objc-send-super self (%scrubber-class) "layoutSubviews" :void)
  (let ((s (%obj self)))
    (when s
      (multiple-value-bind (bx by bw bh) (%bounds self)
        (declare (ignore bx by))
        (let* ((w (if (scrub-dragging s) 9d0 5d0)) (th (scrub-thumb-height s))
               (y (+ 4 (* (- bh th 8) (scrub-frac s)))))
          (%frame (scrub-thumb s) (- bw w 4) y w th)
          (main (main (scrub-thumb s) "layer" :pointer) "setCornerRadius:" :void (/ w 2))
          (let* ((size (main (scrub-bubble s) "intrinsicContentSize" :doubles))
                 (bubble-w (min (+ size 24) 240)) (bubble-h 30))
            (%frame (scrub-bubble s) (- (- bubble-w) 6) (max 0 (min (- bh bubble-h) (- (+ y (/ th 2)) (/ bubble-h 2))))
                    bubble-w bubble-h)))))))

(defun %scrub-dragged (self g)
  (let ((s (%obj self)))
    (when s
      (let* ((y (second (multiple-value-list (main g "locationInView:" :doubles self))))
             (bh (%height self)) (th (scrub-thumb-height s))
             (f (/ (- y (/ th 2) 4) (max 1 (- bh th 8)))))
        (case (main g "state" :s64)
          (1 (setf (scrub-dragging s) t)                                   ; began
           (%scrub-place s f)
           (funcall (scrub-on-scrub s) (scrub-frac s) nil)
           (%animate 0.15 (lambda () (main (scrub-bubble s) "setAlpha:" :void 1d0) (main self "layoutIfNeeded" :void))))
          (2 (%scrub-place s f)                                            ; changed
           (funcall (scrub-on-scrub s) (scrub-frac s) nil)
           (main self "layoutIfNeeded" :void))
          ((3 4) (funcall (scrub-on-scrub s) (scrub-frac s) t)              ; ended, cancelled
           (setf (scrub-dragging s) nil)
           (%animate 0.25 (lambda () (main (scrub-bubble s) "setAlpha:" :void 0d0) (main self "layoutIfNeeded" :void)))))))))

;; a table's scrubber, for a list many screens long

(defun %long-p (tb) (let ((table (ntable-table tb))) (> (%content-height table) (* 5 (%height table)))))

(defun %update-indicator (tb)
  (main (ntable-table tb) "setShowsVerticalScrollIndicator:" :void (if (and (ntable-scrubbable tb) (not (%long-p tb))) 1 0)))

(defun %set-scrubbable (tb on)
  (setf (ntable-scrubbable tb) on)
  (unless on (%hide-scrubber tb t))
  (%update-indicator tb))

(defun %scroll-range (table) (max 1d0 (- (+ (%content-height table) (%inset-top table) (%inset-bottom table)) (%height table))))

(defun %table-scrubber (tb)
  (or (car (ntable-scrubber tb))
      (let* ((table (ntable-table tb)) (s (%make-scrubber (lambda (frac done) (%table-scrubbed tb frac done))))
             (v (scrub-view s)) (g (main table "frameLayoutGuide" :pointer)))
        (main v "setAlpha:" :void 0d0)
        (main v "setUserInteractionEnabled:" :void 0)
        (%tamic v)
        (main table "addSubview:" :void v)
        ;; pinned to the table's frame, not its content: it holds still while the rows scroll under it
        (let ((top (%eq (%anchor v "topAnchor") (%anchor g "topAnchor")))
              (bottom (%eq (%anchor v "bottomAnchor") (%anchor g "bottomAnchor"))))
          (%activate (list (kiln-c:objc-retain top) (kiln-c:objc-retain bottom)
                           (%eq (%anchor v "trailingAnchor") (%anchor g "trailingAnchor"))
                           (%eq-const (%anchor v "widthAnchor") 30d0)))
          (setf (ntable-scrubber tb) (list s top bottom))
          s))))

(defun %table-scrolled (tb)
  (%update-indicator tb)
  (if (not (and (ntable-scrubbable tb) (%long-p tb)))
      (%hide-scrubber tb t)
      (let* ((table (ntable-table tb)) (s (%table-scrubber tb)) (v (scrub-view s)))
        (destructuring-bind (top bottom) (cdr (ntable-scrubber tb))
          (main top "setConstant:" :void (%inset-top table))
          (main bottom "setConstant:" :void (- (%inset-bottom table))))
        (main table "bringSubviewToFront:" :void v)
        (unless (scrub-dragging s)
          (%scrub-place s (/ (+ (%offset-y table) (%inset-top table)) (%scroll-range table))))
        (when (< (main v "alpha" :double) 1)
          (main v "setUserInteractionEnabled:" :void 1)
          (%animate 0.15 (lambda () (main v "setAlpha:" :void 1d0))))
        (%hide-scrubber tb nil))))

(defun %hide-scrubber (tb now)
  "Out of sight: now, or once the list has been still a moment (and the thumb is not held)."
  (when (ntable-fade tb) (setf (svref (ntable-fade tb) 0) nil (ntable-fade tb) nil))
  (let ((s (car (ntable-scrubber tb))))
    (when s
      (let ((v (scrub-view s)))
        (if now
            (progn (main v "setAlpha:" :void 0d0) (main v "setUserInteractionEnabled:" :void 0))
            (setf (ntable-fade tb)
                  (%after 2.5 (lambda ()
                                (unless (scrub-dragging s)
                                  (%animate 0.3 (lambda () (main v "setAlpha:" :void 0d0)))
                                  (main v "setUserInteractionEnabled:" :void 0))))))))))

(defun %table-scrubbed (tb frac done)
  (let ((table (ntable-table tb)))
    (%set-offset-y table (- (* frac (%scroll-range table)) (%inset-top table)))
    ;; the bubble: the name at the top of the list
    (let* ((y (+ (%offset-y table) (%inset-top table) 1))
           (ip (main table "indexPathForRowAtPoint:" :retained 1d0 (float (max y 0) 1d0))))
      (unless (zerop ip)
        (multiple-value-bind (s r) (%ip ip)
          (kiln-c:objc-release ip)
          (let ((row (%row-at tb s r))) (when row (%scrub-label (car (ntable-scrubber tb)) (nrow-title row)))))))
    (when done (%hide-scrubber tb nil))))

;;; The row tapped last, which a browser shows MARKED while what it opened is beside it (a column, a preview).
(defun %mark (tb on)
  (let ((table (ntable-table tb)) (last (ntable-last-selected tb)))
    (if (and on last (< (car last) (main table "numberOfSections" :s64))
             (< (cdr last) (main table "numberOfRowsInSection:" :s64 (car last))))
        (with-objects ((ip (main (%cls "NSIndexPath") "indexPathForRow:inSection:" :retained (cdr last) (car last)))
                       (selected (main table "indexPathForSelectedRow" :retained)))
          (unless (and (plusp selected) (main selected "isEqual:" :bool ip))
            (main table "selectRowAtIndexPath:animated:scrollPosition:" :void ip 0 0)))
        (with-objects ((selected (main table "indexPathForSelectedRow" :retained)))
          (unless (zerop selected) (main table "deselectRowAtIndexPath:animated:" :void selected 1))))))

;;; ---- the calls ---------------------------------------------------------------------------------------------------------

(defun %make-table (plain x y w h)
  "A table and its source, registered under a new handle, not yet in any view: its NTABLE."
  (%source-class-table) (%cell-class)
  (let* ((table (%new "UITableView" "initWithFrame:style:" (float x 1d0) (float y 1d0) (float w 1d0) (float h 1d0)
                      (if plain 0 2)))                                     ; plain, inset grouped
         (source (%new "ModusTableSource"))
         (th (%mint))
         (tb (make-ntable :handle th :table table :source source)))
    (with-objects ((id (%string "native")))
      (main table "registerClass:forCellReuseIdentifier:" :void (%cls "ModusCell") id))
    (setf (gethash source *objects*) tb (gethash th *native-tables*) tb)
    (main table "setDataSource:" :void source)
    (main table "setDelegate:" :void source)
    tb))

(defun %forget-table (th)
  (let ((tb (gethash th *native-tables*)))
    (when tb
      (remhash th *native-tables*)
      (remhash (ntable-source tb) *objects*)
      (dolist (c (ntable-cells tb)) (remhash c *cell-state*))
      (main (ntable-table tb) "setDataSource:" :void 0)
      (main (ntable-table tb) "setDelegate:" :void 0)
      (loop for g across (ntable-groups tb) do (kiln-c:objc-release (car g)))
      (when (car (ntable-scrubber tb)) (remhash (scrub-view (car (ntable-scrubber tb))) *objects*))
      (kiln-c:objc-release (ntable-source tb))
      (kiln-c:objc-release (ntable-table tb)))))

(defui "app_table" (h plain)
  (let ((vc (gethash h *screens*)))
    (if (not vc)
        0
        (let* ((view (main vc "view" :pointer)) (tb (multiple-value-call #'%make-table (/= plain 0) (%bounds view)))
               (table (ntable-table tb)))
          (%tamic table)
          (main view "addSubview:" :void table)
          (%pin-edges table view)
          (ntable-handle tb)))))

(defui "app_table_set" (h p n)
  (let ((tb (%table-of h)))
    (if tb (progn (%set-rows tb (let ((items (%term p n))) (if (listp items) items '()))) 1) 0)))

(defui "app_table_append" (h p n)
  (let ((tb (%table-of h)))
    (if (not tb)
        0
        (let ((base (length (ntable-all tb))))
          (loop for item in (let ((items (%term p n))) (if (listp items) items '())) for i from base
                do (vector-push-extend (%row-of item i) (ntable-all tb)))
          (%regroup tb)
          1))))

(defui "app_table_actions" (h p n)
  (let ((tb (%table-of h)))
    (if tb (progn (setf (ntable-actions tb) (let ((a (%term p n))) (if (listp a) a '()))) 1) 0)))

(defui "app_table_refresh" (h)
  (let ((tb (%table-of h)))
    (if (not tb)
        0
        (with-objects ((control (%new "UIRefreshControl")))
          (main control "addTarget:action:forControlEvents:" :void (ntable-source tb) (kiln-c:objc-sel "refreshed:")
                (ash 1 12))                                                  ; value changed
          (main (ntable-table tb) "setRefreshControl:" :void control)
          1))))

(defui "app_table_refresh_end" (h)
  (let ((tb (%table-of h)))
    (when tb
      (let ((c (main (ntable-table tb) "refreshControl" :pointer))) (unless (zerop c) (main c "endRefreshing" :void))))
    1))

(defui "app_table_empty" (h p n)
  (let ((tb (%table-of h)) (term (%term p n)))
    (if (not tb)
        0
        (progn
          (kiln-c:objc-release (ntable-empty tb))
          (setf (ntable-empty tb) (%unavailable "emptyConfiguration" :title (%str (%pget term "TITLE"))
                                                :message (%str (%pget term "MESSAGE")) :image (%str (%pget term "IMAGE"))))
          (%show-empty tb)
          1))))

(defui "app_table_loading" (h on)
  (let ((tb (%table-of h)))
    (if (not tb)
        0
        (progn
          (setf (ntable-loading tb) (/= on 0))
          (cond ((zerop on) (%show-empty tb))
                (t (setf (ntable-loading-since tb) (%now))
                   (%after 0.45 (lambda () (when (ntable-loading tb) (%show-footer tb))))
                   ;; not "empty" while it loads -- but what a placeholder says (still connecting) stays up
                   (when (zerop (ntable-placeholder tb)) (main (ntable-table tb) "setBackgroundView:" :void 0))
                   (%after 0.15 (lambda () (when (ntable-loading tb) (%show-empty tb))))))
          1))))

(defui "app_table_placeholder" (h p n)
  (let ((tb (%table-of h)) (term (%term p n)))
    (if (not tb)
        0
        (progn
          (kiln-c:objc-release (ntable-placeholder tb))
          (setf (ntable-placeholder tb)
                (if (or (null term) (not (listp term)))
                    0
                    (let ((c (%unavailable (if (%flag (%pget term "LOADING")) "loadingConfiguration" "emptyConfiguration")
                                           :title (%str (%pget term "TITLE")) :message (%str (%pget term "MESSAGE"))
                                           :image (%str (%pget term "IMAGE")))))
                      (when (%str (%pget term "BUTTON"))
                        (with-objects ((b (main (%cls "UIButtonConfiguration") "filledButtonConfiguration" :retained))
                                       (action (%action "" :placeholder h nil)))
                          (%set-text b (%pget term "BUTTON") "setTitle:")
                          (main c "setButton:" :void b)
                          (main (main c "buttonProperties" :pointer) "setPrimaryAction:" :void action)))
                      c)))
          (%show-empty tb)
          1))))

(defui "app_table_scroll_end" (h animated)
  (let ((tb (%table-of h)))
    (if (not tb)
        0
        (progn (main (ntable-table tb) "layoutIfNeeded" :void)
               (%scroll-to-end (ntable-table tb) (/= animated 0))
               1))))

(defui "app_table_options" (h p n)
  (let ((tb (%table-of h))) (when tb (%set-options tb (%term p n))) 1))

(defui "app_table_info" (h p n)
  (let ((tb (%table-of h))) (when tb (%set-info tb (%text p n))) 1))

(defui "app_table_menu" (h p n)
  (let ((tb (%table-of h)))
    (if (not tb)
        0
        (progn
          (setf (ntable-space-menu tb)
                (remove-if-not (lambda (m) (%int (%pget m "ID"))) (let ((items (%term p n))) (if (listp items) items '()))))
          (unless (ntable-space-interaction tb)
            (let ((i (%new "UIContextMenuInteraction" "initWithDelegate:" (ntable-source tb))))
              (main (ntable-table tb) "addInteraction:" :void i)
              (setf (ntable-space-interaction tb) i)))
          1))))

(defui "app_table_order" (h p n)
  (let ((tb (%table-of h)) (term (%term p n)))
    (if (not tb)
        0
        (progn
          (setf (ntable-order-key tb) (%str (%pget term "KEY"))
                (ntable-descending tb) (%flag (%pget term "DESCENDING"))
                (ntable-groups-first tb) (%flag (%pget term "GROUPS-FIRST")))
          (%regroup tb)
          1))))

(defui "app_table_readme" (h p n)
  (let ((tb (%table-of h)) (items (%term p n)))
    (if (not (and tb (listp items) (>= (length items) 2)))
        0
        (progn (%set-readme tb (or (%str (first items)) "") (or (%str (second items)) "")
                            (and (third items) (%flag (third items))))
               1))))

) ; #+kiln-c
