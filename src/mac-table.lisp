;;;; mac-table.lisp -- the app-grade tables on a Mac (ios-native.lisp's app_table_* calls), made from Lisp in place of
;;;; NativeMac.swift's MacTable: an NSTableView in its inset style (or plain); sections are group rows; a row an icon,
;;;; a title, a subtitle, a detail, a dot, a button or a chevron; a click is a SELECT; swipe actions are the
;;;; trackpad's row actions and a right click's menu; Command-R or Refresh in that menu is a REFRESH; an empty state,
;;;; a placeholder, a spinner while it loads; a filter above the rows, with a few lines about the folder and an options
;;;; menu beside it; a README under the rows.
;;;;
;;;; THE TABLE IS ANSWERED FROM TABLES PUT IN AHEAD.  Its rows' views are made when the rows come (a row's view kept
;;;; while the row is, so a filter or a new order makes none again) and its source (mac-nav.lisp's recorder) answers
;;;; the table's questions from C memory: how many, the view of each, which are group rows, which can be chosen,
;;;; each row's actions.  The heights are the views' own (automatic row heights, a height constraint on each), not a
;;;; question asked of Lisp.  A row's right-click menu is made with its view; off the rows, the table's own menu.
;;;; What NativeMac.swift's table did on Return (choose the row) is not here: it needs keyDown: answered.  Load after
;;;; mac-nav.lisp.

(in-package #:kiln-mac-native)

#+kiln-c
(progn

(defstruct (mrow (:conc-name row-)) title subtitle detail image tint chevron section index sort group keys bar button
  italic strong trim actions dot menu)

(defstruct (mtable (:conc-name tb-)) handle plain box scroll table overlay overlay-stack refresh-spinner source
  (groups '())                                ; ((title . rows) ...), as shown
  (shown #())                                 ; #((:header title) | (:row mrow) | (:footer)) -- what each table row is
  (all (make-array 0 :adjustable t :fill-pointer 0))   ; every row, in the order they came
  (actions '())                               ; the swipe actions: (title destructive tint) each
  empty placeholder loading (loading-since 0d0) refreshable
  (space-menu '()) order-key descending (groups-first t)
  (filter "") search info-label (info-parts '()) options-button (info-height 0d0)
  readme (readme-width 0d0) last-selected marked
  (mem '()) (transient '())                   ; the answers' C memory; views made for one load (headers, footer)
  (cache (make-hash-table))                   ; a row's index: its view (retained), made once
  action-block (action-objects (make-hash-table)) (action-arrays '()))   ; a row action: its index; the arrays

(defun %table-box (tb) (tb-box tb))
(defun %table-refreshable-p (tb) (tb-refreshable tb))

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

(defun %key-compare (a b)
  (cond ((and (integerp a) (integerp b)) (cond ((< a b) -1) ((> a b) 1) (t 0)))
        ((and (stringp a) (stringp b)) (%natural-compare a b))
        ((and (null a) (null b)) 0)
        ((null a) -1)
        ((null b) 1)
        (t 0)))

(defun %ordered (tb rows)
  "ROWS in TB's order: by one of the rows' :KEYS, or by :SORT (as the Finder sorts names); either way round; lower
   :GROUPs first when GROUPS-FIRST.  A tie goes by :SORT, A to Z."
  (let ((key (tb-order-key tb)) (descending (tb-descending tb)) (groups-first (tb-groups-first tb)))
    (stable-sort (copy-list rows)
                 (lambda (a b)
                   (let ((ga (row-group a)) (gb (row-group b)))
                     (if (and groups-first ga gb (/= ga gb))
                         (< ga gb)
                         (let ((by-name (%natural-compare (or (row-sort a) (row-title a)) (or (row-sort b) (row-title b)))))
                           (if key
                               (let ((c (%key-compare (%pget (row-keys a) key) (%pget (row-keys b) key))))
                                 (if (/= c 0) (if descending (> c 0) (< c 0)) (< by-name 0)))
                               (if descending (> by-name 0) (< by-name 0))))))))))

(defun %row-of (item index)
  (flet ((g (k) (%pget item k)))
    (make-mrow :title (or (%str (g "TITLE")) "") :subtitle (%str (g "SUBTITLE")) :detail (%str (g "DETAIL"))
               :image (%str (g "IMAGE")) :tint (g "TINT") :chevron (%flag (g "CHEVRON")) :section (%str (g "SECTION"))
               :index index :sort (%str (g "SORT")) :group (%int (g "GROUP")) :keys (g "KEYS")
               :bar (let ((b (%int (g "BAR")))) (and b (/ (min 1000 (max 0 b)) 1000d0)))
               :button (%str (g "BUTTON")) :italic (%flag (g "ITALIC")) :strong (%str (g "STRONG"))
               :trim (%str (g "TRIM"))
               :actions (let ((a (g "ACTIONS"))) (and a (listp a) (mapcar #'%action-of a)))
               :dot (g "DOT") :menu (%menu-choices (g "MENU")))))

(defun %action-of (item)
  (list (or (%str (%pget item "TITLE")) "") (%flag (%pget item "DESTRUCTIVE")) (%pget item "TINT")))

;;; ---- views ---------------------------------------------------------------------------------------------------------

(defun %priority (v selector priority &optional (orientation 0))
  (main v selector :void (float priority 1f0) orientation))

(defun %anchor-eq (a-view a-sel b-view b-sel &optional (constant 0) (relation "constraintEqualToAnchor:constant:"))
  (with-objects ((a (main a-view a-sel :retained)) (b (main b-view b-sel :retained)))
    (with-objects ((c (main a relation :retained b (%d constant)))) (main c "setActive:" :void 1))))

(defun %cell (height)
  "A table's cell view (+1), HEIGHT points tall: its height is what the table gives its row."
  (let ((cell (%new "NSTableCellView")))
    (with-objects ((a (main cell "heightAnchor" :retained)))
      (with-objects ((c (main a "constraintEqualToConstant:" :retained (%d height))))
        (main c "setPriority:" :void 999f0)
        (main c "setActive:" :void 1)))
    cell))

(defun %image-view (symbol size &key (weight 0d0) tint)
  "An image view (+1) of the SF Symbol SYMBOL at SIZE, TINT (a colour, let go here) its colour."
  (let ((v (%new "NSImageView")))
    (with-objects ((i (%symbol-image symbol))) (unless (zerop i) (main v "setImage:" :void i)))
    (with-objects ((config (main (%cls "NSImageSymbolConfiguration") "configurationWithPointSize:weight:" :retained
                                 (%d size) (%d weight))))
      (main v "setSymbolConfiguration:" :void config))
    (when tint (main v "setContentTintColor:" :void tint) (%release tint))
    v))

(defun %header-cell (title)
  (let ((cell (%cell 28)) (l (%tlabel title :size 11 :color "secondaryLabelColor" :bold t)))
    (%tamic l)
    (main cell "addSubview:" :void l)
    (%anchor-eq l "leadingAnchor" cell "leadingAnchor" 8)
    (%anchor-eq l "trailingAnchor" cell "trailingAnchor" -8 "constraintLessThanOrEqualToAnchor:constant:")
    (%anchor-eq l "bottomAnchor" cell "bottomAnchor" -4)
    (%release l)
    cell))

(defun %italic (font)
  "FONT made italic (retained)."
  (main (main (%cls "NSFontManager") "sharedFontManager" :pointer) "convertFont:toHaveTrait:" :retained font 1))

(defun %row-menu (tb r)
  "A row's right-click menu (+1), or 0: its own choices (a MENU with (row id)), its swipe actions (ROWACTION), and
   Refresh where the table refreshes."
  (let ((choices (row-menu r)) (acts (or (row-actions r) (tb-actions tb))) (h (tb-handle tb)) (index (row-index r)))
    (if (and (null choices) (null acts) (not (tb-refreshable tb)))
        0
        (let ((menu (%menu)))
          (dolist (c choices)
            (destructuring-bind (id title image destructive) c
              (%add-item menu (%menu-item title (lambda () (%send :menu h (list index id))) :image image :destructive destructive))))
          (when (and acts choices) (%add-separator menu))
          (loop for (title destructive) in acts for i from 0
                do (let ((i i)) (%add-item menu (%menu-item title (lambda () (%send :rowaction h (list i index))) :destructive destructive))))
          (%add-refresh tb menu)
          menu))))

(defun %add-refresh (tb menu)
  (when (tb-refreshable tb)
    (when (plusp (main menu "numberOfItems" :s64)) (%add-separator menu))
    (let ((item (%menu-item "Refresh" (lambda () (%table-begin-refresh tb)) :image "arrow.clockwise")))
      (%key-equivalent item "r")
      (%add-item menu item))))

(defun %row-cell (tb r)
  "A row as the phone's cell has it (+1): its icon, its title (italic, or its start strong), its subtitle (a path at
   its end cut from the front to fit), and at its end a status dot, a button, a detail or a chevron."
  (let* ((subtitle (if (and (row-chevron r) (row-detail r) (null (row-dot r)) (null (row-button r)))
                       (format nil "~{~a~^ · ~}" (remove nil (list (row-subtitle r) (row-detail r))))
                       (row-subtitle r)))
         (cell (%cell (if subtitle 44 30)))
         (parts '()))
    (when (row-bar r)                                       ; the fill behind a row that shows its share
      (let ((fill (%new "NSView")))
        (main fill "setWantsLayer:" :void 1)
        (with-objects ((c (%gray 1d0 0.08d0))) (%cg-set (main fill "layer" :pointer) "setBackgroundColor:" c))
        (%tamic fill)
        (main cell "addSubview:" :void fill)
        (%anchor-eq fill "leadingAnchor" cell "leadingAnchor")
        (%anchor-eq fill "topAnchor" cell "topAnchor")
        (%anchor-eq fill "bottomAnchor" cell "bottomAnchor")
        (with-objects ((a (main fill "widthAnchor" :retained)) (b (main cell "widthAnchor" :retained)))
          (with-objects ((c (main a "constraintEqualToAnchor:multiplier:" :retained b (%d (max 0.001d0 (row-bar r))))))
            (main c "setActive:" :void 1)))
        (%release fill)))
    (when (and (row-image r) (%symbol-p (row-image r)))
      (let* ((tint (let ((c (%term-color (row-tint r)))) (if (zerop c) (%accent) c)))
             (v (%image-view (row-image r) 15 :tint tint)))
        (%tamic v)
        (%width-is v 22)
        (%priority v "setContentHuggingPriority:forOrientation:" 1000)
        (push v parts)))
    (let ((title (%tlabel (row-title r))))
      (when (row-italic r)
        (with-objects ((f (%font 13))) (with-objects ((i (%italic f))) (main title "setFont:" :void i))))
      (let ((strong (row-strong r)) (text (row-title r)))
        (when (and strong (<= (length strong) (length text)) (string= strong text :end2 (length strong)))
          (with-objects ((small (%font 11)) (secondary (%color-of "secondaryLabelColor")) (label (%color-of "labelColor"))
                         (font (main title "font" :retained)))
            (let ((s (with-objects ((a (%astring text "NSFontAttributeName" small "NSForegroundColorAttributeName" secondary)))
                       (main a "mutableCopy" :retained))))
              (with-objects ((d (%attrs "NSFontAttributeName" font "NSForegroundColorAttributeName" label)))
                (main s "addAttributes:range:" :void d 0 (%utf16-length strong)))
              (main title "setAttributedStringValue:" :void s)
              (%release s)))))
      (%priority title "setContentCompressionResistancePriority:forOrientation:" 250)
      (let ((column (%vstack :spacing 2 :alignment 7)))               ; width
        (%arrange column title)
        (when subtitle
          (let ((trim (row-trim r)))
            (if (and trim (> (length subtitle) (length trim))
                     (string= trim subtitle :start2 (- (length subtitle) (length trim))))
                (let ((head (%tlabel (subseq subtitle 0 (- (length subtitle) (length trim))) :size 11 :color "secondaryLabelColor"))
                      (path (%tlabel trim :size 11 :color "secondaryLabelColor" :line-break 3)))
                  (%priority head "setContentHuggingPriority:forOrientation:" 1000)
                  (%priority head "setContentCompressionResistancePriority:forOrientation:" 750)
                  (%priority path "setContentCompressionResistancePriority:forOrientation:" 249)
                  (%priority path "setContentHuggingPriority:forOrientation:" 250)
                  (let ((line (%hstack (list head path) :spacing 0)))
                    (main line "setDistribution:" :void 0)
                    (%arrange column line)))
                (let ((l (%tlabel subtitle :size 11 :color "secondaryLabelColor")))
                  (%priority l "setContentCompressionResistancePriority:forOrientation:" 250)
                  (%arrange column l)))))
        (%priority column "setHuggingPriority:forOrientation:" 249)
        (%priority column "setContentCompressionResistancePriority:forOrientation:" 250)
        (push column parts)))
    (flet ((chevron ()
             (let ((v (%image-view "chevron.forward" 11 :weight 0.3d0 :tint (%color-of "tertiaryLabelColor"))))
               (%priority v "setContentHuggingPriority:forOrientation:" 1000)
               v)))
      (cond ((row-dot r)                                    ; a status dot, before the chevron if there is one
             (let ((dot (%new "NSView")) (c (let ((c (%term-color (row-dot r)))) (if (zerop c) (%color-of "systemGreenColor") c))))
               (main dot "setWantsLayer:" :void 1)
               (main (main dot "layer" :pointer) "setCornerRadius:" :void 4d0)
               (%cg-set (main dot "layer" :pointer) "setBackgroundColor:" c)
               (%release c)
               (%tamic dot) (%width-is dot 8) (%height-is dot 8)
               (%priority dot "setContentHuggingPriority:forOrientation:" 1000)
               (push dot parts)
               (when (row-chevron r) (push (chevron) parts))))
            ((row-button r)
             (let* ((index (row-index r)) (h (tb-handle tb))
                    (b (%push-button (row-button r) (lambda () (%send :select h index)))))
               (main b "setControlSize:" :void 1)
               (%priority b "setContentHuggingPriority:forOrientation:" 1000)
               (push b parts)))
            (t
             (when (and (row-detail r) (not (row-chevron r)))
               (let ((l (%tlabel (row-detail r) :size 12 :color "secondaryLabelColor")))
                 (%priority l "setContentHuggingPriority:forOrientation:" 1000)
                 (%priority l "setContentCompressionResistancePriority:forOrientation:" 750)
                 (push l parts)))
             (when (row-chevron r) (push (chevron) parts)))))
    (let ((row (%hstack (nreverse parts) :spacing 8)))
      (main row "setAlignment:" :void 10)                              ; centre y
      (main row "setDistribution:" :void 0)                            ; fill
      (%tamic row)
      (main cell "addSubview:" :void row)
      (%anchor-eq row "leadingAnchor" cell "leadingAnchor" 6)
      (%anchor-eq row "trailingAnchor" cell "trailingAnchor" -8)
      (%anchor-eq row "centerYAnchor" cell "centerYAnchor")
      (%release row))
    (let ((menu (%row-menu tb r)))
      (unless (zerop menu) (main cell "setMenu:" :void menu) (%release menu)))
    cell))

(defun %utf16-length (text)
  (loop for ch across text sum (if (> (char-code ch) #xffff) 2 1)))

(defun %footer-loading-p (tb)
  (and (tb-loading tb) (plusp (length (tb-all tb))) (> (- (%now) (tb-loading-since tb)) 0.4d0)))

(defun %wants-footer (tb) (or (%footer-loading-p tb) (tb-readme tb)))

(defun %loading-footer (tb)
  (let ((cell (%cell 44)) (spinner (%new "NSProgressIndicator"))
        (count (%tlabel (format nil "~:d so far" (length (tb-all tb))) :size 11 :color "secondaryLabelColor")))
    (main spinner "setStyle:" :void 1)
    (main spinner "setControlSize:" :void 1)
    (main spinner "startAnimation:" :void 0)
    (let ((row (%hstack (list spinner count) :spacing 8)))
      (%tamic row)
      (main cell "addSubview:" :void row)
      (%anchor-eq row "centerXAnchor" cell "centerXAnchor")
      (%anchor-eq row "centerYAnchor" cell "centerYAnchor")
      (%release row))
    cell))

(defun %readme-body-height (tb width)
  (multiple-value-bind (x y w h)
      (main (cdr (tb-readme tb)) "boundingRectWithSize:options:context:" :doubles (%d (max 1 width)) 1d6 3 0)
    (declare (ignore x y w))
    (fceiling h)))

(defun %readme-footer (tb)
  (let* ((w (%width (tb-scroll tb))) (inset 28) (body-w (max 0 (- w (* 2 inset))))
         (body-h (%readme-body-height tb body-w))
         (cell (%cell (+ 50 body-h 40)))
         (rule (%rule)) (heading (%tlabel (car (tb-readme tb)) :size 11 :color "secondaryLabelColor"))
         (body (%new-frame "NSTextView" inset 50 body-w body-h)))
    (setf (tb-readme-width tb) w)
    (main body "setEditable:" :void 0)
    (main body "setSelectable:" :void 1)
    (main body "setDrawsBackground:" :void 0)
    (main body "setTextContainerInset:" :void 0d0 0d0)
    (main (main body "textContainer" :pointer) "setLineFragmentPadding:" :void 0d0)
    (main (main body "textStorage" :pointer) "setAttributedString:" :void (cdr (tb-readme tb)))
    ;; the cell is not flipped: its parts placed from the top by constraints
    (dolist (v (list rule heading body)) (%tamic v) (main cell "addSubview:" :void v))
    (%anchor-eq rule "topAnchor" cell "topAnchor" 12)
    (%height-is rule 1)
    (%anchor-eq heading "topAnchor" cell "topAnchor" 24)
    (%anchor-eq body "topAnchor" cell "topAnchor" 50)
    (%height-is body body-h)
    (dolist (v (list rule heading body))
      (%anchor-eq v "leadingAnchor" cell "leadingAnchor" inset)
      (%anchor-eq v "trailingAnchor" cell "trailingAnchor" (- inset)))
    (%release rule heading body)
    cell))

;;; ---- the rows, shown --------------------------------------------------------------------------------------------

(defun %regroup (tb)
  (let* ((filter (tb-filter tb))
         (all (coerce (tb-all tb) 'list))
         (visible (if (zerop (length filter)) all (remove-if-not (lambda (r) (search filter (row-title r) :test #'char-equal)) all)))
         (rows (if (some (lambda (r) (or (row-sort r) (row-group r))) visible) (%ordered tb visible) visible))
         (out '()))
    (dolist (r rows)
      (if (and out (equal (car (first out)) (row-section r)))
          (push r (cdr (first out)))
          (push (list (row-section r) r) out)))
    (setf (tb-groups tb) (mapcar (lambda (g) (cons (car g) (reverse (cdr g)))) (nreverse out)))
    (%table-reload tb)
    (%show-empty tb)))

(defun %action-array (tb acts)
  "An NSArray (retained) of NSTableViewRowActions for ACTS, their handler TB's block."
  (unless (tb-action-block tb)
    (let ((table (tb-table tb)) (h (tb-handle tb)))
      (setf (tb-action-block tb)
            (%completion (lambda (action row &rest more)
                           (declare (ignore more))
                           (let ((i (gethash action (tb-action-objects tb)))
                                 (entry (and (< -1 row (length (tb-shown tb))) (aref (tb-shown tb) row))))
                             (when (and i entry (eq (first entry) :row))
                               (%send :rowaction h (list i (row-index (second entry))))))
                           (main table "setRowActionsVisible:" :void 0))
                         :entries 8))))
  (let ((objects (loop for (title destructive tint) in acts for i from 0
                       collect (let ((a (with-objects ((s (%string title)))
                                          (main (%cls "NSTableViewRowAction") "rowActionWithStyle:title:handler:" :retained
                                                (if destructive 1 0) s (tb-action-block tb)))))
                                 (let ((c (%term-color tint))) (unless (zerop c) (main a "setBackgroundColor:" :void c) (%release c)))
                                 (setf (gethash a (tb-action-objects tb)) i)
                                 a))))
    (prog1 (%array objects) (apply #'%release objects))))

(defun %table-reload (tb)
  "What TB shows, answered: each row's view (made once), the group rows, the rows that can be chosen, each row's
   actions -- the table not asking while they change (its source off, then back and reloaded)."
  (let* ((shown (let ((s '()))
                  (dolist (g (tb-groups tb))
                    (when (car g) (push (list :header (car g)) s))
                    (dolist (r (cdr g)) (push (list :row r) s)))
                  (when (%wants-footer tb) (push (list :footer) s))
                  (coerce (nreverse s) 'vector)))
         (n (length shown))
         (old-transient (tb-transient tb)) (old-mem (tb-mem tb)) (transient '())
         (table-actions (and (tb-actions tb) (%action-array tb (tb-actions tb))))
         (arrays (if table-actions (list table-actions) '()))
         (cells (kiln-c:c-alloc (* 8 (max 1 n)))) (groups (kiln-c:c-alloc (* 8 (max 1 n))))
         (selectable (kiln-c:c-alloc (* 8 (max 1 n)))) (actions (kiln-c:c-alloc (* 8 (max 1 n)))))
    (loop for entry across shown for i from 0
          do (let ((view (case (first entry)
                           (:header (let ((v (%header-cell (second entry)))) (push v transient) v))
                           (:footer (let ((v (if (%footer-loading-p tb) (%loading-footer tb) (%readme-footer tb)))) (push v transient) v))
                           (t (let ((r (second entry)))
                                (or (gethash (row-index r) (tb-cache tb))
                                    (setf (gethash (row-index r) (tb-cache tb)) (%row-cell tb r))))))))
               (kiln-c:c-set cells (* 8 i) view)
               (kiln-c:c-set groups (* 8 i) (if (eq (first entry) :header) 1 0))
               (kiln-c:c-set selectable (* 8 i) (if (eq (first entry) :row) 1 0))
               (kiln-c:c-set actions (* 8 i)
                             (if (eq (first entry) :row)
                                 (let ((own (row-actions (second entry))))
                                   (if own (let ((a (%action-array tb own))) (push a arrays) a) (or table-actions 0)))
                                 0))))
    (let ((table (tb-table tb)) (o (tb-source tb)))
      (main table "setDataSource:" :void 0)
      (main table "setDelegate:" :void 0)
      (kiln-c:objc-recorder-answer o "numberOfRowsInTableView:" n)
      (kiln-c:objc-recorder-answer o "tableView:viewForTableColumn:row:" cells :index-arg 4 :count n)
      (kiln-c:objc-recorder-answer o "tableView:isGroupRow:" groups :index-arg 3 :count n)
      (kiln-c:objc-recorder-answer o "tableView:shouldSelectRow:" selectable :index-arg 3 :count n)
      (kiln-c:objc-recorder-answer o "tableView:rowActionsForRow:edge:" actions :index-arg 3 :count n)
      (main table "setDataSource:" :void o)
      (main table "setDelegate:" :void o)
      (main table "reloadData" :void))
    (setf (tb-shown tb) shown (tb-transient tb) transient (tb-mem tb) (list cells groups selectable actions))
    (mapc #'kiln-c:c-free old-mem)
    (apply #'%release old-transient)
    (apply #'%release (tb-action-arrays tb))
    (setf (tb-action-arrays tb) arrays)
    (when (tb-marked tb) (%table-mark tb t))))

(defun %drop-cache (tb)
  "The rows' views made again at the next load (their menus changed)."
  (let ((views '()))
    (maphash (lambda (k v) (declare (ignore k)) (push v views)) (tb-cache tb))
    (clrhash (tb-cache tb))
    ;; held until after the load that replaces them: the table may still show them
    (%after 1 (lambda () (apply #'%release views)))))

(defun %show-footer (tb)
  (let ((has (and (plusp (length (tb-shown tb))) (eq :footer (first (aref (tb-shown tb) (1- (length (tb-shown tb)))))))))
    (when (or has (%wants-footer tb)) (%table-reload tb))))

;;; ---- what it shows with no rows ----------------------------------------------------------------------------------

(defun %overlay-show (tb &key spinner image title message button)
  (let ((stack (tb-overlay-stack tb)))
    (dolist (v (%items stack "arrangedSubviews"))
      (main stack "removeArrangedSubview:" :void v)
      (main v "removeFromSuperview" :void))
    (when spinner
      (let ((s (%new "NSProgressIndicator")))
        (main s "setStyle:" :void 1)
        (main s "setControlSize:" :void (if title 1 0))
        (main s "startAnimation:" :void 0)
        (%arrange stack s)))
    (when (and image (%symbol-p image))
      (%arrange stack (%image-view image 40 :tint (%color-of "secondaryLabelColor"))))
    (when title (%arrange stack (%tlabel title :size 17 :bold t)))
    (when message (%arrange stack (%wrapping-label message :size 13 :color "secondaryLabelColor" :width 360 :align 1)))
    (when button
      (let ((h (tb-handle tb))) (%arrange stack (%push-button button (lambda () (%send :placeholder h))))))
    (%hide (tb-overlay tb) nil)))

(defun %show-empty (tb)
  (%table-layout tb)
  (let ((none (every (lambda (g) (null (cdr g))) (tb-groups tb))) (p (tb-placeholder tb)) (e (tb-empty tb)))
    (cond ((and none (plusp (length (tb-filter tb))) (plusp (length (tb-all tb))))
           (%overlay-show tb :image "magnifyingglass" :title "No Results"
                             :message (format nil "No names here have “~a” in them." (tb-filter tb))))
          ((and none p)
           (destructuring-bind (&key loading title message image button) p
             (%overlay-show tb :spinner loading :image (and (not loading) image) :title title :message message :button button)))
          ((and none (tb-loading tb)) (%overlay-show tb :spinner t))
          ((and none e)
           (destructuring-bind (&key title message image &allow-other-keys) e
             (%overlay-show tb :image image :title title :message message)))
          (t (%hide (tb-overlay tb) t)))))

;;; ---- the header: a few lines about the folder, the options button, the filter -----------------------------------

(defun %header-shown-p (tb) (and (tb-search tb) (not (and (zerop (length (tb-all tb))) (null (tb-info-parts tb))))))

(defun %info-text (tb width)
  "The info line's parts, wrapped a whole part at a time (retained), or 0."
  (if (null (tb-info-parts tb))
      0
      (let ((out (%new "NSMutableAttributedString")) (line 0d0))
        (with-objects ((font (%font 11)))
          (with-objects ((gap (%astring "    " "NSFontAttributeName" font))
                         (newline (%astring (string #\Newline) "NSFontAttributeName" font)))
            (let ((gap-w (nth-value 0 (main gap "size" :doubles))))
              (dolist (part (tb-info-parts tb))
                (let ((w (fceiling (nth-value 0 (main part "size" :doubles)))))
                  (when (plusp (main out "length" :u64))
                    (if (<= (+ line gap-w w) width)
                        (progn (main out "appendAttributedString:" :void gap) (incf line gap-w))
                        (progn (main out "appendAttributedString:" :void newline) (setf line 0d0))))
                  (main out "appendAttributedString:" :void part)
                  (incf line w))))))
        out)))

(defun %table-layout (tb)
  (multiple-value-bind (bx by w h) (%bounds (tb-box tb))
    (declare (ignore bx by))
    (let ((y 0) (inset 14) (shown (%header-shown-p tb)))
      (when (tb-search tb) (%hide (tb-search tb) (not shown)))
      (when (tb-options-button tb) (%hide (tb-options-button tb) (not shown)))
      (when (tb-info-label tb) (%hide (tb-info-label tb) t))
      (when (and shown (tb-search tb))
        (let ((text (%info-text tb (- w (* 2 inset)))) (info-h 0))
          (unless (zerop text)
            (main (tb-info-label tb) "setAttributedStringValue:" :void text)
            (%hide (tb-info-label tb) nil)
            (setf info-h (+ 14 (fceiling (fourth (multiple-value-list
                                                  (main text "boundingRectWithSize:options:context:" :doubles
                                                        (%d (- w (* 2 inset))) 1d4 3 0))))))
            (%frame (tb-info-label tb) inset 10 (- w (* 2 inset)) (- info-h 12))
            (%release text))
          (let ((room (if (tb-options-button tb) 34 0)))
            (when (tb-options-button tb) (%frame (tb-options-button tb) (- inset 4) (+ info-h 6) 30 24))
            (%frame (tb-search tb) (+ inset room) (+ info-h 6) (max 0 (- w (* 2 inset) room)) 24))
          (setf y (+ info-h 38))))
      (%frame (tb-scroll tb) 0 y w (max 0 (- h y)))
      (%frame (tb-overlay tb) 0 y w (max 0 (- h y)))
      (%frame (tb-refresh-spinner tb) (/ (- w 16) 2) (+ y 8) 16 16)
      (main (tb-table tb) "sizeLastColumnToFit" :void)
      ;; a README's height follows the width
      (when (and (tb-readme tb) (> (abs (- (tb-readme-width tb) (%width (tb-scroll tb)))) 1)
                 (plusp (length (tb-shown tb))) (eq :footer (first (aref (tb-shown tb) (1- (length (tb-shown tb)))))))
        (%table-reload tb)))))

(defun %enable-search (tb)
  "A search field heads the table; what is typed in it filters the rows by name, as they come too."
  (let ((field (%new-frame "NSSearchField" 0 0 100 24)) (info (%wrapping-label "" :size 11 :color "secondaryLabelColor")))
    (%set-text field "Filter" "setPlaceholderString:")
    (main field "setDelegate:" :void (tb-source tb))
    (setf (tb-search tb) field (tb-info-label tb) info)
    (let ((r (%new "NSClickGestureRecognizer" "initWithTarget:action:" (%target) (kiln-c:objc-sel "gesture:"))) (h (tb-handle tb)))
      (setf (gethash r kiln-mac-ui::*actions*) (lambda (g) (declare (ignore g)) (%send :info h)))
      (main info "addGestureRecognizer:" :void r)
      (%release r))
    (main (tb-box tb) "addSubview:" :void info)
    (main (tb-box tb) "addSubview:" :void field)
    (%table-layout tb)))

(defun %set-info (tb text)
  "The info line's parts (TEXT split at its runs of four spaces), [[symbol]]s drawn as SF Symbols."
  (apply #'%release (tb-info-parts tb))
  (setf (tb-info-parts tb)
        (if (zerop (length text))
            '()
            (with-objects ((font (%font 11)) (secondary (%color-of "secondaryLabelColor")))
              (loop for part in (%split-runs text "    ")
                    unless (zerop (length part))
                      collect (let ((out (%new "NSMutableAttributedString")) (rest part))
                                (flet ((add (s) (with-objects ((a (%astring s "NSFontAttributeName" font
                                                                            "NSForegroundColorAttributeName" secondary)))
                                                  (main out "appendAttributedString:" :void a))))
                                  (loop
                                    (let* ((open (search "[[" rest)) (close (and open (search "]]" rest :start2 (+ open 2)))))
                                      (unless close (return))
                                      (add (subseq rest 0 open))
                                      (with-objects ((image (%symbol-image (subseq rest (+ open 2) close))))
                                        (unless (zerop image)
                                          (with-objects ((config (main (%cls "NSImageSymbolConfiguration") "configurationWithPointSize:weight:"
                                                                       :retained 10d0 0d0)))
                                            (with-objects ((sized (main image "imageWithSymbolConfiguration:" :retained config))
                                                           (a (%new "NSTextAttachment")))
                                              (main a "setImage:" :void (if (zerop sized) image sized))
                                              (with-objects ((s (main (%cls "NSAttributedString") "attributedStringWithAttachment:" :retained a)))
                                                (main out "appendAttributedString:" :void s))))))
                                      (setf rest (subseq rest (+ close 2)))))
                                  (add rest))
                                out)))))
  (%table-layout tb)
  (%show-empty tb))

(defun %split-runs (text sep)
  (loop with start = 0 for at = (search sep text :start2 start)
        collect (subseq text start at) while at do (setf start (+ at (length sep)))))

(defun %set-options (tb items)
  "A button to the left of the filter that opens a menu: how the rows are sorted, what is shown.  A choice is an
   OPTIONS event with its id."
  (let ((b (or (tb-options-button tb)
               (let ((b (%menu-button "slider.horizontal.3" "Sort and View")))
                 (main (tb-box tb) "addSubview:" :void b)
                 (setf (tb-options-button tb) b)))))
    (%set-pull-down b (%bar-menu (tb-handle tb) items :event :options :title-item (%face-item "slider.horizontal.3" "Sort and View")))
    (%table-layout tb)))

;;; ---- choosing ------------------------------------------------------------------------------------------------------

(defun %table-selected (tb)
  "The selection changed (a click, or the test's :select-row): the row is chosen -- unless the change was ours."
  (let ((r (main (tb-table tb) "selectedRow" :s64)))
    (when (and (>= r 0) (not (and (tb-marked tb) (eql r (%marked-position tb)))))
      (%choose tb r))))

(defun %choose (tb r)
  (let ((entry (and (< -1 r (length (tb-shown tb))) (aref (tb-shown tb) r))))
    (when (and entry (eq (first entry) :row))
      (let ((index (row-index (second entry))))
        (setf (tb-last-selected tb) index)
        (%send :select (tb-handle tb) index)
        (unless (tb-marked tb) (main (tb-table tb) "deselectAll:" :void 0))))))

(defun %marked-position (tb)
  (let ((want (tb-last-selected tb)))
    (and want (position-if (lambda (e) (and (eq (first e) :row) (= (row-index (second e)) want))) (tb-shown tb)))))

(defun %table-mark (tb on)
  "The row chosen last, shown MARKED while what it opened is beside it (a column, a preview)."
  (setf (tb-marked tb) on)
  (let ((pos (and on (%marked-position tb))) (table (tb-table tb)))
    (cond (pos (unless (= pos (main table "selectedRow" :s64))
                 (with-objects ((set (main (%cls "NSIndexSet") "indexSetWithIndex:" :retained pos)))
                   (main table "selectRowIndexes:byExtendingSelection:" :void set 0))))
          ((>= (main table "selectedRow" :s64) 0) (main table "deselectAll:" :void 0)))))

(defun %table-begin-refresh (tb)
  (main (tb-refresh-spinner tb) "startAnimation:" :void 0)
  (%send :refresh (tb-handle tb)))

(defun %scroll-to-end (tb animated)
  (let* ((table (tb-table tb)) (n (main table "numberOfRows" :s64)))
    (when (plusp n)
      (let ((last (1- n)))
        (when (and (> last 0) (eq :footer (first (aref (tb-shown tb) last)))) (decf last))
        (if (not animated)
            (main table "scrollRowToVisible:" :void last)
            (let* ((clip (main (tb-scroll tb) "contentView" :pointer))
                   (y (multiple-value-bind (rx ry rw rh) (main table "rectOfRow:" :doubles last)
                        (declare (ignore rx rw))
                        (max 0 (- (+ ry rh) (%height clip)))))
                   (scroll (tb-scroll tb)))
              (%animate 250 (lambda () (main (main clip "animator" :pointer) "setBoundsOrigin:" :void 0d0 (%d y)))
                        (lambda () (main scroll "reflectScrolledClipView:" :void clip)))))))))

;;; ---- a table made, and let go -------------------------------------------------------------------------------------

(defun %space-menu (tb)
  "The table's own menu, a right click off the rows: its choices (MENU with (-1 id)), and Refresh."
  (let ((menu (%menu)) (h (tb-handle tb)))
    (dolist (c (tb-space-menu tb))
      (destructuring-bind (id title image destructive) c
        (%add-item menu (%menu-item title (lambda () (%send :menu h (list -1 id))) :image image :destructive destructive))))
    (%add-refresh tb menu)
    (main (tb-table tb) "setMenu:" :void menu)
    (main (tb-overlay tb) "setMenu:" :void menu)                      ; the overlay over an empty table takes its clicks
    (%release menu)))

(defun %make-table (plain)
  (let* ((h (%mint))
         (tb (make-mtable :handle h :plain plain :box (%flipped 0 0 400 400)
                          :scroll (%new-frame "NSScrollView" 0 0 400 400) :table (%new "NSTableView")
                          :overlay (%flipped 0 0 400 400) :overlay-stack (%vstack :spacing 8 :alignment 9)
                          :refresh-spinner (%new-frame "NSProgressIndicator" 0 0 16 16)))
         (table (tb-table tb)))
    (setf (tb-source tb)
          (%source (lambda (name call)
                     (declare (ignore call))
                     (cond ((string= name "tableViewSelectionDidChange:") (%table-selected tb))
                           ((string= name "controlTextDidChange:")
                            (when (tb-search tb)
                              (setf (tb-filter tb) (%text-of (tb-search tb) "stringValue"))
                              (%regroup tb)))))))
    (let ((column (with-objects ((id (%string "row"))) (%new "NSTableColumn" "initWithIdentifier:" id))))
      (main column "setResizingMask:" :void 1)
      (main table "addTableColumn:" :void column)
      (%release column))
    (main table "setHeaderView:" :void 0)
    (main table "setStyle:" :void (if plain 4 2))                      ; plain, or inset
    (main table "setColumnAutoresizingStyle:" :void 1)                 ; uniform
    (with-objects ((clear (%color-of "clearColor"))) (main table "setBackgroundColor:" :void clear))
    (main table "setUsesAutomaticRowHeights:" :void 1)
    (main table "setRowHeight:" :void 30d0)
    (main table "setFloatsGroupRows:" :void 0)
    (let ((scroll (tb-scroll tb)))
      (main scroll "setDocumentView:" :void table)
      (main scroll "setHasVerticalScroller:" :void 1)
      (main scroll "setAutohidesScrollers:" :void 1)
      (main scroll "setDrawsBackground:" :void 0))
    (let ((s (tb-refresh-spinner tb)))
      (main s "setStyle:" :void 1)
      (main s "setControlSize:" :void 1)
      (main s "setDisplayedWhenStopped:" :void 0))
    (let ((overlay (tb-overlay tb)) (stack (tb-overlay-stack tb)))
      (%tamic stack)
      (main overlay "addSubview:" :void stack)
      (%anchor-eq stack "centerXAnchor" overlay "centerXAnchor")
      (%anchor-eq stack "centerYAnchor" overlay "centerYAnchor")
      (%anchor-eq stack "widthAnchor" overlay "widthAnchor" -40 "constraintLessThanOrEqualToAnchor:constant:")
      (%hide overlay t))
    (dolist (v (list (tb-scroll tb) (tb-overlay tb) (tb-refresh-spinner tb))) (main (tb-box tb) "addSubview:" :void v))
    (%mask (tb-box tb) 18) (%mask (tb-scroll tb) 18) (%mask (tb-overlay tb) 18) (%mask (tb-refresh-spinner tb) 5)
    (%space-menu tb)
    (setf (gethash h *tables*) tb)
    (%table-reload tb)
    tb))

(defun %forget-table (th)
  (let ((tb (gethash th *tables*)))
    (when tb
      (remhash th *tables*)
      (%forget-source (tb-source tb))
      (main (tb-table tb) "setDataSource:" :void 0)
      (main (tb-table tb) "setDelegate:" :void 0)
      (when (tb-search tb) (main (tb-search tb) "setDelegate:" :void 0))
      (%drop-cache tb))))

;;; ---- the calls -----------------------------------------------------------------------------------------------------

(defui "app_table" (h plain)
  (let ((s (gethash h *screens*)))
    (if (null s)
        0
        (let ((tb (%make-table (/= plain 0))))
          (if (scr-composer s)
              (main (scr-view s) "addSubview:positioned:relativeTo:" :void (tb-box tb) -1 (comp-view (scr-composer s)))
              (main (scr-view s) "addSubview:" :void (tb-box tb)))
          (setf (scr-tables s) (append (scr-tables s) (list (tb-handle tb))))
          (%screen-relayout s)
          (tb-handle tb)))))

(defun %rows-term (p n base)
  (let ((items (%term p n)))
    (loop for item in (if (listp items) items '()) for i from base collect (%row-of item i))))

(defui "app_table_set" (h p n)
  (let ((tb (gethash h *tables*)))
    (if (null tb)
        0
        (let ((rows (%rows-term p n 0)))
          (%drop-cache tb)
          (setf (tb-all tb) (make-array (length rows) :adjustable t :fill-pointer (length rows) :initial-contents rows)
                (tb-loading tb) nil)
          (%regroup tb)
          1))))

(defui "app_table_append" (h p n)
  (let ((tb (gethash h *tables*)))
    (if (null tb)
        0
        (progn (dolist (r (%rows-term p n (length (tb-all tb)))) (vector-push-extend r (tb-all tb)))
               (%regroup tb)
               1))))

(defui "app_table_actions" (h p n)
  (let ((tb (gethash h *tables*)))
    (if (null tb)
        0
        (let ((term (%term p n)))
          (setf (tb-actions tb) (mapcar #'%action-of (if (listp term) term '())))
          (%drop-cache tb)
          (%table-reload tb)
          1))))

(defui "app_table_refresh" (h)
  (let ((tb (gethash h *tables*)))
    (if (null tb)
        0
        (progn (setf (tb-refreshable tb) t)
               (%space-menu tb)
               (%drop-cache tb)
               (%table-reload tb)
               1))))

(defui "app_table_refresh_end" (h)
  (let ((tb (gethash h *tables*))) (when tb (main (tb-refresh-spinner tb) "stopAnimation:" :void 0)) 1))

(defun %plist-of (p n keys)
  "The term's plist, its KEYS (keywords) as Lisp keys: (:title \"x\" ...)."
  (let ((term (%term p n)))
    (loop for k in keys
          for v = (%pget term (symbol-name k))
          when v append (list k (if (eq k :loading) (%flag v) v)))))

(defui "app_table_empty" (h p n)
  (let ((tb (gethash h *tables*)))
    (if (null tb)
        0
        (progn (setf (tb-empty tb) (%plist-of p n '(:title :message :image)))
               (%show-empty tb)
               1))))

(defui "app_table_loading" (h on)
  ;; while ON and the table has no rows, a spinner where its empty view would be -- after 150 ms, so a quick load
  ;; does not flash one; with rows, the count so far under them after 0.4 s
  (let ((tb (gethash h *tables*)))
    (if (null tb)
        0
        (progn
          (setf (tb-loading tb) (/= on 0))
          (if (/= on 0)
              (progn
                (setf (tb-loading-since tb) (%now))
                (%after 0.45 (lambda () (when (and (tb-loading tb) (gethash h *tables*)) (%show-footer tb))))
                (unless (tb-placeholder tb) (%hide (tb-overlay tb) t))
                (%after 0.15 (lambda () (when (and (tb-loading tb) (gethash h *tables*)) (%show-empty tb)))))
              (progn (%show-footer tb) (%show-empty tb)))
          1))))

(defui "app_table_placeholder" (h p n)
  (let ((tb (gethash h *tables*)))
    (if (null tb)
        0
        (let ((m (%plist-of p n '(:loading :title :message :image :button))))
          (setf (tb-placeholder tb) (and m (or (getf m :loading) (getf m :title) (getf m :message)) m))
          (%show-empty tb)
          1))))

(defui "app_table_order" (h p n)
  (let ((tb (gethash h *tables*)) (term (%term p n)))
    (if (null tb)
        0
        (progn (setf (tb-order-key tb) (%str (%pget term "KEY"))
                     (tb-descending tb) (%flag (%pget term "DESCENDING"))
                     (tb-groups-first tb) (%flag (%pget term "GROUPS-FIRST")))
               (%regroup tb)
               1))))

(defui "app_table_menu" (h p n)
  (let ((tb (gethash h *tables*)))
    (if (null tb) 0 (progn (setf (tb-space-menu tb) (%menu-choices (%term p n))) (%space-menu tb) 1))))

(defui "app_table_info" (h p n)
  (let ((tb (gethash h *tables*))) (when tb (%set-info tb (%text p n))) 1))

(defui "app_table_options" (h p n)
  (let ((tb (gethash h *tables*))) (when tb (%set-options tb (%term p n))) 1))

(defui "app_table_readme" (h p n)
  (let ((tb (gethash h *tables*)) (items (%term p n)))
    (if (or (null tb) (not (listp items)) (< (length items) 2))
        0
        (let ((title (or (%str (first items)) "")) (text (or (%str (second items)) ""))
              (markdown (and (third items) (integerp (third items)) (/= 0 (third items)))))
          (when (tb-readme tb) (%release (cdr (tb-readme tb))))
          (setf (tb-readme tb)
                (cond ((zerop (length text)) nil)
                      (markdown (with-objects ((base (%font 13))) (cons title (%markdown text base))))
                      (t (with-objects ((mono (%mono 12)) (label (%color-of "labelColor")))
                           (cons title (%astring text "NSFontAttributeName" mono "NSForegroundColorAttributeName" label))))))
          (%table-reload tb)
          1))))

(defui "app_table_scroll_end" (h animated)
  (let ((tb (gethash h *tables*))) (if tb (progn (%scroll-to-end tb (/= animated 0)) 1) 0)))

) ; #+kiln-c
