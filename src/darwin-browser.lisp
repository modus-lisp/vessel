;;;; darwin-browser.lisp -- the browser (ios-native.lisp's app_browser_* calls), made from Lisp in place of
;;;; Native.swift's NativeBrowser: one screen whose navigation bar holds still while PAGES -- tables -- slide in and out
;;;; beneath it, a file browser's folders.  A push on this iOS moves the whole screen, bar and all; between the folders
;;;; of one place that is more motion than the step deserves.  Each page carries its path, which the bar's title
;;;; cross-fades to.  In landscape the folder and its parent stand side by side as columns.  A file opens in a PREVIEW:
;;;; in portrait a shelf over the list (half the screen, the list live behind it; dragged up for nearly all of it,
;;;; down and away to close), in landscape a column beside it -- Quick Look, or views of our own: text, an image to
;;;; pinch, a hex dump read a part at a time.  And Markdown, drawn (Markdown.swift's): a README, a preview.  Load
;;;; after darwin-table.lisp.

(in-package :kiln-ui)

#+kiln-c
(progn

;;; ---- Markdown, drawn as attributed text --------------------------------------------------------------------------
;;; Foundation parses it (headings, lists, quotes, code, emphasis, links -- CommonMark and GitHub's tables and
;;; strikethrough) into runs carrying presentation intents; this lays out its blocks, which the parse leaves to
;;; whoever shows it.

(defconstant +pi-paragraph+ 0) (defconstant +pi-header+ 1) (defconstant +pi-ordered+ 2) (defconstant +pi-unordered+ 3)
(defconstant +pi-item+ 4) (defconstant +pi-code+ 5) (defconstant +pi-quote+ 6) (defconstant +pi-rule+ 7)
(defconstant +pi-table+ 8) (defconstant +pi-header-row+ 9) (defconstant +pi-row+ 10)

(defun %intents (intent)
  "INTENT's chain, innermost first: (kind identity ordinal header-level) each."
  (loop for i = intent then (main i "parentIntent" :pointer)
        until (zerop i)
        collect (list (main i "intentKind" :s64) (main i "identity" :s64)
                      (if (= (main i "intentKind" :s64) +pi-item+) (main i "ordinal" :s64) 0)
                      (if (= (main i "intentKind" :s64) +pi-header+) (main i "headerLevel" :s64) 0))))

(defun %md-paragraph (kinds base-size)
  "A block's indent (retained): a list's or a quote's, by how deep it is -- in proportion to the type, as GitHub's."
  (let* ((lists (count-if (lambda (k) (member k (list +pi-ordered+ +pi-unordered+))) kinds))
         (quotes (count +pi-quote+ kinds))
         (step (fround (* base-size 1.4d0)))
         (indent (* (+ lists quotes) step))
         (p (%new "NSMutableParagraphStyle")))
    (main p "setFirstLineHeadIndent:" :void (max 0d0 (- indent (if (plusp lists) step 0))))
    (main p "setHeadIndent:" :void indent)
    (with-objects ((tab (%new "NSTextTab" "initWithTextAlignment:location:options:" 0 indent 0)))
      (with-objects ((tabs (%nsarray (list tab)))) (main p "setTabStops:" :void tabs)))
    (main p "setDefaultTabInterval:" :void step)
    (main p "setParagraphSpacing:" :void (fround (* base-size 0.25d0)))
    (main p "setLineSpacing:" :void (fround (* base-size 0.3d0)))
    p))

(defun %markdown (source base)
  "SOURCE drawn (an NSMutableAttributedString, retained) in the font BASE."
  (let* ((out (%new "NSMutableAttributedString"))
         (size (main base "pointSize" :double))
         (parsed (with-objects ((options (%new "NSAttributedStringMarkdownParsingOptions")) (s (%string source)))
                   (main options "setAllowsExtendedAttributes:" :void 1)
                   (main options "setInterpretedSyntax:" :void 0)                  ; full
                   (main options "setFailurePolicy:" :void 1)                      ; partially parsed if possible
                   (%new "NSAttributedString" "initWithMarkdownString:options:baseURL:error:" s options 0 0))))
    (with-objects ((label (%ui-color "labelColor")) (secondary (%ui-color "secondaryLabelColor"))
                   (tertiary (%ui-color "tertiaryLabelColor")) (separator (%ui-color "separatorColor"))
                   (code-bg (%ui-color "secondarySystemBackgroundColor"))
                   (mono (main (%cls "UIFont") "monospacedSystemFontOfSize:weight:" :retained (* size 0.88d0) 0d0)))
      (flet ((add (text attrs)
               (with-objects ((a (%attributed text attrs))) (main out "appendAttributedString:" :void a))))
        (if (zerop parsed)
            (add source `(("NSFontAttributeName" ,base) ("NSForegroundColorAttributeName" ,label)))
            (let ((n (main parsed "length" :u64)) (range (kiln-c:c-alloc 16)) (at 0)
                  (last-block nil) (last-kinds '()) (last-row nil) (last-table nil))
              (unwind-protect
                   (loop while (< at n)
                         do (let* ((attrs (main parsed "attributesAtIndex:effectiveRange:" :retained at range))
                                   (len (max 1 (kiln-c:c-ref range 8)))
                                   (comps (%intents (main attrs "objectForKey:" :pointer
                                                          (kiln-c:c-variable "NSPresentationIntentAttributeName"))))
                                   (kinds (mapcar #'first comps))
                                   (block (second (first comps)))
                                   (row (second (find-if (lambda (c) (member (first c) (list +pi-row+ +pi-header-row+))) comps)))
                                   (table (second (find +pi-table+ comps :key #'first)))
                                   (header-row (member +pi-header-row+ kinds)))
                              ;; a new block: the break before it, and a list item's marker
                              (cond ((and (not (eql block last-block)) row (eql row last-row))
                                     (add "   |   " `(("NSFontAttributeName" ,base) ("NSForegroundColorAttributeName" ,tertiary)))
                                     (setf last-block block))
                                    ((and (not (eql block last-block)) row table (eql table last-table))
                                     (add (string #\Newline) `(("NSFontAttributeName" ,base)))
                                     (setf last-block block last-row row))
                                    ((not (eql block last-block))
                                     (setf last-row row last-table table)
                                     (when (plusp (main out "length" :u64))
                                       (let ((tight (and (member +pi-item+ kinds) (member +pi-item+ last-kinds))))
                                         (add (if tight (string #\Newline) (format nil "~%~%")) `(("NSFontAttributeName" ,base)))))
                                     (let ((item (find +pi-item+ comps :key #'first)))
                                       (when item
                                         (with-objects ((p (%md-paragraph kinds size)))
                                           (add (if (member +pi-ordered+ kinds) (format nil "~d.~c" (third item) #\Tab) (format nil "•~c" #\Tab))
                                                `(("NSFontAttributeName" ,base) ("NSForegroundColorAttributeName" ,secondary)
                                                  ("NSParagraphStyleAttributeName" ,p))))))
                                     (when (member +pi-rule+ kinds)       ; a rule: a short line, in the separators' grey
                                       (add (make-string 16 :initial-element (code-char #x2500))
                                            `(("NSFontAttributeName" ,base) ("NSForegroundColorAttributeName" ,separator))))
                                     (setf last-block block last-kinds kinds)))
                              (unless (member +pi-rule+ kinds)
                                (let* ((text (with-objects ((piece (main parsed "attributedSubstringFromRange:" :retained at len)))
                                               (%text-of piece "string")))
                                       (inline (let ((v (main attrs "objectForKey:" :pointer
                                                              (kiln-c:c-variable "NSInlinePresentationIntentAttributeName"))))
                                                 (if (zerop v) 0 (main v "unsignedIntegerValue" :u64))))
                                       (link (main attrs "objectForKey:" :pointer (kiln-c:c-variable "NSLinkAttributeName")))
                                       (image-url (main attrs "objectForKey:" :pointer (kiln-c:c-variable "NSImageURLAttributeName")))
                                       (font (kiln-c:objc-retain base)) (traits (if header-row 2 0)) (color label) (background 0))
                                  (dolist (c comps)
                                    (cond
                                      ((= (first c) +pi-header+)
                                       (kiln-c:objc-release font)
                                       (setf font (%style-font (case (fourth c) (1 "UIFontTextStyleTitle1") (2 "UIFontTextStyleTitle2")
                                                                 (3 "UIFontTextStyleTitle3") (t "UIFontTextStyleHeadline")))
                                             traits (logior traits 2)))
                                      ((= (first c) +pi-code+)
                                       (kiln-c:objc-release font)
                                       (setf font (kiln-c:objc-retain mono) background code-bg)
                                       (when (and (plusp (length text)) (char= (char text (1- (length text))) #\Newline))
                                         (setf text (subseq text 0 (1- (length text))))))
                                      ((= (first c) +pi-quote+) (setf color secondary))))
                                  (when (logbitp 1 inline) (setf traits (logior traits 2)))          ; strongly emphasized: bold
                                  (when (logbitp 0 inline) (setf traits (logior traits 1)))          ; emphasized: italic
                                  (when (logbitp 2 inline)                                           ; code
                                    (let ((m (main (%cls "UIFont") "monospacedSystemFontOfSize:weight:" :retained
                                                   (* (main font "pointSize" :double) 0.9d0) 0d0)))
                                      (kiln-c:objc-release font) (setf font m background code-bg)))
                                  (unless (zerop traits)
                                    (with-objects ((d (main font "fontDescriptor" :retained)))
                                      (with-objects ((d2 (main d "fontDescriptorWithSymbolicTraits:" :retained
                                                               (logior (main d "symbolicTraits" :u32) traits))))
                                        (unless (zerop d2)
                                          (let ((f (main (%cls "UIFont") "fontWithDescriptor:size:" :retained d2 (main font "pointSize" :double))))
                                            (kiln-c:objc-release font) (setf font f))))))
                                  (when (and (plusp image-url) (zerop (length text)))
                                    (setf text (format nil "[~a]" (%text-of image-url "lastPathComponent"))))
                                  (with-objects ((p (%md-paragraph kinds size))
                                                 (one (main (%cls "NSNumber") "numberWithInteger:" :retained 1)))
                                    (add text (append `(("NSFontAttributeName" ,font) ("NSForegroundColorAttributeName" ,color)
                                                        ("NSParagraphStyleAttributeName" ,p))
                                                      (unless (zerop background) `(("NSBackgroundColorAttributeName" ,background)))
                                                      (when (logbitp 5 inline) `(("NSStrikethroughStyleAttributeName" ,one)))
                                                      (unless (zerop link) `(("NSLinkAttributeName" ,link)
                                                                             ("NSUnderlineStyleAttributeName" ,one))))))
                                  (kiln-c:objc-release font)))
                              (kiln-c:objc-release attrs)
                              (incf at len)))
                (kiln-c:c-free range)
                (kiln-c:objc-release parsed))))))
    out))

;;; ---- an image to look at: fitted and centred, pinched (or double-tapped) closer, panned about when closer ---------
;;; Ours, not Quick Look's: on a device Quick Look draws out of the app's reach, where the shelf's drag cannot follow.

(defstruct iviewer view image-view (fitted t))

(defun %viewer-class ()
  (kiln-c:objc-define-class
   "ModusImageViewer" "UIScrollView"
   (list (list "layoutSubviews" "v@:"
               (lambda (xs ds) (declare (ignore ds))
                 (let* ((self (first xs)) (iv (%obj self)))
                   (kiln-c:objc-send-super self (%viewer-class) "layoutSubviews" :void)
                   (when iv
                     (let ((fit (%fit-scale iv)))
                       (main self "setMinimumZoomScale:" :void fit)
                       (main self "setMaximumZoomScale:" :void (max (* fit 4) 2d0))
                       (when (or (iviewer-fitted iv) (< (main self "zoomScale" :double) fit))
                         (main self "setZoomScale:" :void fit))
                       (%viewer-centre iv))))
                 0))
         (list "viewForZoomingInScrollView:" "@@:@"
               (lambda (xs ds) (declare (ignore ds)) (let ((iv (%obj (first xs)))) (if iv (iviewer-image-view iv) 0))))
         (list "scrollViewDidZoom:" "v@:@"
               (lambda (xs ds) (declare (ignore ds))
                 (let* ((self (first xs)) (iv (%obj self)))
                   (when iv
                     (setf (iviewer-fitted iv) (<= (main self "zoomScale" :double) (+ (main self "minimumZoomScale" :double) 0.001d0)))
                     (%viewer-centre iv)))
                 0))
         (list "doubleTapped:" "v@:@"
               (lambda (xs ds) (declare (ignore ds))
                 (let* ((self (first xs)) (iv (%obj self)) (g (third xs)))
                   (when iv
                     (let ((zoom (main self "zoomScale" :double)) (lo (main self "minimumZoomScale" :double)))
                       (if (> zoom (+ lo 0.001d0))
                           (main self "setZoomScale:animated:" :void lo 1)
                           (multiple-value-bind (px py) (main g "locationInView:" :doubles (iviewer-image-view iv))
                             (let* ((scale (min (main self "maximumZoomScale" :double) (* lo 2.5d0)))
                                    (w (/ (%width self) scale)) (h (/ (%height self) scale)))
                               (main self "zoomToRect:animated:" :void (- px (/ w 2)) (- py (/ h 2)) w h 1)))))))
                 0)))
   '("UIScrollViewDelegate")))

(defun %make-viewer ()
  (%viewer-class)
  (let* ((v (%new "ModusImageViewer" "initWithFrame:" 0d0 0d0 0d0 0d0)) (image-view (%new "UIImageView"))
         (iv (make-iviewer :view v :image-view image-view)))
    (setf (gethash v *objects*) iv)
    (main v "setDelegate:" :void v)
    (main v "setShowsVerticalScrollIndicator:" :void 0)
    (main v "setShowsHorizontalScrollIndicator:" :void 0)
    (main v "setContentInsetAdjustmentBehavior:" :void 2)                  ; never
    (main v "setDecelerationRate:" :void 0.99d0)                           ; fast
    (main v "addSubview:" :void image-view)
    (with-objects ((double (%new "UITapGestureRecognizer" "initWithTarget:action:" v (kiln-c:objc-sel "doubleTapped:"))))
      (main double "setNumberOfTapsRequired:" :void 2)
      (main v "addGestureRecognizer:" :void double))
    iv))

(defun %viewer-image (iv image)
  (let ((v (iviewer-view iv)) (image-view (iviewer-image-view iv)))
    (main image-view "setImage:" :void image)
    (main v "setZoomScale:" :void 1d0)
    (multiple-value-bind (w h) (if (zerop image) (values 0d0 0d0) (main image "size" :doubles))
      (%frame image-view 0 0 w h)
      (main v "setContentSize:" :void (float w 1d0) (float h 1d0)))
    (setf (iviewer-fitted iv) t)
    (main v "setNeedsLayout" :void)))

(defun %fit-scale (iv)
  "The scale that fits the whole image (and never enlarges a small one past its own size)."
  (let ((image (main (iviewer-image-view iv) "image" :pointer)) (v (iviewer-view iv)))
    (if (zerop image)
        1d0
        (multiple-value-bind (w h) (main image "size" :doubles)
          (if (or (<= w 0) (<= h 0) (<= (%width v) 0)) 1d0 (min (/ (%width v) w) (/ (%height v) h) 1d0))))))

(defun %viewer-centre (iv)
  "Smaller than the view: in the middle of it, by its insets."
  (let ((v (iviewer-view iv)))
    (multiple-value-bind (x y w h) (%frame-of (iviewer-image-view iv))
      (declare (ignore x y))
      (main v "setContentInset:" :void (max 0d0 (/ (- (%height v) h) 2)) (max 0d0 (/ (- (%width v) w) 2)) 0d0 0d0))))

;;; ---- a hex dump: offset, the bytes in hex, the same as text -- 16 to a line where there is room, else 8 ----------
;;; It holds a WINDOW of the file, at most a megabyte, from BASE: scrolled near either end of it, it asks for the part
;;; beyond (a HEXMORE: the app reads that range and hands it over) and the far end goes.  Its scrubber stands for the
;;; whole file, so a drag goes anywhere in a file of any size, and only the part there is read.

(defconstant +hex-part+ 65536)        ; what the app reads at a time
(defconstant +hex-cap+ (ash 1 20))    ; what is held at once

(defstruct hexv view (bytes (make-array 0 :element-type '(unsigned-byte 8))) (base 0) (total 0) asked (per-line 16)
  scrubber (last-jump 0d0) jump-to on-want (char-width 0d0))

(defun %hex-class ()
  (kiln-c:objc-define-class
   "ModusHexView" "UITableView"
   (list (list "tableView:numberOfRowsInSection:" "q@:@q"
               (lambda (xs ds) (declare (ignore ds)) (let ((hv (%obj (first xs)))) (if hv (%hex-lines hv) 0))))
         (list "tableView:cellForRowAtIndexPath:" "@@:@@"
               (lambda (xs ds) (declare (ignore ds)) (%hex-cell (%obj (first xs)) (fourth xs))))
         (list "tableView:contextMenuConfigurationForRowAtIndexPath:point:" "@@:@@{CGPoint=dd}"
               (lambda (xs ds) (declare (ignore ds)) (let ((hv (%obj (first xs)))) (if hv (%hex-menu hv (fourth xs)) 0))))
         (list "tableView:willDisplayCell:forRowAtIndexPath:" "v@:@@@"
               (lambda (xs ds) (declare (ignore ds)) (let ((hv (%obj (first xs)))) (when hv (%hex-will-show hv (fifth xs)))) 0))
         (list "scrollViewDidScroll:" "v@:@"
               (lambda (xs ds) (declare (ignore ds)) (let ((hv (%obj (first xs)))) (when hv (%hex-place-thumb hv))) 0))
         (list "layoutSubviews" "v@:" (lambda (xs ds) (declare (ignore ds)) (%hex-layout (first xs)) 0))
         ;; the scrubber floats over the right edge: a sibling, so it does not scroll with the lines
         (list "didMoveToSuperview" "v@:"
               (lambda (xs ds) (declare (ignore ds))
                 (let* ((self (first xs)) (hv (%obj self)))
                   (kiln-c:objc-send-super self (%hex-class) "didMoveToSuperview" :void)
                   (when hv (%hex-attach-scrubber hv)))
                 0))
         (list "setHidden:" "v@:B"
               (lambda (xs ds) (declare (ignore ds))
                 (let* ((self (first xs)) (hv (%obj self)))
                   (kiln-c:objc-send-super self (%hex-class) "setHidden:" :void (logand (third xs) 1))
                   (when hv (%hex-scrubber-shown hv)))
                 0)))
   '("UITableViewDataSource" "UITableViewDelegate")))

(defun %hex-font () (main (%cls "UIFont") "monospacedSystemFontOfSize:weight:" :retained 11.5d0 0d0))

(defun %make-hex (on-want)
  (%hex-class)
  (let* ((v (%new "ModusHexView" "initWithFrame:style:" 0d0 0d0 0d0 0d0 0))
         (hv (make-hexv :view v :on-want on-want)))
    (setf (gethash v *objects*) hv)
    (setf (hexv-scrubber hv) (%make-scrubber (lambda (frac done) (%hex-scrubbed hv frac done))))
    (main v "setDataSource:" :void v)
    (main v "setDelegate:" :void v)
    (main v "setSeparatorStyle:" :void 0)
    (main v "setRowHeight:" :void 17d0)
    (main v "setEstimatedRowHeight:" :void 17d0)
    (main v "setAllowsSelection:" :void 0)
    (with-objects ((id (%string "hex"))) (main v "registerClass:forCellReuseIdentifier:" :void (%cls "UITableViewCell") id))
    (with-objects ((font (%hex-font)) (zero (%string "0")))
      (with-objects ((d (main (%cls "NSDictionary") "dictionaryWithObject:forKey:" :retained font
                              (kiln-c:c-variable "NSFontAttributeName"))))
        (setf (hexv-char-width hv) (main zero "sizeWithAttributes:" :doubles d))))
    hv))

(defun %hex-big-p (hv) (> (hexv-total hv) +hex-cap+))
(defun %hex-lines (hv) (ceiling (length (hexv-bytes hv)) (hexv-per-line hv)))

(defun %hex-attach-scrubber (hv)
  (let* ((v (hexv-view hv)) (sv (main v "superview" :pointer)) (s (scrub-view (hexv-scrubber hv))))
    (unless (or (zerop sv) (= (main s "superview" :pointer) sv))
      (%tamic s)
      (main sv "addSubview:" :void s)
      ;; above the home indicator: the PANE's safe area -- a scroll view's own guides move with its content
      (%activate (list (%eq (%anchor s "topAnchor") (%anchor v "topAnchor"))
                       (%eq (%anchor s "bottomAnchor") (%anchor (main sv "safeAreaLayoutGuide" :pointer) "bottomAnchor"))
                       (%eq (%anchor s "trailingAnchor") (%anchor v "trailingAnchor"))
                       (%eq-const (%anchor s "widthAnchor") 30d0))))))

(defun %hex-scrubber-shown (hv)
  (main (scrub-view (hexv-scrubber hv)) "setHidden:" :void
        (if (or (main (hexv-view hv) "isHidden" :bool) (not (%hex-big-p hv))) 1 0)))

(defun %hex-reload (hv &optional (offset nil))
  (let ((v (hexv-view hv)))
    (%without-animation (lambda ()
                          (main v "reloadData" :void)
                          (main v "layoutIfNeeded" :void)
                          (when offset (%set-offset-y v offset))))))

(defun %hex-start (hv first total)
  (setf (hexv-base hv) 0 (hexv-bytes hv) first (hexv-total hv) total (hexv-asked hv) nil)
  (let ((v (hexv-view hv)))
    (main v "setShowsVerticalScrollIndicator:" :void (if (%hex-big-p hv) 0 1))
    (%hex-scrubber-shown hv)
    (main v "reloadData" :void)
    (%hex-footer hv)
    (%set-offset-y v (- (%inset-top v)))
    (%hex-place-thumb hv)))

(defun %hex-received (hv mode start target data)
  "The app read a part of the file: MODE as asked (0 a jump to TARGET, 1 the part after, 2 the part before, 3 bytes from
   START rewritten -- an edit saved)."
  (let ((v (hexv-view hv)) (per (hexv-per-line hv)) (s (hexv-scrubber hv)))
    (case mode
      (0 ;; a jump: a new window, TARGET's line on top -- while the scrubber is held any part shows where it is going;
         ;; after, only the last one asked for
       (when (or (scrub-dragging s) (eql (hexv-jump-to hv) target))
         (when (eql (hexv-jump-to hv) target) (setf (hexv-jump-to hv) nil))
         (setf (hexv-asked hv) (or (hexv-jump-to hv) (scrub-dragging s)))
         (when (and (zerop (length data)) (< start (hexv-total hv))) (setf (hexv-total hv) start))   ; the end, sooner
         (setf (hexv-base hv) start (hexv-bytes hv) data)
         (let ((row (max 0 (floor (- (min target (+ (hexv-base hv) (length data) -1)) (hexv-base hv)) per))))
           (%hex-reload hv (- (* row 17) (%inset-top v))))))
      (1 ;; the part after: onto the end
       (when (and (null (hexv-jump-to hv)) (= start (+ (hexv-base hv) (length (hexv-bytes hv)))))
         (setf (hexv-asked hv) nil)
         (when (zerop (length data)) (setf (hexv-total hv) start))
         (let ((bytes (concatenate '(vector (unsigned-byte 8)) (hexv-bytes hv) data)) (shift 0))
           (when (> (length bytes) +hex-cap+)                             ; the start goes, whole parts of it
             (let ((drop (* +hex-part+ (ceiling (- (length bytes) +hex-cap+) +hex-part+))))
               (setf bytes (subseq bytes drop))
               (incf (hexv-base hv) drop)
               (setf shift (- (floor drop per)))))
           (setf (hexv-bytes hv) (coerce bytes '(simple-array (unsigned-byte 8) (*))))
           (%hex-reload hv (+ (%offset-y v) (* shift 17))))))
      (2 ;; the part before: onto the start
       (when (and (null (hexv-jump-to hv)) (= (+ start (length data)) (hexv-base hv)))
         (setf (hexv-asked hv) nil)
         (let ((bytes (concatenate '(vector (unsigned-byte 8)) data (hexv-bytes hv))))
           (when (> (length bytes) +hex-cap+)                             ; the end goes
             (setf bytes (subseq bytes 0 (* +hex-part+ (floor +hex-cap+ +hex-part+)))))
           (setf (hexv-bytes hv) (coerce bytes '(simple-array (unsigned-byte 8) (*))) (hexv-base hv) start)
           (%hex-reload hv (+ (%offset-y v) (* (floor (length data) per) 17))))))
      (3 ;; rewritten in place
       (let* ((base (hexv-base hv)) (bytes (hexv-bytes hv))
              (lo (max start base)) (hi (min (+ start (length data)) (+ base (length bytes)))))
         (when (< lo hi)
           (replace bytes data :start1 (- lo base) :end1 (- hi base) :start2 (- lo start))
           (%hex-reload hv (%offset-y v))))))
    (%hex-footer hv)
    (%hex-place-thumb hv)))

(defun %hex-layout (self)
  (kiln-c:objc-send-super self (%hex-class) "layoutSubviews" :void)
  (let ((hv (%obj self)))
    (when (and hv (plusp (hexv-char-width hv)))
      ;; as many to a line as fit: 9 for the offset, 3 a byte, 1, 1 a byte
      (let* ((fit (/ (- (%width self) 24 (if (%hex-big-p hv) 20 0)) (hexv-char-width hv)))
             (want (if (>= fit (+ 10 (* 16 4))) 16 8)))
        (unless (= want (hexv-per-line hv))
          (let ((top (%hex-top-offset hv)))
            (setf (hexv-per-line hv) want)
            (%hex-reload hv (- (* 17 (floor (- top (hexv-base hv)) want)) (%inset-top self)))))))))

(defun %hex-footer (hv)
  (let ((v (hexv-view hv)))
    (if (>= (+ (hexv-base hv) (length (hexv-bytes hv))) (hexv-total hv))
        (main v "setTableFooterView:" :void 0)
        (with-objects ((spinner (%new "UIActivityIndicatorView" "initWithActivityIndicatorStyle:" 100)))
          (%frame spinner 0 0 (%width v) 44)
          (main spinner "startAnimating" :void)
          (main v "setTableFooterView:" :void spinner)))))

(defun %hex-top-offset (hv)
  "The file offset of the line at the top."
  (let* ((v (hexv-view hv)) (row (max 0 (floor (+ (%offset-y v) (%inset-top v)) 17))))
    (min (+ (hexv-base hv) (* row (hexv-per-line hv))) (max 0 (1- (hexv-total hv))))))

(defun %hex-place-thumb (hv)
  (let ((s (hexv-scrubber hv)))
    (when (and (%hex-big-p hv) (not (scrub-dragging s)))
      (%scrub-place s (/ (%hex-top-offset hv) (float (max 1 (hexv-total hv)) 1d0))))))

;; the scrubber dragged to FRAC of the file: there -- at once, if the window holds it; else the part there, asked for
;; as the drag goes (at most every tenth of a second; the app answers only the latest) and once more where it ends
(defun %hex-scrubbed (hv frac done)
  (let* ((total (hexv-total hv)) (v (hexv-view hv)) (per (hexv-per-line hv))
         (target (* 16 (floor (min (floor (* total frac)) (max 0 (1- total))) 16))))
    (%scrub-label (hexv-scrubber hv) (format nil "~8,'0x  ·  ~d%" target (round (* frac 100))))
    (if (and (>= target (hexv-base hv)) (< target (+ (hexv-base hv) (length (hexv-bytes hv)))))
        (progn
          (when done (setf (hexv-jump-to hv) nil (hexv-asked hv) nil))     ; ends here: a part on its way is not wanted
          (%set-offset-y v (min (- (* 17 (floor (- target (hexv-base hv)) per)) (%inset-top v))
                                (max (- (%inset-top v)) (+ (- (%content-height v) (%height v)) (%inset-bottom v))))))
        (let ((now (%now)))
          (when (or done (> (- now (hexv-last-jump hv)) 0.1d0))
            (setf (hexv-last-jump hv) now (hexv-asked hv) t (hexv-jump-to hv) target)
            (funcall (hexv-on-want hv) 0 target))))))

(defun %hex-line (hv row)
  "Row ROW's file offset and bytes."
  (let* ((bytes (hexv-bytes hv)) (at (min (* row (hexv-per-line hv)) (length bytes))))
    (values (+ (hexv-base hv) at) (subseq bytes at (min (+ at (hexv-per-line hv)) (length bytes))))))

(defun %hex-cell (hv ip)
  (if (null hv)
      0
      (let* ((v (hexv-view hv)) (row (nth-value 1 (%ip ip)))
             (cell (with-objects ((id (%string "hex"))) (main v "dequeueReusableCellWithIdentifier:forIndexPath:" :pointer id ip)))
             (per (hexv-per-line hv)))
        (multiple-value-bind (start line) (%hex-line hv row)
          (let ((hex (with-output-to-string (o)
                       (loop for b across line for i from 0
                             do (format o "~(~2,'0x~)~a" b (if (= i (1- (floor per 2))) "  " " ")))))
                (text (map 'string (lambda (b) (if (<= #x20 b #x7e) (code-char b) (code-char #xb7))) line)))
            (setf hex (if (< (length hex) (1+ (* per 3)))
                          (concatenate 'string hex (make-string (- (1+ (* per 3)) (length hex)) :initial-element #\Space))
                          hex))
            (with-objects ((font (%hex-font)) (tertiary (%ui-color "tertiaryLabelColor")) (label (%ui-color "labelColor"))
                           (secondary (%ui-color "secondaryLabelColor"))
                           (out (%new "NSMutableAttributedString")))
              (dolist (piece (list (list (format nil "~(~8,'0x~)  " start) tertiary) (list hex label) (list text secondary)))
                (with-objects ((a (%attributed (first piece) `(("NSFontAttributeName" ,font)
                                                               ("NSForegroundColorAttributeName" ,(second piece))))))
                  (main out "appendAttributedString:" :void a)))
              (with-objects ((c (main cell "defaultContentConfiguration" :retained)))
                (main c "setAttributedText:" :void out)
                (main (main c "textProperties" :pointer) "setNumberOfLines:" :void 1)
                (main c "setDirectionalLayoutMargins:" :void 0d0 12d0 0d0 12d0)
                (main cell "setContentConfiguration:" :void c)))))
        cell)))

;; a long press on a line, not a tap -- a tap is too easily a scroll's -- for what can be done with it
(defun %hex-menu (hv ip)
  (multiple-value-bind (start line) (%hex-line hv (nth-value 1 (%ip ip)))
    (let ((hex (format nil "~(~{~2,'0x~^ ~}~)" (coerce line 'list))) (offset (format nil "~(~8,'0x~)" start)))
      (%menu-config nil (lambda ()
                          (let ((copy-hex (%action "Copy Hex" (lambda () (%pasteboard hex)) 0 nil))
                                (copy-offset (%action "Copy Offset" (lambda () (%pasteboard offset)) 0 nil)))
                            (with-objects ((a (%symbol-image "doc.on.doc")) (b (%symbol-image "number")))
                              (main copy-hex "setImage:" :void a)
                              (main copy-offset "setImage:" :void b))
                            (with-objects ((kids (%nsarray (list copy-hex copy-offset))) (empty (%string "")))
                              (kiln-c:objc-release copy-hex) (kiln-c:objc-release copy-offset)
                              (main (%cls "UIMenu") "menuWithTitle:children:" :retained empty kids))))))))

(defun %pasteboard (text)
  (with-objects ((s (%string text)))
    (main (main (%cls "UIPasteboard") "generalPasteboard" :pointer) "setString:" :void s)))

(defun %hex-will-show (hv ip)
  (unless (or (hexv-asked hv) (scrub-dragging (hexv-scrubber hv)))
    (let ((row (nth-value 1 (%ip ip))) (end (+ (hexv-base hv) (length (hexv-bytes hv)))))
      (cond ((and (>= row (- (%hex-lines hv) 60)) (< end (hexv-total hv)))
             (setf (hexv-asked hv) t)
             (funcall (hexv-on-want hv) 1 end))
            ((and (< row 60) (plusp (hexv-base hv)))
             (setf (hexv-asked hv) t)
             (funcall (hexv-on-want hv) 2 (hexv-base hv)))))))

;;; ---- the browser ------------------------------------------------------------------------------------------------------

(defstruct page table view path)

(defstruct nbrowser handle vc title (pages '()) pages-view
  ;; the preview
  preview-path (preview-name "") pane ql text-view viewer hex hex-path (hex-total 0) shelf-header shelf-name floating
  pane-rule shelf-tall (shelf-drag 0d0) share-button shelf-share (view-buttons '()) view-twin preview-table
  separators (edge-strips '()) qlt textt imaget hext
  ;; a drag on the preview's content
  content-drag content-scroll takeover-at started-at-top held-offset
  swipe)

(defvar *browsers* (make-hash-table) "a browser screen's handle: its NBROWSER")

(defun %browser-of (h) (gethash h *browsers*))

(defun %browser-class ()
  (kiln-c:objc-define-class
   "ModusBrowser" "NSObject"
   (list (list "numberOfPreviewItemsInPreviewController:" "q@:@"
               (lambda (xs ds) (declare (ignore ds)) (let ((b (%obj (first xs)))) (if (and b (nbrowser-preview-path b)) 1 0))))
         (list "previewController:previewItemAtIndex:" "@@:@q"
               (lambda (xs ds) (declare (ignore ds))
                 (let ((b (%obj (first xs)))) (if (and b (nbrowser-preview-path b)) (cdr (nbrowser-preview-path b)) 0))))
         (list "previewController:editingModeForPreviewItem:" "q@:@@" (lambda (xs ds) (declare (ignore xs ds)) 0))  ; disabled
         (list "gestureRecognizerShouldBegin:" "B@:@"
               (lambda (xs ds) (declare (ignore ds)) (let ((b (%obj (first xs)))) (and b (%browser-gesture-begins-p b (third xs))))))
         (list "gestureRecognizer:shouldRecognizeSimultaneouslyWithGestureRecognizer:" "B@:@@"
               (lambda (xs ds) (declare (ignore ds)) (let ((b (%obj (first xs)))) (and b (= (third xs) (nbrowser-content-drag b))))))
         (list "swiped:" "v@:@" (lambda (xs ds) (declare (ignore ds)) (let ((b (%obj (first xs)))) (when b (%browser-swiped b (third xs)))) 0))
         (list "shelfDragged:" "v@:@" (lambda (xs ds) (declare (ignore ds)) (let ((b (%obj (first xs)))) (when b (%shelf-dragged b (third xs)))) 0))
         (list "contentDragged:" "v@:@" (lambda (xs ds) (declare (ignore ds)) (let ((b (%obj (first xs)))) (when b (%content-dragged b (third xs)))) 0))
         ;; A TAP ON THE TITLE (the path): a TITLE event, for the app's menu of what to do with where it is
         (list "titleTapped:" "v@:@" (lambda (xs ds) (declare (ignore ds)) (let ((b (%obj (first xs)))) (when b (%send :title (nbrowser-handle b) 0))) 0)))
   '("QLPreviewControllerDataSource" "QLPreviewControllerDelegate" "UIGestureRecognizerDelegate")))

;; the browser's screen: it tells the browser when its bounds change (a rotation), so the pages and the pane are
;; laid out again
(defun %browser-screen-class ()
  (kiln-c:objc-define-class
   "ModusBrowserScreen" "UIViewController"
   (list (list "viewDidLayoutSubviews" "v@:"
               (lambda (xs ds) (declare (ignore ds))
                 (let ((self (first xs)))
                   (kiln-c:objc-send-super self (%browser-screen-class) "viewDidLayoutSubviews" :void)
                   (let* ((h (gethash self *screen-handles*)) (b (and h (%browser-of h)))) (when b (%browser-layout b))))
                 0)))))

(defun %browser-forget (b)
  (dolist (p (nbrowser-pages b)) (%forget-table (page-table p)))
  (remhash (nbrowser-handle b) *browsers*))

(defun %browser-swipe-leaves-p (b)
  "The system's back swipe: it leaves the browser only from its first folder, with no shelf up."
  (and (<= (length (nbrowser-pages b)) 1) (not (%shelf-shown-p b))))

(defun %browser-update-gestures (b)
  "The system's own swipe-back leaves the browser, so it is on only when there is no page to go back to."
  (let ((nav (main (nbrowser-vc b) "navigationController" :pointer)))
    (unless (zerop nav) (%nav-swipes nav (<= (length (nbrowser-pages b)) 1)))))

(defun %bview (b) (main (nbrowser-vc b) "view" :pointer))
(defun %landscape-p (b) (multiple-value-bind (x y w h) (%bounds (%bview b)) (declare (ignore x y)) (> w h)))
(defun %pane-shown-p (b) (and (nbrowser-preview-path b) (%landscape-p b)))
(defun %shelf-shown-p (b) (and (nbrowser-preview-path b) (not (%landscape-p b))))
(defun %pages-width (b) (%width (nbrowser-pages-view b)))
(defun %columns (b)
  "Side by side: in landscape the folder and its parent (one at the first folder, and one beside a preview)."
  (if (%landscape-p b) (max 1 (min (length (nbrowser-pages b)) (if (%pane-shown-p b) 1 2))) 1))

(defun %glass-button (symbol fn)
  "A round button in glass (gray before iOS 26), SYMBOL on it, doing FN: retained."
  (with-objects ((config (main (%cls "UIButtonConfiguration")
                               (if (main (%cls "UIButtonConfiguration") "respondsToSelector:" :bool (kiln-c:objc-sel "glassButtonConfiguration"))
                                   "glassButtonConfiguration" "grayButtonConfiguration")
                               :retained))
                 (image (%symbol-image symbol))
                 (action (%action "" fn 0 nil)))
    (main config "setImage:" :void image)
    (main config "setCornerStyle:" :void 4)
    (let ((b (main (%cls "UIButton") "buttonWithConfiguration:primaryAction:" :retained config action)))
      (%activate (list (%eq-const (%anchor b "widthAnchor") 44d0) (%eq-const (%anchor b "heightAnchor") 44d0)))
      b)))

(defun %make-browser ()
  (%frameworks)                                                         ; Quick Look's
  (%browser-class) (%browser-screen-class)
  (let ((screen (%new "ModusBrowserScreen" "initWithNibName:bundle:" 0 0)))
    (multiple-value-bind (sh vc) (%make-screen "" screen)
      (main (main vc "navigationItem" :pointer) "setLargeTitleDisplayMode:" :void 2)
      (let* ((o (%new "ModusBrowser")) (title (%make-title-box))
             (b (make-nbrowser :handle sh :vc vc :title title :pages-view (%new "UIView")))
             (item (main vc "navigationItem" :pointer)) (view (main vc "view" :pointer)))
        (setf (gethash o *objects*) b (gethash sh *browsers*) b)
        (main item "setTitleView:" :void (tbox-view title))
        (main item "setHidesBackButton:" :void 1)
        (with-objects ((chevron (%symbol-image "chevron.backward"))
                       (action (%action "" (lambda () (%browser-back b)) sh nil)))
          (main action "setImage:" :void chevron)
          (with-objects ((back (%new "UIBarButtonItem" "initWithPrimaryAction:" action)))
            (main item "setLeftBarButtonItem:" :void back)))
        (let ((swipe (%new "UIPanGestureRecognizer" "initWithTarget:action:" o (kiln-c:objc-sel "swiped:"))))
          (main swipe "setDelegate:" :void o)
          (main (nbrowser-pages-view b) "addGestureRecognizer:" :void swipe)
          (setf (nbrowser-swipe b) swipe))
        (main (nbrowser-pages-view b) "setClipsToBounds:" :void 1)
        (with-objects ((bg (%ui-color "systemBackgroundColor"))) (main view "setBackgroundColor:" :void bg))   ; one colour under all
        (main view "addSubview:" :void (nbrowser-pages-view b))
        (%build-pane b o)
        (let ((tv (tbox-view title)))
          (main tv "setUserInteractionEnabled:" :void 1)
          (with-objects ((tap (%new "UITapGestureRecognizer" "initWithTarget:action:" o (kiln-c:objc-sel "titleTapped:"))))
            (main tv "addGestureRecognizer:" :void tap)))
        sh))))

(defun %build-pane (b o)
  (let* ((vc (nbrowser-vc b)) (pane (%new "UIView")) (ql (%new "QLPreviewController")) (text (%new "UITextView"))
         (viewer (%make-viewer))
         (hex (%make-hex (lambda (mode offset) (%send :hexmore (nbrowser-handle b) (list mode offset)))))
         (rule (%new "UIView")) (header (%new "UIView")) (name (%new "UILabel")) (floating (%new "UIStackView"))
         (twin (%new "UIView")) (grabber (%new "UIView")))
    (setf (nbrowser-pane b) pane (nbrowser-ql b) ql (nbrowser-text-view b) text (nbrowser-viewer b) viewer
          (nbrowser-hex b) hex (nbrowser-pane-rule b) rule (nbrowser-shelf-header b) header (nbrowser-shelf-name b) name
          (nbrowser-floating b) floating (nbrowser-view-twin b) twin)
    (main pane "setHidden:" :void 1)
    (with-objects ((bg (%ui-color "systemBackgroundColor")) (sep (%ui-color "separatorColor"))
                   (black (%ui-color "blackColor")) (tertiary (%ui-color "tertiaryLabelColor")))
      (main pane "setBackgroundColor:" :void bg)
      (let ((layer (main pane "layer" :pointer)))
        (main layer "setShadowColor:" :void (main black "CGColor" :pointer))
        (main layer "setShadowRadius:" :void 18d0)
        (main layer "setShadowOffset:" :void 0d0 -2d0))
      (main rule "setBackgroundColor:" :void sep)
      (main grabber "setBackgroundColor:" :void tertiary))
    (%tamic rule)
    (main ql "setDataSource:" :void o)
    (main ql "setDelegate:" :void o)
    (main vc "addChildViewController:" :void ql)
    (let ((qv (main ql "view" :pointer))) (%tamic qv) (main pane "addSubview:" :void qv))
    (main text "setEditable:" :void 0)
    (with-objects ((mono (main (%cls "UIFont") "monospacedSystemFontOfSize:weight:" :retained 12.5d0 0d0)))
      (main text "setFont:" :void mono))
    (main text "setTextContainerInset:" :void 12d0 10d0 24d0 10d0)
    (main text "setAlwaysBounceVertical:" :void 1)
    (%tamic text)
    (main text "setHidden:" :void 1)
    (main pane "addSubview:" :void text)
    (let ((iv (iviewer-view viewer))) (%tamic iv) (main iv "setHidden:" :void 1) (main pane "addSubview:" :void iv))
    (let ((hv (hexv-view hex))) (%tamic hv) (main hv "setHidden:" :void 1) (main pane "addSubview:" :void hv))
    (main pane "addSubview:" :void rule)
    (main ql "didMoveToParentViewController:" :void vc)
    ;; landscape's floating buttons
    (let ((share (%glass-button "square.and.arrow.up" (lambda () (%share-preview b))))
          (view-button (%glass-button "eye" (lambda ())))
          (close (%glass-button "xmark" (lambda () (%close-preview b t)))))
      (setf (nbrowser-share-button b) share)
      (push view-button (nbrowser-view-buttons b))
      (dolist (x (list view-button share close)) (main floating "addArrangedSubview:" :void x))
      (kiln-c:objc-release close))
    (main floating "setSpacing:" :void 10d0)
    (%tamic floating)
    (main pane "addSubview:" :void floating)
    ;; portrait's header: the grabber, then close, the view button, the name, share -- the drag handle for the shelf
    (main (main grabber "layer" :pointer) "setCornerRadius:" :void 2.5d0)
    (%tamic grabber)
    (with-objects ((f (%style-font "UIFontTextStyleHeadline"))) (main name "setFont:" :void f))
    (main name "setTextAlignment:" :void 1)
    (main name "setLineBreakMode:" :void 5)
    (let ((shelf-share (%glass-button "square.and.arrow.up" (lambda () (%share-preview b))))
          (shelf-view (%glass-button "eye" (lambda ())))
          (close (%glass-button "xmark" (lambda () (%close-preview b t)))))
      (setf (nbrowser-shelf-share b) shelf-share)
      (push shelf-view (nbrowser-view-buttons b))
      ;; and its twin on the right, empty, so the name stays in the middle
      (let ((c (%eq-const (%anchor twin "widthAnchor") 44d0))) (main c "setActive:" :void 1) (kiln-c:objc-release c))
      (with-objects ((items (%nsarray (list close shelf-view name twin shelf-share))))
        (let ((row (%new "UIStackView" "initWithArrangedSubviews:" items)))
          (main row "setAlignment:" :void 3)
          (main row "setSpacing:" :void 8d0)
          (%tamic row)
          (%tamic header)
          (main header "addSubview:" :void grabber)
          (main header "addSubview:" :void row)
          (main pane "addSubview:" :void header)
          (with-objects ((drag (%new "UIPanGestureRecognizer" "initWithTarget:action:" o (kiln-c:objc-sel "shelfDragged:"))))
            (main header "addGestureRecognizer:" :void drag))
          (let ((content-drag (%new "UIPanGestureRecognizer" "initWithTarget:action:" o (kiln-c:objc-sel "contentDragged:"))))
            (main content-drag "setDelegate:" :void o)
            (main pane "addGestureRecognizer:" :void content-drag)
            (setf (nbrowser-content-drag b) content-drag))
          (let* ((qv (main ql "view" :pointer)) (iv (iviewer-view viewer)) (hv (hexv-view hex))
                 (qlt (%eq (%anchor qv "topAnchor") (%anchor pane "topAnchor")))
                 (textt (%eq (%anchor text "topAnchor") (%anchor pane "topAnchor")))
                 (imaget (%eq (%anchor iv "topAnchor") (%anchor pane "topAnchor")))
                 (hext (%eq (%anchor hv "topAnchor") (%anchor pane "topAnchor")))
                 (safe (main pane "safeAreaLayoutGuide" :pointer)))
            (setf (nbrowser-qlt b) (kiln-c:objc-retain qlt) (nbrowser-textt b) (kiln-c:objc-retain textt)
                  (nbrowser-imaget b) (kiln-c:objc-retain imaget) (nbrowser-hext b) (kiln-c:objc-retain hext))
            (%activate
             (list qlt textt imaget hext
                   (%eq (%anchor hv "bottomAnchor") (%anchor pane "bottomAnchor"))
                   (%eq (%anchor hv "leadingAnchor") (%anchor pane "leadingAnchor"))
                   (%eq (%anchor hv "trailingAnchor") (%anchor pane "trailingAnchor"))
                   (%eq (%anchor iv "bottomAnchor") (%anchor safe "bottomAnchor"))
                   (%eq (%anchor iv "leadingAnchor") (%anchor pane "leadingAnchor"))
                   (%eq (%anchor iv "trailingAnchor") (%anchor pane "trailingAnchor"))
                   (%eq (%anchor text "bottomAnchor") (%anchor pane "bottomAnchor"))
                   (%eq (%anchor text "leadingAnchor") (%anchor pane "leadingAnchor"))
                   (%eq (%anchor text "trailingAnchor") (%anchor pane "trailingAnchor"))
                   (%eq (%anchor qv "bottomAnchor") (%anchor pane "bottomAnchor"))
                   (%eq (%anchor qv "leadingAnchor") (%anchor pane "leadingAnchor"))
                   (%eq (%anchor qv "trailingAnchor") (%anchor pane "trailingAnchor"))
                   (%eq (%anchor rule "topAnchor") (%anchor pane "topAnchor"))
                   (%eq (%anchor rule "bottomAnchor") (%anchor pane "bottomAnchor"))
                   (%eq (%anchor rule "leadingAnchor") (%anchor pane "leadingAnchor"))
                   (%eq-const (%anchor rule "widthAnchor")
                              (/ 1d0 (main (main (%cls "UIScreen") "mainScreen" :pointer) "scale" :double)))
                   (%eq (%anchor floating "topAnchor") (%anchor pane "topAnchor") 10)
                   (%eq (%anchor floating "trailingAnchor") (%anchor safe "trailingAnchor") -10)
                   (%eq (%anchor header "topAnchor") (%anchor pane "topAnchor"))
                   (%eq (%anchor header "leadingAnchor") (%anchor pane "leadingAnchor"))
                   (%eq (%anchor header "trailingAnchor") (%anchor pane "trailingAnchor"))
                   (%eq-const (%anchor header "heightAnchor") 64d0)
                   (%eq (%anchor grabber "topAnchor") (%anchor header "topAnchor") 6)
                   (%eq (%anchor grabber "centerXAnchor") (%anchor header "centerXAnchor"))
                   (%eq-const (%anchor grabber "widthAnchor") 36d0)
                   (%eq-const (%anchor grabber "heightAnchor") 5d0)
                   (%eq (%anchor row "leadingAnchor") (%anchor header "leadingAnchor") 12)
                   (%eq (%anchor row "trailingAnchor") (%anchor header "trailingAnchor") -12)
                   (%eq (%anchor row "topAnchor") (%anchor grabber "bottomAnchor") 4))))
          (kiln-c:objc-release row)))
      (kiln-c:objc-release close))
    (main (main vc "view" :pointer) "addSubview:" :void pane)
    (%set-views b '() 0)))

(defun %set-views (b views current)
  "The view button: a menu of the ways to show the file (VIEWS: (title symbol) each), the one shown checked and its
   symbol on the button.  A choice is a VIEWAS event with its index.  Fewer than two: no button."
  (let ((shown (> (length views) 1)))
    (main (nbrowser-view-twin b) "setHidden:" :void (if shown 0 1))
    (dolist (button (nbrowser-view-buttons b))
      (main button "setHidden:" :void (if shown 0 1))
      (with-objects ((config (main button "configuration" :retained))
                     (image (%symbol-image (if (< -1 current (length views)) (second (nth current views)) "eye"))))
        (main config "setImage:" :void image)
        (main button "setConfiguration:" :void config))
      (let ((actions (loop for (title symbol) in views for i from 0
                           collect (let ((a (%action title :viewas (nbrowser-handle b) i)))
                                     (with-objects ((image (%symbol-image symbol))) (main a "setImage:" :void image))
                                     (when (= i current) (main a "setState:" :void 1))
                                     a))))
        (with-objects ((kids (%nsarray actions)) (title (%string "View As")))
          (mapc #'kiln-c:objc-release actions)
          (with-objects ((menu (main (%cls "UIMenu") "menuWithTitle:children:" :retained title kids)))
            (main button "setMenu:" :void menu))))
      (main button "setShowsMenuAsPrimaryAction:" :void 1))))

;;; layout

(defun %shelf-height (b)
  (multiple-value-bind (x y w h) (%bounds (%bview b))
    (declare (ignore x y w))
    (if (nbrowser-shelf-tall b)
        (- h (%safe-top b) 8)
        (fround (* h 0.5d0)))))

(defun %safe-top (b) (first (multiple-value-list (main (%bview b) "safeAreaInsets" :doubles))))
(defun %safe-bottom (b) (third (multiple-value-list (main (%bview b) "safeAreaInsets" :doubles))))

(defun %browser-layout (b)
  (multiple-value-bind (bx by bw bh) (%bounds (%bview b))
    (declare (ignore bx by))
    (let ((top (%safe-top b)) (pv (nbrowser-pages-view b)) (pane (nbrowser-pane b)))
      (cond ((%pane-shown-p b)
             (let ((list-width (fround (* bw 0.5d0))))              ; two even columns: the folder, the preview
               (%frame pv 0 0 list-width bh)
               (%frame pane list-width top (- bw list-width) (- bh top))))
            ((%landscape-p b)
             (%frame pv 0 0 bw bh)
             (%frame pane bw top (* bw 0.5d0) (- bh top)))
            (t
             (%frame pv 0 0 bw bh)
             ;; edge to edge, from the bottom of the screen
             (let* ((h (%shelf-height b)) (drag (nbrowser-shelf-drag b))
                    (y (if (%shelf-shown-p b) (+ (- bh h) (max drag (- (- bh h top 8)))) (+ bh 20))))
               (%frame pane 0 y bw (+ h (max 0 (- drag)))))))
      (%style-pane b)
      ;; what the shelf covers, the list can scroll out from under -- and its scroll bar goes while the shelf is up
      (let ((cover (if (%shelf-shown-p b) (- (%shelf-height b) (%safe-bottom b)) 0d0)))
        (dolist (p (nbrowser-pages b))
          (let ((tb (%table-of (page-table p))))
            (when tb
              (unless (eq (ntable-scrubbable tb) (not (%shelf-shown-p b))) (%set-scrubbable tb (not (%shelf-shown-p b))))
              (when (> (abs (- (ntable-cover tb) cover)) 1) (%set-cover tb cover))))))
      (%layout-pages b))))

(defun %style-pane (b)
  "Portrait: a shelf from the screen's edges and bottom -- its top corners rounded, a shadow above it, a grabber and its
   header.  Landscape: a column like the others, a rule beside it and its buttons floating."
  (let* ((shelf (not (%landscape-p b))) (layer (main (nbrowser-pane b) "layer" :pointer)))
    (main layer "setCornerRadius:" :void (if shelf 28d0 0d0))
    (main layer "setMaskedCorners:" :void 3)                               ; the top two
    (main layer "setCornerCurve:" :void (kiln-c:c-variable "kCACornerCurveContinuous"))
    (main layer "setShadowOpacity:" :void (if shelf 0.16 0.0))
    (main (nbrowser-shelf-header b) "setHidden:" :void (if shelf 0 1))
    (main (nbrowser-floating b) "setHidden:" :void (if shelf 1 0))
    (main (nbrowser-pane-rule b) "setHidden:" :void (if shelf 1 0))
    (dolist (c (list (nbrowser-qlt b) (nbrowser-textt b) (nbrowser-imaget b) (nbrowser-hext b)))
      (main c "setConstant:" :void (if shelf 64d0 0d0)))))

(defun %layout-pages (b)
  "The pages where they go: the last COLUMNS of them side by side, the rest hidden to the left; the rule between them;
   the rows that opened what is beside them marked; the bar's title over them."
  (let* ((n (%columns b)) (pv (nbrowser-pages-view b)) (w (/ (%pages-width b) n)) (h (%height pv))
         (pages (nbrowser-pages b)) (count (length pages)))
    (loop for p in pages for i from 0
          do (let ((slot (- i (- count n))))
               (%frame (page-view p) (if (>= slot 0) (* slot w) (- w)) 0 w h)
               (main (page-view p) "setHidden:" :void (if (< slot 0) 1 0))
               (let ((tb (%table-of (page-table p))))
                 (when tb
                   ;; its header laid out for the width it has now: a page's rows can come before its first layout
                   (when (and (ntable-search-bar tb) (> (abs (- (ntable-header-width tb) w)) 1)) (%layout-header tb))
                   (%mark tb (or (< i (1- count)) (eql (page-table p) (nbrowser-preview-table b))))))))
    (unless (nbrowser-separators b)
      (let ((line (%new "UIView")))
        (with-objects ((sep (%ui-color "separatorColor"))) (main line "setBackgroundColor:" :void sep))
        (main pv "addSubview:" :void line)
        (setf (nbrowser-separators b) (list line))))
    (loop for line in (nbrowser-separators b) for k from 0
          do (%frame line (* (1+ k) w) 0 (/ 1d0 (main (main (%cls "UIScreen") "mainScreen" :pointer) "scale" :double)) h)
             (main line "setAlpha:" :void (if (< (1+ k) n) 1d0 0d0))
             (main pv "bringSubviewToFront:" :void line))
    (%layout-browser-title b)
    (%layout-edges b)))

;; THE BAR'S FROSTED EDGE over every page that shows, not only the first: the bar tracks the page on top, and -- iOS 26
;; -- each page that shows has a strip of its own over its top edge, the width of its column, asking for the same.
(defun %layout-edges (b)
  (let ((vc (nbrowser-vc b)) (top (car (last (nbrowser-pages b)))))
    (when (and top (main (page-view top) "isKindOfClass:" :bool (%cls "UIScrollView"))
               (/= (main vc "contentScrollViewForEdge:" :pointer 1) (page-view top)))
      (main vc "setContentScrollView:forEdge:" :void (page-view top) 1))
    (when (plusp (%cls "UIScrollEdgeElementContainerInteraction"))
      (let ((live (mapcar #'page-table (nbrowser-pages b))))
        (setf (nbrowser-edge-strips b)
              (remove-if (lambda (e) (unless (member (car e) live)
                                       (main (cdr e) "removeFromSuperview" :void) (kiln-c:objc-release (cdr e)) t))
                         (nbrowser-edge-strips b))))
      (dolist (p (nbrowser-pages b))
        (let ((strip (or (cdr (assoc (page-table p) (nbrowser-edge-strips b)))
                         (let ((v (%new "UIView")) (mark (%new "UIView"))
                               (interaction (%new "UIScrollEdgeElementContainerInteraction")))
                           (main v "setUserInteractionEnabled:" :void 0)
                           (main mark "setAutoresizingMask:" :void 18)
                           (main v "addSubview:" :void mark)
                           (kiln-c:objc-release mark)
                           (main interaction "setScrollView:" :void (page-view p))
                           (main interaction "setEdge:" :void 1)           ; top
                           (main v "addInteraction:" :void interaction)
                           (kiln-c:objc-release interaction)
                           (main (%bview b) "addSubview:" :void v)
                           (push (cons (page-table p) v) (nbrowser-edge-strips b))
                           v))))
          (multiple-value-bind (fx fy fw fh) (%frame-of (page-view p))
            (multiple-value-bind (cx cy cw) (main (%bview b) "convertRect:fromView:" :doubles fx fy fw fh (nbrowser-pages-view b))
              (declare (ignore cy))
              (%frame strip cx 0 cw (%safe-top b))))
          (let ((mark (first (%items strip "subviews"))))
            (when mark (multiple-value-call #'%frame mark (%bounds strip))))
          (main strip "setHidden:" :void (if (main (page-view p) "isHidden" :bool) 1 0))
          (main (%bview b) "bringSubviewToFront:" :void strip)))
      (unless (main (nbrowser-pane b) "isHidden" :bool) (main (%bview b) "bringSubviewToFront:" :void (nbrowser-pane b))))))

(defun %layout-browser-title (b)
  "The path -- or, in landscape with columns, each one's folder over it.  Not in portrait: there the bar's buttons take
   most of the room over the right-hand column, and the path says it better."
  (let* ((title (nbrowser-title b)) (tv (tbox-view title)) (pages (nbrowser-pages b)))
    (if (not (and (%landscape-p b) (or (> (%columns b) 1) (%pane-shown-p b)) (plusp (main tv "window" :pointer)) pages))
        (progn (%title-segments title '()) (%title-span title nil))
        (let* ((n (%columns b)) (w (/ (%pages-width b) n)) (items '()) (tw (%width tv)) (th (%height tv)))
          (%title-span title nil)
          (flet ((span (x width from)
                   (multiple-value-bind (cx cy cw) (main tv "convertRect:fromView:" :doubles x 0d0 width 1d0 from)
                     (declare (ignore cy))
                     (let ((lo (max cx 4)) (hi (min (+ cx cw) (- tw 4))))
                       (and (> (- hi lo) 24) (list lo 0 (- hi lo) th))))))
            (dotimes (slot n)
              (let* ((p (nth (+ (- (length pages) n) slot) pages))
                     (rect (span (+ (* slot w) 8) (- w 16) (nbrowser-pages-view b))))
                (when rect
                  (push (list (or (car (last (page-path p))) "/") rect (and (= slot (1- n)) (not (%pane-shown-p b)))) items)
                  ;; the server's name, under the folder on top
                  (when (= slot (1- n)) (setf (tbox-span title) rect)))))
            (when (%pane-shown-p b)
              (multiple-value-bind (px py pw) (%frame-of (nbrowser-pane b))
                (declare (ignore py))
                (let ((rect (span (+ px 8) (- pw 16) (%bview b))))
                  (when rect (push (list (nbrowser-preview-name b) rect t) items))))))
          (main tv "setNeedsLayout" :void)
          (%title-segments title (nreverse items))))))

;;; the preview

(defun %read-text (path &key tail)
  "A text file's contents to show: UTF-8 (Latin-1 if it is not), the first 2 MB -- or with TAIL its last (a program's
   output: what it says last matters most)."
  (handler-case
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (let* ((size (file-length in)) (cap 2000000))
          (when (and tail (> size cap)) (file-position in (- size cap)))
          (let* ((buf (make-array (min cap size) :element-type '(unsigned-byte 8)))
                 (n (read-sequence buf in)))
            (handler-case (seal:utf8-decode buf :end n)
              (error () (map 'string #'code-char (subseq buf 0 n)))))))
    (error () "")))

(defun %read-bytes (path)
  (handler-case
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (let ((buf (make-array (file-length in) :element-type '(unsigned-byte 8))))
          (read-sequence buf in)
          buf))
    (error () (make-array 0 :element-type '(unsigned-byte 8)))))

(defun %show-preview (b path name kind)
  "PATH, named NAME, in the pane: KIND 0 Quick Look, 1 text, 2 an image, 3 a hex dump, 4 Markdown, 5 a log."
  (let ((opening (null (nbrowser-preview-path b))) (text (nbrowser-text-view b)))
    (when (nbrowser-preview-path b) (kiln-c:objc-release (cdr (nbrowser-preview-path b))))
    (setf (nbrowser-preview-path b) (cons path (%url path)) (nbrowser-preview-name b) name)
    (%set-text (nbrowser-shelf-name b) name)
    (setf (nbrowser-preview-table b) (and (nbrowser-pages b) (page-table (car (last (nbrowser-pages b))))))
    (let ((tb (and (nbrowser-preview-table b) (%table-of (nbrowser-preview-table b))))) (when tb (%mark tb t)))
    (main text "setHidden:" :void (if (member kind '(1 4 5)) 0 1))
    (main (iviewer-view (nbrowser-viewer b)) "setHidden:" :void (if (= kind 2) 0 1))
    (main (hexv-view (nbrowser-hex b)) "setHidden:" :void (if (= kind 3) 0 1))
    (main (main (nbrowser-ql b) "view" :pointer) "setHidden:" :void (if (= kind 0) 0 1))
    ;; a hex dump's local copy, or a file's beginning shown as text, is only part of it: nothing to share
    (let ((part (or (= kind 3) (let ((dot (position #\. path :from-end t))) (and dot (string= (subseq path (1+ dot)) "part"))))))
      (main (nbrowser-share-button b) "setHidden:" :void (if part 1 0))
      (main (nbrowser-shelf-share b) "setAlpha:" :void (if part 0d0 1d0))
      (main (nbrowser-shelf-share b) "setUserInteractionEnabled:" :void (if part 0 1)))
    (flet ((mono ()
             (main text "setTextContainerInset:" :void 12d0 10d0 24d0 10d0)
             (with-objects ((f (main (%cls "UIFont") "monospacedSystemFontOfSize:weight:" :retained 12.5d0 0d0))
                            (label (%ui-color "labelColor")))
               (main text "setFont:" :void f)
               (main text "setTextColor:" :void label)))
           (to-top () (main text "setContentOffset:animated:" :void 0d0 (- (%inset-top text)) 0)))
      (case kind
        (3 (setf (nbrowser-hex-path b) path)
         (%hex-start (nbrowser-hex b) (%read-bytes path) (nbrowser-hex-total b)))
        (4 ;; a page: wider margins than the code view's, and type a size up
         (main text "setTextContainerInset:" :void 18d0 24d0 40d0 24d0)
         (with-objects ((body (%style-font "UIFontTextStyleBody")))
           (with-objects ((bigger (main body "fontWithSize:" :retained (1+ (main body "pointSize" :double)))))
             (with-objects ((md (%markdown (%read-text path) bigger))) (main text "setAttributedText:" :void md))))
         (to-top))
        (1 (mono) (%set-text text (%read-text path)) (to-top))
        (5 ;; output as it comes: its end, and kept in view as it grows -- unless scrolled up to read
         (let ((following (or opening (zerop (length (%text-of text "text")))
                              (>= (+ (%offset-y text) (%height text)) (- (%content-height text) 40)))))
           (mono)
           (%set-text text (%read-text path :tail t))
           (when following
             (main text "layoutIfNeeded" :void)
             (main text "setContentOffset:animated:" :void 0d0
                   (max (- (%inset-top text)) (+ (- (%content-height text) (%height text)) (%inset-bottom text))) 0))))
        (2 (with-objects ((s (%string path)))
             (with-objects ((image (main (%cls "UIImage") "imageWithContentsOfFile:" :retained s)))
               (%viewer-image (nbrowser-viewer b) image))))
        (t (main (nbrowser-ql b) "reloadData" :void)
           (main (nbrowser-ql b) "refreshCurrentPreviewItem" :void))))
    (if (not opening)
        (%layout-browser-title b)                                          ; another file: the same shelf, new contents
        (let ((keep (nbrowser-preview-path b)))
          (setf (nbrowser-shelf-tall b) nil (nbrowser-shelf-drag b) 0d0 (nbrowser-preview-path b) nil)
          (%browser-layout b)                                              ; from below the screen (or past its edge)...
          (main (nbrowser-pane b) "setHidden:" :void 0)
          (setf (nbrowser-preview-path b) keep)
          (%animate 0.42 (lambda () (%browser-layout b)) :spring 0.9d0)))))  ; ...to where it rests

(defun %close-preview (b by-user &optional (flick 0d0))
  (when (nbrowser-preview-path b)
    (kiln-c:objc-release (cdr (nbrowser-preview-path b)))
    (setf (nbrowser-preview-path b) nil (nbrowser-preview-table b) nil)
    (%animate 0.3 (lambda () (%browser-layout b)) :spring 1d0 :velocity (max 0d0 (min (/ flick 1000) 4d0))
              :completion (lambda (finished)
                            (declare (ignore finished))
                            (unless (nbrowser-preview-path b)
                              (main (nbrowser-pane b) "setHidden:" :void 1)
                              (setf (nbrowser-shelf-drag b) 0d0))))
    (when by-user (%send :previewed (nbrowser-handle b)))))

(defun %share-preview (b)
  (let ((p (nbrowser-preview-path b)))
    (when p
      (with-objects ((items (%nsarray (list (cdr p)))))
        (let ((sheet (%new "UIActivityViewController" "initWithActivityItems:applicationActivities:" items 0)))
          (let ((pop (main sheet "popoverPresentationController" :pointer)))
            (unless (zerop pop) (main pop "setSourceView:" :void (or (nbrowser-share-button b) (nbrowser-pane b)))))
          (main (nbrowser-vc b) "presentViewController:animated:completion:" :void sheet 1 0)
          (kiln-c:objc-release sheet))))))

;;; the shelf follows the finger; let go, and it springs to the nearer of its two heights -- or away, dragged down far
;;; enough or flicked.  Above its tall height it resists.

(defun %pan (g view)
  "G's translation and velocity in VIEW, vertically: (values dy vy) -- and horizontally after."
  (multiple-value-bind (tx ty) (main g "translationInView:" :doubles view)
    (multiple-value-bind (vx vy) (main g "velocityInView:" :doubles view)
      (values ty vy tx vx))))

(defun %shelf-dragged (b g)
  (multiple-value-bind (dy v) (%pan g (%bview b))
    (case (main g "state" :s64)
      (2 (setf (nbrowser-shelf-drag b) (if (> dy 0) dy (if (nbrowser-shelf-tall b) (/ dy 4) dy)))
       (%browser-layout b))
      ((3 4) (%release-shelf b dy v)))))

(defun %release-shelf (b dy v)
  "Let go after a drag of DY at speed V: the nearer height, or away."
  (let ((h (%shelf-height b)))
    (cond ((or (> dy (* h 0.3)) (> v 900))
           (if (and (nbrowser-shelf-tall b) (< dy (* h 0.6)) (< v 1800))
               (setf (nbrowser-shelf-tall b) nil)
               (return-from %release-shelf (%close-preview b t v))))
          ((and (not (nbrowser-shelf-tall b)) (or (< dy -60) (< v -700)))
           (setf (nbrowser-shelf-tall b) t)))
    (setf (nbrowser-shelf-drag b) 0d0)
    (%animate 0.45 (lambda () (%browser-layout b)) :spring 0.85d0 :velocity (max 0d0 (min (/ (abs v) 1000) 4d0)))))

;; A DRAG ON THE PREVIEW ITSELF, as a sheet's content does: it scrolls the content while the content can scroll; at the
;; content's top, down moves the shelf (and up grows it, while it is not yet tall).  It runs beside the content's own
;; scrolling, taking over from it -- the content held where it was -- when it moves the shelf.

(defun %vertical-scroll-view (b x y)
  "The scroll view under the finger that scrolls up and down -- not the one that pages between items."
  (let ((pane (nbrowser-pane b)))
    (loop for v = (main pane "hitTest:withEvent:" :pointer x y 0) then (main v "superview" :pointer)
          until (or (zerop v) (= v pane))
          when (and (main v "isKindOfClass:" :bool (%cls "UIScrollView")) (not (main v "isPagingEnabled" :bool)))
            return v
          finally (return nil))))

(defun %at-top-p (s)
  "Nothing above to scroll back to: at the top, or content that fits and so does not scroll at all."
  (or (null s)
      (let ((room (- (%height s) (%inset-top s) (%inset-bottom s))))
        (or (<= (%content-height s) (1+ room)) (<= (%offset-y s) (1+ (- (%inset-top s))))))))

(defun %content-dragged (b g)
  (when (%shelf-shown-p b)
    (let ((dy (%pan g (%bview b))))
      (case (main g "state" :s64)
        (1 (multiple-value-bind (x y) (main g "locationInView:" :doubles (nbrowser-pane b))
             (setf (nbrowser-content-scroll b) (%vertical-scroll-view b x y)))
         (setf (nbrowser-started-at-top b) (%at-top-p (nbrowser-content-scroll b)) (nbrowser-takeover-at b) nil))
        (2 ;; the shelf takes the drag: from the start, if the content began at its top (down moves it, up grows it);
           ;; or, scrolled down, once the content has come back to its top and the drag goes on down
         (let ((s (nbrowser-content-scroll b)))
           (when (and (null (nbrowser-takeover-at b))
                      (if (nbrowser-started-at-top b) (or (> dy 0) (not (nbrowser-shelf-tall b))) (and (> dy 0) (%at-top-p s))))
             (setf (nbrowser-takeover-at b) (if (nbrowser-started-at-top b) 0d0 dy))
             (when s                                                   ; the content lets go: no scroll, no momentum
               (let ((pan (main s "panGestureRecognizer" :pointer)))
                 (main pan "setEnabled:" :void 0) (main pan "setEnabled:" :void 1))
               (setf (nbrowser-held-offset b) (multiple-value-list (main s "contentOffset" :doubles)))))
           (let ((t0 (nbrowser-takeover-at b)))
             (when t0
               (let ((d (- dy t0)))
                 (setf (nbrowser-shelf-drag b) (if (> d 0) d (if (nbrowser-shelf-tall b) (/ d 4) d))))
               (when (and s (nbrowser-held-offset b))
                 (main s "setContentOffset:" :void (first (nbrowser-held-offset b)) (second (nbrowser-held-offset b))))
               (%browser-layout b)))))
        ((3 4)
         (let ((t0 (nbrowser-takeover-at b)))
           (when t0 (%release-shelf b (- dy t0) (nth-value 1 (%pan g (%bview b))))))
         (setf (nbrowser-takeover-at b) nil (nbrowser-content-scroll b) nil (nbrowser-held-offset b) nil))))))

;;; swiping back: a swipe to the right, anywhere on the list, goes back up -- following the finger in portrait, as the
;;; system's own swipe-back does; to the left is the rows' own (their actions)

(defun %browser-gesture-begins-p (b g)
  (if (= g (nbrowser-content-drag b))
      (let* ((s (scrub-view (hexv-scrubber (nbrowser-hex b)))))
        (and (not (and (not (main s "isHidden" :bool))
                       (multiple-value-bind (x y) (main g "locationInView:" :doubles s)
                         (multiple-value-bind (bx by bw bh) (%bounds s)
                           (declare (ignore bx by)) (and (<= 0 x bw) (<= 0 y bh))))))
             (multiple-value-bind (vx vy) (main g "velocityInView:" :doubles (%bview b))
               (and (%shelf-shown-p b) (> (abs vy) (abs vx))))))
      (and (> (length (nbrowser-pages b)) 1)
           (multiple-value-bind (vx vy) (main g "velocityInView:" :doubles (nbrowser-pages-view b))
             (and (> vx 0) (> vx (* 1.5 (abs vy))))))))

(defun %add-shadow (v)
  (let ((layer (main v "layer" :pointer)))
    (with-objects ((black (%ui-color "blackColor"))) (main layer "setShadowColor:" :void (main black "CGColor" :pointer)))
    (main layer "setShadowOpacity:" :void 0.12)
    (main layer "setShadowRadius:" :void 8d0)
    (main layer "setShadowOffset:" :void -2d0 0d0)))

(defun %no-shadow (v) (main (main v "layer" :pointer) "setShadowOpacity:" :void 0.0))
(defun %set-x (v x) (multiple-value-bind (fx fy fw fh) (%frame-of v) (declare (ignore fx)) (%frame v x fy fw fh)))

(defun %browser-swiped (b g)
  (let ((pages (nbrowser-pages b)))
    (when (> (length pages) 1)
      (let* ((pv (nbrowser-pages-view b))
             (dx (max 0d0 (nth-value 2 (%pan g pv))))
             (top (page-view (car (last pages)))) (below (page-view (car (last pages 2))))
             (width (%pages-width b)) (single (= 1 (%columns b)))
             (home (if single 0d0 (/ (* (1- (%columns b)) width) (%columns b)))))   ; the top page's resting x
        (case (main g "state" :s64)
          (1 (when (main top "isKindOfClass:" :bool (%cls "UITableView"))    ; the list stops scrolling: this is a swipe
               (let ((pan (main top "panGestureRecognizer" :pointer)))
                 (main pan "setEnabled:" :void 0) (main pan "setEnabled:" :void 1)))
           (when single
             (multiple-value-call #'%frame below (%bounds pv))
             (%set-x below (* width -0.3d0))
             (main below "setHidden:" :void 0))
           (%add-shadow top))
          (2 (%set-x top (+ home dx))
           (when single (%set-x below (+ (* width -0.3d0) (* dx 0.3d0)))))
          (t (if (and (= 3 (main g "state" :s64))
                      (or (> dx (* 0.35 (%width top))) (> (nth-value 3 (%pan g pv)) 600)))
                 (%browser-back b dx)
                 ;; not far enough: back where it was
                 (%animate 0.25 (lambda ()
                                  (%set-x top home)
                                  (when single (%set-x below (* width -0.3d0))))
                           :options (ash 2 16)                         ; ease out
                           :completion (lambda (finished) (declare (ignore finished)) (%no-shadow top) (%layout-pages b))))))))))

;;; pages

(defun %show-path (b path)
  "The title changes where it is: a cross-fade, no travel."
  (let ((label (tbox-label (nbrowser-title b))))
    (with-objects ((s (%path-string path)))
      (%cross-fade label 0.2 (lambda () (main label "setAttributedText:" :void s)))))
  (%title-fit (nbrowser-title b))
  (%set-text (nbrowser-vc b) (car (last path)) "setTitle:")
  (%layout-browser-title b))

(defun %browser-push (b th page path)
  (multiple-value-call #'%frame page (%bounds (nbrowser-pages-view b)))
  (let ((below (and (nbrowser-pages b) (page-view (car (last (nbrowser-pages b)))))) (width (%pages-width b)))
    (setf (nbrowser-pages b) (append (nbrowser-pages b) (list (make-page :table th :view page :path path))))
    (main (nbrowser-pages-view b) "addSubview:" :void page)
    (%show-path b path)
    (%browser-update-gestures b)
    (cond ((or (null below) (zerop (main (%bview b) "window" :pointer)))    ; the first, or not on screen yet
           (%layout-pages b))
          ((> (%columns b) 1)
           ;; a column more: it comes in at the right, and the columns make room
           (%frame page width 0 (/ width (%columns b)) (%height (nbrowser-pages-view b)))
           (%animate 0.3 (lambda () (%layout-pages b)) :options (ash 2 16)))
          (t
           ;; one at a time: it slides in over the one before, which gives way a little to the left
           (multiple-value-call #'%frame below (%bounds (nbrowser-pages-view b)))
           (main below "setHidden:" :void 0)
           (%set-x page width)
           (%add-shadow page)
           (%animate 0.35 (lambda () (%set-x page 0) (%set-x below (* width -0.3d0)))
                     :options (ash 2 16)
                     :completion (lambda (finished) (declare (ignore finished)) (%no-shadow page) (%layout-pages b)))))))

(defun %page-gone (p)
  (main (page-view p) "removeFromSuperview" :void)
  (%forget-table (page-table p))
  (%send :pop (page-table p)))

(defun %browser-pop-to (b th)
  "Back to the page whose table is TH: those after it go (a POP for each), as a tap in an earlier column does."
  (let ((i (position th (nbrowser-pages b) :key #'page-table)))
    (when (and i (< i (1- (length (nbrowser-pages b)))))
      (let ((gone (nthcdr (1+ i) (nbrowser-pages b))))
        (setf (nbrowser-pages b) (subseq (nbrowser-pages b) 0 (1+ i)))
        (when (member (nbrowser-preview-table b) gone :key #'page-table) (setf (nbrowser-preview-table b) nil))
        (%show-path b (page-path (car (last (nbrowser-pages b)))))
        (%browser-update-gestures b)
        (%animate 0.25 (lambda ()
                         (dolist (p gone) (main (page-view p) "setAlpha:" :void 0d0))
                         (%layout-pages b))
                  :options (ash 2 16)
                  :completion (lambda (finished) (declare (ignore finished)) (mapc #'%page-gone gone)))))))

(defun %browser-back (b &optional dx)
  (let ((pages (nbrowser-pages b)))
    (if (<= (length pages) 1)
        (progn
          (%close-preview b t)                                     ; the sheet goes with the screen that shows it
          (let ((nav (main (nbrowser-vc b) "navigationController" :pointer)))
            (unless (zerop nav) (main nav "popViewControllerAnimated:" :pointer 1))))
        (let* ((top (car (last pages))) (width (%pages-width b)))
          (setf (nbrowser-pages b) (butlast pages))
          (when (eql (nbrowser-preview-table b) (page-table top)) (setf (nbrowser-preview-table b) nil))
          (%show-path b (page-path (car (last (nbrowser-pages b)))))
          (%browser-update-gestures b)
          (if (= 1 (%columns b))
              ;; one at a time: it slides off (from where a swipe has it), the one under it back from the left
              (let ((below (page-view (car (last (nbrowser-pages b))))))
                (multiple-value-call #'%frame below (%bounds (nbrowser-pages-view b)))
                (main below "setHidden:" :void 0)
                (%set-x below (+ (* width -0.3d0) (* (or dx 0) 0.3d0)))
                (%set-x (page-view top) (or dx 0))
                (%add-shadow (page-view top))
                (%animate 0.3 (lambda () (%set-x (page-view top) width) (%set-x below 0))
                          :options (ash 2 16)
                          :completion (lambda (finished) (declare (ignore finished))
                                        (%no-shadow (page-view top)) (%page-gone top) (%layout-pages b))))
              ;; a column less: it leaves to the right, and the columns spread again
              (%animate 0.3 (lambda ()
                              (%set-x (page-view top) width)
                              (main (page-view top) "setAlpha:" :void 0d0)
                              (%layout-pages b))
                        :options (ash 2 16)
                        :completion (lambda (finished) (declare (ignore finished))
                                      (%no-shadow (page-view top)) (%page-gone top))))))))

;;; ---- the calls ---------------------------------------------------------------------------------------------------------

(defun %path-term (p n) (remove-if-not #'stringp (let ((term (%term p n))) (if (listp term) term '()))))

(defui "app_browser" () (%make-browser))

(defui "app_browser_push" (h p n plain)
  (let ((b (%browser-of h)))
    (if (not b)
        0
        (let ((tb (multiple-value-call #'%make-table (/= plain 0) (%bounds (%bview b)))))
          (%enable-search tb)
          (%browser-push b (ntable-handle tb) (ntable-table tb) (%path-term p n))
          (ntable-handle tb)))))

(defui "app_browser_preview" (h pp pn np nn kind)
  (let ((b (%browser-of h)))
    (if b (progn (%show-preview b (%text pp pn) (%text np nn) (if (<= 0 kind 5) kind 0)) 1) 0)))

(defui "app_browser_subtitle" (h p n)
  (let ((b (%browser-of h))) (if b (progn (%title-subtitle (nbrowser-title b) (%text p n)) 1) 0)))

(defui "app_browser_set_path" (h th p n)
  (let ((b (%browser-of h)))
    (if (not b)
        0
        (let* ((path (%path-term p n)) (i (position th (nbrowser-pages b) :key #'page-table)))
          (when i
            (setf (page-path (nth i (nbrowser-pages b))) path)
            (if (= i (1- (length (nbrowser-pages b)))) (%show-path b path) (%layout-browser-title b)))
          1))))

(defui "app_browser_preview_views" (h p n)
  (let ((b (%browser-of h)) (items (%term p n)))
    (if (not (and b (consp items) (integerp (car (last items)))))
        0
        (progn
          (%set-views b (remove-if-not (lambda (v) (and (listp v) (= 2 (length v)) (stringp (first v)) (stringp (second v))))
                                       (butlast items))
                      (car (last items)))
          1))))

(defui "app_browser_hex_total" (h size)
  (let ((b (%browser-of h))) (when b (setf (nbrowser-hex-total b) size)) 1))

(defui "app_browser_hex_part" (h mode start target)
  (let ((b (%browser-of h)))
    (when (and b (nbrowser-hex-path b))
      (%hex-received (nbrowser-hex b) mode start target (%read-bytes (nbrowser-hex-path b))))
    1))

(defui "app_browser_pop_to" (h th)
  (let ((b (%browser-of h))) (when b (%browser-pop-to b th)) 1))

(defui "app_browser_preview_close" (h)
  (let ((b (%browser-of h))) (when b (%close-preview b nil)) 1))

) ; #+kiln-c
