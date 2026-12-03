;;;; mac-browser.lisp -- the browser on a Mac (ios-native.lisp's app_browser_* calls), made from Lisp in place of
;;;; NativeMac.swift's MacBrowser: one screen whose bar holds still while PAGES -- tables -- slide in and out beneath
;;;; it, a file browser's folders; always as the phone is in landscape: the folder and its parent as columns, or the
;;;; folder beside the preview pane -- Quick Look's view, or views of our own: text, Markdown drawn, a log followed, an
;;;; image to zoom, a hex dump read a part at a time.  Back (the chevron, Command-[) slides the top page away with a
;;;; POP for its table; on the first page it leaves the browser (a POP for the browser's screen).
;;;;
;;;; As mac-nav.lisp says, nothing here is asked of Lisp while AppKit lays out or draws.  So: the hex dump is TEXT, an
;;;; NSTextView in a monospaced font holding its lines (NativeMac.swift's was a table asking for each line), its
;;;; scrolling watched by the clip view's bounds notification, read a frame later; a line's right-click menu acts on
;;;; the line the selection is in.  The image viewer's image view fills the clip and centres the image itself (the
;;;; Swift centred a smaller document by overriding the clip view).  Changes of columns are laid out at once, not
;;;; animated; a page that slides in or out still slides.  Load after mac-table.lisp.

(in-package #:kiln-mac-native)

#+kiln-c
(progn

;;; ---- Markdown, drawn as attributed text --------------------------------------------------------------------------
;;; Foundation parses it into runs carrying presentation intents; this lays out its blocks (the phone's Markdown.swift,
;;; darwin-browser.lisp's %MARKDOWN, in AppKit's fonts and colours).

(defun %intents (intent)
  "INTENT's chain, innermost first: (kind identity ordinal header-level) each.  Kinds: 0 paragraph, 1 header, 2
   ordered list, 3 unordered list, 4 list item, 5 code block, 6 quote, 7 rule, 8 table, 9 header row, 10 row."
  (loop for i = intent then (main i "parentIntent" :pointer)
        until (zerop i)
        collect (let ((kind (main i "intentKind" :s64)))
                  (list kind (main i "identity" :s64)
                        (if (= kind 4) (main i "ordinal" :s64) 0)
                        (if (= kind 1) (main i "headerLevel" :s64) 0)))))

(defun %md-paragraph (kinds base-size)
  "A block's indent (retained): a list's or a quote's, by how deep it is."
  (let* ((lists (count-if (lambda (k) (member k '(2 3))) kinds))
         (quotes (count 6 kinds))
         (step (fround (* base-size 1.4d0)))
         (indent (* (+ lists quotes) step))
         (p (%new "NSMutableParagraphStyle")))
    (main p "setFirstLineHeadIndent:" :void (max 0d0 (- indent (if (plusp lists) step 0))))
    (main p "setHeadIndent:" :void indent)
    (with-objects ((tab (%new "NSTextTab" "initWithTextAlignment:location:options:" 0 indent 0)))
      (with-objects ((tabs (%array (list tab)))) (main p "setTabStops:" :void tabs)))
    (main p "setDefaultTabInterval:" :void step)
    (main p "setParagraphSpacing:" :void (fround (* base-size 0.25d0)))
    (main p "setLineSpacing:" :void (fround (* base-size 0.3d0)))
    p))

(defun %with-traits (font traits)
  "FONT (let go here) with the symbolic TRAITS (1 italic, 2 bold) added: a font, retained."
  (if (zerop traits)
      font
      (with-objects ((d (main font "fontDescriptor" :retained)))
        (with-objects ((d2 (main d "fontDescriptorWithSymbolicTraits:" :retained (logior (main d "symbolicTraits" :u32) traits))))
          (let ((f (if (zerop d2) 0 (main (%cls "NSFont") "fontWithDescriptor:size:" :retained d2 (main font "pointSize" :double)))))
            (if (zerop f) font (progn (%release font) f)))))))

(defun %markdown (source base)
  "SOURCE drawn (an NSMutableAttributedString, retained) in the font BASE."
  (let* ((out (%new "NSMutableAttributedString"))
         (size (main base "pointSize" :double))
         (parsed (with-objects ((options (%new "NSAttributedStringMarkdownParsingOptions")) (s (%string source)))
                   (main options "setAllowsExtendedAttributes:" :void 1)
                   (main options "setInterpretedSyntax:" :void 0)                  ; full
                   (main options "setFailurePolicy:" :void 1)                      ; partially parsed if possible
                   (%new "NSAttributedString" "initWithMarkdownString:options:baseURL:error:" s options 0 0))))
    (with-objects ((label (%color-of "labelColor")) (secondary (%color-of "secondaryLabelColor"))
                   (tertiary (%color-of "tertiaryLabelColor")) (separator (%color-of "separatorColor"))
                   (code-bg (with-objects ((l (%color-of "labelColor"))) (main l "colorWithAlphaComponent:" :retained 0.08d0)))
                   (mono (%mono (* size 0.88d0))))
      (flet ((add (text &rest attrs)
               (with-objects ((a (apply #'%astring text attrs))) (main out "appendAttributedString:" :void a))))
        (if (zerop parsed)
            (add source "NSFontAttributeName" base "NSForegroundColorAttributeName" label)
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
                                   (row (second (find-if (lambda (c) (member (first c) '(9 10))) comps)))
                                   (table (second (find 8 comps :key #'first)))
                                   (header-row (member 9 kinds)))
                              (cond ((and (not (eql block last-block)) row (eql row last-row))
                                     (add "   |   " "NSFontAttributeName" base "NSForegroundColorAttributeName" tertiary)
                                     (setf last-block block))
                                    ((and (not (eql block last-block)) row table (eql table last-table))
                                     (add (string #\Newline) "NSFontAttributeName" base)
                                     (setf last-block block last-row row))
                                    ((not (eql block last-block))
                                     (setf last-row row last-table table)
                                     (when (plusp (main out "length" :u64))
                                       (let ((tight (and (member 4 kinds) (member 4 last-kinds))))
                                         (add (if tight (string #\Newline) (format nil "~%~%")) "NSFontAttributeName" base)))
                                     (let ((item (find 4 comps :key #'first)))
                                       (when item
                                         (with-objects ((p (%md-paragraph kinds size)))
                                           (add (if (member 2 kinds) (format nil "~d.~c" (third item) #\Tab) (format nil "•~c" #\Tab))
                                                "NSFontAttributeName" base "NSForegroundColorAttributeName" secondary
                                                "NSParagraphStyleAttributeName" p))))
                                     (when (member 7 kinds)
                                       (add (make-string 16 :initial-element (code-char #x2500))
                                            "NSFontAttributeName" base "NSForegroundColorAttributeName" separator))
                                     (setf last-block block last-kinds kinds)))
                              (unless (member 7 kinds)
                                (let* ((text (with-objects ((piece (main parsed "attributedSubstringFromRange:" :retained at len)))
                                               (%text-of piece "string")))
                                       (inline (let ((v (main attrs "objectForKey:" :pointer
                                                              (kiln-c:c-variable "NSInlinePresentationIntentAttributeName"))))
                                                 (if (zerop v) 0 (main v "unsignedIntegerValue" :u64))))
                                       (link (main attrs "objectForKey:" :pointer (kiln-c:c-variable "NSLinkAttributeName")))
                                       (image-url (main attrs "objectForKey:" :pointer (kiln-c:c-variable "NSImageURLAttributeName")))
                                       (font (kiln-c:objc-retain base)) (traits (if header-row 2 0)) (color label) (background 0))
                                  (dolist (c comps)
                                    (cond ((= (first c) 1)
                                           (%release font)
                                           (setf font (%font (fround (* size (case (fourth c) (1 1.7d0) (2 1.4d0) (3 1.2d0) (t 1.05d0)))))
                                                 traits (logior traits 2)))
                                          ((= (first c) 5)
                                           (%release font)
                                           (setf font (kiln-c:objc-retain mono) background code-bg)
                                           (when (and (plusp (length text)) (char= (char text (1- (length text))) #\Newline))
                                             (setf text (subseq text 0 (1- (length text))))))
                                          ((= (first c) 6) (setf color secondary))))
                                  (when (logbitp 1 inline) (setf traits (logior traits 2)))          ; strongly emphasized
                                  (when (logbitp 0 inline) (setf traits (logior traits 1)))          ; emphasized
                                  (when (logbitp 2 inline)                                           ; code
                                    (let ((m (%mono (* (main font "pointSize" :double) 0.9d0))))
                                      (%release font) (setf font m background code-bg)))
                                  (setf font (%with-traits font traits))
                                  (when (and (plusp image-url) (zerop (length text)))
                                    (setf text (format nil "[~a]" (%text-of image-url "lastPathComponent"))))
                                  (with-objects ((p (%md-paragraph kinds size))
                                                 (one (main (%cls "NSNumber") "numberWithInteger:" :retained 1)))
                                    (apply #'add text "NSFontAttributeName" font "NSForegroundColorAttributeName" color
                                           "NSParagraphStyleAttributeName" p
                                           (append (unless (zerop background) (list "NSBackgroundColorAttributeName" background))
                                                   (when (logbitp 5 inline) (list "NSStrikethroughStyleAttributeName" one))
                                                   (unless (zerop link) (list "NSLinkAttributeName" link
                                                                              "NSUnderlineStyleAttributeName" one)))))
                                  (%release font)))
                              (%release attrs)
                              (incf at len)))
                (kiln-c:c-free range)
                (%release parsed))))))
    out))

;;; ---- an image to look at: fitted and centred, pinched (or double-clicked) closer, scrolled about when closer --------

(defstruct (mviewer (:conc-name iv-)) scroll image-view)

(defun %make-viewer ()
  (let* ((scroll (%new-frame "NSScrollView" 0 0 100 100)) (iv (%new-frame "NSImageView" 0 0 100 100))
         (v (make-mviewer :scroll scroll :image-view iv)))
    (main iv "setImageScaling:" :void 0)                               ; proportionally down: its own pixels, or fitted
    (main iv "setImageAlignment:" :void 0)                             ; centred
    (main scroll "setDocumentView:" :void iv)
    (main scroll "setAllowsMagnification:" :void 1)
    (main scroll "setMinMagnification:" :void 1d0)
    (main scroll "setMaxMagnification:" :void 4d0)
    (main scroll "setHasVerticalScroller:" :void 1)
    (main scroll "setHasHorizontalScroller:" :void 1)
    (main scroll "setAutohidesScrollers:" :void 1)
    (main scroll "setDrawsBackground:" :void 0)
    (let ((r (%new "NSClickGestureRecognizer" "initWithTarget:action:" (%target) (kiln-c:objc-sel "gesture:"))))
      (main r "setNumberOfClicksRequired:" :void 2)
      (setf (gethash r kiln-mac-ui::*actions*) (lambda (g) (%viewer-double-clicked v g)))
      (main scroll "addGestureRecognizer:" :void r)
      (%release r))
    v))

(defun %viewer-fit (v)
  "The image view as big as the view (at magnification 1): the image fitted in it, or its own size, centred."
  (let ((scroll (iv-scroll v)))
    (main scroll "setMagnification:" :void 1d0)
    (multiple-value-bind (w h) (main scroll "contentSize" :doubles)
      (%frame (iv-image-view v) 0 0 w h))))

(defun %viewer-image (v path)
  (let ((image (with-objects ((s (%string path))) (%new "NSImage" "initWithContentsOfFile:" s))))
    (unless (zerop image)
      ;; its own pixels, a point each, as the phone shows a file's picture
      (let ((rep (let ((reps (%items image "representations"))) (first reps))))
        (when (and rep (plusp (main rep "pixelsWide" :s64)) (plusp (main rep "pixelsHigh" :s64)))
          (main image "setSize:" :void (%d (main rep "pixelsWide" :s64)) (%d (main rep "pixelsHigh" :s64))))))
    (main (iv-image-view v) "setImage:" :void image)
    (%release image)
    (%viewer-fit v)))

(defun %viewer-double-clicked (v g)
  (let ((scroll (iv-scroll v)))
    (if (> (main scroll "magnification" :double) 1.001d0)
        (%animate 250 (lambda () (main (main scroll "animator" :pointer) "setMagnification:" :void 1d0)))
        (multiple-value-bind (x y) (main g "locationInView:" :doubles (iv-image-view v))
          (main scroll "setMagnification:centeredAtPoint:" :void 2.5d0 (%d x) (%d y))))))

;;; ---- the hex view ------------------------------------------------------------------------------------------------
;;; A hex dump: offset, the bytes in hex, the same as text -- 16 to a line where there is room, else 8.  It holds a
;;; WINDOW of the file, at most a megabyte, from BASE: scrolled near either end, ON-WANT asks for the part beyond
;;; (the app reads it and hands it over), and the far end goes.  For a file bigger than the window, a slider at its
;;; right stands for the whole file: dragged, only the part there is read.

(defstruct (mhex (:conc-name hx-)) view scroll text slider
  (bytes (make-array 0 :element-type '(unsigned-byte 8))) (base 0) (total 0) asked (per-line 16)
  on-want on-edit dragging (last-jump 0d0) jump-to (line-height 14d0) (char-width 7d0) source drag-done)

(defun %hex-big-p (hv) (> (hx-total hv) (ash 1 20)))
(defun %hex-lines (hv) (ceiling (length (hx-bytes hv)) (hx-per-line hv)))
(defun %hex-line-chars (hv) (+ 10 (* 3 (hx-per-line hv)) 1 (hx-per-line hv)))

(defun %make-hex (on-want on-edit)
  (let* ((view (%flipped 0 0 100 100))
         (scroll (main (%cls "NSTextView") "scrollableTextView" :retained))
         (text (main scroll "documentView" :pointer))
         (slider (%new-frame "NSSlider" 0 0 20 100))
         (hv (make-mhex :view view :scroll scroll :text text :slider slider :on-want on-want :on-edit on-edit)))
    (main text "setEditable:" :void 0)
    (main text "setSelectable:" :void 1)
    (main text "setDrawsBackground:" :void 0)
    (main text "setRichText:" :void 0)
    (main text "setTextContainerInset:" :void 7d0 0d0)
    ;; no wrapping: a line is a line, whatever the width
    (main (main text "textContainer" :pointer) "setWidthTracksTextView:" :void 0)
    (main (main text "textContainer" :pointer) "setContainerSize:" :void 1d5 1d7)
    (main text "setHorizontallyResizable:" :void 1)
    (main text "setMaxSize:" :void 1d5 1d7)
    (with-objects ((font (%mono 11.5d0)) (c (%color-of "labelColor")))
      (main text "setFont:" :void font)
      (main text "setTextColor:" :void c)
      (setf (hx-line-height hv) (main (main text "layoutManager" :pointer) "defaultLineHeightForFont:" :double font))
      (with-objects ((attrs (%attrs "NSFontAttributeName" font)) (zero (%string "0")))
        (setf (hx-char-width hv) (nth-value 0 (main zero "sizeWithAttributes:" :doubles attrs)))))
    (main scroll "setDrawsBackground:" :void 0)
    (main scroll "setHasHorizontalScroller:" :void 0)
    (main slider "setVertical:" :void 1)
    (main slider "setMinValue:" :void 0d0)
    (main slider "setMaxValue:" :void 1d0)
    (main slider "setDoubleValue:" :void 1d0)
    (main slider "setContinuous:" :void 1)
    (%clicks slider (lambda () (%hex-slid hv)))
    (%hide slider t)
    (main view "addSubview:" :void scroll)
    (main view "addSubview:" :void slider)
    ;; its scrolling, watched
    (let ((clip (main scroll "contentView" :pointer))
          (o (%source (lambda (name call) (declare (ignore call)) (when (string= name "viewChanged:") (%hex-scrolled hv))))))
      (setf (hx-source hv) o)
      (main clip "setPostsBoundsChangedNotifications:" :void 1)
      (%observe o clip "NSViewBoundsDidChangeNotification"))
    ;; a line's menu: what can be done with the line the selection is in
    (let ((menu (%menu)))
      (%add-item menu (%menu-item "Copy Hex" (lambda () (multiple-value-bind (start data) (%hex-selected-line hv)
                                                           (declare (ignore start))
                                                           (when data (%copy-string (%hex-spaced data)))))
                                  :image "doc.on.doc"))
      (%add-item menu (%menu-item "Copy Offset" (lambda () (let ((start (%hex-selected-line hv)))
                                                              (when start (%copy-string (format nil "~8,'0x" start)))))
                                  :image "number"))
      (%add-separator menu)
      (%add-item menu (%menu-item "Edit Bytes…" (lambda () (multiple-value-bind (start data) (%hex-selected-line hv)
                                                              (when data (funcall (hx-on-edit hv) start data))))
                                  :image "pencil"))
      (main text "setMenu:" :void menu)
      (%release menu))
    hv))

(defun %hex-spaced (data)
  (string-downcase (format nil "~{~2,'0x~^ ~}" (coerce data 'list))))

(defun %clip (hv) (main (hx-scroll hv) "contentView" :pointer))
(defun %clip-y (hv) (second (multiple-value-list (%bounds (%clip hv)))))

(defun %hex-scroll-to (hv y)
  (let* ((clip (%clip hv))
         (max-y (max 0 (- (* (%hex-lines hv) (hx-line-height hv)) (%height clip)))))
    (main clip "scrollToPoint:" :void 0d0 (%d (max 0 (min y max-y))))
    (main (hx-scroll hv) "reflectScrolledClipView:" :void clip)))

(defun %hex-top-offset (hv)
  (let ((row (max 0 (floor (%clip-y hv) (hx-line-height hv)))))
    (min (+ (hx-base hv) (* row (hx-per-line hv))) (max 0 (1- (hx-total hv))))))

(defvar *hex-digits* "0123456789abcdef")

(defun %hex-text (hv)
  "The window's lines, as text."
  (let* ((bytes (hx-bytes hv)) (per (hx-per-line hv)) (n (length bytes)) (base (hx-base hv))
         (width (%hex-line-chars hv)) (lines (ceiling n per))
         (out (make-string (max 0 (1- (* lines (1+ width)))) :initial-element #\Space)) (at 0))
    (dotimes (row lines)
      (let ((start (* row per)))
        (let ((offset (+ base start)))
          (loop for k from 7 downto 0
                do (setf (char out (+ at (- 7 k))) (char *hex-digits* (ldb (byte 4 (* 4 k)) offset)))))
        (loop for i below per
              for b = (and (< (+ start i) n) (aref bytes (+ start i)))
              do (let ((hx (+ at 10 (* 3 i) (if (>= i (floor per 2)) 1 0))) (tx (+ at 10 (* 3 per) 1 i)))
                   (when b
                     (setf (char out hx) (char *hex-digits* (ash b -4))
                           (char out (1+ hx)) (char *hex-digits* (logand b 15)))
                     (when (< tx (length out))
                       (setf (char out tx) (if (<= #x20 b #x7e) (code-char b) (code-char #xb7)))))))
        (incf at width)
        (when (< at (length out)) (setf (char out at) #\Newline) (incf at))))
    ;; the last line ends where its bytes do
    (string-right-trim " " out)))

(defun %hex-render (hv)
  (with-objects ((s (%string (%hex-text hv)))) (main (hx-text hv) "setString:" :void s)))

(defun %hex-relayout (hv)
  (multiple-value-bind (bx by w h) (%bounds (hx-view hv))
    (declare (ignore bx by))
    (let ((big (%hex-big-p hv)))
      (%hide (hx-slider hv) (not big))
      (%frame (hx-slider hv) (- w 22) 4 20 (max 0 (- h 8)))
      (%frame (hx-scroll hv) 0 0 (if big (- w 24) w) h)
      ;; as many to a line as fit: 10 for the offset, 3 a byte, 1, 1 a byte
      (let* ((fit (/ (- w 24 (if big 24 0)) (max 1 (hx-char-width hv)))) (want (if (>= fit (+ 10 (* 16 4))) 16 8)))
        (when (/= want (hx-per-line hv))
          (let ((top (%hex-top-offset hv)))
            (setf (hx-per-line hv) want)
            (%hex-render hv)
            (%hex-scroll-to hv (* (floor (- top (hx-base hv)) want) (hx-line-height hv)))))))))

(defun %hex-start (hv first total)
  (setf (hx-base hv) 0 (hx-bytes hv) first (hx-total hv) total (hx-asked hv) nil (hx-jump-to hv) nil)
  (%hex-relayout hv)
  (%hex-render hv)
  (%hex-scroll-to hv 0)
  (%hex-place-thumb hv)
  (%after 0 (lambda () (%hex-check-edges hv))))

(defun %concat-octets (a b)
  (let ((v (make-array (+ (length a) (length b)) :element-type '(unsigned-byte 8))))
    (replace v a) (replace v b :start1 (length a)) v))

(defun %hex-received (hv mode start target data)
  "The app read a part of the file: MODE as asked (3: bytes from START rewritten, an edit saved)."
  (let ((cap (ash 1 20)) (part 65536) (per (hx-per-line hv)) (lh (hx-line-height hv)))
    (case mode
      (0                                                     ; a jump: a new window, TARGET's line on top
       (when (or (hx-dragging hv) (eql (hx-jump-to hv) target))
         (when (eql (hx-jump-to hv) target) (setf (hx-jump-to hv) nil))
         (setf (hx-asked hv) (or (hx-jump-to hv) (hx-dragging hv)))
         (when (and (zerop (length data)) (< start (hx-total hv))) (setf (hx-total hv) start))
         (setf (hx-base hv) start (hx-bytes hv) data)
         (let ((row (max 0 (floor (- (min target (+ (hx-base hv) (length data) -1)) (hx-base hv)) per))))
           (%hex-render hv)
           (%hex-scroll-to hv (* row lh)))))
      (1                                                     ; the part after: onto the end
       (when (and (null (hx-jump-to hv)) (= start (+ (hx-base hv) (length (hx-bytes hv)))))
         (setf (hx-asked hv) nil)
         (when (zerop (length data)) (setf (hx-total hv) start))
         (let ((bytes (%concat-octets (hx-bytes hv) data)) (shift 0) (y (%clip-y hv)))
           (when (> (length bytes) cap)                      ; the start goes, whole parts of it
             (let ((drop (* part (ceiling (- (length bytes) cap) part))))
               (setf bytes (subseq bytes drop))
               (incf (hx-base hv) drop)
               (setf shift (- (floor drop per)))))
           (setf (hx-bytes hv) bytes)
           (%hex-render hv)
           (%hex-scroll-to hv (+ y (* shift lh))))))
      (2                                                     ; the part before: onto the start
       (when (and (null (hx-jump-to hv)) (= (+ start (length data)) (hx-base hv)))
         (setf (hx-asked hv) nil)
         (let ((bytes (%concat-octets data (hx-bytes hv))) (y (%clip-y hv)))
           (setf (hx-base hv) start)
           (when (> (length bytes) cap) (setf bytes (subseq bytes 0 (* part (floor cap part)))))
           (setf (hx-bytes hv) bytes)
           (%hex-render hv)
           (%hex-scroll-to hv (+ y (* (floor (length data) per) lh))))))
      (3                                                     ; rewritten in place
       (let* ((base (hx-base hv)) (bytes (hx-bytes hv))
              (lo (max start base)) (hi (min (+ start (length data)) (+ base (length bytes)))))
         (when (< lo hi)
           (replace bytes data :start1 (- lo base) :end1 (- hi base) :start2 (- lo start))
           (let ((y (%clip-y hv))) (%hex-render hv) (%hex-scroll-to hv y))))))
    (%hex-place-thumb hv)
    (%after 0 (lambda () (%hex-check-edges hv)))))

(defun %hex-place-thumb (hv)
  (when (and (%hex-big-p hv) (not (hx-dragging hv)))
    (main (hx-slider hv) "setDoubleValue:" :void (- 1d0 (/ (%hex-top-offset hv) (max 1d0 (float (hx-total hv) 1d0)))))))

(defun %hex-scrolled (hv)
  (%hex-place-thumb hv)
  (%hex-check-edges hv))

(defun %hex-check-edges (hv)
  "Near either end of the window, the part beyond it asked for."
  (let ((lines (%hex-lines hv)))
    (unless (or (hx-asked hv) (hx-dragging hv) (zerop lines))
      (let* ((lh (hx-line-height hv)) (y (%clip-y hv)) (first (floor y lh))
             (last (ceiling (+ y (%height (%clip hv))) lh)) (end (+ (hx-base hv) (length (hx-bytes hv)))))
        (cond ((and (>= last (- lines 60)) (< end (hx-total hv)))
               (setf (hx-asked hv) t)
               (funcall (hx-on-want hv) 1 end))
              ((and (< first 60) (plusp (hx-base hv)))
               (setf (hx-asked hv) t)
               (funcall (hx-on-want hv) 2 (hx-base hv))))))))

(defun %hex-slid (hv)
  ;; a mouse-up is not seen a frame later: the drag is over when the slider has been still a quarter of a second
  (let ((frac (- 1d0 (main (hx-slider hv) "doubleValue" :double))))
    (setf (hx-dragging hv) t)
    (%cancel (hx-drag-done hv))
    (setf (hx-drag-done hv) (%after 0.25 (lambda () (setf (hx-dragging hv) nil) (%hex-scrubbed hv frac t))))
    (%hex-scrubbed hv frac nil)))

(defun %hex-scrubbed (hv frac done)
  "The slider at FRAC of the file: there -- at once, if the window holds it; else the part there, asked for as the
   drag goes (at most every tenth of a second) and once more where it ends."
  (let* ((total (hx-total hv)) (target (* 16 (floor (min (floor (* total frac)) (max 0 (1- total))) 16)))
         (base (hx-base hv)))
    (%set-text (hx-slider hv) (format nil "~8,'0x  ·  ~d%" target (round (* frac 100))) "setToolTip:")
    (if (and (>= target base) (< target (+ base (length (hx-bytes hv)))))
        (progn (when done (setf (hx-jump-to hv) nil (hx-asked hv) nil))
               (%hex-scroll-to hv (* (floor (- target base) (hx-per-line hv)) (hx-line-height hv))))
        (let ((now (%now)))
          (when (or done (> (- now (hx-last-jump hv)) 0.1d0))
            (setf (hx-last-jump hv) now (hx-asked hv) t (hx-jump-to hv) target)
            (funcall (hx-on-want hv) 0 target))))))

(defun %hex-selected-line (hv)
  "The line the selection is in: (values offset bytes), or NIL."
  (multiple-value-bind (location length) (main (hx-text hv) "selectedRange" :pair)
    (declare (ignore length))
    (let ((row (floor location (1+ (%hex-line-chars hv)))))
      (when (< -1 row (%hex-lines hv))
        (let* ((per (hx-per-line hv)) (at (min (* row per) (length (hx-bytes hv)))))
          (values (+ (hx-base hv) at) (subseq (hx-bytes hv) at (min (+ at per) (length (hx-bytes hv))))))))))

;;; ---- the browser -----------------------------------------------------------------------------------------------------

(defstruct (mpage (:conc-name pg-)) table view path)
(defstruct (mbrowser (:conc-name br-)) handle screen (pages '()) pages-view separator preview-path (preview-name "")
  preview-table pane pane-rule pane-name view-button share-button close-button ql text-scroll text-view viewer hex
  hex-path (hex-total 0))

(defun %browser-pages (b) (br-pages b))
(defun %page-table-handle (p) (pg-table p))
(defun %pane-shown-p (b) (and (br-preview-path b) t))
(defun %columns (b) (max 1 (min (length (br-pages b)) (if (%pane-shown-p b) 1 2))))
(defun %pages-width (b) (%width (br-pages-view b)))

(defun %make-browser ()
  (let* ((s (%make-screen ""))
         (b (make-mbrowser :handle (scr-handle s) :screen s :pages-view (%flipped 0 0 100 100) :separator (%new-frame "NSBox" 0 0 1 100)
                           :pane (%fill-view "controlBackgroundColor") :pane-rule (%new-frame "NSBox" 0 0 1 100)
                           :pane-name (%tlabel "" :bold t :line-break 5)
                           :text-scroll (main (%cls "NSTextView") "scrollableTextView" :retained)
                           :viewer (%make-viewer))))
    (dolist (rule (list (br-separator b) (br-pane-rule b))) (main rule "setBoxType:" :void 2))
    (main (br-pages-view b) "setWantsLayer:" :void 1)
    (main (main (br-pages-view b) "layer" :pointer) "setMasksToBounds:" :void 1)
    (main (br-pages-view b) "addSubview:" :void (br-separator b))
    (main (scr-view s) "addSubview:" :void (br-pages-view b))
    ;; the pane
    (let ((pane (br-pane b)) (h (br-handle b)))
      (%hide pane t)
      (main (br-pane-name b) "setAlignment:" :void 1)
      (setf (br-view-button b) (%menu-button "eye" "View As")
            (br-share-button b) (%bar-button "square.and.arrow.up" "Share" (lambda () (%share-preview b)))
            (br-close-button b) (%bar-button "xmark" "Close" (lambda () (%browser-close-preview b t))))
      (%set-pull-down (br-view-button b) (let ((m (%menu))) (%add-item m (%face-item "eye" "View As")) m))
      (%hide (br-view-button b) t)
      (setf (br-text-view b) (main (br-text-scroll b) "documentView" :pointer))
      (let ((tv (br-text-view b)))
        (main tv "setEditable:" :void 0)
        (main tv "setSelectable:" :void 1)
        (main tv "setDrawsBackground:" :void 0)
        (main tv "setTextContainerInset:" :void 10d0 12d0))
      (main (br-text-scroll b) "setDrawsBackground:" :void 0)
      (%hide (br-text-scroll b) t)
      (%hide (iv-scroll (br-viewer b)) t)
      (setf (br-hex b) (%make-hex (lambda (mode offset) (%send :hexmore h (list mode offset)))
                                  (lambda (offset line) (%edit-hex b offset line))))
      (%hide (hx-view (br-hex b)) t)
      (dolist (v (list (br-text-scroll b) (iv-scroll (br-viewer b)) (hx-view (br-hex b)) (br-pane-name b)
                       (br-view-button b) (br-share-button b) (br-close-button b) (br-pane-rule b)))
        (main pane "addSubview:" :void v))
      (main (scr-view s) "addSubview:" :void pane))
    (setf (gethash (br-handle b) *browsers*) b)
    b))

(defun %browser-forget (b)
  (dolist (p (br-pages b)) (%forget-table (pg-table p)))
  (%forget-source (hx-source (br-hex b)))
  (%unobserve (hx-source (br-hex b)))
  (remhash (br-handle b) *browsers*))

;;; ---- layout --------------------------------------------------------------------------------------------------------

(defun %browser-layout (b)
  (multiple-value-bind (bx by w h) (%bounds (scr-view (br-screen b)))
    (declare (ignore bx by))
    (let ((half (fround (* w 0.5d0))))
      (if (%pane-shown-p b)
          (progn (%frame (br-pages-view b) 0 0 half h) (%mask (br-pages-view b) (logior 2 4 16))
                 (%frame (br-pane b) half 0 (- w half) h) (%mask (br-pane b) (logior 1 2 16)))
          (progn (%frame (br-pages-view b) 0 0 w h) (%mask (br-pages-view b) 18)
                 (%frame (br-pane b) w 0 half h) (%mask (br-pane b) (logior 1 16)))))
    (%layout-pane b)
    (%layout-pages b)))

(defun %layout-pane (b)
  (multiple-value-bind (bx by w h) (%bounds (br-pane b))
    (declare (ignore bx by))
    (let ((header 40) (x (- w 8)))
      (%frame (br-pane-rule b) 0 0 1 h)
      (dolist (button (list (br-close-button b) (br-share-button b) (br-view-button b)))
        (unless (%hidden-p button)
          (decf x 32)
          (%frame button x (/ (- header 28) 2) 30 28)))
      (%frame (br-pane-name b) 12 (/ (- header 18) 2) (max 0 (- x 20)) 18)
      (dolist (v (list (br-text-scroll b) (iv-scroll (br-viewer b)) (hx-view (br-hex b))))
        (%frame v 1 header (max 0 (- w 1)) (max 0 (- h header))))
      (when (br-ql b) (%frame (br-ql b) 1 header (max 0 (- w 1)) (max 0 (- h header))))
      (unless (%hidden-p (hx-view (br-hex b))) (%hex-relayout (br-hex b)))
      (unless (%hidden-p (iv-scroll (br-viewer b))) (%viewer-fit (br-viewer b))))))

(defun %layout-pages (b)
  "The last COLUMNS pages side by side, the rest hidden to the left; the rule between them; the rows that opened what
   is beside them marked; the bar's title over them."
  (let* ((pages (br-pages b)) (count (length pages)) (n (%columns b)) (w (/ (%pages-width b) n))
         (h (%height (br-pages-view b))))
    (loop for p in pages for i from 0
          do (let ((slot (- i (- count n))) (v (pg-view p)))
               (%frame v (if (>= slot 0) (* slot w) (- w)) 0 w h)
               (%mask v (logior 1 2 4 16))
               (%hide v (< slot 0))
               (let ((tb (gethash (pg-table p) *tables*)))
                 (when tb (%table-mark tb (or (< i (1- count)) (eql (pg-table p) (br-preview-table b))))))))
    (%frame (br-separator b) w 0 1 h)
    (%hide (br-separator b) (< n 2))
    (main (br-pages-view b) "addSubview:" :void (br-separator b))     ; over the pages
    (%browser-layout-title b)))

(defun %browser-layout-title (b)
  "With columns (or the preview), each one's folder over it in the bar; else the path."
  (let* ((s (br-screen b)) (n (scr-nav s)))
    (when (and n (eq (%top n) s))
      (let* ((tt (nav-title n)) (title (tt-view tt)) (pages (br-pages b)))
        (if (or (not (or (> (%columns b) 1) (%pane-shown-p b))) (null pages) (zerop (%window-of title)))
            (progn (setf (tt-span tt) nil) (%title-segments tt '()) (%title-relayout tt))
            (let* ((cols (%columns b)) (w (/ (%pages-width b) cols)) (tw (%width title)) (th (%height title)) (items '()))
              (setf (tt-span tt) nil)
              (dotimes (slot cols)
                (let ((page (nth (+ (- (length pages) cols) slot) pages)))
                  (multiple-value-bind (cx cy cw) (main title "convertRect:fromView:" :doubles
                                                        (%d (+ (* slot w) 8)) 0d0 (%d (- w 16)) 1d0 (br-pages-view b))
                    (declare (ignore cy))
                    (let ((min-x (max cx 4)) (max-x (min (+ cx cw) (- tw 4))))
                      (when (> (- max-x min-x) 24)
                        (let ((rect (list min-x 0 (- max-x min-x) th)))
                          (push (list (or (car (last (pg-path page))) "/") rect (and (= slot (1- cols)) (not (%pane-shown-p b))))
                                items)
                          (when (= slot (1- cols)) (setf (tt-span tt) rect))))))))
              (when (%pane-shown-p b)
                (multiple-value-bind (px py pw) (%frame-of (br-pane b))
                  (declare (ignore py))
                  (multiple-value-bind (cx cy cw) (main title "convertRect:fromView:" :doubles
                                                        (%d (+ px 8)) 0d0 (%d (- pw 16)) 1d0 (scr-view s))
                    (declare (ignore cy))
                    (let ((min-x (max cx 4)) (max-x (min (+ cx cw) (- tw 4))))
                      (when (> (- max-x min-x) 24)
                        (push (list (br-preview-name b) (list min-x 0 (- max-x min-x) th) t) items))))))
              (%title-segments tt (nreverse items))
              (%title-relayout tt)))))))

;;; ---- pages ---------------------------------------------------------------------------------------------------------

(defun %show-path (b path)
  (let ((s (br-screen b)))
    (setf (scr-path s) path (scr-title s) (or (car (last path)) ""))
    (%bar-changed s)))                                   ; the title, the back button, the columns' titles

(defun %browser-push (b th page path)
  (let ((below (car (last (br-pages b)))) (pv (br-pages-view b)))
    (multiple-value-bind (x y w h) (%bounds pv) (%frame page x y w h))
    (setf (br-pages b) (append (br-pages b) (list (make-mpage :table th :view page :path path))))
    (main pv "addSubview:" :void page)
    (%show-path b path)
    (if (or (null below) (zerop (%window-of pv)) (> (%columns b) 1))
        (%layout-pages b)                                ; a column more: the columns make room
        ;; one at a time: it slides in over the one before, which gives way a little to the left
        (let ((w (%pages-width b)) (bv (pg-view below)))
          (multiple-value-bind (x y pw ph) (%bounds pv) (%frame bv x y pw ph))
          (%hide bv nil)
          (%origin page w 0)
          (%animate 300 (lambda ()
                          (main (main page "animator" :pointer) "setFrameOrigin:" :void 0d0 0d0)
                          (main (main bv "animator" :pointer) "setFrameOrigin:" :void (%d (* w -0.3)) 0d0))
                    (lambda () (%layout-pages b)))))))

(defun %page-gone (p)
  (main (pg-view p) "removeFromSuperview" :void)
  (%forget-table (pg-table p))
  (%send :pop (pg-table p)))

(defun %browser-pop-to (b th)
  "Back to the page whose table is TH: those after it go, a POP for each."
  (let ((i (position th (br-pages b) :key #'pg-table)))
    (when (and i (< i (1- (length (br-pages b)))))
      (let ((gone (nthcdr (1+ i) (br-pages b))))
        (setf (br-pages b) (subseq (br-pages b) 0 (1+ i)))
        (when (member (br-preview-table b) gone :key #'pg-table) (setf (br-preview-table b) nil))
        (%show-path b (pg-path (car (last (br-pages b)))))
        (mapc #'%page-gone gone)
        (%layout-pages b)))))

(defun %browser-back (b)
  (if (<= (length (br-pages b)) 1)
      (progn (%browser-close-preview b t)
             (let ((n (scr-nav (br-screen b)))) (when n (%nav-pop n t))))
      (let* ((top (car (last (br-pages b)))) (tv (pg-view top)) (w (%pages-width b)))
        (setf (br-pages b) (butlast (br-pages b)))
        (when (eql (br-preview-table b) (pg-table top)) (setf (br-preview-table b) nil))
        (%show-path b (pg-path (car (last (br-pages b)))))
        (if (= (%columns b) 1)
            (let ((bv (pg-view (car (last (br-pages b))))))
              (multiple-value-bind (x y pw ph) (%bounds (br-pages-view b)) (%frame bv x y pw ph))
              (%hide bv nil)
              (%origin bv (* w -0.3) 0)
              (%animate 280 (lambda ()
                              (main (main tv "animator" :pointer) "setFrameOrigin:" :void (%d w) 0d0)
                              (main (main bv "animator" :pointer) "setFrameOrigin:" :void 0d0 0d0))
                        (lambda () (%page-gone top) (%layout-pages b))))
            ;; a column less: it leaves to the right, and the columns spread again
            (progn
              (%layout-pages b)
              (main (br-pages-view b) "addSubview:" :void tv)          ; over them as it goes
              (%animate 280 (lambda ()
                              (main (main tv "animator" :pointer) "setFrameOrigin:" :void (%d w) 0d0)
                              (main (main tv "animator" :pointer) "setAlphaValue:" :void 0d0))
                        (lambda () (%page-gone top))))))))

;;; ---- the preview -----------------------------------------------------------------------------------------------------

(defun %read-bytes (path &key tail (limit 2000000))
  "The first LIMIT bytes of the file at PATH -- or, TAIL, the last."
  (handler-case
      (with-open-file (in path :element-type '(unsigned-byte 8))
        (let* ((size (file-length in)) (from (if (and tail (> size limit)) (- size limit) 0))
               (v (make-array (min limit (- size from)) :element-type '(unsigned-byte 8))))
          (when (plusp from) (file-position in from))
          (read-sequence v in)
          v))
    (error () (make-array 0 :element-type '(unsigned-byte 8)))))

(defun %decode (bytes)
  "BYTES as UTF-8, or as near as it decodes."
  (or (ignore-errors (seal:utf8-decode bytes))
      (map 'string #'code-char bytes)))

(defun %browser-text (b attributed &key (inset '(10 12)))
  (let ((tv (br-text-view b)))
    (main tv "setTextContainerInset:" :void (%d (first inset)) (%d (second inset)))
    (main (main tv "textStorage" :pointer) "setAttributedString:" :void attributed)
    (%release attributed)))

(defun %show-preview (b path name kind)
  "PATH in the pane -- KIND 0 Quick Look, 1 text, 2 an image, 3 a hex dump, 4 Markdown, 5 a log -- headed NAME."
  (let* ((opening (null (br-preview-path b)))
         (tv (br-text-view b)) (clip (main (br-text-scroll b) "contentView" :pointer))
         (following (and (= kind 5)
                         (or opening (zerop (main (main tv "textStorage" :pointer) "length" :u64))
                             (multiple-value-bind (cx cy cw ch) (%bounds clip)
                               (declare (ignore cx cw))
                               (>= (+ cy ch) (- (%height tv) 40)))))))
    (setf (br-preview-path b) path (br-preview-name b) name)
    (%set-text (br-pane-name b) name)
    (setf (br-preview-table b) (let ((p (car (last (br-pages b))))) (and p (pg-table p))))
    (%hide (br-text-scroll b) (not (member kind '(1 4 5))))
    (%hide (iv-scroll (br-viewer b)) (/= kind 2))
    (%hide (hx-view (br-hex b)) (/= kind 3))
    ;; a hex dump's local copy, or a file's beginning shown as text, is only part of it: nothing to share
    (%hide (br-share-button b) (or (= kind 3) (let ((dot (search ".part" path :from-end t))) (and dot (= dot (- (length path) 5))))))
    (if (= kind 0)
        (progn
          (unless (br-ql b)
            (let ((ql (%ql-view)))
              (unless (zerop ql)
                (main ql "setShouldCloseWithWindow:" :void 0)
                (main (br-pane b) "addSubview:" :void ql)
                (setf (br-ql b) ql))))
          (when (br-ql b)
            (%hide (br-ql b) nil)
            (%ql-show (br-ql b) path)
            (main (br-ql b) "refreshPreviewItem" :void)))
        (when (br-ql b) (%hide (br-ql b) t)))
    (case kind
      (3 (setf (br-hex-path b) path))
      (4 (with-objects ((base (%font 14)))
           (%browser-text b (%markdown (%decode (%read-bytes path)) base) :inset '(24 18)))
         (main tv "scrollToBeginningOfDocument:" :void 0))
      ((1 5)
       (with-objects ((mono (%mono 12)) (label (%color-of "labelColor")))
         (%browser-text b (%astring (%decode (%read-bytes path :tail (= kind 5))) "NSFontAttributeName" mono
                                    "NSForegroundColorAttributeName" label)))
       (if (= kind 5)
           (when following (main tv "scrollToEndOfDocument:" :void 0))
           (main tv "scrollToBeginningOfDocument:" :void 0)))
      (2 (%viewer-image (br-viewer b) path)))
    (when opening (%hide (br-pane b) nil))
    (%browser-layout b)
    (when (= kind 3) (%hex-start (br-hex b) (%read-bytes path :limit (ash 1 20)) (br-hex-total b)))))

(defun %browser-close-preview (b by-user)
  (when (br-preview-path b)
    (setf (br-preview-path b) nil (br-preview-table b) nil)
    (%hide (br-pane b) t)
    (%browser-layout b)
    (when by-user (%send :previewed (br-handle b)))))

(defun %share-preview (b)
  (let ((path (br-preview-path b)) (button (br-share-button b)))
    (when path
      (multiple-value-bind (x y w h) (%bounds button) (%share-picker path button x y w h)))))

(defun %edit-hex (b offset line)
  "A hex line's bytes, to change and write back in place: a HEXEDIT with the offset and the text as typed."
  (let ((host (%host-window)))
    (unless (zerop host)
      (let ((alert (%new "NSAlert")) (field (%new-frame "NSTextField" 0 0 380 24)) (h (br-handle b)))
        (%set-text alert (format nil "Bytes at ~8,'0x" offset) "setMessageText:")
        (%set-text alert (format nil "~d bytes, in hex. They are written over the file's own." (length line)) "setInformativeText:")
        (main (main alert "window" :pointer) "setAppearance:" :void (%dark-appearance))
        (%set-text field (%hex-spaced line))
        (with-objects ((f (%mono 12))) (main field "setFont:" :void f))
        (main alert "setAccessoryView:" :void field)
        (let ((write (with-objects ((s (%string "Write"))) (main alert "addButtonWithTitle:" :pointer s))))
          (main write "setHasDestructiveAction:" :void 1))
        (with-objects ((s (%string "Cancel"))) (main alert "addButtonWithTitle:" :pointer s))
        (main alert "beginSheetModalForWindow:completionHandler:" :void host
              (%completion (lambda (response &rest more)
                             (declare (ignore more))
                             (when (= response 1000)
                               (%send :hexedit h (list offset (%text-of field "stringValue"))))
                             (%release field alert))))
        (main (main alert "window" :pointer) "makeFirstResponder:" :bool field)))))

(defun %set-views (b views current)
  "The view button: a menu of the ways to show the file, the one shown checked and its symbol on the button.  A
   choice is a VIEWAS event with its index.  Fewer than two: no button."
  (let ((button (br-view-button b)) (h (br-handle b))
        (symbol (if (< -1 current (length views)) (second (nth current views)) "eye")))
    (%hide button (< (length views) 2))
    (let ((menu (%menu)))
      (%add-item menu (%face-item symbol "View As"))
      (%section-header menu "View As")
      (loop for (title sym) in views for i from 0
            do (let ((i i)) (%add-item menu (%menu-item title (lambda () (%send :viewas h i)) :image sym :on (= i current)))))
      (%set-pull-down button menu))
    (%layout-pane b)))

;;; ---- the calls -----------------------------------------------------------------------------------------------------

(defui "app_browser" () (br-handle (%make-browser)))

(defui "app_browser_push" (h p n plain)
  (let ((b (gethash h *browsers*)))
    (if (null b)
        0
        (let ((tb (%make-table (/= plain 0))))
          (%enable-search tb)
          (%browser-push b (tb-handle tb) (tb-box tb) (%strings (%term p n)))
          (tb-handle tb)))))

(defui "app_browser_preview" (h pp pn np nn kind)
  (let ((b (gethash h *browsers*)))
    (if (null b) 0 (progn (%show-preview b (%text pp pn) (%text np nn) (if (<= 0 kind 5) kind 0)) 1))))

(defui "app_browser_preview_close" (h)
  (let ((b (gethash h *browsers*))) (when b (%browser-close-preview b nil)) 1))

(defui "app_browser_pop_to" (h th)
  (let ((b (gethash h *browsers*))) (when b (%browser-pop-to b th)) 1))

(defui "app_browser_set_path" (h th p n)
  (let ((b (gethash h *browsers*)))
    (if (null b)
        0
        (let ((page (find th (br-pages b) :key #'pg-table)) (path (%strings (%term p n))))
          (when page
            (setf (pg-path page) path)
            (if (eq page (car (last (br-pages b)))) (%show-path b path) (%browser-layout-title b)))
          1))))

(defui "app_browser_subtitle" (h p n)
  (let ((s (gethash h *screens*)))
    (if (and s (gethash h *browsers*))
        (progn (setf (scr-subtitle s) (%text p n)) (%bar-changed s) 1)
        0)))

(defui "app_browser_preview_views" (h p n)
  (let ((items (%term p n)) (b (gethash h *browsers*)))
    (if (or (null b) (not (consp items)) (not (integerp (car (last items)))))
        0
        (let ((views (loop for v in (butlast items)
                           when (and (listp v) (= 2 (length v)) (stringp (first v)) (stringp (second v)))
                             collect v)))
          (%set-views b views (car (last items)))
          1))))

(defui "app_browser_hex_total" (h size)
  (let ((b (gethash h *browsers*))) (when b (setf (br-hex-total b) size)) 1))

(defui "app_browser_hex_part" (h mode start target)
  (let ((b (gethash h *browsers*)))
    (when (and b (br-hex-path b))
      (%hex-received (br-hex b) mode start target (%read-bytes (br-hex-path b) :limit (ash 1 20))))
    1))

) ; #+kiln-c
