;;;; app-windows-test.lisp -- kiln-native's app layer on Windows (win-ui-xaml-app.lisp, win-ui-app.lisp), driven from
;;;; inside the storybook: the Windows counterpart of kiln's test/mac-app-ui-native.lisp (its native-more suite).
;;;;
;;;;   set STORYBOOK_TEST=vessel\src\app-windows-test.lisp
;;;;   modus.exe --script vessel\src\storybook-windows.lisp
;;;;
;;;; A navigation over the storybook, then: a placeholder and its button, rows ordered by a key, a README in Markdown,
;;;; rows still coming, the status bar, a path title; a browser with its info, options, filter, subtitle, its pane's
;;;; views (a hex dump, Markdown, an image), Back; pictures (WIC), a file's stamp and time, the resolver; Quick Look.
;;;; What it checks it reads from the XAML (a text block's text, an element's visibility) or from the events the calls
;;;; send.  A button is pressed through its automation peer, as UI Automation presses one; where Windows offers none,
;;;; the step says SKIP.  Each line PASS, FAIL or SKIP; the last "== N passed, M failed, K skipped"; then the storybook
;;;; quits, its exit code the failures.

(load (merge-pathnames "app-windows-test-png.lisp" *load-truename*))
(defpackage #:app-windows-test (:use #:cl) (:import-from #:app-windows-test-png #:write-test-png))
(in-package #:app-windows-test)

(defvar *pass* 0) (defvar *fail* 0) (defvar *skip* 0)
(defvar *heard* '() "(kind handle value) each, newest first")

(defun %native (name &rest args) (apply (find-symbol name "KILN-NATIVE") args))
(defun frames (n) (funcall (find-symbol "FRAMES" "CL-USER") n))
(defun ok (what) (incf *pass*) (format t "~&PASS ~a~%" what) (finish-output))
(defun fail (what)
  (incf *fail*)
  (format t "~&FAIL ~a~%     on screen: ~s~%" what
          (mapcar (lambda (s) (if (> (length s) 60) (concatenate 'string (subseq s 0 60) "...") s))
                  (ignore-errors (subseq (nav-texts) 0 (min 30 (length (nav-texts)))))))
  (finish-output))
(defun skip (what) (incf *skip*) (format t "~&SKIP ~a~%" what) (finish-output))
(defun check (what ok) (if ok (ok what) (fail what)))
(defun hear (kind h) (kiln-swift:on-event kind h (lambda (v hh) (push (list kind hh v) *heard*))))
(defmacro wait-until (form &optional (seconds 10))
  "The frames run until FORM is true or SECONDS have passed; FORM's value."
  `(let ((end (+ (get-internal-real-time) (* ,seconds internal-time-units-per-second))))
     (loop (let ((v ,form)) (when (or v (> (get-internal-real-time) end)) (return v)))
           (frames 2))))

(defun heard-p (kind &optional (value nil value-p))
  (find-if (lambda (e) (and (eq (first e) kind) (or (not value-p) (equal (third e) value)))) *heard*))
(defun heard (kind &rest value)
  (frames 5)
  (check (format nil "heard ~(~s~)~@[ ~s~]" kind (first value)) (apply #'heard-p kind value)))

;;; the XAML, read

(defun xg (obj prop) (modus-int::wrt-get obj prop))
(defun vw (name) (find-symbol name "VESSEL-WINDOWS"))
(defun call (name &rest args) (apply (vw name) args))

(defun visible-p (el) (member (xg el "Visibility") '(0 :visible)))

(defun texts (el &optional (depth 0))
  "Every TextBlock's text and every ContentControl's string content under EL (a XAML element), depth first."
  (let ((out '()))
    (labels ((walk (e d)
               (when (and e (< d 40) (visible-p e))
                 (let ((tx (ignore-errors (xg e "Text"))))
                   (when (and (stringp tx) (plusp (length tx))) (push tx out)))
                 (let ((c (ignore-errors (xg e "Content"))))
                   (when (and (stringp c) (plusp (length c))) (push c out)))
                 (let ((n (or (ignore-errors (modus-int::wrt-static "Windows.UI.Xaml.Media.VisualTreeHelper"
                                                                    "GetChildrenCount" e))
                              0)))
                   (dotimes (i n)
                     (let ((k (modus-int::wrt-static "Windows.UI.Xaml.Media.VisualTreeHelper" "GetChild" e i)))
                       (walk k (1+ d))
                       (modus-int::wrt-unref k)))))))
      (walk el depth))
    (nreverse out)))

(defun named (root name &optional class)
  "The visible element under ROOT whose Name is NAME (or, NAME NIL, whose class's name ends in CLASS), searched
   through the visual tree (FindName stops at the name scope of the piece of XAML it was loaded in), or NIL."
  (labels ((walk (e d)
             (when (and e (< d 40) (visible-p e))
               (when (if name
                         (equal (ignore-errors (xg e "Name")) name)
                         (let ((c (modus-int::wrt-class-name e)))
                           (and c (>= (length c) (length class)) (string= class c :start2 (- (length c) (length class))))))
                 (return-from named e))
               (dotimes (i (or (ignore-errors (modus-int::wrt-static "Windows.UI.Xaml.Media.VisualTreeHelper"
                                                                     "GetChildrenCount" e))
                               0))
                 (walk (modus-int::wrt-static "Windows.UI.Xaml.Media.VisualTreeHelper" "GetChild" e i) (1+ d))))))
    (walk root 0)
    nil))

(defun nav-root () (funcall (vw "XNAV-ROOT") (first (symbol-value (vw "*XA-NAVS*")))))

(defun nav-texts () (texts (funcall (vw "XNAV-ROOT") (first (symbol-value (vw "*XA-NAVS*"))))))
(defun on-screen (pred &optional (want t))
  "PRED of what the navigation says, given up to 60 frames to become WANT (as the Mac suite's :expect waits)."
  (loop repeat 20
        do (frames 3)
           (when (eq want (and (funcall pred (nav-texts)) t)) (return want))
        finally (return (not want))))
(defun shows-p (text &optional (want t)) (on-screen (lambda (l) (find text l :test #'string=)) want))
(defun shows-containing-p (text) (on-screen (lambda (l) (find-if (lambda (s) (search text s)) l))))
(defun gone-p (text) (not (shows-p text nil)))

(defun press (button what)
  "BUTTON pressed as UI Automation presses it."
  (let ((peer (handler-case (modus-int::wrt-new "Windows.UI.Xaml.Automation.Peers.ButtonAutomationPeer" button)
                (error (e) (format t "~&  (no peer: ~a)~%" e) nil))))
    (if (member peer '(nil 0))
        (progn (skip (format nil "~a (no automation peer for a button here)" what)) nil)
        (progn (handler-case (modus-int::wrt-send peer "Invoke") (error (e) (format t "~&  (no Invoke: ~a)~%" e))) (modus-int::wrt-unref peer) (frames 5) t))))

(defun table-of (h) (funcall (vw "XA-OF") h :xa-table))

;;; ---- the suite ------------------------------------------------------------------------------------------------------

(defun documents () (%native "APP-DOCUMENTS"))
(defun doc (name) (format nil "~a/~a" (documents) name))

(defun write-text (path text)
  (with-open-file (o path :direction :output :if-exists :supersede) (write-string text o)) path)
(defun write-bytes (path n)
  (with-open-file (o path :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
    (dotimes (i n) (write-byte (mod i 256) o)))
  path)

(defun run ()
  (frames 20)
  (let* ((nav (%native "APP-NAV-PRESENT" "More")) (root (%native "APP-NAV-ROOT" nav))
         (table (%native "APP-TABLE" root)) (tb (table-of table)))
    (hear :placeholder table) (hear :statuscancel nav)
    ;; a placeholder and its button
    (%native "APP-TABLE-PLACEHOLDER" table :title "Nothing" :message "Here yet." :image "tray" :button "Load")
    (check "placeholder: its title and message" (and (shows-p "Nothing") (shows-p "Here yet.")))
    (let ((b (modus-int::xaml-find (funcall (vw "XTABLE-EMPTY") tb) "button")))
      (when (press b "the placeholder's button") (heard :placeholder)))
    ;; rows, ordered by a key
    (%native "APP-TABLE-PLACEHOLDER" table)
    (%native "APP-TABLE-SET" table '((:title "small" :keys (:size 1) :sort "small" :section "Files")
                                     (:title "big" :keys (:size 9) :sort "big" :section "Files")
                                     (:title "mid" :keys (:size 5) :sort "mid" :section "Files" :chevron t)))
    (%native "APP-TABLE-ORDER" table :key :size :descending t)
    (check "rows ordered by :size, descending: big, mid, small"
           (equal (mapcar (lambda (r) (getf (cdr r) :title)) (call "XA-TABLE-SHOWN" tb)) '("big" "mid" "small")))
    (check "the placeholder gone, the rows shown" (and (gone-p "Nothing") (shows-p "big") (shows-p "Files")))
    ;; a README, rows still coming
    (%native "APP-TABLE-README" table "README" (format nil "# Welcome~%~%Some *text* and `code`.~%~%- one~%- two") :markdown t)
    (check "the README: its title and its Markdown, as text" (and (shows-p "README") (shows-containing-p "Some text and code.")))
    (%native "APP-TABLE-APPEND" table '((:title "late" :section "Files")))
    (%native "APP-TABLE-LOADING" table t)
    (check "rows still coming: 4 so far" (shows-p "4 so far"))
    (%native "APP-TABLE-LOADING" table nil)
    (check "done coming: the count gone" (gone-p "4 so far"))
    ;; the status bar
    (%native "APP-STATUS" nav (format nil "Copied ~c 3 files" (code-char #x2014)))
    (check "status: its text and OK" (and (shows-p (format nil "Copied ~c 3 files" (code-char #x2014))) (shows-p "OK")))
    (%native "APP-STATUS" nav "Going" :progress 0.4 :cancel t)
    (check "status: progress and Cancel" (and (shows-p "Going") (shows-p "Cancel")))
    (let ((b (modus-int::xaml-find (funcall (vw "XNAV-STATUS") (first (symbol-value (vw "*XA-NAVS*")))) "status-button")))
      (when (press b "the status bar's Cancel") (heard :statuscancel)))
    (%native "APP-STATUS" nav "")
    (check "status: hidden by \"\"" (gone-p "Going"))
    ;; titles
    (%native "APP-SET-TITLE" root "Renamed")
    (check "a title set" (shows-p "Renamed"))
    (%native "APP-PATH-TITLE" root '("home" "docs" "deep"))
    (check "a path title" (shows-containing-p "docs"))
    ;; a browser
    (let* ((b (%native "APP-BROWSER")) (page (%native "APP-BROWSER-PUSH" b '("srv" "root"))) (ptb (table-of page)))
      (dolist (k '(:options :viewas :previewed :pop :hexmore)) (hear k b) (hear k page))
      (%native "APP-TABLE-SET" page '((:title "alpha.txt" :image "doc") (:title "beta.bin" :image "doc")
                                      (:title "gamma.md" :image "doc") (:title "pic.jpg" :image "photo")))
      (%native "APP-TABLE-INFO" page "4 files    [[externaldrive]] srv")
      (%native "APP-TABLE-OPTIONS" page '((:id 7 :title "By Name" :on t :group 0) (:id 8 :title "By Size" :group 0)
                                          (:id 9 :title "Hidden Files" :group 1)))
      (%native "APP-BROWSER-SUBTITLE" b "a server")
      (write-bytes (doc "beta.bin") 300)
      (write-text (doc "gamma.md") (format nil "# Gamma~%~%A **bold** word."))
      (%native "APP-SHOW" nav b)
      (check "the browser: its rows, subtitle, info" (and (shows-p "alpha.txt") (shows-p "a server") (shows-containing-p "4 files")))
      (check "the browser: its path" (shows-containing-p "root"))
      ;; the filter: typing is the TextBox's text changing
      (let ((f (funcall (vw "XTABLE-FILTER") ptb)))
        (modus-int::wrt-set f "Text" "ta") (frames 5)
        (check "filter \"ta\": beta.bin, not alpha.txt" (and (shows-p "beta.bin") (gone-p "alpha.txt")))
        (modus-int::wrt-set f "Text" "zzz") (frames 5)
        (check "filter \"zzz\": No Results" (shows-p "No Results"))
        (modus-int::wrt-set f "Text" "") (frames 5)
        (check "filter cleared: alpha.txt again" (shows-p "alpha.txt")))
      ;; the pane: a hex dump, the view menu, Markdown, an image
      (%native "APP-BROWSER-HEX-TOTAL" b 300)
      (%native "APP-BROWSER-PREVIEW" b (doc "beta.bin") "beta.bin" :kind :hex)
      (%native "APP-BROWSER-PREVIEW-VIEWS" b '(("Text" "doc.plaintext") ("Hex" "number")) 1)
      (check "hex: its first line" (shows-containing-p "00000000  00 01 02 03"))
      (check "hex: line 0x120" (shows-containing-p "00000120  20 21 22 23"))
      (check "the pane: its name" (shows-p "beta.bin"))
      (check "the view menu shown" (visible-p (funcall (vw "XBROWSER-PANE-VIEWS") (call "XB-OF" b))))
      ;; the hex window paged: scrolled to its end, the next part asked for; given, onto the end; a jump
      (let ((local (doc "hex.part")) (xb (call "XB-OF" b)))
        (flet ((part (from n) (with-open-file (o local :direction :output :if-exists :supersede :element-type '(unsigned-byte 8))
                               (dotimes (i n) (write-byte (mod (+ from i) 251) o)))))
          (part 0 65536)
          (%native "APP-BROWSER-HEX-TOTAL" b 200000)
          (%native "APP-BROWSER-PREVIEW" b local "big.bin" :kind :hex)
          (frames 5)
          (modus-int::wrt-send (funcall (vw "XBROWSER-HEX-SCROLL") xb) "ChangeView" nil 1d9 nil t)
          (heard :hexmore '(1 65536))
          (part 65536 65536)
          (%native "APP-BROWSER-HEX-PART" b :after 65536)
          (check "hex: the next part onto the end (line 0x10000)" (shows-containing-p "00010000  19 1A 1B 1C"))
          (check "hex: the first part still there" (shows-containing-p "00000000  00 01 02 03"))
          (part 131072 65536)
          (%native "APP-BROWSER-HEX-PART" b :jump 131072 131200)
          (check "hex: a jump, a new window (line 0x20080)" (and (shows-containing-p "00020080")
                                                                (gone-p "00000000  00 01 02 03")))
          (modus-int::wrt-send (funcall (vw "XBROWSER-HEX-SCROLL") xb) "ChangeView" nil 0d0 nil t)
          (heard :hexmore '(2 131072))))
      (%native "APP-BROWSER-PREVIEW" b (doc "gamma.md") "gamma.md" :kind :markdown)
      (check "Markdown in the pane" (shows-containing-p "A **bold** word."))
      ;; pictures: WIC's
      (let ((png (doc "pic.png")) (jpg (doc "pic.jpg")))
        (write-test-png png)
        (multiple-value-bind (w h px) (%native "APP-THUMBNAIL" png 64 :background #xFF0000)
          (check (format nil "app_thumbnail: ~ax~a pixels" w h) (and w (= w 64) (= h 32) (= (length px) (* w h))))
          (check "app_thumbnail: red over the background on the left, the picture's blue on the right"
                 (and px (= (aref px 0) #xFF0000) (= (aref px (1- (* w h))) #x0000FF))))
        (let ((n (%native "APP-IMAGE-JPEG" png 32 jpg)))
          (check (format nil "app_image_jpeg: a JPEG written (~a bytes)" n) (and n (> n 100))))
        (%native "APP-BROWSER-PREVIEW" b jpg "pic.jpg" :kind :image)
        (check "the image's pane" (shows-p "pic.jpg")))
      (let ((close (named (nav-root) "close")))
        (when (press close "the pane's Close") (heard :previewed)))
      ;; back: the browser leaves
      (call "XA-POP" (first (symbol-value (vw "*XA-NAVS*"))))
      (heard :pop)
      (check "back from the browser: the path title again" (shows-containing-p "deep")))
    ;; files, the clock, the resolver
    (check "app_documents: a folder" (probe-file (documents)))
    (multiple-value-bind (size mtime) (%native "APP-FILE-STAMP" (doc "beta.bin"))
      (check (format nil "app_file_stamp: size ~a, time ~a" size mtime) (and (eql size 300) (> mtime 1700000000))))
    (check "app_set_mtime" (and (%native "APP-SET-MTIME" (doc "beta.bin") 1000000000)
                                (= 1000000000 (nth-value 1 (%native "APP-FILE-STAMP" (doc "beta.bin"))))))
    ;; sharing: the file as a storage item (a folder of its own, listed), through a DataPackage and back; the sheet
    (let ((done nil) (items nil) (back nil))
      (vessel-windows::share-items (doc "beta.bin") 9999 (lambda (it name) (declare (ignore name)) (setf items it done t)))
      (wait-until done)
      (check "share: the file as the one storage item"
             (and items (= 1 (modus-int::wrt-get items "Size"))
                  (equal "beta.bin" (modus-int::wrt-get (modus-int::wrt-send items "GetAt" 0) "Name"))))
      (when items
        (let ((dp (modus-int::wrt-new "Windows.ApplicationModel.DataTransfer.DataPackage")) (done2 nil))
          (modus-int::wrt-send dp "SetStorageItems" items)
          (vessel-windows::when-done (modus-int::wrt-send (modus-int::wrt-send dp "GetView") "GetStorageItemsAsync")
                                     (lambda (ok v) (setf back (and ok v) done2 t)))
          (wait-until done2)
          (check "share: a DataPackage holds it (SetStorageItems, GetStorageItemsAsync)"
                 (and back (/= back 0)
                      (= 1 (modus-int::wrt-get (modus-int::wrt-declare back "Windows.Foundation.Collections.IVectorView`1<Windows.Storage.IStorageItem>") "Size")))))))
    (let ((h (%native "APP-SHARE-FILE" (doc "beta.bin"))))
      (hear :share h)
      (wait-until (heard-p :share))
      (check "app_share_file: the sheet, or here (no sheet on Server) Explorer, and :share" (heard-p :share)))
    (check "app_utc_offset: within a day" (< -50400 (%native "APP-UTC-OFFSET") 50400))
    (let ((h (%native "APP-RESOLVE" "localhost"))) (hear :resolved h))
    (heard :resolved "127.0.0.1")
    (%native "APP-NAV-DISMISS" nav)
    (frames 5)
    ;; the window printed: Microsoft Print to PDF, the default printer, into a file
    (let ((pdf (doc "window.pdf")))
      (ignore-errors (delete-file pdf))
      (check "print_window: the window printed into a PDF"
             (and (let ((vessel-windows::*print-to* pdf)) (vessel-windows::print-window-picture "Storybook"))
                  (loop repeat 50 until (probe-file pdf) do (frames 4) finally (return (probe-file pdf)))
                  (with-open-file (in pdf :element-type '(unsigned-byte 8))
                    (let ((head (make-array 5 :element-type '(unsigned-byte 8))))
                      (read-sequence head in)
                      (and (equalp head (map 'vector #'char-code "%PDF-")) (> (file-length in) 10000)))))))
    ;; an invoice: its amount, its QR code, Done
    (let* ((bolt11 "lnbc50u1pjqqqqqpp5qqqsyqcyq5rqwzqfqqqsyqcyq5rqwzqfqypqdq5xysxxatsyp3k7enxv4jsxqzpu")
           (h (%native "APP-INVOICE" "Top Up" "5,000 sats" bolt11)))
      (hear :invoice h)
      (frames 5)
      (let ((grid (funcall (vw "XD") (first (symbol-value (vw "*XAML-FULL*"))) :grid)))
        (check "the invoice: its amount" (find "5,000 sats" (texts grid) :test #'string=))
        (check "the invoice: its QR code, the size of a version-4 code at M"
               (let ((qr (vessel-qr:qr-matrix (string-upcase bolt11) :ecc :m)))
                 (and qr (= 33 (array-dimension qr 0)) (named grid nil "Path"))))
        (when (press (named grid "done") "the invoice's Done") (heard :invoice))))
    ;; Quick Look over the app
    (let ((h (%native "APP-PREVIEW" (doc "gamma.md"))) (grid nil))
      (hear :previewed h)
      (loop repeat 30
            until (setq grid (find-if (lambda (g) (find-if (lambda (s) (search "bold" s)) (texts g)))
                                      (mapcar (lambda (i) (funcall (vw "XD") i :grid)) (symbol-value (vw "*XAML-FULL*")))))
            do (frames 3))
      (check "Quick Look: the file's text" grid)
      (when grid
        (when (press (named grid "close") "Quick Look's Close") (heard :previewed))))))

(handler-case (run)
  (error (e) (fail (format nil "the suite stopped: ~a" e))))
(format t "~&== ~d passed, ~d failed, ~d skipped~%" *pass* *fail* *skip*)
(finish-output)
(sb-ext:exit :code *fail*)
