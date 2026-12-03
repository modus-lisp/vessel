;;;; darwin-native.lisp -- the app-grade components (ios-native.lisp's calls, "app_*") made from Lisp, in place of
;;;; modus's host/ios/swift/Native.swift, a group at a time: here, what the public apps use -- alerts with fields,
;;;; forms, a Lightning invoice, Quick Look, the document picker, the share sheet for a file, the pasteboard, the
;;;; Documents folder, a picture's thumbnail or JPEG, a file's dates.  The calls keep their names and their events
;;;; (Native.swift lists them); what is not here yet still goes to Swift.  Load it after darwin-ui.lisp, whose
;;;; machinery it uses (DEFUI, handles, the target, sources, %ACTION, %PRESENT).

(in-package :kiln-ui)

#+kiln-c
(progn

;;; The frameworks these classes live in: Native.swift's imports linked them; Lisp names them.
(defun %frameworks ()
  (dolist (f '("QuickLook" "UniformTypeIdentifiers" "CoreImage" "ImageIO"))
    (kiln-c:c-library (format nil "/System/Library/Frameworks/~a.framework/~a" f f))))

(defun %native-class ()
  (%frameworks)
  (kiln-c:objc-define-recorder-class
   "ModusNativeSource" nil
   '(;; a form: its table
     ("numberOfSectionsInTableView:" "q@:@" :answer)
     ("tableView:numberOfRowsInSection:" "q@:@q" :answer)
     ("tableView:cellForRowAtIndexPath:" "@@:@@" :answer)
     ("tableView:titleForFooterInSection:" "@@:@q" :answer)
     ("tableView:didSelectRowAtIndexPath:" . "v@:@@")
     ;; Quick Look
     ("numberOfPreviewItemsInPreviewController:" "q@:@" :answer)
     ("previewController:previewItemAtIndex:" "@@:@q" :answer)
     ("previewControllerDidDismiss:" . "v@:@")
     ;; the document picker
     ("documentPicker:didPickDocumentsAtURLs:" . "v@:@@")
     ("documentPickerWasCancelled:" . "v@:@"))))

(defun %terms (p n)
  "The plist encoded in P (N bytes), as a hash of its keys' names: \"TITLE\" -> value."
  (let ((term (%term p n)) (m (make-hash-table :test 'equal)))
    (loop for (k v) on (if (listp term) term '()) by #'cddr
          when (symbolp k) do (setf (gethash (symbol-name k) m) v))
    m))

(defun %ns-string-of (ns)
  (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))

(defun %url (path) (kiln-c:objc-send (kiln-c:objc-class "NSURL") "fileURLWithPath:" :retained (kiln-c:objc-string path)))

;;; ---- files: dates, size, the Documents folder, the pasteboard, the clock ----------------------------------------

(defun %attributes (path)
  (let ((fm (kiln-c:objc-send (kiln-c:objc-class "NSFileManager") "defaultManager" :pointer)))
    (kiln-c:with-autorelease-pool ()
      (kiln-c:objc-retain (kiln-c:objc-send fm "attributesOfItemAtPath:error:" :pointer (kiln-c:objc-string path) 0)))))

(defui "app_file_stamp" (p n)
  (let ((a (%attributes (%text p n))))
    (if (zerop a)
        0
        (prog1 (let ((date (kiln-c:objc-send a "objectForKey:" :pointer (kiln-c:c-variable "NSFileModificationDate"))))
                 (if (zerop date) 0 (max 0 (floor (kiln-c:objc-send date "timeIntervalSince1970" :double)))))
          (kiln-c:objc-release a)))))

(defui "app_file_size" (p n)
  (let ((a (%attributes (%text p n))))
    (if (zerop a)
        0
        (prog1 (let ((size (kiln-c:objc-send a "objectForKey:" :pointer (kiln-c:c-variable "NSFileSize"))))
                 (if (zerop size) 0 (kiln-c:objc-send size "unsignedLongLongValue" :u64)))
          (kiln-c:objc-release a)))))

(defui "app_set_mtime" (p n secs)
  (with-objects ((date (kiln-c:objc-send (kiln-c:objc-class "NSDate") "dateWithTimeIntervalSince1970:" :retained
                                         (float secs 1d0)))
                 (attrs (kiln-c:objc-send (kiln-c:objc-class "NSMutableDictionary") "dictionary" :retained)))
    (kiln-c:objc-send attrs "setObject:forKey:" :void date (kiln-c:c-variable "NSFileModificationDate"))
    (if (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSFileManager") "defaultManager" :pointer)
                          "setAttributes:ofItemAtPath:error:" :bool attrs (kiln-c:objc-string (%text p n)) 0)
        1 0)))

(defun %put-text (text buf cap)
  "TEXT's UTF-8 into BUF (an octet vector, CAP long) when it fits: its length in bytes."
  (let ((bytes (seal:utf8-encode text)))
    (when (and (vectorp buf) (<= (length bytes) (min cap (length buf)))) (replace buf bytes))
    (length bytes)))

(defui "app_documents" (buf cap)
  (let* ((urls (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSFileManager") "defaultManager" :pointer)
                                 "URLsForDirectory:inDomains:" :pointer 9 1))   ; the documents folder, the user's
         (url (if (zerop urls) 0 (kiln-c:objc-send urls "firstObject" :pointer))))
    (%put-text (if (zerop url) "" (%ns-string-of (kiln-c:objc-send url "path" :pointer))) buf cap)))

(defui "app_copy" (p n)
  (with-objects ((s (%string (%text p n))))
    (main (main (kiln-c:objc-class "UIPasteboard") "generalPasteboard" :pointer) "setString:" :void s))
  1)

(defui "app_utc_offset" ()
  (+ 86400 (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSTimeZone") "localTimeZone" :pointer)
                             "secondsFromGMT" :s64)))

;;; ---- pictures: a thumbnail's pixels, a smaller JPEG (ImageIO: no UIKit, any thread) -----------------------------

(defun %thumbnail-image (path max-side)
  "A CGImage (+1) of the picture at PATH, scaled to fit MAX-SIDE pixels and turned upright -- 0 if it does not decode."
  (%frameworks)
  (with-objects ((url (%url path))
                 (opts (kiln-c:objc-send (kiln-c:objc-class "NSMutableDictionary") "dictionary" :retained))
                 (side (kiln-c:objc-send (kiln-c:objc-class "NSNumber") "numberWithInteger:" :retained max-side)))
    (let ((yes (kiln-c:c-variable "kCFBooleanTrue")))
      (kiln-c:objc-send opts "setObject:forKey:" :void yes (kiln-c:c-variable "kCGImageSourceCreateThumbnailFromImageAlways"))
      (kiln-c:objc-send opts "setObject:forKey:" :void yes (kiln-c:c-variable "kCGImageSourceCreateThumbnailWithTransform"))
      (kiln-c:objc-send opts "setObject:forKey:" :void side (kiln-c:c-variable "kCGImageSourceThumbnailMaxPixelSize")))
    (let ((src (kiln-c:c-call "CGImageSourceCreateWithURL" :pointer url 0)))
      (if (zerop src)
          0
          (prog1 (kiln-c:c-call "CGImageSourceCreateThumbnailAtIndex" :pointer src 0 opts)
            (kiln-c:c-call "CFRelease" :void src))))))

(defui "app_thumbnail" (p n max-side buf cap bg)
  ;; the pixels as a glass framebuffer's: one little-endian word each, #x00RRGGBB, over BG; (W << 16) | H, or 0
  (let ((img (%thumbnail-image (%text p n) max-side)))
    (if (zerop img)
        0
        (let* ((w (kiln-c:c-call "CGImageGetWidth" :u64 img)) (h (kiln-c:c-call "CGImageGetHeight" :u64 img))
               (bytes (* w h 4)))
          (prog1
              (if (or (zerop w) (zerop h) (>= w 65536) (>= h 65536) (> bytes cap) (not (vectorp buf)) (> bytes (length buf)))
                  0
                  (let ((mem (kiln-c:c-alloc bytes)) (space (kiln-c:c-call "CGColorSpaceCreateDeviceRGB" :pointer)))
                    (unwind-protect
                         ;; BGRA in memory, alpha skipped: noneSkipFirst (6) | byteOrder32Little (2 << 12)
                         (let ((ctx (kiln-c:c-call "CGBitmapContextCreate" :pointer mem w h 8 (* w 4) space 8198)))
                           (if (zerop ctx)
                               0
                               (progn
                                 (kiln-c:c-call "CGContextSetRGBFillColor" :void ctx (/ (ldb (byte 8 16) bg) 255d0)
                                                (/ (ldb (byte 8 8) bg) 255d0) (/ (ldb (byte 8 0) bg) 255d0) 1d0)
                                 (kiln-c:c-call "CGContextFillRect" :void ctx 0d0 0d0 (float w 1d0) (float h 1d0))
                                 (kiln-c:c-call "CGContextDrawImage" :void ctx 0d0 0d0 (float w 1d0) (float h 1d0) img)
                                 (kiln-c:c-call "CFRelease" :void ctx)
                                 (kiln-c:c-copy-out mem buf :end bytes)
                                 (logior (ash w 16) h))))
                      (kiln-c:c-call "CGColorSpaceRelease" :void space)
                      (kiln-c:c-free mem))))
            (kiln-c:c-call "CGImageRelease" :void img))))))

(defui "app_image_jpeg" (p n max-side op on quality)
  (let ((img (%thumbnail-image (%text p n) max-side)) (out (%text op on)))
    (if (zerop img)
        0
        (prog1
            (with-objects ((url (%url out)) (type (%string "public.jpeg"))
                           (opts (kiln-c:objc-send (kiln-c:objc-class "NSMutableDictionary") "dictionary" :retained))
                           (q (kiln-c:objc-send (kiln-c:objc-class "NSNumber") "numberWithDouble:" :retained (/ quality 100d0))))
              (kiln-c:objc-send opts "setObject:forKey:" :void q (kiln-c:c-variable "kCGImageDestinationLossyCompressionQuality"))
              (let ((dst (kiln-c:c-call "CGImageDestinationCreateWithURL" :pointer url type 1 0)))
                (if (zerop dst)
                    0
                    (progn
                      (kiln-c:c-call "CGImageDestinationAddImage" :void dst img opts)
                      (prog1 (if (kiln-c:c-call "CGImageDestinationFinalize" :bool dst)
                                 (funcall (gethash "app_file_size" *calls*) (seal:utf8-encode out) (length (seal:utf8-encode out)))
                                 0)
                        (kiln-c:c-call "CFRelease" :void dst))))))
          (kiln-c:c-call "CGImageRelease" :void img)))))

;;; ---- alerts with fields ------------------------------------------------------------------------------------------
;;; A button's handler is one block for every native alert, recording the UIAlertAction; the alert's fields are read
;;; when the event is: (:alert alert (index text ...)).

(defvar *native-alerts* (make-hash-table) "an alert's handle: its UIAlertController (retained)")
(defvar *native-alert-actions* (make-hash-table) "a UIAlertAction: (alert-handle . index)")
(defvar *native-alert-block* (make-array 1 :initial-element 0))
(defvar *native-alert-reader* (kiln-c:make-ring-reader))

(defun %poll-native ()
  (unless (zerop (svref *native-alert-block* 0))
    (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring (svref *native-alert-block* 0)) *native-alert-reader*))
      (let* ((where (gethash (second call) *native-alert-actions*))
             (alert (and where (gethash (car where) *native-alerts*))))
        (when alert
          (let* ((fields (kiln-c:objc-send alert "textFields" :pointer))
                 (n (if (zerop fields) 0 (kiln-c:objc-send fields "count" :u64)))
                 (texts (loop for i below n
                              collect (%ns-string-of (kiln-c:objc-send (kiln-c:objc-send fields "objectAtIndex:" :pointer i)
                                                                       "text" :pointer)))))
            (remhash (car where) *native-alerts*)
            (kiln-swift::%deliver :alert (car where) (cons (cdr where) texts))
            (kiln-c:objc-release alert)))))))

(defun %native-alert-block ()
  (when (zerop (svref *native-alert-block* 0))
    (setf (svref *native-alert-block* 0) (kiln-c:c-block 32))
    (kiln-swift:add-poller '%poll-native))
  (svref *native-alert-block* 0))

(defui "app_alert" (tp tn mp mn sheet)
  (let ((title (if (plusp tn) (%string (%text tp tn)) 0)) (message (if (plusp mn) (%string (%text mp mn)) 0)))
    (let ((alert (main (kiln-c:objc-class "UIAlertController") "alertControllerWithTitle:message:preferredStyle:"
                       :retained title message (if (zerop sheet) 1 0)))
          (h (%mint)))
      (kiln-c:objc-release title) (kiln-c:objc-release message)
      (setf (gethash h *native-alerts*) alert)
      h)))

(defui "app_alert_action" (h p n style)
  (let ((alert (gethash h *native-alerts*)))
    (if (not alert)
        (%swift "app_alert_action" h p n style)
        (with-objects ((title (%string (%text p n))) (actions (main alert "actions" :retained)))
          (let ((index (main actions "count" :u64))
                (action (main (kiln-c:objc-class "UIAlertAction") "actionWithTitle:style:handler:" :retained
                              title (case style (1 1) (2 2) (t 0)) (%native-alert-block))))   ; default cancel destructive
            (setf (gethash action *native-alert-actions*) (cons h index))
            (main alert "addAction:" :void action)
            (kiln-c:objc-release action)
            index)))))

(defui "app_alert_field" (h pp pn tp tn secure)
  (let ((alert (gethash h *native-alerts*)))
    (if (not alert)
        (%swift "app_alert_field" h pp pn tp tn secure)
        (progn
          (main alert "addTextFieldWithConfigurationHandler:" :void 0)       ; then the field it made, set up here
          (let ((field (with-objects ((fields (main alert "textFields" :retained)))   ; a copy, maybe autoreleased
                         (main fields "lastObject" :pointer))))                        ; the alert keeps the field
            (with-objects ((placeholder (%string (%text pp pn))) (value (%string (%text tp tn))))
              (main field "setPlaceholder:" :void placeholder)
              (main field "setText:" :void value))
            (main field "setSecureTextEntry:" :void (if (zerop secure) 0 1))
            (main field "setAutocapitalizationType:" :void 0)
            (main field "setAutocorrectionType:" :void 1)                     ; no
            (main field "setClearButtonMode:" :void 1))                       ; while editing
          1))))

(defui "app_alert_show" (h)
  (let ((alert (gethash h *native-alerts*)))
    (if (not alert)
        (%swift "app_alert_show" h)
        (progn (%center-popover alert) (%present alert)))))

;;; ---- forms -------------------------------------------------------------------------------------------------------
;;; A grouped table presented in a navigation controller: a cell made ahead per field (a label and its control) and
;;; per button, answered by index path; Cancel and Save in the bar.  Closing it reads the controls: (:form h (1 v ...))
;;; or (:form h (0)).

(defstruct (nform (:constructor %make-nform)) controller (fields '()) (buttons '()) note source nav)

(defvar *forms* (make-hash-table) "a form's handle: its NFORM")

(defun %form-close (h saved)
  (let ((f (gethash h *forms*)))
    (when f
      (main (main (nform-controller f) "view" :pointer) "endEditing:" :bool 1)
      (kiln-swift::%deliver :form h (if saved (cons 1 (mapcar #'%field-value (nform-fields f))) (list 0)))
      (unless (zerop (or (nform-nav f) 0)) (main (nform-nav f) "dismissViewControllerAnimated:completion:" :void 1 0))
      (remhash h *forms*))))

(defun %field-value (field)
  "A field's value now, read from its control: (kind control . initial)."
  (destructuring-bind (kind control . nil) field
    (case kind
      (4 (if (main control "isOn" :bool) "1" "0"))                            ; a switch
      (5 (with-objects ((children (main (main control "menu" :pointer) "children" :retained)))   ; the one marked
           (let ((n (main children "count" :u64)))
             (princ-to-string (or (loop for i below n
                                        when (= 1 (main (main children "objectAtIndex:" :pointer i) "state" :s64)) return i)
                                  0)))))
      (t (%ns-string-of (main control "text" :pointer))))))

(defui "app_form" (tp tn sp sn)
  (let* ((h (%mint))
         (vc (%new "UITableViewController" "initWithStyle:" 2))               ; inset grouped
         (item (main vc "navigationItem" :pointer)))
    (with-objects ((title (%string (%text tp tn)))) (main vc "setTitle:" :void title))
    (with-objects ((cancel-action (%action "Cancel" (lambda () (%form-close h nil)) h nil)))
      (with-objects ((cancel (%new "UIBarButtonItem" "initWithBarButtonSystemItem:primaryAction:" 1 cancel-action)))
        (main item "setLeftBarButtonItem:" :void cancel)))
    (with-objects ((save-action (%action (if (plusp sn) (%text sp sn) "Save") (lambda () (%form-close h t)) h nil)))
      (with-objects ((save (%new "UIBarButtonItem" "initWithPrimaryAction:" save-action)))
        (main save "setStyle:" :void 2)                                       ; done
        (main item "setRightBarButtonItem:" :void save)))
    (setf (gethash h *forms*) (%make-nform :controller vc))
    h))

(defun %form-row (label control)
  "A cell (+1): LABEL, then CONTROL to the right, in a row held to the cell's margins."
  (let ((cell (%new "UITableViewCell" "initWithStyle:reuseIdentifier:" 0 0))
        (l (%new "UILabel")))
    (main cell "setSelectionStyle:" :void 0)
    (with-objects ((s (%string label))
                   (font (main (kiln-c:objc-class "UIFont") "preferredFontForTextStyle:" :retained
                               (kiln-c:c-variable "UIFontTextStyleBody"))))
      (main l "setText:" :void s)
      (main l "setFont:" :void font))
    (main l "setContentHuggingPriority:forAxis:" :void 1000.0 0)              ; required, horizontal
    (with-objects ((views (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
      (main views "addObject:" :void l)
      (main views "addObject:" :void control)
      (with-objects ((row (%new "UIStackView" "initWithArrangedSubviews:" views)))
        (main row "setSpacing:" :void 12d0)
        (main row "setAlignment:" :void 3)                                     ; centre
        (main row "setTranslatesAutoresizingMaskIntoConstraints:" :void 0)
        (let ((content (main cell "contentView" :pointer)))
          (main content "addSubview:" :void row)
          (with-objects ((margins (main content "layoutMarginsGuide" :retained))
                         (constraints (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
            (flet ((tie (a b k) (with-objects ((x (main row a :retained)) (y (main (if (member a '("leadingAnchor" "trailingAnchor") :test #'string=) margins content) b :retained)))
                                  (with-objects ((c (main x "constraintEqualToAnchor:constant:" :retained y k)))
                                    (main constraints "addObject:" :void c)))))
              (tie "leadingAnchor" "leadingAnchor" 0d0)
              (tie "trailingAnchor" "trailingAnchor" 0d0)
              (tie "topAnchor" "topAnchor" 6d0)
              (tie "bottomAnchor" "bottomAnchor" -6d0))
            (with-objects ((height (main row "heightAnchor" :retained)))
              (with-objects ((c (main height "constraintGreaterThanOrEqualToConstant:" :retained 32d0)))
                (main constraints "addObject:" :void c)))
            (main (kiln-c:objc-class "NSLayoutConstraint") "activateConstraints:" :void constraints)))))
    (kiln-c:objc-release l)
    cell))

(defun %spaced (control)
  "CONTROL at the right edge of a row (a spacer before it), as Settings has a switch: a stack (+1)."
  (with-objects ((spacer (%new "UIView")) (views (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
    (main spacer "setContentHuggingPriority:forAxis:" :void 250.0 0)
    (main views "addObject:" :void spacer)
    (main views "addObject:" :void control)
    (%new "UIStackView" "initWithArrangedSubviews:" views)))

(defui "app_form_field" (h p n)
  (let ((f (gethash h *forms*)))
    (if (not f)
        (%swift "app_form_field" h p n)
        (let* ((m (%terms p n))
               (kind (let ((k (gethash "KIND" m))) (if (integerp k) (max 0 k) 0)))
               (value (let ((v (gethash "VALUE" m))) (if (stringp v) v "")))
               (control
                 (case kind
                   (4 (let ((sw (%new "UISwitch"))) (main sw "setOn:" :void (if (equal value "1") 1 0)) sw))
                   (5 (let* ((choices (remove-if-not #'stringp (let ((c (gethash "CHOICES" m))) (if (listp c) c '()))))
                             (chosen (or (ignore-errors (parse-integer value)) 0))
                             (b (main (kiln-c:objc-class "UIButton") "buttonWithType:" :retained 1))
                             (children (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
                        (loop for title in choices for k from 0
                              do (with-objects ((a (%action title (lambda ()) h nil)))   ; the button marks it
                                   (main a "setState:" :void (if (= k chosen) 1 0))
                                   (main children "addObject:" :void a)))
                        (with-objects ((menu (main (kiln-c:objc-class "UIMenu") "menuWithChildren:" :retained children)))
                          (main b "setMenu:" :void menu))
                        (kiln-c:objc-release children)
                        (main b "setShowsMenuAsPrimaryAction:" :void 1)
                        (main b "setChangesSelectionAsPrimaryAction:" :void 1)
                        (main b "setContentHorizontalAlignment:" :void 2)       ; trailing... right
                        b))
                   (t (let ((field (%new "UITextField")))
                        (with-objects ((v (%string value))
                                       (ph (%string (let ((x (gethash "PLACEHOLDER" m))) (if (stringp x) x "")))))
                          (main field "setText:" :void v)
                          (main field "setPlaceholder:" :void ph))
                        (main field "setTextAlignment:" :void 2)                ; right
                        (main field "setAutocapitalizationType:" :void 0)
                        (main field "setAutocorrectionType:" :void 1)
                        (main field "setSecureTextEntry:" :void (if (= kind 2) 1 0))
                        (main field "setKeyboardType:" :void (case kind (1 4) (3 3) (t 0)))   ; number pad, URL
                        (main field "setClearButtonMode:" :void 1)
                        field))))
               (row-control (if (member kind '(4 5)) (%spaced control) (kiln-c:objc-retain control)))
               (cell (%form-row (let ((l (gethash "LABEL" m))) (if (stringp l) l "")) row-control)))
          (kiln-c:objc-release row-control)
          (setf (nform-fields f) (append (nform-fields f) (list (list* kind control cell))))
          (1- (length (nform-fields f)))))))

(defui "app_form_button" (h p n)
  (let ((f (gethash h *forms*)))
    (if (not f)
        (%swift "app_form_button" h p n)
        (let ((cell (%new "UITableViewCell" "initWithStyle:reuseIdentifier:" 0 0)) (bh (%mint)))
          (with-objects ((s (%string (%text p n)))
                         (tint (main (kiln-c:objc-class "UIColor") "tintColor" :retained)))
            (main (main cell "textLabel" :pointer) "setText:" :void s)
            (main (main cell "textLabel" :pointer) "setTextColor:" :void tint))
          (setf (nform-buttons f) (append (nform-buttons f) (list (cons bh cell))))
          bh))))

(defui "app_form_note" (h p n)
  (let ((f (gethash h *forms*)))
    (if (not f) (%swift "app_form_note" h p n) (progn (setf (nform-note f) (%text p n)) 1))))

(defun %form-answers (h f)
  "F's source: its sections and cells answered by index path, its footnote under the last section."
  (let* ((o (%source-for h 5 (%native-class)))
         (sections (if (nform-buttons f) 2 1))
         (counts (kiln-c:c-alloc 16)) (notes (kiln-c:c-alloc 16)))
    (kiln-c:c-set counts 0 (length (nform-fields f)))
    (kiln-c:c-set counts 8 (length (nform-buttons f)))
    (kiln-c:c-set notes 0 0) (kiln-c:c-set notes 8 0)
    (when (nform-note f) (kiln-c:c-set notes (* 8 (1- sections)) (%string (nform-note f))))
    (multiple-value-bind (place total)
        (kiln-c:c-sections (list (mapcar #'cddr (nform-fields f)) (mapcar #'cdr (nform-buttons f))))
      (kiln-c:objc-recorder-answer o "numberOfSectionsInTableView:" sections)
      (kiln-c:objc-recorder-answer o "tableView:numberOfRowsInSection:" counts :index-arg 3 :count 2)
      (kiln-c:objc-recorder-answer o "tableView:titleForFooterInSection:" notes :index-arg 3 :count 2)
      (kiln-c:objc-recorder-answer o "tableView:cellForRowAtIndexPath:" place :index-path-arg 3 :count total))
    o))

(defui "app_form_show" (h)
  (let ((f (gethash h *forms*)))
    (if (not f)
        (%swift "app_form_show" h)
        (let* ((vc (nform-controller f)) (table (main vc "tableView" :pointer)) (o (%form-answers h f)))
          (main table "setDataSource:" :void o)
          (main table "setDelegate:" :void o)
          (let ((nav (%new "UINavigationController" "initWithRootViewController:" vc)))
            (setf (nform-nav f) nav (nform-source f) o)
            (main nav "setModalInPresentation:" :void 1)                    ; Cancel or Save, not a swipe that loses edits
            (%present nav))))))

;;; a tap on a form's button: (:tap button)
(setf (gethash "tableView:didSelectRowAtIndexPath:" *source-handlers*)
      (lambda (h call)
        (let ((f (gethash h *forms*)))
          (if (not f)
              (%list-selected h (third call) (fourth call))                   ; a list's, as darwin-ui.lisp has it
              (let ((section (kiln-c:objc-send (fourth call) "indexAtPosition:" :u64 0))
                    (row (kiln-c:objc-send (fourth call) "indexAtPosition:" :u64 1)))
                (main (third call) "deselectRowAtIndexPath:animated:" :void (fourth call) 1)
                (when (= section 1)
                  (let ((b (nth row (nform-buttons f)))) (when b (kiln-swift::%deliver :tap (car b) nil)))))))))

;;; ---- a Lightning invoice ------------------------------------------------------------------------------------------
;;; The amount, the QR code a wallet scans (CoreImage's generator, scaled without smoothing), the bolt11, Copy and Open
;;; in Wallet, and a status line; Done closes it: (:invoice h).

(defvar *invoices* (make-hash-table) "an invoice's handle: (status-label nav bolt11)")

(defun %qr-image (text)
  "A UIImage (+1) of TEXT's QR code, eight pixels a module -- 0 if CoreImage made none."
  (%frameworks)
  (let ((filter (kiln-c:objc-send (kiln-c:objc-class "CIFilter") "filterWithName:" :pointer (kiln-c:objc-string "CIQRCodeGenerator"))))
    (if (zerop filter)
        0
        (let ((bytes (seal:utf8-encode text)))
          (with-objects ((data (kiln-c:objc-send (kiln-c:objc-class "NSData") "dataWithBytes:length:" :retained bytes (length bytes))))
            (kiln-c:objc-send filter "setValue:forKey:" :void data (kiln-c:objc-string "inputMessage"))
            (kiln-c:objc-send filter "setValue:forKey:" :void (kiln-c:objc-string "M") (kiln-c:objc-string "inputCorrectionLevel")))
          (let ((out (kiln-c:objc-send filter "outputImage" :pointer)) (scale (kiln-c:c-alloc 48)))
            (unwind-protect
                 (if (zerop out)
                     0
                     ;; a CGAffineTransform is six doubles, more than registers carry: passed by its address
                     (progn
                       (loop for v in '(8d0 0d0 0d0 8d0 0d0 0d0) for i from 0
                             do (kiln-c:c-set scale (* 8 i) (kiln-c::%double-bits v)))
                       (let* ((big (kiln-c:objc-send out "imageByApplyingTransform:" :pointer scale))
                              (ctx (kiln-c:objc-send (kiln-c:objc-class "CIContext") "context" :pointer)))
                         (multiple-value-bind (ex ey ew eh) (kiln-c:objc-send big "extent" :doubles)
                           (let ((cg (kiln-c:objc-send ctx "createCGImage:fromRect:" :pointer big ex ey ew eh)))
                             (if (zerop cg)
                                 0
                                 (prog1 (kiln-c:objc-send (kiln-c:objc-class "UIImage") "imageWithCGImage:" :retained cg)
                                   (kiln-c:c-call "CGImageRelease" :void cg))))))))
              (kiln-c:c-free scale)))))))

(defun %invoice-close (h)
  (let ((inv (gethash h *invoices*)))
    (when inv
      (kiln-swift::%deliver :invoice h nil)
      (main (second inv) "dismissViewControllerAnimated:completion:" :void 1 0)
      (remhash h *invoices*))))

(defun %label (text &key style mono (lines 1) (align 1) (color "labelColor"))
  "A UILabel (+1)."
  (let ((l (%new "UILabel")))
    (with-objects ((s (%string text))
                   (font (cond (mono (main (kiln-c:objc-class "UIFont") "monospacedSystemFontOfSize:weight:" :retained mono 0d0))
                               (t (main (kiln-c:objc-class "UIFont") "preferredFontForTextStyle:" :retained
                                        (kiln-c:c-variable (or style "UIFontTextStyleBody"))))))
                   (c (main (kiln-c:objc-class "UIColor") color :retained)))
      (main l "setText:" :void s)
      (main l "setFont:" :void font)
      (main l "setTextColor:" :void c))
    (main l "setNumberOfLines:" :void lines)
    (main l "setTextAlignment:" :void align)
    l))

(defun %config-button (config title symbol action)
  "A UIButton (+1) of the configuration CONFIG (\"borderedButtonConfiguration\" ...), TITLE and SYMBOL, doing ACTION."
  (with-objects ((c (main (kiln-c:objc-class "UIButtonConfiguration") config :retained))
                 (s (%string title))
                 (image (with-objects ((n (%string symbol)))
                          (main (kiln-c:objc-class "UIImage") "systemImageNamed:" :retained n))))
    (main c "setTitle:" :void s)
    (main c "setImage:" :void image)
    (main c "setImagePadding:" :void 6d0)
    ;; RETAINED where it is made: the main queue lets an autoreleased answer go when the call's block ends
    (main (kiln-c:objc-class "UIButton") "buttonWithConfiguration:primaryAction:" :retained c action)))

(defvar *wallet-block* (make-array 1 :initial-element 0) "Open in Wallet's completion block")
(defvar *wallet-invoice* (make-array 1 :initial-element 0) "the invoice Open in Wallet was last tapped on")

(defun %open-wallet (h bolt11)
  (with-objects ((s (%string (format nil "lightning:~a" bolt11))))
    (let ((url (kiln-c:objc-send (kiln-c:objc-class "NSURL") "URLWithString:" :pointer s)))
      (unless (zerop url)
        (when (zerop (svref *wallet-block* 0))
          (setf (svref *wallet-block* 0) (kiln-c:c-block 4))
          (kiln-swift:add-poller
           (let ((reader (kiln-c:make-ring-reader)))
             (lambda ()
               (dolist (call (kiln-c:c-ring-take (kiln-c:c-block-ring (svref *wallet-block* 0)) reader))
                 (when (zerop (logand (second call) 1))                      ; ok NO: no wallet opens lightning:
                   (let ((inv (gethash (svref *wallet-invoice* 0) *invoices*)))
                     (when inv
                       (with-objects ((t2 (%string "No wallet on this phone opens lightning: links. Copy the invoice instead.")))
                         (main (first inv) "setText:" :void t2)))))))))))
        (setf (svref *wallet-invoice* 0) h)
        (main (main (kiln-c:objc-class "UIApplication") "sharedApplication" :pointer)
              "openURL:options:completionHandler:" :void url
              (kiln-c:objc-send (kiln-c:objc-class "NSDictionary") "dictionary" :pointer)
              (svref *wallet-block* 0)))))

(defui "app_invoice" (zero p n)
  (declare (ignore zero))
  (let* ((m (%terms p n)) (h (%mint))
         (title (let ((v (gethash "TITLE" m))) (if (stringp v) v "Invoice")))
         (amount (let ((v (gethash "AMOUNT" m))) (if (stringp v) v "")))
         (bolt11 (let ((v (gethash "BOLT11" m))) (if (stringp v) v "")))
         (vc (%new "UIViewController")) (v (main vc "view" :pointer)))
    (with-objects ((back (main (kiln-c:objc-class "UIColor") "systemBackgroundColor" :retained)) (s (%string title)))
      (main v "setBackgroundColor:" :void back)
      (main vc "setTitle:" :void s))
    (with-objects ((done-action (%action "Done" (lambda () (%invoice-close h)) h nil)))
      (with-objects ((done (%new "UIBarButtonItem" "initWithBarButtonSystemItem:primaryAction:" 0 done-action)))
        (main (main vc "navigationItem" :pointer) "setRightBarButtonItem:" :void done)))
    (let* ((amount-label (%label amount :style "UIFontTextStyleTitle1"))
           (qr (let ((image (%qr-image (string-upcase bolt11))))
                 (prog1 (%new "UIImageView" "initWithImage:" image) (kiln-c:objc-release image))))
           (text (%label bolt11 :mono 11d0 :lines 3 :color "secondaryLabelColor"))
           (status (%label "Waiting for payment..." :style "UIFontTextStyleSubheadline" :lines 0 :color "secondaryLabelColor"))
           (copy (with-objects ((a (%action "Copy" (lambda ()
                                                     (with-objects ((s (%string bolt11)) (c (%string "Copied")))
                                                       (main (main (kiln-c:objc-class "UIPasteboard") "generalPasteboard" :pointer) "setString:" :void s)
                                                       (main status "setText:" :void c)))
                                            h nil)))
                   (%config-button "borderedButtonConfiguration" "Copy" "doc.on.doc" a)))
           (open (with-objects ((a (%action "Open in Wallet" (lambda () (%open-wallet h bolt11)) h nil)))
                   (%config-button "borderedProminentButtonConfiguration" "Open in Wallet" "bolt.fill" a)))
           (buttons (with-objects ((views (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
                      (main views "addObject:" :void copy) (main views "addObject:" :void open)
                      (%new "UIStackView" "initWithArrangedSubviews:" views)))
           (stack (with-objects ((views (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
                    (dolist (x (list amount-label qr text buttons status)) (main views "addObject:" :void x))
                    (%new "UIStackView" "initWithArrangedSubviews:" views))))
      (main text "setLineBreakMode:" :void 5)                                  ; truncating the middle
      (main qr "setContentMode:" :void 1)                                      ; aspect fit
      (main (main qr "layer" :pointer) "setMagnificationFilter:" :void (kiln-c:c-variable "kCAFilterNearest"))
      (with-objects ((white (%white))) (main qr "setBackgroundColor:" :void white))
      (main buttons "setSpacing:" :void 12d0)
      (main buttons "setDistribution:" :void 1)                                ; fill equally
      (main stack "setAxis:" :void 1)
      (main stack "setAlignment:" :void 3)                                     ; centre
      (main stack "setSpacing:" :void 18d0)
      (dolist (x (list qr stack)) (main x "setTranslatesAutoresizingMaskIntoConstraints:" :void 0))
      (main v "addSubview:" :void stack)
      (with-objects ((constraints (main (kiln-c:objc-class "NSMutableArray") "array" :retained))
                     (safe (main v "safeAreaLayoutGuide" :retained)) (margins (main v "layoutMarginsGuide" :retained)))
        (flet ((add (c) (main constraints "addObject:" :void c) (kiln-c:objc-release c))
               (anchor (o name) (main o name :retained)))
          (with-objects ((a (anchor stack "topAnchor")) (b (anchor safe "topAnchor")))
            (add (main a "constraintEqualToAnchor:constant:" :retained b 24d0)))
          (with-objects ((a (anchor stack "leadingAnchor")) (b (anchor margins "leadingAnchor")))
            (add (main a "constraintEqualToAnchor:" :retained b)))
          (with-objects ((a (anchor stack "trailingAnchor")) (b (anchor margins "trailingAnchor")))
            (add (main a "constraintEqualToAnchor:" :retained b)))
          (dolist (x (list text buttons status))
            (with-objects ((a (anchor x "widthAnchor")) (b (anchor stack "widthAnchor")))
              (add (main a "constraintEqualToAnchor:" :retained b))))
          (dolist (dim '("widthAnchor" "heightAnchor"))
            (with-objects ((a (anchor qr dim))) (add (main a "constraintEqualToConstant:" :retained 260d0)))))
        (main (kiln-c:objc-class "NSLayoutConstraint") "activateConstraints:" :void constraints))
      (let ((nav (%new "UINavigationController" "initWithRootViewController:" vc)))
        (setf (gethash h *invoices*) (list status nav bolt11))
        (%present nav))
      (mapc #'kiln-c:objc-release (list amount-label qr text copy open buttons stack vc))
      h)))

(defui "app_invoice_status" (h p n)
  (let ((inv (gethash h *invoices*)))
    (if (not inv)
        (%swift "app_invoice_status" h p n)
        (let* ((m (%terms p n)) (label (first inv))
               (text (let ((v (gethash "TEXT" m))) (if (stringp v) v "")))
               (paid (let ((v (gethash "PAID" m))) (and (integerp v) (/= v 0)))))
          (with-objects ((s (%string text))) (main label "setText:" :void s))
          (when paid
            (with-objects ((green (main (kiln-c:objc-class "UIColor") "systemGreenColor" :retained))
                           (font (main (kiln-c:objc-class "UIFont") "preferredFontForTextStyle:" :retained
                                       (kiln-c:c-variable "UIFontTextStyleHeadline"))))
              (main label "setTextColor:" :void green)
              (main label "setFont:" :void font)))
          1))))

;;; ---- Quick Look, the document picker, a file's share sheet ---------------------------------------------------------

(defui "app_preview" (p n)
  (let* ((h (%mint)) (o (%source-for h 2 (%native-class))) (url (%url (%text p n))))
    (kiln-c:objc-recorder-answer o "numberOfPreviewItemsInPreviewController:" 1)
    (kiln-c:objc-recorder-answer o "previewController:previewItemAtIndex:" url)   ; kept: the source answers it
    (let ((ql (%new "QLPreviewController")))
      (main ql "setDataSource:" :void o)
      (main ql "setDelegate:" :void o)                                     ; no editing: unanswered, 0, disabled
      (%present ql)
      (kiln-c:objc-release ql))
    h))

(setf (gethash "previewControllerDidDismiss:" *source-handlers*)
      (lambda (h call) (declare (ignore call)) (kiln-swift::%deliver :previewed h nil)))

(defui "app_pick_file" ()
  (%frameworks)
  (let* ((h (%mint))
         (picker (with-objects ((types (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained
                                             (kiln-c:c-variable "UTTypeItem"))))
                   (%new "UIDocumentPickerViewController" "initForOpeningContentTypes:asCopy:" types 1))))
    (main picker "setDelegate:" :void (%source-for h 0 (%native-class)))
    (%present picker)
    (kiln-c:objc-release picker)
    h))

(defvar *pickers* (make-hash-table) "a picker's handle: what it is for -- (:into dir) or (:folder key); else a file")

(setf (gethash "documentPicker:didPickDocumentsAtURLs:" *source-handlers*)
      (lambda (h call)
        (let* ((urls (fourth call)) (what (gethash h *pickers*)))
          (remhash h *pickers*)
          (case (first what)
            (:into (%picked-into (second what) urls))
            (:folder (%folder-picked h (second what) urls))
            (t (let ((url (if (zerop urls) 0 (kiln-c:objc-send urls "firstObject" :pointer))))
                 (kiln-swift::%deliver :picked h (if (zerop url) "" (%ns-string-of (kiln-c:objc-send url "path" :pointer))))))))))

(setf (gethash "documentPickerWasCancelled:" *source-handlers*)
      (lambda (h call) (declare (ignore call))
        (let ((what (gethash h *pickers*)))
          (remhash h *pickers*)
          (case (first what)
            (:into)
            (:folder (kiln-swift::%deliver :folder h ""))            ; "": nothing was chosen
            (t (kiln-swift::%deliver :picked h ""))))))

(defui "app_share_file" (p n)
  (with-objects ((url (%url (%text p n))))
    (with-objects ((items (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained url)))
      (let ((sheet (%new "UIActivityViewController" "initWithActivityItems:applicationActivities:" items 0))
            (h (%mint)) (b (kiln-c:c-block 4)))
        (push (list b (kiln-c:make-ring-reader) h) (svref *shares* 0))
        (%target)
        (main sheet "setCompletionWithItemsHandler:" :void b)
        (%center-popover sheet)
        (%present sheet)
        (kiln-c:objc-release sheet)
        h))))

;;; ---- the phone's files (Files.swift's files_*): the Documents folder, the document picker, a folder kept ----------

(defun %documents-path ()
  "The app's Documents folder: what the Files app shows as On My iPhone > the app.  A TV's cannot be written: the
   shim moved HOME into Library/Caches and made Documents there."
  (if (%tv-p)
      (concatenate 'string (string-right-trim "/" (or (modus-int::%cli-getenv "HOME") "/tmp")) "/Documents")
      (let* ((urls (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSFileManager") "defaultManager" :pointer)
                                     "URLsForDirectory:inDomains:" :pointer 9 1))
             (url (if (zerop urls) 0 (kiln-c:objc-send urls "firstObject" :pointer))))
        (if (zerop url) "" (%ns-string-of (kiln-c:objc-send url "path" :pointer))))))

(defui "files_documents" (buf cap) (%put-text (%documents-path) buf cap))

(defun %file-manager () (kiln-c:objc-send (kiln-c:objc-class "NSFileManager") "defaultManager" :pointer))

(defui "files_copy" (sp sn dp dn)
  (let ((dst (%text dp dn)))
    (if (probe-file dst)
        0
        (with-objects ((from (%string (%text sp sn))) (to (%string dst)))
          (if (kiln-c:objc-send (%file-manager) "copyItemAtPath:toPath:error:" :bool from to 0)
              1
              (progn (format t "~&files_copy: ~a failed~%" dst) 0))))))

(defun %free-name (name dir)
  "A name not yet taken in DIR: \"song.mp3\", then \"song 2.mp3\", \"song 3.mp3\", ..."
  (let* ((dot (position #\. name :from-end t))
         (stem (if (and dot (plusp dot)) (subseq name 0 dot) name)) (ext (if (and dot (plusp dot)) (subseq name dot) "")))
    (loop for n from 1
          for path = (format nil "~a/~a" (string-right-trim "/" dir) (if (= n 1) name (format nil "~a ~d~a" stem n ext)))
          unless (probe-file path) return path)))

(defun %picked-into (dir urls)
  "The picker's own copies (in our tmp/...-Inbox) moved into DIR, each under a name not yet taken there."
  (ignore-errors (ensure-directories-exist (concatenate 'string (string-right-trim "/" dir) "/")))
  (unless (zerop urls)
    (dotimes (i (kiln-c:objc-send urls "count" :u64))
      (let* ((url (kiln-c:objc-send urls "objectAtIndex:" :pointer i))
             (scoped (kiln-c:objc-send url "startAccessingSecurityScopedResource" :bool))
             (from (kiln-c:objc-send url "path" :pointer)))
        (with-objects ((to (%string (%free-name (%ns-string-of (kiln-c:objc-send url "lastPathComponent" :pointer)) dir))))
          (unless (or (kiln-c:objc-send (%file-manager) "moveItemAtPath:toPath:error:" :bool from to 0)
                      (kiln-c:objc-send (%file-manager) "copyItemAtPath:toPath:error:" :bool from to 0))
            (format t "~&files_pick: ~a failed~%" (%ns-string-of from))))
        (when scoped (kiln-c:objc-send url "stopAccessingSecurityScopedResource" :void))))))

(defun %types (&rest names)
  "An NSArray (retained) of the UTTypes NAMES (\"UTTypeAudio\" ...)."
  (let ((a (main (kiln-c:objc-class "NSMutableArray") "array" :retained)))
    (dolist (n names) (main a "addObject:" :void (kiln-c:c-variable n)))
    a))

(defui "files_pick" (p n)
  (%frameworks)
  (if (or (%tv-p) (plusp (hash-table-count *pickers*)))                 ; a TV has none; one picker at a time
      0
      (let* ((h (%mint))
             (picker (with-objects ((types (%types "UTTypeAudio" "UTTypeMovie" "UTTypeImage" "UTTypePDF")))
                       (%new "UIDocumentPickerViewController" "initForOpeningContentTypes:asCopy:" types 1))))
        (setf (gethash h *pickers*) (list :into (if (plusp n) (%text p n) (%documents-path))))
        (main picker "setAllowsMultipleSelection:" :void 1)
        (main picker "setDelegate:" :void (%source-for h 0 (%native-class)))
        (%present picker)
        (kiln-c:objc-release picker)
        1)))

;; A FOLDER OF THE PERSON'S, chosen once and kept: the picker hands back a URL that is the app's only while it is
;; "accessing" it, so what is kept is its security-scoped bookmark (the user defaults, under the caller's key), which
;; files_folder_path resolves again on a later run.  Writing into it is then the image's own file I/O.

(defun %defaults () (kiln-c:objc-send (kiln-c:objc-class "NSUserDefaults") "standardUserDefaults" :pointer))

(defun %bookmark (url key)
  (let ((mark (kiln-c:objc-send url "bookmarkDataWithOptions:includingResourceValuesForKeys:relativeToURL:error:"
                                :pointer 0 0 0 0)))
    (unless (zerop mark)
      (with-objects ((k (%string (concatenate 'string "folder." key))))
        (main (%defaults) "setObject:forKey:" :void mark k)))))

(defun %folder-picked (h key urls)
  (let ((url (if (zerop urls) 0 (kiln-c:objc-send urls "firstObject" :pointer))))
    (if (zerop url)
        (kiln-swift::%deliver :folder h "")
        (progn
          (kiln-c:objc-send url "startAccessingSecurityScopedResource" :bool)   ; kept open: the app writes there now
          (when (plusp (length key)) (%bookmark url key))
          (kiln-swift::%deliver :folder h (%ns-string-of (kiln-c:objc-send url "path" :pointer)))))))

(defui "files_choose_folder" (k n)
  (%frameworks)
  (if (or (%tv-p) (plusp (hash-table-count *pickers*)))
      0
      (let* ((h (%mint))
             (picker (with-objects ((types (%types "UTTypeFolder")))
                       (%new "UIDocumentPickerViewController" "initForOpeningContentTypes:" types))))
        (setf (gethash h *pickers*) (list :folder (if (plusp n) (%text k n) "")))
        (main picker "setAllowsMultipleSelection:" :void 0)
        (main picker "setDelegate:" :void (%source-for h 0 (%native-class)))
        (%present picker)
        (kiln-c:objc-release picker)
        h)))

(defvar *folders-open* (make-hash-table :test 'equal) "a key: the folder's path, its access begun this run")

(defui "files_folder_path" (k n buf cap)
  (let* ((key (%text k n)) (open (gethash key *folders-open*)))
    (if open
        (%put-text open buf cap)
        (with-objects ((kk (%string (concatenate 'string "folder." key))))
          (let ((mark (kiln-c:objc-send (%defaults) "dataForKey:" :pointer kk)))
            (if (zerop mark)
                0
                (let* ((stale (kiln-c:c-alloc 8))
                       (url (kiln-c:objc-send (kiln-c:objc-class "NSURL") "URLByResolvingBookmarkData:options:relativeToURL:bookmarkDataIsStale:error:"
                                              :pointer mark 0 0 stale 0)))
                  (prog1
                      (if (or (zerop url) (not (kiln-c:objc-send url "startAccessingSecurityScopedResource" :bool)))
                          0
                          (let ((path (%ns-string-of (kiln-c:objc-send url "path" :pointer))))
                            (when (plusp (kiln-c:c-ref-u8 stale 0)) (%bookmark url key))
                            (setf (gethash key *folders-open*) path)
                            (%put-text path buf cap)))
                    (kiln-c:c-free stale)))))))))

;;; ---- Bluetooth LE links for a mesh (Bluetooth.swift's ble_*) ----------------------------------------------------
;;; This phone both a central (it finds and connects to others offering a service) and a peripheral (it offers the
;;; service, for others to connect to), each link a number, its bytes handed to Lisp as they come: (:ble 0 value),
;;; value (:state on), (:link link up max), (:data link bytes) or (:log text).  One service with one characteristic: a
;;; peer writes to it, and is told of what this side sends by notification; as a central this side writes to the
;;; other's and subscribes to it.  The managers' delegate is a recorder, its calls taken each frame -- but for a
;;; notification's value, which the characteristic holds only until the next: that one Lisp is asked as it comes.

(defstruct (radio (:conc-name radio%-)) delegate central peripheral service characteristic offered
  (reader (kiln-c:make-ring-reader))
  (links (make-hash-table)) (next-link 1)      ; link -> (:to peripheral characteristic) or (:from central)
  (of-peripheral (make-hash-table :test 'equal)) (of-central (make-hash-table :test 'equal))   ; identifier -> link
  (connecting (make-hash-table :test 'equal))  ; identifier -> peripheral (retained: CoreBluetooth holds it weakly)
  (keep (make-hash-table :test 'equal))        ; a linked peripheral, held
  (pending '())                                ; notifications waiting for room: (bytes . central)
  (data '()))                                  ; notifications' bytes, as they came: (peripheral-id . bytes), newest first

(defvar *radio* (make-array 1 :initial-element nil))

(defun %ble-send (&rest items) (kiln-swift::%deliver :ble 0 items))
(defun %ble-log (text) (%ble-send :log text))

(defun %ns-id (o) "An object's identifier (an NSUUID), as text." (%ns-string-of (kiln-c:objc-send (kiln-c:objc-send o "identifier" :pointer) "UUIDString" :pointer)))

(defun %data-bytes (data)
  (let* ((n (if (zerop data) 0 (kiln-c:objc-send data "length" :u64)))
         (v (make-array n :element-type '(unsigned-byte 8))))
    (when (plusp n) (kiln-c:c-copy-out (kiln-c:objc-send data "bytes" :pointer) v))
    v))

(defun %radio-class ()
  (kiln-c:c-library "/System/Library/Frameworks/CoreBluetooth.framework/CoreBluetooth")
  (let ((existing (kiln-c:objc-class "ModusRadio")))
    (if (plusp existing)
        existing
        (let ((cls (kiln-c:objc-define-recorder-class
                    "ModusRadio" nil
                    '(("centralManagerDidUpdateState:" . "v@:@")
                      ("centralManager:didDiscoverPeripheral:advertisementData:RSSI:" . "v@:@@@@")
                      ("centralManager:didConnectPeripheral:" . "v@:@@")
                      ("centralManager:didFailToConnectPeripheral:error:" . "v@:@@@")
                      ("centralManager:didDisconnectPeripheral:error:" . "v@:@@@")
                      ("peripheral:didDiscoverServices:" . "v@:@@")
                      ("peripheral:didDiscoverCharacteristicsForService:error:" . "v@:@@@")
                      ("peripheral:didUpdateNotificationStateForCharacteristic:error:" . "v@:@@@")
                      ("peripheralManagerDidUpdateState:" . "v@:@")
                      ("peripheralManager:didAddService:error:" . "v@:@@@")
                      ("peripheralManager:central:didSubscribeToCharacteristic:" . "v@:@@@")
                      ("peripheralManager:central:didUnsubscribeFromCharacteristic:" . "v@:@@@")
                      ("peripheralManager:didReceiveWriteRequests:" . "v@:@@")
                      ("peripheralManagerIsReadyToUpdateSubscribers:" . "v@:@")))))
          ;; a notification's value: copied as it comes (the next one replaces it)
          (kiln-c:objc-callback-method
           cls "peripheral:didUpdateValueForCharacteristic:error:" "v@:@@@"
           (lambda (xs ds) (declare (ignore ds))
             (let ((r (svref *radio* 0)))
               (when (and r (= (first xs) (radio%-delegate r)))
                 (push (cons (%ns-id (third xs)) (%data-bytes (kiln-c:objc-send (fourth xs) "value" :pointer))) (radio%-data r))))
             0))
          cls))))

(defun %uuid-array (uuid)
  (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained uuid))

(defun %scan (r)
  (with-objects ((services (%uuid-array (radio%-service r))) (no (main (kiln-c:objc-class "NSNumber") "numberWithBool:" :retained 0)))
    (with-objects ((options (main (kiln-c:objc-class "NSDictionary") "dictionaryWithObject:forKey:" :retained
                                  no (kiln-c:c-variable "CBCentralManagerScanOptionAllowDuplicatesKey"))))
      (main (radio%-central r) "scanForPeripheralsWithServices:options:" :void services options))))

(defun %link-up (r link max) (%ble-send :link link 1 max))
(defun %link-down (r link)
  (when (remhash link (radio%-links r)) (%ble-send :link link 0 0)))

(defun %new-link (r what)
  (let ((l (radio%-next-link r))) (incf (radio%-next-link r)) (setf (gethash l (radio%-links r)) what) l))

(defun %find-uuid (array uuid)
  (find-if (lambda (o) (main (main o "UUID" :pointer) "isEqual:" :bool uuid)) (%array-of array)))
(defun %array-of (a) (if (zerop a) '() (loop for i below (main a "count" :u64) collect (main a "objectAtIndex:" :pointer i))))

(defun %poll-radio ()
  (let ((r (svref *radio* 0)))
    (if (null r)
        t
        (progn
          (dolist (d (reverse (shiftf (radio%-data r) '())))
            (let ((l (gethash (car d) (radio%-of-peripheral r)))) (when l (%ble-send :data l (cdr d)))))
          (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (radio%-delegate r)) (radio%-reader r)))
            (handler-case (%radio-call r call)
              (serious-condition (e) (format t "~&ble: ~a~%" e)))
            (kiln-c:objc-release-recorded call))
          nil))))

(defun %radio-call (r call)
  (let ((name (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call))))
        (a (third call)) (b (fourth call)) (c (fifth call)))
    (macrolet ((is (s) `(string= name ,s)))
      (cond
        ;; ---- the central: finding peers that offer the service
        ((is "centralManagerDidUpdateState:")
         (let ((state (main a "state" :s64)))
           (%ble-send :state (if (= state 5) 1 0))                       ; powered on
           (%ble-log (format nil "central ~d" state))
           (when (= state 5) (%scan r))))
        ((is "centralManager:didDiscoverPeripheral:advertisementData:RSSI:")
         (let ((id (%ns-id b)))
           (unless (or (gethash id (radio%-of-peripheral r)) (gethash id (radio%-connecting r)))
             (let ((ours (loop for v being the hash-values of (radio%-links r) count (eq (first v) :to))))
               (when (< (+ ours (hash-table-count (radio%-connecting r))) 6)
                 (%ble-log (format nil "found ~a rssi ~d" (subseq id 0 8) (main (fifth call) "integerValue" :s64)))
                 (setf (gethash id (radio%-connecting r)) (kiln-c:objc-retain b))
                 (main b "setDelegate:" :void (radio%-delegate r))
                 (main (radio%-central r) "connectPeripheral:options:" :void b 0))))))
        ((is "centralManager:didConnectPeripheral:")
         (with-objects ((services (%uuid-array (radio%-service r)))) (main b "discoverServices:" :void services)))
        ((is "centralManager:didFailToConnectPeripheral:error:")
         (let ((p (gethash (%ns-id b) (radio%-connecting r))))
           (remhash (%ns-id b) (radio%-connecting r))
           (when p (kiln-c:objc-release p)))
         (%ble-log (format nil "connect failed ~a" (if (zerop c) "" (%ns-string-of (main c "localizedDescription" :pointer))))))
        ((is "centralManager:didDisconnectPeripheral:error:")
         (let* ((id (%ns-id b)) (p (gethash id (radio%-connecting r))) (kept (gethash id (radio%-keep r)))
                (l (gethash id (radio%-of-peripheral r))))
           (remhash id (radio%-connecting r)) (remhash id (radio%-keep r)) (remhash id (radio%-of-peripheral r))
           (when p (kiln-c:objc-release p))
           (when kept (kiln-c:objc-release kept))
           (when l (%link-down r l))
           ;; scanning again, so it is found when it comes back
           (main (radio%-central r) "stopScan" :void)
           (%scan r)))
        ((is "peripheral:didDiscoverServices:")
         (let ((s (%find-uuid (main a "services" :pointer) (radio%-service r))))
           (if (null s)
               (main (radio%-central r) "cancelPeripheralConnection:" :void a)
               (with-objects ((chars (%uuid-array (radio%-characteristic r))))
                 (main a "discoverCharacteristics:forService:" :void chars s)))))
        ((is "peripheral:didDiscoverCharacteristicsForService:error:")
         (let ((ch (%find-uuid (main b "characteristics" :pointer) (radio%-characteristic r))))
           (if (null ch)
               (main (radio%-central r) "cancelPeripheralConnection:" :void a)
               (main a "setNotifyValue:forCharacteristic:" :void 1 ch))))
        ((is "peripheral:didUpdateNotificationStateForCharacteristic:error:")
         (let ((id (%ns-id a)))
           (when (and (main b "isNotifying" :bool) (null (gethash id (radio%-of-peripheral r))))
             (let ((p (gethash id (radio%-connecting r))))
               (remhash id (radio%-connecting r))
               (let ((l (%new-link r (list :to (kiln-c:objc-retain a) (kiln-c:objc-retain b)))))
                 (setf (gethash id (radio%-of-peripheral r)) l
                       (gethash id (radio%-keep r)) (or p (kiln-c:objc-retain a)))
                 (%link-up r l (main a "maximumWriteValueLengthForType:" :s64 1)))))))
        ;; ---- the peripheral: offering the service
        ((is "peripheralManagerDidUpdateState:")
         (%ble-log (format nil "peripheral ~d" (main a "state" :s64)))
         (when (= 5 (main a "state" :s64))
           (let ((ch (%new "CBMutableCharacteristic" "initWithType:properties:value:permissions:"
                           (radio%-characteristic r) (logior 2 4 8 16) 0 3))   ; read, write (both), notify; rw
                 (service (%new "CBMutableService" "initWithType:primary:" (radio%-service r) 1)))
             (with-objects ((chars (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained ch)))
               (main service "setCharacteristics:" :void chars))
             (when (radio%-offered r) (kiln-c:objc-release (radio%-offered r)))
             (setf (radio%-offered r) ch)
             (main a "removeAllServices" :void)
             (main a "addService:" :void service)
             (kiln-c:objc-release service))))
        ((is "peripheralManager:didAddService:error:")
         (if (plusp c)
             (%ble-log (format nil "service: ~a" (%ns-string-of (main c "localizedDescription" :pointer))))
             ;; no local name: as bitchat advertises, the service only
             (with-objects ((services (%uuid-array (radio%-service r))))
               (with-objects ((ad (main (kiln-c:objc-class "NSDictionary") "dictionaryWithObject:forKey:" :retained
                                        services (kiln-c:c-variable "CBAdvertisementDataServiceUUIDsKey"))))
                 (main a "startAdvertising:" :void ad)))))
        ((is "peripheralManager:central:didSubscribeToCharacteristic:")
         (let ((id (%ns-id b)))
           (unless (gethash id (radio%-of-central r))
             (let ((l (%new-link r (list :from (kiln-c:objc-retain b)))))
               (setf (gethash id (radio%-of-central r)) l)
               (%link-up r l (main b "maximumUpdateValueLength" :s64))))))
        ((is "peripheralManager:central:didUnsubscribeFromCharacteristic:")
         (let ((l (gethash (%ns-id b) (radio%-of-central r))))
           (remhash (%ns-id b) (radio%-of-central r))
           (when l (%link-down r l))))
        ((is "peripheralManager:didReceiveWriteRequests:")
         (let ((requests (%array-of b)))
           (dolist (q requests)
             (let ((value (main q "value" :pointer)))
               (unless (zerop value)
                 ;; a write from a central that has not subscribed (yet): its link all the same
                 (let* ((central (main q "central" :pointer)) (id (%ns-id central))
                        (l (or (gethash id (radio%-of-central r))
                               (let ((l (%new-link r (list :from (kiln-c:objc-retain central)))))
                                 (setf (gethash id (radio%-of-central r)) l)
                                 (%link-up r l (main central "maximumUpdateValueLength" :s64))
                                 l))))
                   (%ble-send :data l (%data-bytes value))))))
           (when requests (main a "respondToRequest:withResult:" :void (first requests) 0))))   ; success
        ((is "peripheralManagerIsReadyToUpdateSubscribers:")
         (%flush-pending r))))))

(defun %notify (r bytes central)
  "BYTES to CENTRAL by notification: true if it went now."
  (with-objects ((data (main (kiln-c:objc-class "NSData") "dataWithBytes:length:" :retained bytes (length bytes)))
                 (to (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained central)))
    (main (radio%-peripheral r) "updateValue:forCharacteristic:onSubscribedCentrals:" :bool data (radio%-offered r) to)))

(defun %flush-pending (r)
  (loop while (radio%-pending r)
        do (destructuring-bind (bytes . central) (first (radio%-pending r))
             (unless (%notify r bytes central) (return))
             (pop (radio%-pending r)))))

(defun %radio-stop (r)
  (main (radio%-central r) "stopScan" :void)
  (loop for p being the hash-values of (radio%-connecting r)
        do (main (radio%-central r) "cancelPeripheralConnection:" :void p))
  (loop for v being the hash-values of (radio%-links r)
        when (eq (first v) :to) do (main (radio%-central r) "cancelPeripheralConnection:" :void (second v)))
  (main (radio%-peripheral r) "stopAdvertising" :void)
  (main (radio%-peripheral r) "removeAllServices" :void)
  (loop for l in (loop for k being the hash-keys of (radio%-links r) collect k) do (%link-down r l))
  (main (radio%-central r) "setDelegate:" :void 0)
  (main (radio%-peripheral r) "setDelegate:" :void 0)
  (setf (svref *radio* 0) nil))

(defui "ble_start" (sp sn cp cn)
  (if (%tv-p)
      0                                                                  ; a TV cannot be a peripheral
      (let ((old (svref *radio* 0)))
        (when old (%radio-stop old))
        (let* ((cls (%radio-class))
               (delegate (kiln-c:objc-recorder cls 128))
               (uuid (lambda (text) (with-objects ((s (%string text)))
                                      (main (kiln-c:objc-class "CBUUID") "UUIDWithString:" :retained s))))
               (r (make-radio :delegate delegate :service (funcall uuid (%text sp sn)) :characteristic (funcall uuid (%text cp cn)))))
          (setf (svref *radio* 0) r)
          (setf (radio%-central r) (%new "CBCentralManager" "initWithDelegate:queue:" delegate 0)
                (radio%-peripheral r) (%new "CBPeripheralManager" "initWithDelegate:queue:" delegate 0))
          (kiln-swift:add-poller '%poll-radio)
          1))))

(defui "ble_send" (link p n)
  (let* ((r (svref *radio* 0)) (what (and r (gethash link (radio%-links r)))) (bytes (if (vectorp p) (subseq p 0 n) nil)))
    (cond ((or (null what) (null bytes) (zerop n)) 0)
          ((eq (first what) :to)
           (destructuring-bind (peripheral ch) (rest what)
             (let* ((fits (<= n (main peripheral "maximumWriteValueLengthForType:" :s64 1)))
                    (no-response (and fits (logtest 4 (main ch "properties" :u64)))))
               (with-objects ((data (main (kiln-c:objc-class "NSData") "dataWithBytes:length:" :retained bytes n)))
                 (main peripheral "writeValue:forCharacteristic:type:" :void data ch (if no-response 1 0))))
             1))
          (t (unless (and (radio%-offered r) (%notify r bytes (second what)))
               (setf (radio%-pending r) (append (radio%-pending r) (list (cons bytes (second what))))))
             1))))

(defui "ble_stop" ()
  (let ((r (svref *radio* 0))) (when r (%radio-stop r)) 1))

)
