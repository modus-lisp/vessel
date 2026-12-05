;;;; mac-services.lisp -- the Mac's files from Lisp: Files.swift's files_* as it is on a Mac (its macOS branch), for
;;;; the host built with no Apple tool.  The app's own folder is Application Support's org.modus-lisp.modus/Documents;
;;;; picking files or a folder is an open panel, as a sheet on the window.  The phone's are darwin-native.lisp's.
;;;; Load after mac-ui.lisp, whose machinery it uses (DEFUI, %COMPLETION, %STRING).

(in-package #:kiln-mac-ui)

#+kiln-c
(progn

(defun %file-manager () (kiln-c:objc-send (%cls "NSFileManager") "defaultManager" :pointer))

(defun %put-text (text buf cap)
  "TEXT's UTF-8 bytes into BUF (when they fit in CAP): their count."
  (let ((bytes (seal:utf8-encode text)))
    (when (and (vectorp buf) (plusp (length bytes)) (<= (length bytes) cap)) (replace buf bytes))
    (length bytes)))

(defun %documents ()
  "The app's own folder, made if it is not there: Application Support's org.modus-lisp.modus/Documents."
  (let* ((urls (kiln-c:objc-send (%file-manager) "URLsForDirectory:inDomains:" :pointer 14 1))   ; application support
         (support (if (zerop urls) "" (%lisp-text (kiln-c:objc-send (kiln-c:objc-send urls "firstObject" :pointer) "path" :pointer))))
         (dir (concatenate 'string support "/org.modus-lisp.modus/Documents")))
    (ignore-errors (ensure-directories-exist (concatenate 'string dir "/")))
    dir))

(defui "files_documents" (buf cap) (%put-text (%documents) buf cap))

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

(defun %open-panel (&key folders (multiple t) types prompt)
  "An NSOpenPanel (retained): files of TYPES (UTType variable names), or FOLDERS."
  (kiln-c:c-library "/System/Library/Frameworks/UniformTypeIdentifiers.framework/UniformTypeIdentifiers")
  (let ((panel (main (%cls "NSOpenPanel") "openPanel" :retained)))
    (main panel "setCanChooseDirectories:" :void (if folders 1 0))
    (main panel "setCanChooseFiles:" :void (if folders 0 1))
    (main panel "setAllowsMultipleSelection:" :void (if multiple 1 0))
    (when types
      (with-objects ((a (%array (mapcar #'kiln-c:c-variable types)))) (main panel "setAllowedContentTypes:" :void a)))
    (when prompt (with-objects ((s (%string prompt))) (main panel "setPrompt:" :void s)))
    panel))

(defun %panel-paths (panel)
  (let ((urls (main panel "URLs" :retained)))
    (prog1 (loop for i below (main urls "count" :u64)
                 collect (%lisp-text (kiln-c:objc-send (kiln-c:objc-send urls "objectAtIndex:" :pointer i) "path" :pointer)))
      (kiln-c:objc-release urls))))

(defun %sheet (panel fn)
  "PANEL as a sheet on the window; FN of whether it was answered OK (the panel let go after)."
  (let ((window (main (%root) "window" :pointer)))
    (if (zerop window)
        0
        (progn
          (main panel "beginSheetModalForWindow:completionHandler:" :void window
                (%completion (lambda (response &rest more) (declare (ignore more))
                               (unwind-protect (funcall fn (= response 1))           ; NSModalResponseOK
                                 (kiln-c:objc-release panel)))))
          1))))

(defui "files_pick" (p n)
  ;; files chosen in the panel, copied into the folder P (the app's own if none), each under a name not taken there
  (let ((into (if (plusp n) (%text p n) (%documents)))
        (panel (%open-panel :types '("UTTypeAudio" "UTTypeMovie" "UTTypeImage" "UTTypePDF"))))
    (%sheet panel (lambda (ok)
                    (when ok
                      (ignore-errors (ensure-directories-exist (concatenate 'string (string-right-trim "/" into) "/")))
                      (dolist (from (%panel-paths panel))
                        (with-objects ((f (%string from))
                                       (to (%string (%free-name (subseq from (1+ (or (position #\/ from :from-end t) -1))) into))))
                          (unless (kiln-c:objc-send (%file-manager) "copyItemAtPath:toPath:error:" :bool f to 0)
                            (format t "~&files_pick: ~a failed~%" from)))))))))

(defui "files_choose_folder" ()
  ;; a folder chosen in the panel: (:folder h path), the Mac's way (it is the person's to read and write from then on)
  (let ((h (%mint)) (panel (%open-panel :folders t :multiple nil :prompt "Open")))
    (if (zerop (%sheet panel (lambda (ok) (when ok (%deliver :folder h (or (first (%panel-paths panel)) ""))))))
        0
        h)))

) ; #+kiln-c
