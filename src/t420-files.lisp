;;;; t420-files.lisp -- Files: warren, the column file browser, over the data volume.
;;;;
;;;; warren lists directories with UIOP and reads files with OPEN, so it needs nothing of the desk's
;;;; own: t420-data.lisp mounts the data volume under CL's file functions (T4-DATA-MOUNT), and "/"
;;;; is then the volume -- settings.lisp, test files, whatever was put there from the Zero.  Two
;;;; things a bare desk has to give it:
;;;;
;;;;   FONTS.  gesso finds a face by family name among the system's font files, and this machine has
;;;;   none: the desk's own faces (GLASS::*FONT-REGULAR* / *FONT-BOLD*, which kiln
;;;;   loaded) go into gesso's font cache under the names warren asks for.
;;;;
;;;;   PREVIEWS.  warren decodes a picture on a thread of its own, which this desk does not have; the
;;;;   decode is made here and now instead (WARREN:*PREVIEW-FN*), for pictures up to 4 MB.
;;;;
;;;; *T4-OPENERS* are asked first about a file that is opened: functions of its path, true from one that
;;;; took it.
;;;;
;;;; The root is warren's places: Data (the volume, "/") under Local, and each file share of the
;;;; settings under Network (t420-shares.lisp), mounted at /Volumes/NAME when it is chosen.
;;;;
;;;; warren comes with kiln t420's libraries, installed AFTER the desk is compiled, so its functions
;;;; are called by name (%T4F).  Files is on the root menu when warren is there and the volume is
;;;; mounted.

(defparameter *t4-files-preview-max* (* 4 1024 1024)
  "Largest picture Files decodes for its preview, in bytes: the decode runs on the desk's thread.")

(defun %t4f (pkg name &rest args)
  "Call PKG's function NAME (strings) on ARGS."
  (apply (symbol-function (or (find-symbol name pkg) (error "~A has no ~A" pkg name))) args))

(defun %t4f-var (pkg name) (symbol-value (find-symbol name pkg)))

(defun %t4f-seed-fonts ()
  "The desk's faces, in gesso's cache under every weight warren asks for."
  (let ((cache (%t4f-var "GESSO" "*FONT-CACHE*"))
        (family (%t4f-var "WARREN" "*FONT-FAMILY*"))
        (regular (%t4f-var "GLASS" "*FONT-REGULAR*"))
        (bold (or (%t4f-var "GLASS" "*FONT-BOLD*") (%t4f-var "GLASS" "*FONT-REGULAR*"))))
    (dolist (w '(100 200 300 400 500 600 700 800 900))
      (dolist (style '(:normal :italic))
        (setf (gethash (list family w style) cache) (if (< w 600) regular bold))))))

(defun %t4f-preview (path box-w box-h)
  "WARREN:*PREVIEW-FN* on the desk: the picture at PATH decoded now, fitted to the box, as
   (values rgba w h); NIL for one too large or not a picture."
  (let ((size (ignore-errors (with-open-file (s path :element-type '(unsigned-byte 8)) (file-length s)))))
    (when (and size (<= size *t4-files-preview-max*))
      (let ((pv (%t4f "WARREN" "DECODE-PREVIEW-THUMB" path box-w box-h)))
        (when (%t4f "WARREN" "PV-P" pv)
          (let ((img (%t4f "WARREN" "PV-IMG" pv)))
            (values (%t4f "PIGMENT" "IMG-RGBA" img) (%t4f "PIGMENT" "IMG-W" img)
                    (%t4f "PIGMENT" "IMG-H" img))))))))

(defvar *t4-openers* nil)

(defun t420-files-app (fb)
  "The Files window: warren over FB, rooted at the data volume."
  (unless (t4-data-mounted-p) (t4-data-mount))
  (%t4f-seed-fonts)
  (setf (symbol-value (find-symbol "*PREVIEW-FN*" "WARREN")) #'%t4f-preview)
  ;; OPENING A FILE (Enter, a double-click) plays or shows it in Media, where warren can hand one
  ;; over and the desk has Media's library
  (let ((open (find-symbol "*OPEN-FN*" "WARREN")))
    (when (and open (or *t4-openers* (%t4-media-p)))
      (setf (symbol-value open)
            (lambda (path)
              (or (some (lambda (f) (funcall f (namestring path))) *t4-openers*)
                  (when (%t4-media-p) (%kiln-open-with (namestring path) *kiln-desk*)))))))
  ;; PLACES: the data volume under Local, the settings' file shares under Network
  ;; (t420-shares.lisp) -- where warren has places; an older one starts at "/"
  (let ((places (find-symbol "*PLACES*" "WARREN")))
    (when (and places (find-symbol "ADD-PLACE" "WARREN"))
      (setf (symbol-value places) nil)
      (%t4f "WARREN" "ADD-PLACE" :local "Data" #p"/")
      (t4-share-places)))
  ;; RESIZE-FN, the sixth: a warren that answers the whole app contract can be resized
  (multiple-value-bind (on-key on-pointer dirty-p copy-p close-fn resize-fn)
      (%t4f "WARREN" "DESKTOP-SURFACE" fb
            :root (if (find-symbol "ADD-PLACE" "WARREN") :places #p"/"))
    (values on-key on-pointer dirty-p copy-p close-fn resize-fn nil)))

(defun %t4f-on-desk (desk dw dh)
  "app.lisp's desk-setup hook: Files on the root menu, when warren is installed and the data
   volume is there."
  (when (and (find-package "WARREN") (find-package "GESSO") (t4-data-mounted-p))
    (%kiln-desk-register-app desk "Files" #'t420-files-app
                             :width (min dw 900) :height (min (- dh 60) 520))))

(pushnew '%t4f-on-desk *kiln-desk-setup-hooks*)
