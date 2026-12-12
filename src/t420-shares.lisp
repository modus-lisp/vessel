;;;; t420-shares.lisp -- file shares on the network, mounted at /Volumes/NAME.
;;;;
;;;; The data volume is the desk's root filesystem ("/", t420-data.lisp).  A share on the network
;;;; joins it the way a Mac's does: mounted at /Volumes/NAME, after which it is files like any
;;;; other -- Files lists it, OPEN reads it, ASDF loads from it.  The servers are the data volume's
;;;; settings, since they carry a password that must be in no repository or built image:
;;;;
;;;;   :smb ((:name "Pi" :host "10.0.0.1" :share "pi" :user "t420" :password "..."))
;;;;
;;;; (one plist alone is taken as a list of one; :port 445 and :domain "" by default).  Each is a
;;;; place in Files' Network section; choosing it connects (cl-smb's SMB-FILESYSTEM) and mounts it
;;;; (modus's CAB-MOUNT under the data volume).  Nothing connects at boot: a server that is off
;;;; costs nothing until somebody asks for it.
;;;;
;;;; A SHARE WITH THE ORG ON IT.  A share holding a sync of the org's repositories -- a folder
;;;; modus-lisp/ with one folder per repo, as `kiln sync` makes -- adds each repo's folder to
;;;; ASDF's registry when it is mounted, so a library the image does not have loads from the
;;;; share: (asdf:load-system "spool/desk").  Systems the image installed answer from ASDF's
;;;; registry first and are never loaded again from there.
;;;;
;;;; cl-smb comes with kiln t420's --with libraries, installed after the desk is compiled, and
;;;; CAB-MOUNT is a modus function newer images have, so both are called by name.

(defparameter *t4-shares-at* "/Volumes/" "Where shares are mounted, each in a folder of its name.")
(defparameter *t4-shares-org-folder* "modus-lisp" "The folder on a share holding a sync of the org.")

(defvar *t4-shares* nil "Mounted shares: alist NAME -> (MOUNT-POINT . CLOSE-FUNCTION).")

(defun %t4sh-fn (pkg name)
  (let ((s (and (find-package pkg) (find-symbol name pkg))))
    (and s (fboundp s) (symbol-function s))))

(defun t4-share-servers ()
  "The :SMB servers from the settings, each a plist with at least :NAME and :HOST."
  (let ((v (t4-setting :smb)))
    (remove-if-not (lambda (p) (and (listp p) (stringp (getf p :name)) (stringp (getf p :host))))
                   (if (and v (keywordp (first v))) (list v) v))))

(defun t4-share-mount-point (name) (concatenate 'string *t4-shares-at* name))

(defun t4-share-mounted-p (name)
  (let ((mounts (%t4sh-fn "MODUS-INT" "CAB-MOUNTS")))
    (and mounts (member (t4-share-mount-point name) (funcall mounts) :test #'string=) t)))

(defun %t4sh-register-org (at)
  "AT's sync of the org, if it has one, into ASDF's registry: each repo's folder.  How many."
  (let ((org (concatenate 'string at "/" *t4-shares-org-folder* "/"))
        (init (%t4sh-fn "ASDF" "INITIALIZE-SOURCE-REGISTRY")))
    (when (and init (probe-file org))
      (let ((dirs (directory (concatenate 'string org "*/"))))
        (funcall init (list* :source-registry
                             (append (mapcar (lambda (d) (list :directory d)) dirs)
                                     (list :inherit-configuration))))
        (length dirs)))))

(defun t4-share-mount (server)
  "Connect to SERVER (a plist of the :SMB setting) and mount it at /Volumes/NAME, unless it is
   already.  Signals when it cannot -- no cl-smb, no route, refused -- saying which.  The mount
   point."
  (let* ((name (getf server :name))
         (at (t4-share-mount-point name))
         (smbfs (or (%t4sh-fn "CL-SMB" "SMB-FILESYSTEM") (error "this image has no cl-smb (kiln t420 --with=cl-smb)")))
         (mount (or (%t4sh-fn "MODUS-INT" "CAB-MOUNT") (error "this modus cannot mount a filesystem (no CAB-MOUNT)"))))
    (unless (t4-share-mounted-p name)
      (unless (t4-data-mounted-p) (t4-data-mount))
      (multiple-value-bind (fs close)
          (funcall smbfs (getf server :host) :share (getf server :share)
                   :user (or (getf server :user) "") :password (or (getf server :password) "")
                   :domain (or (getf server :domain) "") :port (or (getf server :port) 445))
        ;; connect now, so a server that is not there says so here rather than as an empty folder
        (unless (funcall fs :dir-p "/") (funcall close) (error "~A: the share's root is not a folder" name))
        (funcall mount at fs)
        (setq *t4-shares* (cons (cons name (cons at close)) (remove name *t4-shares* :key #'car :test #'string=))))
      (%t4sh-register-org at))
    at))

(defun t4-share-unmount (name)
  "Take share NAME away and disconnect it.  T if it was mounted."
  (let ((e (assoc name *t4-shares* :test #'string=))
        (unmount (%t4sh-fn "MODUS-INT" "CAB-UNMOUNT")))
    (when unmount (funcall unmount (t4-share-mount-point name)))
    (setq *t4-shares* (remove name *t4-shares* :key #'car :test #'string=))
    (when e (ignore-errors (funcall (cddr e))) t)))

(defun t4-share-places ()
  "Each server as a Network place in Files (warren's ADD-PLACE), connecting when chosen."
  (let ((add (%t4sh-fn "WARREN" "ADD-PLACE")))
    (when add
      (dolist (server (t4-share-servers))
        (let ((server server))
          (funcall add :network (getf server :name)
                   (pathname (concatenate 'string (t4-share-mount-point (getf server :name)) "/"))
                   :connect (lambda () (t4-share-mount server))))))))
