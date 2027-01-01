;;;; pc-android.lisp -- "space/android": Android's applications in windows of the x64 desk, with no Linux under them.
;;;;
;;;; It is one more environment of pc-linux.lisp's, whose thread, store and settings it has; modus's x64-linux-android*.lisp
;;;; are the rest of what Android finds here.  Android itself is never seen: each application that is chosen in the menu has
;;;; a screen of its own, as large as its window, which is plugged in with the window and unplugged when that is closed.
;;;; A mouse button is a finger, the wheel pulls, the right button and Escape are Back.
;;;;
;;;; THE DISK.  ANDROID.IMG (kiln/bin/desk-android makes it) has Android's own files.  They are never written, and are new
;;;; at each start; /data, where the applications are and all they know, is in the store with LINUX.DAT.  So it needs LINUX.STO.
;;;; The first start takes a minute; how things are after it is kept there too, and every later one goes on from that.
;;;;
;;;; WHAT IT REACHES.  Whom its settings name, as for each environment: nobody at first.

(in-package :cl-user)

(pushnew '("ANDROID IMG" . :android-programs) *pcu-names* :key #'cdr)
(defun %pca-dpi (size)
  "How many of an application's 160 to the inch go into SIZE's height: as many as a telephone has, however small this screen is."
  (max 80 (min 160 (floor (* 160 (cdr size)) 864))))
(defun %pca-size ()
  "On the desk's thread: (WIDTH . HEIGHT) of a new application's window, a telephone's that this screen has room for."
  (let ((h (* 16 (floor (max 480 (min 864 (- (glass.wm::screen-h *kiln-desk*) 100))) 16)))) (cons (* 16 (floor h 32)) h)))
(defparameter +pca-first+ '(480 . 864) "Android's first screen, which nobody sees.")
(defstruct (pcandroid (:conc-name pca-))
  "What the desk has of an environment's Android."
  (size nil) (init nil) (surf nil)                          ; a telephone's; modus's INIT, while it runs; the window that shows how it gets ready, or NIL
  (since 0)                                        ; when it was started
  (id nil) (frozen nil) (calm nil) (why nil)       ; which system this is; whether it is frozen on the disk; since when it has been calm; why it could not be frozen
  (ready nil) (open nil) (tries 0)                 ; whether applications can start; the PCAPPs that are open; how often it could not be frozen
  (trial nil) (woken nil)                          ; how far its trial is before it is frozen, %PCA-TRIAL; whether that was after it had been frozen once
  (busy nil)                                       ; true while one package is fetched or installed: the next one waits, for the desk's memory holds each whole
  (jobs nil) (mark nil) (stale nil)                ; packages to install, (name . bytes) each; ANDROID-CHANGED as it is frozen; since when it is not that any more, or :KILL, or (time) since it was cleared
  (others nil)                                     ; what it was told last about who may install others: (the setting . packages)
  (disk nil))                                      ; ANDROID.IMG: what the desk says of the file, and the function that reads it
(unless (find :android *pcl-spaces* :key #'pcs-key)
  (setq *pcl-spaces* (append *pcl-spaces* (list (make-pcspace :key :android :name "space/android" :archive :android-programs :put "ANDROID.IMG" :droid (make-pcandroid)
                                                              :programs '((:android "Get Android ready" :screen)) :cwd "/" :shares '(("/data" . "/spaces/android/data")))))))

(defun %pca-text (tree path) (let ((n (modus-int::lx-walk tree (modus-int::lx-parts path) t))) (and n (map 'string #'code-char (modus-int::lx-node-bytes n 0 (modus-int::lxn-size n))))))
(defun %pca-read ()
  "On the programs' thread: Android's files are at hand."
  (let ((file (%pcl-desk (lambda () (%pcl-file :android-programs)))))
    (unless *pcl-store* (error "Android needs LINUX.STO, a store, on this disk"))
    (unless (and file (> (fourth file) 4096)) (error "ANDROID.IMG is not on this disk"))
    (let ((a (pcs-droid *pcl*)))
      (unless (equal file (car (pca-disk a))) (setf (pca-disk a) (cons file (modus-int::linux-unpacked (%pcl-disk file)))))
      (setq modus-int::*lxs-bases* (cons (cons 3 (cdr (pca-disk a))) (remove 3 modus-int::*lxs-bases* :key #'car))))
    (%pcl-read-kept)
    t))
;;; ---- frozen ----
;;; Android takes most of a minute to start, and always ends up the same.  So when it first has, all of it is written to the
;;; store as it is there, programs and memory, with no application in it yet (modus x64-linux-freeze.lisp); and from then on it
;;; starts from that.  What applications have of their own is not in it: that is as they left it.  Everything else of /data
;;; is as it was when it was frozen.
(defvar *pcl-sources* "" "Which programs of ours this image has, a sum of them: kiln says it.  What another image froze is of no use.")
(defun %pca-frozen-files () (let ((d (modus-int::linux-kept-directory *pcl-kept* "/spaces/android/frozen"))) (list (gethash "pages" (modus-int::lxn-kids d)) (gethash "state" (modus-int::lxn-kids d)) d)))
(defun %pca-id () (format nil "~A ~D" *pcl-sources* (modus-int::linux-base-sum 3)))
(defun %pca-kids (tree path) "The table of what is in the directory PATH, an empty one if it is none."
  (let ((d (modus-int::lx-walk tree (modus-int::lx-parts path) nil))) (or (and d (modus-int::lxn-kids d)) (make-hash-table :test 'equal))))
(defun %pca-added (tree)
  "The packages that were installed: /data/app has a directory with one named PACKAGE-something for each."
  (let ((l nil))
    (loop for name being the hash-keys of (%pca-kids tree "/data/app")
          do (loop for x being the hash-keys of (%pca-kids tree (concatenate 'string "/data/app/" name)) for end = (position #\- x) when end do (pushnew (subseq x 0 end) l :test #'string=)))
    l))
(defun %pca-runs-p (top tree package)
  (let* ((n (gethash package (%pca-kids tree "/data/data"))) (who (and n (car (modus-int::lxn-who n)))))
    (and who (some (lambda (p) (and (not (modus-int::lx-dead p)) (eql who (modus-int::lx-uid p)))) (modus-int::lx-all top)))))
(defun %pca-live-paths (top tree)
  "Which paths are the applications' own: their files, and the directories of those that do not run in TOP."
  (let ((uids nil) (l (list "/data/app" "/data/media")))
    (dolist (p (modus-int::lx-all top)) (unless (modus-int::lx-dead p) (pushnew (modus-int::lx-uid p) uids)))
    (dolist (dir '("/data/data" "/data/user_de/0"))
      (let ((d (modus-int::lx-walk tree (modus-int::lx-parts dir) nil)))
        (when (and d (modus-int::lxn-kids d))
          (loop for name being the hash-keys of (modus-int::lxn-kids d) using (hash-value n)
                do (let ((who (car (or (modus-int::lxn-who n) '(0 . 0))))) (when (and (>= who 10000) (not (member who uids))) (push (concatenate 'string dir "/" name) l)))))))
    l))
(defun %pca-adopt (tree paths more)
  "What is at PATHS in TREE's /data is kept from now on, as what was there when Android first started is: an application that
   was installed later has its directories in one that is only in what was frozen.  NIL, and nothing is done, if there is no
   room for that and MORE bytes."
  (let ((l nil) (n more))
    (labels ((weigh (x) (if (modus-int::lxn-kids x) (loop for y being the hash-values of (modus-int::lxn-kids x) do (weigh y)) (incf n (* 4096 (ceiling (modus-int::lxn-size x) 4096))))))
      (dolist (path paths)
        (multiple-value-bind (x dir name) (modus-int::lx-walk tree (modus-int::lx-parts path) nil)
          (declare (ignore dir))
          (when x
            (let ((to (modus-int::linux-kept-directory *pcl-kept* (concatenate 'string "/spaces/android" (subseq path 0 (position #\/ path :from-end t))))))
              (unless (eq x (gethash name (modus-int::lxn-kids to))) (weigh x) (push (list to name x) l)))))))
    (when (modus-int::lxs-room-p n) (dolist (x l) (apply #'%pca-name x)) t)))
(defun %pca-drop (tree)
  "The directories of applications that are no more are not kept."
  (dolist (dir '("/data/data" "/data/user_de/0"))
    (let ((to (modus-int::linux-kept-directory *pcl-kept* (concatenate 'string "/spaces/android" dir))) (now (%pca-kids tree dir)))
      (dolist (name (loop for name being the hash-keys of (modus-int::lxn-kids to) unless (gethash name now) collect name)) (%pca-unname to name)))))
(defun %pca-erase ()
  "Android as it is in its file: it has to start from the beginning."
  (dolist (path '("/spaces/android/data" "/spaces/android/frozen" "/spaces/android/lists"))
    (let ((d (modus-int::linux-kept-directory *pcl-kept* path)))
      (dolist (name (loop for name being the hash-keys of (modus-int::lxn-kids d) collect name)) (%pca-unname d name)))))
;;; What another Modus froze is of no use, and after each new system of the desk's Android starts from the beginning.  But it
;;; believes only its own lists, and those of /data are as they were when it first started: it removes each application that
;;; was installed later.  So whenever it is frozen its lists are copied too, and it gets them back before it starts so.
(defparameter +pca-lists+ '("/system" "/system_de" "/system_ce" "/misc" "/misc_de" "/misc_ce" "/property") "Where in /data Android has what it knows of its applications.")
(defparameter +pca-no-lists+ '("dropbox" "package_cache" "snapshots" "recent_images") "What of that is only large.")
(defun %pca-copy (n)
  "N, a file or a directory with all that is in it, once more; NIL if it is neither, nor a link."
  (let ((new (case (modus-int::lxn-kind n)
               (:dir (let ((d (modus-int::lx-new-dir)))
                       (loop for name being the hash-keys of (modus-int::lxn-kids n) using (hash-value x)
                             do (let ((y (and (not (member name +pca-no-lists+ :test #'equal)) (%pca-copy x)))) (when y (setf (gethash name (modus-int::lxn-kids d)) y))))
                       d))
               (:link (modus-int::lx-new-node :kind :link :target (modus-int::lxn-target n)))
               (:file (let ((size (modus-int::lxn-size n))) (modus-int::lx-new-node :data (modus-int::lx-node-bytes n 0 size) :size size))))))
    (when new
      (setf (modus-int::lxn-mode new) (modus-int::lxn-mode n) (modus-int::lxn-mtime new) (modus-int::lxn-mtime n)
            (modus-int::lxn-who new) (modus-int::lxn-who n) (modus-int::lxn-notes new) (copy-list (modus-int::lxn-notes n))))
    new))
(defun %pca-weight (n) (if (modus-int::lxn-kids n) (loop for x being the hash-values of (modus-int::lxn-kids n) sum (%pca-weight x)) (* 4096 (ceiling (modus-int::lxn-size n) 4096))))
(defun %pca-keep-lists (tree)
  "It has been frozen: what it knows of its applications is copied, all of it or, if there is no room, nothing."
  (let ((new (modus-int::lx-new-dir)) (to (modus-int::linux-kept-directory *pcl-kept* "/spaces/android")))
    (dolist (path +pca-lists+)
      (let* ((n (modus-int::lx-walk tree (modus-int::lx-parts (concatenate 'string "/data" path)) nil)) (c (and n (%pca-copy n))))
        (when c (setf (gethash (subseq path 1) (modus-int::lxn-kids new)) c))))
    (if (modus-int::lxs-room-p (%pca-weight new)) (%pca-name to "lists" new)
        (t4-log "~A: no room to copy its lists" (pcs-name *pcl*)))))
(defun %pca-give-lists ()
  "Before Android starts from the beginning: it knows the applications that were there when it was last frozen."
  (let ((to (modus-int::linux-kept-directory *pcl-kept* "/spaces/android/data")) (from (gethash "lists" (modus-int::lxn-kids (modus-int::linux-kept-directory *pcl-kept* "/spaces/android")))))
    (when (and from (plusp (hash-table-count (modus-int::lxn-kids to))))
      (loop for name being the hash-keys of (modus-int::lxn-kids from) using (hash-value n) do (%pca-name to name (%pca-copy n)))
      (t4-log "~A: it gets its lists back" (pcs-name *pcl*)))))
(defun %pca-live (paths)
  (let ((l paths))
    (lambda (path) (some (lambda (x) (let ((n (length x))) (and (>= (length path) n) (string= x path :end2 n) (or (= n (length path)) (char= #\/ (char path n)))))) l))))
(defun %pca-unname (d name) (when (gethash name (modus-int::lxn-kids d)) (remhash name (modus-int::lxn-kids d)) (modus-int::lx-kept :unname d name)))
(defun %pca-name (d name n) (%pca-unname d name) (setf (gethash name (modus-int::lxn-kids d)) n) (modus-int::lx-kept :name d name n) n)
(defun %pca-freeze ()
  "All of Android to the store, as it is now: true, or NIL when it has to be tried later."
  (let* ((a (pcs-droid *pcl*)) (top (pcs-linux *pcl*)) (d (third (%pca-frozen-files))) (by (modus-int::linux-session *pcl-kept*)) (files nil) (t0 (get-internal-real-time)) (r nil) (tree (pcs-tree *pcl*)) (paths (%pca-live-paths top tree)))
    (dolist (p (%pca-added tree)) (when (%pca-runs-p top tree p) (setf (pca-why a) (format nil "~A runs" p)) (return-from %pca-freeze nil)))      ; its files would be frozen
    (unless (%pca-adopt tree paths (let ((old (first (%pca-frozen-files)))) (if old (modus-int::lxn-size old) 400000000)))
      (setf (pca-why a) "there is too little room on the disk") (return-from %pca-freeze nil))
    (unwind-protect
         (progn
           (setq files (mapcar (lambda (name) (%pca-name d name (modus-int::lx-new-node :data (vector)))) '("new-pages" "new-state"))
                 r (handler-case (modus-int::linux-freeze top (first files) (second files) :by by :id (pca-id a) :kept (gethash "data" (modus-int::lxn-kids (pcs-tree *pcl*))) :at "/data" :live (%pca-live paths))
                     (modus-int::lx-not-now (e) (setf (pca-why a) (princ-to-string e)) nil)))
           (when r
             (loop for n in files for name in '("pages" "state") do (%pca-name d name n))
             (t4-log "~A: frozen, ~S, ~D ms" (pcs-name *pcl*) r (floor (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))
             (%pca-drop tree)
             (%pca-keep-lists tree)
             (setf (pca-frozen a) t)))
      (%pca-unname d "new-pages") (%pca-unname d "new-state")
      (modus-int::linux-stop by))
    r))
(defun %pca-thaw ()
  "Android as it was frozen: true, or NIL when there is nothing to thaw."
  (let ((a (pcs-droid *pcl*)) (t0 (get-internal-real-time)))
    (destructuring-bind (pages state d) (%pca-frozen-files)
      (declare (ignore d))
      (when (and pages state)
        (handler-case
            (let* ((data (modus-int::linux-kept-directory *pcl-kept* "/spaces/android/data"))
                   (top (modus-int::linux-thaw pages state :id (pca-id a) :kept (lambda (path) (values (modus-int::lx-walk data (cdr (modus-int::lx-parts path)) nil))))))
              (modus-int::android-again top) (modus-int::linux-watch top :new t)
              (setf (pcs-linux *pcl*) top (pcs-tree *pcl*) (modus-int::lx-root top) (pca-frozen a) t)
              (%pca-net)
              (t4-log "~A: thawed, ~D ms" (pcs-name *pcl*) (floor (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))
              t)
          (error (e) (t4-log "~A: what was frozen is of no use: ~A" (pcs-name *pcl*) e) nil))))))
;;; It is frozen twice.  Before the first time its applications are compiled.  Then it is woken as it will be ever after, and an
;;; application is started at once, on a screen that nobody sees, and closed again: so all that Android only does the first time
;;; is done, and it is known which pages a start needs, waking up included.  The second time those come first, and from the
;;; disk all at once.  The steps, each begun by the one before: :APPS, :COMPILE, :DONE; when it has been woken :WOKEN,
;;; (SCREEN PACKAGE SINCE SEEN) while one runs, :CLOSE, :DONE.
(defun %pca-trial ()
  "On the programs' thread, again and again while Android is calm, or always in the second trial: true when it can be frozen."
  (let* ((a (pcs-droid *pcl*)) (top (pcs-linux *pcl*)) (now (get-internal-real-time)) (x (pca-trial a)))
    (flet ((done (said) (declare (ignore said)) (setf (pca-trial a) :done (pca-calm a) nil)))
      (cond ((null x)
             (setf (pca-trial a) :apps)
             (modus-int::android-applications top
               (lambda (l) (setf (pca-trial a) :compile) (modus-int::android-compile top (modus-int::android-packages-of l) #'done))))
            ((eq x :woken)
             (setf (pca-trial a) :apps)
             (modus-int::android-applications top
               (lambda (l &aux (added (%pca-added (pcs-tree *pcl*))))     ; one that was installed is not started for this
                 (setq l (remove-if (lambda (x) (member (subseq (first x) 0 (position #\/ (first x))) added :test #'string=)) l))
                 (if (null l) (done nil)
                     (let ((d (modus-int::android-plug (modus-int::dr-of top) (car +pca-first+) (cdr +pca-first+))))
                       (setf (pca-trial a) (list d (first (modus-int::android-packages-of l)) (get-internal-real-time) nil))
                       (modus-int::android-open d (first (first l)) nil))))))
            ((consp x)
             (destructuring-bind (d package since seen) x
               (when (and (null seen) (plusp (modus-int::dr-shown d))) (setf (fourth x) now))
               (when (or (and seen (> (- now seen) (* 4 internal-time-units-per-second))) (> (- now since) (* 60 internal-time-units-per-second)))
                 (setf (pca-trial a) :close)
                 (modus-int::android-close d (lambda (said) (declare (ignore said)) (modus-int::android-ask top "activity" (list "kill" package) #'done))))))))
    (eq x :done)))
(defun %pca-wake ()
  "It has been frozen for the first time: it is what was frozen from now on, and watched.  NIL if that is of no use."
  (let ((a (pcs-droid *pcl*)))
    (setf (pca-woken a) t (pca-frozen a) nil (pca-trial a) :woken (pca-calm a) nil)
    (let ((lx (shiftf (pcs-linux *pcl*) nil))) (modus-int::linux-stop lx) (modus-int::db-forget lx))
    (when (%pca-thaw) (setf (pca-frozen a) nil) t)))
(defun %pca-anew ()
  "It has been frozen again and nobody uses it: it is what was frozen now, and what it was before needs no room any more."
  (let ((lx (shiftf (pcs-linux *pcl*) nil)))
    (modus-int::linux-stop lx) (modus-int::db-forget lx)
    (setf (pca-others (pcs-droid *pcl*)) nil)
    (unless (%pca-thaw) (setf (pca-ready (pcs-droid *pcl*)) nil (pca-trial (pcs-droid *pcl*)) nil (pca-frozen (pcs-droid *pcl*)) nil) (%pca-boot))))
(defun %pca-turn ()
  "Every few seconds, on the programs' thread: is it time to freeze it?"
  (let ((a (pcs-droid *pcl*)) (top (pcs-linux *pcl*)) (now (get-internal-real-time)))
    (when (and top (pca-ready a)) (%pca-refreeze))
    (when (and top (not (pca-ready a)))
      (cond ((or (pca-frozen a) (> (pca-tries a) 3)) (setf (pca-ready a) t) (%pca-list))
            ((or (consp (pca-trial a)) (eq :woken (pca-trial a))) (%pca-trial))
            ((not (modus-int::android-calm-p top)) (setf (pca-calm a) nil))
            ((null (pca-calm a)) (setf (pca-calm a) now))
            ((< (- now (pca-calm a)) (* (if (eq :done (pca-trial a)) 5 15) internal-time-units-per-second)))
            ((%pca-trial)
             (loop repeat 40 until (or (string= *pcl-sources* "") (%pca-freeze)) do (modus-int::linux-go-on (list top) :seconds 1/20))
             (setf (pca-tries a) (+ 1 (pca-tries a)))
             (cond ((not (pca-frozen a)) (t4-log "~A: it could not be frozen: ~A" (pcs-name *pcl*) (pca-why a)))
                   ((pca-woken a) (%pca-turn))
                   ((not (%pca-wake)) (setf (pca-trial a) nil) (%pca-boot))))))))
(defun %pca-net ()
  "Whom Android's programs may reach: the settings say it, of each name and at any time."
  (setf (pcs-net *pcl*) (multiple-value-list (%pcl-net)))
  (let ((top (pcs-linux *pcl*)) (net (or *pcl-net* (first (pcs-net *pcl*))))) (dolist (p (cons top (modus-int::lx-all top))) (setf (modus-int::lx-net p) net))))
(defun %pca-session ()
  "Android starts."
  (let ((a (pcs-droid *pcl*)))
    (setf (pca-since a) (get-internal-real-time) (pca-frozen a) nil (pca-calm a) nil (pca-id a) (%pca-id))
    (setf (pca-tries a) 0 (pca-trial a) nil (pca-woken a) nil (pca-mark a) nil (pca-stale a) nil (pca-others a) nil (pca-busy a) nil)
    (if (%pca-thaw) (%pca-turn) (%pca-boot))))
(defun %pca-boot ()
  (let* ((a (pcs-droid *pcl*)) (tree (modus-int::linux-tree (append (modus-int::android-files) (modus-int::linux-base 3)))))
    (%pca-give-lists)
    (modus-int::linux-share tree "/data" *pcl-kept* "/spaces/android/data")
    (setf (pcs-tree *pcl*) tree
          modus-int::*an-properties* (append (modus-int::android-properties (or (%pca-text tree "/system/build.prop.all") (error "ANDROID.IMG is not one of desk-android's"))) '(("ro.property_service.version" . "2")))
          (pcs-linux *pcl*) (modus-int::linux-session tree))
    (%pca-net)
    (modus-int::android-begin (pcs-linux *pcl*))
    (modus-int::android-screen (pcs-linux *pcl*) (car +pca-first+) (cdr +pca-first+))
    (modus-int::an-packages (pcs-linux *pcl*)) (modus-int::an-spares (pcs-linux *pcl*))
    (setf (pca-init a) (modus-int::android-start (pcs-linux *pcl*)))))
(defun %pca-over (s)
  (let ((a (pcs-droid s)))
    (when a
      (setf (pca-init a) nil (pca-ready a) nil)
      (dolist (w (pca-open a)) (setf (pcap-view w) nil (pcap-screen w) nil) (unless (eq :over (pcap-state w)) (setf (pcap-state w) :wanted))))))

;;; ---- more applications ----
;;; A package comes from an address that somebody typed in, or from a file that was opened; or an application that installs
;;; others did it.  What Android then knows it only has in its memory and in files that are frozen: so when no window is open
;;; it is frozen again.
(defvar *pca-roots* nil "Whom Android believes that a server is who it says, as seal has them: the desk has no list of its own.")
(defun %pca-roots (tree)
  "On the programs' thread."
  (or *pca-roots*
      (let ((d (modus-int::lx-walk tree (modus-int::lx-parts "/apex/com.android.conscrypt/cacerts") t)))
        (setq *pca-roots*
              (seal:make-trust-store-from-pem
                (with-output-to-string (o)
                  (loop for n being the hash-values of (if d (modus-int::lxn-kids d) (error "Android has no list of authorities"))
                        when (< 0 (modus-int::lxn-size n) 65536)
                          do (loop for x across (modus-int::lx-node-bytes n 0 (modus-int::lxn-size n)) do (write-char (code-char x) o)) (terpri o))))))))
(defun %pca-put (job)
  "On the programs' thread: JOB, a name and the bytes of a package, or the address where it is."
  (destructuring-bind (name . bytes) job
    (when (stringp bytes)
      (let ((s *pcl*) (roots (%pca-roots (pcs-tree *pcl*))))
        (setf (pca-busy (pcs-droid s)) t)
        (sb-thread:make-thread (lambda () (let ((b (%pca-fetch name bytes roots)))
                                            (%pcl-locked (when b (push (cons name b) (pca-jobs (pcs-droid s)))) (setf (pca-busy (pcs-droid s)) nil))))
                               :name "package"))
      (return-from %pca-put nil))
    (let ((s *pcl*))
      (setf (pca-busy (pcs-droid s)) t)
      (flet ((word (text) (%pcl-desk (lambda () (%pcl-word text 20)))))
        (modus-int::android-install (pcs-linux s) bytes
          (lambda (said)
            (setf (pca-busy (pcs-droid s)) nil)
            (if (and said (search "Success" said)) (word (format nil "~A is installed, and in the menu of ~A." name (pcs-name s)))
                (word (format nil "~A was not installed: ~A" name (%pcl-shown (substitute #\Space #\Newline (or said "Android has no installer")) 200))))))))))
(defun %pca-others ()
  "On the programs' thread: Android is told which applications may ask to install others, all or none as the settings say.  Its own
   settings, where a telephone's user says it of each, are not in the file."
  (let* ((a (pcs-droid *pcl*)) (may (%pcl-get :others)) (now (cons may (modus-int::android-packages-of (pcs-apps *pcl*)))))
    (when (and (rest now) (not (equal now (pca-others a))))
      (setf (pca-others a) now)
      (dolist (p (rest now)) (modus-int::android-ask (pcs-linux *pcl*) "appops" (list "set" p "REQUEST_INSTALL_PACKAGES" (if may "allow" "default")) #'list)))))
(defun %pca-refreeze ()
  "Every few seconds, on the programs' thread, when Android is ready: if it has other applications than when it was frozen,
   the menu follows, and as soon as no window is open it is cleared of what still runs and frozen again."
  (let* ((a (pcs-droid *pcl*)) (top (pcs-linux *pcl*)) (now (get-internal-real-time)) (mark (modus-int::android-changed top)) (x (pca-stale a)))
    (%pca-others)
    (flet ((later (seconds) (> (- now (if (consp x) (car x) x)) (* seconds internal-time-units-per-second))))
      (cond ((null (pca-mark a)) (setf (pca-mark a) mark))
            ((not (equal mark (pca-mark a))) (setf (pca-mark a) mark (pca-stale a) now) (%pca-list))
            ((null x))
            ((or (pca-open a) (pca-jobs a) (pca-busy a)) (setf (pca-stale a) now))
            ((eq x :kill))
            ((integerp x) (when (later 5) (setf (pca-stale a) :kill)
                            (dolist (p (%pca-added (pcs-tree *pcl*))) (modus-int::android-ask top "activity" (list "stop-app" p) #'list))
                            (modus-int::android-ask top "activity" '("kill-all") (lambda (said) (declare (ignore said)) (setf (pca-stale a) (list (get-internal-real-time)))))))
            ((and (later 4) (modus-int::android-calm-p top))
             (setf (pca-why a) nil)
             (cond ((string= *pcl-sources* "") (setf (pca-stale a) nil))
                   ((%pca-freeze) (setf (pca-stale a) nil) (%pca-anew))
                   ((later 60)                     ; from the beginning
                    (let ((s *pcl*) (why (pca-why a))) (when why (%pcl-desk (lambda () (%pcl-word (format nil "~A: what was installed is not kept over a restart yet: ~A." (pcs-name s) why) 20)))))
                    (setf (pca-stale a) now))))))))
(defun %pca-install (s name bytes)
  "On the desk's thread: the package BYTES, or where it is, is S's next."
  (%pcl-word (format nil "~A: installing ~A..." (pcs-name s) name) 120)
  (%pcl-locked (setf (pca-jobs (pcs-droid s)) (append (pca-jobs (pcs-droid s)) (list (cons name bytes)))))
  (unless (eq :up (pcs-state s)) (%pcl-launch s '(:android "Get Android ready" :screen))) t)
(defun %pca-fetch (name address roots)
  "In a thread of its own: the bytes of the package at ADDRESS, which begins with https://, or NIL.  Its server says how
   long it is, and it is fetched into one vector of that size: what does not fit is refused before it is fetched."
  (let ((seal.http:*trust-store* roots) (said 0))
    (flet ((word (text) (%lv-on-desk (lambda () (%pcl-word text 30)))))
      (handler-case
          (progn
            (word (format nil "Fetching ~A..." name))
            (loop with url = address repeat 6
                  do (multiple-value-bind (read code headers close) (seal.http:open-body-reader :get url)
                       (unwind-protect
                            (cond ((<= 200 code 299)
                                   (let* ((n (or (ignore-errors (parse-integer (seal.http:header headers "content-length"))) (error "nobody says how large it is")))
                                          (bytes (if (< 4 n 600000000) (make-array n :element-type '(unsigned-byte 8)) (error "it is too large"))) (at 0))
                                     (loop while (< at n)
                                           do (let ((k (funcall read bytes at (min n (+ at 65536)))))
                                                (unless (plusp k) (error "it ended early"))
                                                (incf at k)
                                                (when (> (- (get-internal-real-time) said) (* 2 internal-time-units-per-second))
                                                  (setq said (get-internal-real-time)) (word (format nil "Fetching ~A: ~D of ~D KB" name (floor at 1000) (floor n 1000))))))
                                     (unless (and (= 80 (aref bytes 0)) (= 75 (aref bytes 1))) (error "it is no package"))
                                     (return bytes)))
                                  ((member code '(301 302 303 307 308))
                                   (setq url (seal.http::url-string (seal.http::merge-location (seal.http::parse-url url) (or (seal.http:header headers "location") (error "it is somewhere else, and nobody says where")))))
                                   (unless (eql 0 (search "https://" url)) (error "it is sent to an address that is not https")))
                                  (t (error "the server says ~D" code)))
                         (funcall close)))
                  finally (error "it is sent from one address to another")))
        (error (e) (word (format nil "~A was not fetched: ~A" name e)) nil)))))
(defun %pca-package-p (path) (let ((n (length path))) (and (> n 4) (string-equal ".apk" (subseq path (- n 4))))))
(defun %pca-opened (path)
  "A file that Files opens: true if it is a package, which is installed then."
  (let ((s (find-if #'pcs-droid *pcl-spaces*)))
    (when (and s (%pca-package-p path) (pcs-menu s))
      (sb-thread:make-thread (lambda () (%pca-read-package s path)) :name "package")
      t)))
(defun %pca-read-package (s path)
  "In a thread of its own, a piece at a time, for the desk goes on meanwhile: the package in the file PATH is read and installed."
  (let ((name (file-namestring path)))
    (flet ((word (text) (%lv-on-desk (lambda () (%pcl-word text 30)))))
      (handler-case
          (with-open-file (f path :element-type '(unsigned-byte 8))
            (let* ((n (file-length f)) (b (make-array n :element-type '(unsigned-byte 8))) (at 0) (said (get-internal-real-time)))
              (loop while (< at n)
                    do (let ((k (read-sequence b f :start at :end (min n (+ at 65536)))))
                         (when (<= k at) (error "it ends early"))
                         (setq at k)
                         (when (> (- (get-internal-real-time) said) (* 2 internal-time-units-per-second)) (setq said (get-internal-real-time)) (word (format nil "Reading ~A: ~D of ~D KB" name (floor at 1000) (floor n 1000))))))
              (%lv-on-desk (lambda () (%pca-install s name b)))))
        (error (e) (word (format nil "~A was not read: ~A" name e)))))))
(defun %pca-install-panel (done)
  "Where a package is: the values of %PCL-PANEL."
  (let ((address "") (said nil) (hits nil) (s *pcl*))
    (labels ((go-on ()
               (cond ((not (and (> (length address) 12) (eql 0 (search "https://" address)) (find #\/ address :start 9))) (setq said "An address begins with https:// and ends in a file's name."))
                     ((%pcl-get :proxy) (setq said "Everything of this space goes through its proxy, and this cannot yet."))
                     (t (let ((p (subseq address 0 (position-if (lambda (c) (find c "?#")) address)))) (%pca-install s (subseq p (+ 1 (position #\/ p :from-end t))) address)) (funcall done))))
             (draw (fb)
               (setq hits nil)
               (flet ((text (x y s &key (color +t4s-ink+) bold (size 13)) (glass:fb-text fb x y s :size size :color color :font (glass:default-font bold)))
                      (button (x y label kind default) (let ((w (glass:button-width label))) (glass:fb-button fb x y w 24 label :default default) (push (list kind x y w 24) hits) (+ x w 8))))
                 (glass:fb-fill fb +t4s-bg+)
                 (text 16 20 "Address" :bold t)
                 (let ((most (floor (- (glass:fb-width fb) 130) 9))) (glass:fb-field fb 100 16 (- (glass:fb-width fb) 116) 24 (subseq address (max 0 (- (length address) most))) :on t :hint "https://"))
                 (text 100 48 "A package, .apk.  One on a disk or a share is installed by opening it in Files." :color +t4s-dim+ :size 11)
                 (let ((x (button (button (button 100 74 "Install" :go t) 74 "Paste" :paste nil) 74 "Cancel" :done nil))) (when said (text (+ x 6) 79 said :color (glass:look :busy) :size 12)))))
             (paste () (let ((text (and glass:*session-clipboard* (glass:clipboard-text glass:*session-clipboard*)))) (when text (setq said nil address (concatenate 'string address (remove-if-not (lambda (c) (< 32 (char-code c) 127)) (subseq text 0 (min 500 (length text)))))))))
             (key (down ks)
               (when down
                 (cond ((= ks #xff1b) (funcall done)) ((= ks #xff0d) (go-on))
                       ((= ks #xff08) (when (plusp (length address)) (setq address (subseq address 0 (1- (length address))))))
                       ((and (< 32 ks 127) (< (length address) 500)) (setq address (concatenate 'string address (string (code-char ks))) said nil)))))
             (press (x y)
               (let ((h (find-if (lambda (h) (destructuring-bind (k hx hy hw hh) h (declare (ignore k)) (and (<= hx x (+ hx hw -1)) (<= hy y (+ hy hh -1))))) hits)))
                 (when h (ecase (first h) (:go (go-on)) (:paste (paste)) (:done (funcall done)))))))
      (values #'draw #'key #'press))))

;;; ---- an application ----
(defstruct (pcapp (:conc-name pcap-)) space program (state :wanted) (size nil) (sized 0) surf (screen nil) (view nil) (since (get-internal-real-time)) (shown nil) (why nil) (bare nil))
;; STATE: :WANTED, it has no screen yet; :RUN; :CLOSE, its window is gone; :CLOSING; :OVER.  SIZE: its window's, since SIZED; the desk's thread sets those, and :CLOSE.  BARE: since when nothing is on its screen any more, or :ASKED
(defun %pca-resized-p (w) (let ((d (pcap-screen w)) (z (pcap-size w))) (and d (eq :run (pcap-state w)) (> (- (get-internal-real-time) (pcap-sized w)) (floor internal-time-units-per-second 5)) (not (modus-int::android-size-p d (car z) (cdr z))))))
;; what is shown has gone: the application ended, or is between two of its pictures
(defun %pca-bare-p (w) (and (eq :run (pcap-state w)) (or (pcap-shown w) (> (- (get-internal-real-time) (pcap-since w)) (* 30 internal-time-units-per-second))) (null (modus-int::dr-layers (pcap-screen w)))))
(defun %pca-wants-p (s)
  (let ((a (pcs-droid s))) (and a (pca-ready a) (or (pca-jobs a) (some (lambda (w) (or (member (pcap-state w) '(:wanted :close)) (%pca-resized-p w) (and (not (eq :asked (pcap-bare w))) (or (pcap-bare w) (%pca-bare-p w))))) (pca-open a))))))
(defun %pca-step ()
  "On the programs' thread: what windows were opened, closed, or have another size; and packages to install."
  (let ((job (%pcl-locked (and (not (pca-busy (pcs-droid *pcl*))) (pop (pca-jobs (pcs-droid *pcl*))))))) (when job (%pca-put job)))
  (mapc #'%pca-step-window (copy-list (pca-open (pcs-droid *pcl*)))))
(defun %pca-step-window (w)
  (let ((a (pcs-droid *pcl*)))
    (case (pcap-state w)
      (:wanted
          (let ((d (modus-int::android-plug (modus-int::dr-of (pcs-linux *pcl*)) (car (pcap-size w)) (cdr (pcap-size w)) :dpi (%pca-dpi (or (pca-size a) (pcap-size w))) :fine (if (%pcl-get :fine) 2 1))))
            (if (null d) (setf (pcap-why w) "too many are open" (pcap-state w) :sorry)
                (progn (setf (pcap-screen w) d (pcap-view w) (modus-int::android-view d) (pcap-since w) (get-internal-real-time) (pcap-state w) :run)   ; its time to show something begins here, however long Android took
                       (modus-int::android-open d (first (pcap-program w)) (lambda (said) (when (search "Error" said) (setf (pcap-why w) (%pcl-shown (substitute #\Space #\Newline said) 100)))))))))
      (:close (setf (pcap-state w) :closing)
                (let ((over (lambda (&rest x) (declare (ignore x)) (setf (pcap-state w) :over (pca-open a) (remove w (pca-open a))))))
                  (if (pcap-screen w) (progn (setf (pcap-view w) nil) (modus-int::android-close (pcap-screen w) over)) (funcall over))))
      (:run (cond ((not (%pca-bare-p w)) (setf (pcap-bare w) nil))
                    ((null (pcap-bare w)) (setf (pcap-bare w) (get-internal-real-time)))
                    ((and (integerp (pcap-bare w)) (> (- (get-internal-real-time) (pcap-bare w)) (floor internal-time-units-per-second 2)))
                     (setf (pcap-bare w) :asked)
                     (modus-int::android-left (pcap-screen w)
                       (lambda (any) (if any (setf (pcap-bare w) nil)
                                         ;; it ended by itself, or was put away with the key for that
                                         (if (pcap-shown w) (%pcl-desk (lambda () (when (pcap-surf w) (glass.wm::wm-close *kiln-desk* (pcap-surf w)))))
                                             (setf (pcap-why w) (or (pcap-why w) "it ended before it showed anything"))))))))
              (when (%pca-resized-p w) (modus-int::android-size (pcap-screen w) (car (pcap-size w)) (cdr (pcap-size w))))))))
(defun %pca-list ()
  "The desk's menu gets what can be started."
  (let ((s *pcl*))
    (modus-int::android-applications (pcs-linux s)
      (lambda (l) (when l (let ((apps (mapcar (lambda (x) (list (first x) (second x) :app)) l)))
                            (%pcl-desk (lambda () (unless (equal apps (pcs-apps s)) (setf (pcs-apps s) apps) (t4-setting-keep (%pcl-apps-key s) apps)) (setf (pcs-programs s) nil) (%pcl-menu-now s) (%pca-got-ready s)))))))))
(defun %pca-got-ready (s)
  "On the desk's thread: what was only open to see it get ready is not needed any more."
  (let ((w (pca-surf (pcs-droid s)))) (when (and w (member w (glass.wm::wm-surfaces *kiln-desk*))) (glass.wm::wm-close *kiln-desk* w) (%pcl-word "Android is ready: its applications are in the menu." 20))))

(defun %pca-waiting (fb s since why)
  "What a window has before there is a picture."
  (let* ((t0 (floor (- (get-internal-real-time) since) internal-time-units-per-second)) (w (glass:fb-width fb)) (y (- (floor (glass:fb-height fb) 2) 20)) (a (pcs-droid s)))
    (flet ((line (y s color size) (glass:fb-text fb (floor (- w (glass:text-width s :size size :font (glass:default-font nil))) 2) y s :size size :color color :font (glass:default-font nil))))
      (glass:fb-fill fb (glass:look :well))
      (cond (why (line y "It does not start:" (glass:look :ink) 13) (line (+ y 24) why (glass:look :busy) 11))
            ((eq :sorry (pcs-state s)) (line y "Android does not run here:" (glass:look :ink) 13) (line (+ y 24) (or (pcs-why s) "") (glass:look :busy) 11))
            ((or (pca-ready a) (< t0 3)) (when (> t0 1) (line y "Starting" (glass:look :dim) 13)))
            (t (line y "Android is getting ready, this once" (glass:look :ink) 15)
               (line (+ y 26) (format nil "~D:~2,'0D" (floor t0 60) (mod t0 60)) (glass:look :dim) 13))))))
(defun %pca-app (s view since why shown closed sized)
  "The app of a window: VIEW, SINCE and WHY are functions; SHOWN is called when there is a picture, CLOSED when the window is, SIZED, if at all, with a new size."
  (lambda (fb)
    (let ((at nil) (seen nil) (said nil) (drawn nil))
      (values (lambda (down ks) (let ((v (funcall view))) (when v (modus-int::android-tell v :key down ks))))
              (lambda (mask x y) (let ((v (funcall view)) (now (list mask x y)))
                                   ;; where a mouse is that holds nothing down is nothing to a telephone
                                   (when (and v (not (equal now at)) (or (plusp mask) (and at (plusp (first at))))) (modus-int::android-tell v :pointer mask x y))
                                   (setq at now)))
              (lambda ()
                (let ((v (funcall view)) (second (floor (get-internal-real-time) internal-time-units-per-second)))
                  (unless (eq v seen) (setq seen v drawn nil) (when v (modus-int::android-tell v :look)))
                  (cond ((and v (modus-int::android-draw v (glass:fb-pixels fb) (glass:fb-width fb) (glass:fb-height fb))) (funcall shown) (setq drawn t) (glass:fb-touch fb) t)
                        ((or drawn (eql second said)) nil)
                        (t (setq said second) (%pca-waiting fb s (funcall since) (funcall why)) t))))
              nil closed (and sized (lambda (w h) (glass:fb-resize fb w h (glass:look :well)) (funcall sized w h) (when seen (modus-int::android-tell seen :look)))) t nil nil nil nil nil (lambda () (%pcl-settings-window s))))))
(defun %pca-window (s)
  "On the desk's thread: S's first screen, on which nothing is; raised if it is open.  It shows how Android gets ready."
  (let* ((a (pcs-droid s)) (w (pca-surf a)))
    (unless (pca-size a) (setf (pca-size a) (%pca-size)))
    (if (and w (member w (glass.wm::wm-surfaces *kiln-desk*))) (%pcl-front w)
        (setf (pca-surf a) (%pcl-open-window (pcs-name s) (%pca-app s (lambda () nil) (lambda () (pca-since a)) (lambda () nil) (lambda () nil) (lambda () (setf (pca-surf a) nil)) nil) (car (pca-size a)) (cdr (pca-size a)) :xrgb)))))
(defun %pca-open-app (s program)
  "On the desk's thread: the window of the application PROGRAM, raised if it is open."
  (let* ((a (pcs-droid s)) (w (find-if (lambda (w) (and (equal (first program) (first (pcap-program w))) (pcap-surf w))) (pca-open a))))
    (unless (pca-size a) (setf (pca-size a) (%pca-size)))
    (if w (%pcl-front (pcap-surf w))
        (let ((w (make-pcapp :space s :program program :size (cons (car (pca-size a)) (cdr (pca-size a))))))
          (flet ((sized (x y) (setf (pcap-size w) (cons (max 64 x) (max 64 y)) (pcap-sized w) (get-internal-real-time))))
            (setf (pcap-surf w) (%pcl-open-window (format nil "~A: ~A" (pcs-name s) (second program))
                                                  (let ((app (%pca-app s (lambda () (pcap-view w)) (lambda () (if (pca-ready a) (pcap-since w) (pca-since a))) (lambda () (pcap-why w)) (lambda () (setf (pcap-shown w) t))
                                                                       (lambda () (setf (pcap-surf w) nil (pcap-state w) (if (eq :over (pcap-state w)) :over :close))) #'sized)))
                                                    (lambda (fb) (sized (glass:fb-width fb) (glass:fb-height fb)) (funcall app fb)))
                                                  (car (pca-size a)) (cdr (pca-size a)) :xrgb)))
          (setf (pca-open a) (append (pca-open a) (list w)))))))
(defvar *t4-openers* nil)
(pushnew '%pca-opened *t4-openers*)
