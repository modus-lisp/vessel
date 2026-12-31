;;;; pc-android.lisp -- "space/android": Android in a window of the x64 desk, all of it, with no Linux under it.
;;;;
;;;; It is one more environment of pc-linux.lisp's, whose thread, store and settings it has; modus's x64-linux-android*.lisp
;;;; are the rest of what Android finds here.  It is not a program with windows but a whole system with a display: that is
;;;; the window.  A mouse button is a finger, the wheel pulls, the right button and Escape are Back, Command is Home.
;;;; Closing the window leaves Android running; the menu shows it again.
;;;;
;;;; THE DISK.  ANDROID.IMG (kiln/bin/desk-android makes it) has Android's own files.  They are never written, and are new
;;;; at each start; /data, where the applications are and all they know, is in the store with LINUX.DAT.  So it needs LINUX.STO.
;;;;
;;;; WHAT IT REACHES.  Nobody: there is no network in it yet.

(in-package :cl-user)

(pushnew '("ANDROID IMG" . :android-programs) *pcu-names* :key #'cdr)
(defun %pca-size ()
  "On the desk's thread: (WIDTH . HEIGHT) of the display, a telephone's that this screen has room for."
  (let ((h (* 16 (floor (max 480 (min 864 (- (glass.wm::screen-h *kiln-desk*) 100))) 16)))) (cons (* 16 (floor h 32)) h)))
(defstruct (pcandroid (:conc-name pca-))
  "What an environment's Android is seen by."
  (size nil) (view nil) (init nil) (surf nil)               ; its display's; modus's DRVIEW and INIT, while it runs; its window, or NIL
  (since 0) (shown nil)                            ; when it was started; whether there was a picture
  (id nil) (frozen nil) (calm nil) (why nil)       ; which system this is; whether it is frozen on the disk; since when it has been calm; why it could not be frozen
  (disk nil))                                      ; ANDROID.IMG: what the desk says of the file, and the function that reads it
(unless (find :android *pcl-spaces* :key #'pcs-key)
  (setq *pcl-spaces* (append *pcl-spaces* (list (make-pcspace :key :android :name "space/android" :archive :android-programs :put "ANDROID.IMG" :droid (make-pcandroid)
                                                              :programs '((:android "Android" :screen)) :cwd "/" :shares '(("/data" . "/spaces/android/data")))))))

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
(defun %pca-id (a) (format nil "~A ~D ~Dx~D" *pcl-sources* (modus-int::linux-base-sum 3) (car (pca-size a)) (cdr (pca-size a))))
(defun %pca-live (top tree)
  "Which paths are the applications' own: their files, and the directories of those that do not run in TOP."
  (let ((uids nil) (l (list "/data/app" "/data/media")))
    (dolist (p (modus-int::lx-all top)) (unless (modus-int::lx-dead p) (pushnew (modus-int::lx-uid p) uids)))
    (dolist (dir '("/data/data" "/data/user_de/0"))
      (let ((d (modus-int::lx-walk tree (modus-int::lx-parts dir) nil)))
        (when (and d (modus-int::lxn-kids d))
          (loop for name being the hash-keys of (modus-int::lxn-kids d) using (hash-value n)
                do (let ((who (car (or (modus-int::lxn-who n) '(0 . 0))))) (when (and (>= who 10000) (not (member who uids))) (push (concatenate 'string dir "/" name) l)))))))
    (lambda (path) (some (lambda (x) (let ((n (length x))) (and (>= (length path) n) (string= x path :end2 n) (or (= n (length path)) (char= #\/ (char path n)))))) l))))
(defun %pca-unname (d name) (when (gethash name (modus-int::lxn-kids d)) (remhash name (modus-int::lxn-kids d)) (modus-int::lx-kept :unname d name)))
(defun %pca-name (d name n) (%pca-unname d name) (setf (gethash name (modus-int::lxn-kids d)) n) (modus-int::lx-kept :name d name n) n)
(defun %pca-freeze ()
  "All of Android to the store, as it is now: true, or NIL when it has to be tried later."
  (let* ((a (pcs-droid *pcl*)) (top (pcs-linux *pcl*)) (d (third (%pca-frozen-files))) (by (modus-int::linux-session *pcl-kept*)) (files nil) (t0 (get-internal-real-time)) (r nil))
    (unwind-protect
         (progn
           (setq files (mapcar (lambda (name) (%pca-name d name (modus-int::lx-new-node :data (vector)))) '("new-pages" "new-state"))
                 r (handler-case (modus-int::linux-freeze top (first files) (second files) :by by :id (pca-id a) :kept (gethash "data" (modus-int::lxn-kids (pcs-tree *pcl*))) :at "/data" :live (%pca-live top (pcs-tree *pcl*)))
                     (modus-int::lx-not-now (e) (setf (pca-why a) (princ-to-string e)) nil)))
           (when r
             (loop for n in files for name in '("pages" "state") do (%pca-name d name n))
             (t4-log "~A: frozen, ~S, ~D ms" (pcs-name *pcl*) r (floor (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))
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
                   (top (modus-int::linux-thaw pages state :id (pca-id a) :kept (lambda (path) (values (modus-int::lx-walk data (cdr (modus-int::lx-parts path)) nil)))))
                   (d (modus-int::android-again top)))
              (setf (pcs-linux *pcl*) top (pcs-tree *pcl*) (modus-int::lx-root top) (pca-view a) (modus-int::android-view d) (pca-frozen a) t)
              (t4-log "~A: thawed, ~D ms" (pcs-name *pcl*) (floor (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))
              t)
          (error (e) (t4-log "~A: what was frozen is of no use: ~A" (pcs-name *pcl*) e) nil))))))
(defun %pca-turn ()
  "Every few seconds, on the programs' thread: is it time to freeze it?"
  (let ((a (pcs-droid *pcl*)) (top (pcs-linux *pcl*)) (now (get-internal-real-time)))
    (when (and top (pca-view a) (not (pca-frozen a)) (string/= *pcl-sources* ""))
      (cond ((not (modus-int::android-calm-p top)) (setf (pca-calm a) nil))
            ((null (pca-calm a)) (setf (pca-calm a) now))
            ((> (- now (pca-calm a)) (* 15 internal-time-units-per-second))
             (loop repeat 40 until (%pca-freeze) do (modus-int::linux-go-on (list top) :seconds 1/20)))))))
(defun %pca-session ()
  "Android starts."
  (let ((a (pcs-droid *pcl*)))
    (setf (pca-shown a) nil (pca-since a) (get-internal-real-time) (pca-frozen a) nil (pca-calm a) nil (pca-id a) (%pca-id a))
    (unless (%pca-thaw) (%pca-boot))))
(defun %pca-boot ()
  (let* ((a (pcs-droid *pcl*)) (tree (modus-int::linux-tree (append (modus-int::android-files) (modus-int::linux-base 3)))) (d nil))
    (modus-int::linux-share tree "/data" *pcl-kept* "/spaces/android/data")
    (setf (pcs-tree *pcl*) tree
          modus-int::*an-properties* (append (modus-int::android-properties (or (%pca-text tree "/system/build.prop.all") (error "ANDROID.IMG is not one of desk-android's"))) '(("ro.property_service.version" . "2")))
          (pcs-linux *pcl*) (modus-int::linux-session tree))
    (modus-int::android-begin (pcs-linux *pcl*))
    (setq d (modus-int::android-screen (pcs-linux *pcl*) (car (pca-size a)) (cdr (pca-size a))))
    (modus-int::an-packages (pcs-linux *pcl*)) (modus-int::an-spares (pcs-linux *pcl*))
    (setf (pca-shown a) nil (pca-since a) (get-internal-real-time) (pca-view a) (modus-int::android-view d))
    (setf (pca-init a) (modus-int::android-start (pcs-linux *pcl*)))))
(defun %pca-over (s) (let ((a (pcs-droid s))) (when a (setf (pca-view a) nil (pca-init a) nil (pca-shown a) nil))))

(defun %pca-waiting (fb s)
  "What the window has before there is a picture."
  (let* ((a (pcs-droid s)) (t0 (floor (- (get-internal-real-time) (pca-since a)) internal-time-units-per-second)) (w (glass:fb-width fb)) (y (- (floor (glass:fb-height fb) 2) 20)))
    (flet ((line (y s color size) (glass:fb-text fb (floor (- w (glass:text-width s :size size :font (glass:default-font nil))) 2) y s :size size :color color :font (glass:default-font nil))))
      (glass:fb-fill fb (glass:look :well))
      (cond ((eq :sorry (pcs-state s)) (line y "Android does not run here:" (glass:look :ink) 13) (line (+ y 24) (or (pcs-why s) "") (glass:look :busy) 11))
            (t (line y "Android is starting" (glass:look :ink) 15)
               (when (pca-view a) (line (+ y 26) (format nil "~D:~2,'0D" (floor t0 60) (mod t0 60)) (glass:look :dim) 13)))))))
(defun %pca-app (s)
  (lambda (fb)
    (let ((a (pcs-droid s)) (at nil) (seen nil) (said nil))
      (values (lambda (down ks) (let ((v (pca-view a))) (when v (modus-int::android-tell v :key down ks))))
              (lambda (mask x y) (let ((v (pca-view a)) (now (list mask x y)))
                                   ;; where a mouse is that holds nothing down is nothing to a telephone
                                   (when (and v (not (equal now at)) (or (plusp mask) (and at (plusp (first at))))) (modus-int::android-tell v :pointer mask x y))
                                   (setq at now)))
              (lambda ()
                (let ((v (pca-view a)) (second (floor (get-internal-real-time) internal-time-units-per-second)))
                  (when (and v (not (eq v seen))) (setq seen v) (modus-int::android-tell v :look))
                  (cond ((and v (modus-int::android-draw v (glass:fb-pixels fb) (glass:fb-width fb) (glass:fb-height fb))) (setf (pca-shown a) t) (glass:fb-touch fb) t)
                        ((or (pca-shown a) (eql second said)) nil)
                        (t (setq said second) (%pca-waiting fb s) t))))
              nil (lambda () (setf (pca-surf a) nil)) nil t nil nil nil nil (lambda () (pcs-name s)) (lambda () (%pcl-settings-window s))))))
(defun %pca-window (s)
  "On the desk's thread: S's window, raised if it is open."
  (let* ((a (pcs-droid s)) (w (pca-surf a)))
    (unless (pca-size a) (setf (pca-size a) (%pca-size)))
    (if (and w (member w (glass.wm::wm-surfaces *kiln-desk*))) (%pcl-front w)
        (setf (pca-surf a) (%pcl-open-window (pcs-name s) (%pca-app s) (car (pca-size a)) (cdr (pca-size a)) :xrgb)))))
