;;;; pc-live-system.lisp -- the core of a release: a whole new system, written into the version of the
;;;; disk that is not running (pc-update.lisp) while the desk goes on, and in place at the next start.
;;;;
;;;; Peas cannot bring everything: the compiler, the collector and the drivers below them are in the image.  So
;;;; the set a release signs (pc-live.lisp) can also name the image's three files, beside its peas:
;;;;   :system (:build N :core ID :files ((:efi :size S :pieces ((SHA ZIPPED SIZE RAW-SHA) ...)) (:sum ...) (:core ...)))
;;;; each piece a zlib stream on the same servers under its own SHA-256, RAW-SHA the hash of what is in it.
;;;; ID says what the image was made of below its peas (kiln).
;;;;
;;;; WHEN IT IS WANTED: the release's peas need it (%LV-HOW says :IMAGE), or its ID is not this image's, *LV-CORE*.  Then,
;;;; with updates = auto, it is fetched as it is found; with ask, when you say so, since it takes the place of
;;;; the version kept there.  It starts at the next start, whenever that is; with auto the desk makes that start
;;;; itself (%LV-RESTART-TICK), once it has been left alone for five minutes and has nothing open that would end
;;;; with it: a Linux or Windows program, a file changed in the editor, a recording.
;;;;
;;;; IF IT DOES NOT START, or its loop fails in its first minute, the next start is the old version's, which
;;;; is untouched, with what was kept over it; a desk that dies on its way up restarts by itself, one that hangs
;;;; needs the power button.  A minute cut short may have been the power, so it is tried once
;;;; more; an error in its loop is an answer.  Only after that minute is the new one the good one.
;;;;
;;;; KEPT, in pc-live.lisp's state:
;;;;   :system (:build N :sha256 S :slot V :from B :stage :writing or :ready)   on its way into version V
;;;;   :before (:slot V :build B :good U)    the version that ran before this one, and what was kept over it
;;;;   :bad-systems (N ...)                  those that did not start, or that somebody went back from
;;;; A download the power cut goes on where it was: what is on the disk is hashed, and what is right is not fetched.

(in-package :cl-user)

(defparameter *lvs-step* 131072 "Octets written in one go of the desk's thread.")

(defvar *lvs-told* nil "A function of nothing called when *LVS* changes, or NIL (pc-bootstrap.lisp's progress).")
(defun %lvs-stage (stage &rest more)
  (setq *lvs* (append (list :stage stage) more (loop for (k v) on *lvs* by #'cddr unless (or (eq k :stage) (getf more k)) collect k and collect v)))
  (incf *lv-version*)
  (when *lvs-told* (funcall *lvs-told*)))

(defvar *lvs-parts* '(:efi :sum :core) "The files a version of this disk is made of: a PC's.  A Mac's is one, (:core).")

;;; ---- what a set says of it ------------------------------------------------------------------------------------
(defun %lvs-read (set build)
  "SET's system, checked for sense, or NIL: it brings none."
  (let ((s (getf set :system)))
    (when s
      (flet ((size (x most) (and (integerp x) (< 0 x most))))
        (unless (and (eql (getf s :build) build) (stringp (getf s :core))
                     (every (lambda (what)
                              (let ((f (cdr (assoc what (getf s :files)))))
                                (and (size (getf f :size) 2000000000) (consp (getf f :pieces))
                                     (every (lambda (p) (and (%lv-hex-p (first p)) (size (second p) 67108864) (size (third p) 33554433)
                                                             (%lv-hex-p (fourth p))))
                                            (getf f :pieces))
                                     ;; each starts on a sector, or it could not be written by itself
                                     (every (lambda (p) (zerop (mod (third p) 512))) (butlast (getf f :pieces)))
                                     (= (getf f :size) (reduce #'+ (getf f :pieces) :key #'third)))))
                            *lvs-parts*))
          (error "the system it brings is not described right")))
      s)))

(defun %lvs-place ()
  "The version a new system can go to, or NIL: this disk has one version only."
  (if (fboundp 'mac-slot-idle)
      (ignore-errors (funcall 'mac-slot-idle))           ; modus ppcmac-slots.lisp: also when it came from the network
      (let ((r (pc-slot-running)))
        (and r (progn (pc-slots-find) (assoc :slot *pcu*)) (ignore-errors (every #'%pcu-file *lvs-parts*)) (- 3 r)))))

(defun %lvs-look (r set how)
  "Release R's SET, whose peas here are HOW: is there a system in it to have?  On the thread."
  (let* ((build (getf r :build)) (kept (getf *lv-state* :system)))
    (unless (or (eql build (getf *lvs* :build)) (member build (getf *lv-state* :bad)) (member build (getf *lv-state* :bad-systems)))
      (let ((s (%lvs-read set build)))
        (when (and s (or (eq how :image) (not (equal (getf s :core) *lv-core*))))
          (if (%lv-on-desk #'%lvs-place)
              (progn (setq *lvs* (list :build build :release r :system s))
                     (%lvs-stage (if (and (eql build (getf kept :build)) (equal (getf r :sha256) (getf kept :sha256)) (eq (getf kept :stage) :ready)) :ready :found)))
              (t4-log "updates: build ~D has a new system, and this disk no second version to put it in" build)))))
    (when (and (eq (getf *lvs* :stage) :found)
               (or (eql *lvs-wanted* (getf *lvs* :build)) (eq (%lv-mode) :auto)
                   ;; half of it is there: somebody asked for it before the power went
                   (and (eql build (getf kept :build)) (equal (getf r :sha256) (getf kept :sha256)) (eq (getf kept :stage) :writing) (eq (%lv-mode) :ask))))
      (%lvs-fetch))))

;;; ---- into the version not running ------------------------------------------------------------------------------
(defun %lvs-write (file at v)
  "Octets V at byte AT of FILE, a little at a time, so that the desk goes on."
  (let ((buf (make-array *lvs-step* :element-type '(unsigned-byte 8))))
    (loop for from from 0 below (length v) by *lvs-step*
          do (let ((n (min *lvs-step* (- (length v) from))) (to (+ at from)))
               (replace buf v :start2 from :end2 (+ from n))
               (%lv-on-desk (lambda () (%pcu-write file to buf n)))))))

(defun %lvs-there-p (file at p)
  "Is piece P already at byte AT of FILE?"
  (let ((v (make-array (third p) :element-type '(unsigned-byte 8))))
    (loop for from from 0 below (length v) by *lvs-step*
          do (let ((from from)) (%lv-on-desk (lambda () (%pcu-read file (+ at from) v from (min (length v) (+ from *lvs-step*)))))))
    (string= (%lv-sha v) (fourth p))))

(defun %lvs-fetch ()
  "The system of *LVS*, piece by piece, checked, into the version not running; then that is tried at the next start."
  (let* ((s (getf *lvs* :system)) (r (getf *lvs* :release)) (build (getf r :build)) (files (getf s :files))
         (slot (%lv-on-desk #'%lvs-place)) (kept (getf *lv-state* :system)) (k 0)
         (n (loop for f in files sum (length (getf (cdr f) :pieces))))
         (again (and (eql build (getf kept :build)) (equal (getf r :sha256) (getf kept :sha256)) (eql slot (getf kept :slot)))))
    (unless slot (error "this disk has no second version"))
    (%lv-on-desk (lambda ()
                   (when *pcu-writer* (error "somebody else is writing that version"))
                   (dolist (f files)
                     (when (> (getf (cdr f) :size) (* 512 (third (%pcu-file (first f))))) (error "its place on the disk is too small")))
                   (setq *pcu-writer* :release)))
    (unwind-protect
         (progn
           (%lvs-stage :fetching :done 0 :of n)
           ;; from here on there is no version to go back to: said before the first sector is written
           (%lv-state-write :before nil :system (list :build build :sha256 (getf r :sha256) :slot slot :from *lv-build* :stage :writing))
           (%lv-on-desk (lambda () (%pcu-slot-write (- 3 slot) 0) (dolist (f files) (%pcu-size (%pcu-file (first f)) 0)) (%lv-sweep)))
           (dolist (f files)
             (let ((file (%lv-on-desk (lambda () (%pcu-file (first f))))) (at 0))
               (dolist (p (getf (cdr f) :pieces))
                 (unless (and again (%lvs-there-p file at p))
                   (let ((v (cram:zlib-decompress (%lv-blob (first p) (getf r :servers) (second p)))))
                     (unless (= (length v) (third p)) (error "a piece of it is ~D octets, not ~D" (length v) (third p)))
                     (%lvs-write file at v)))
                 (incf at (third p))
                 (%lvs-stage :fetching :done (incf k)))))
           (%lv-on-desk (lambda ()
                          (dolist (f files) (%pcu-size (%pcu-file (first f)) (getf (cdr f) :size)))
                          (%pcu-check-start)))
           (loop until (zerop (%lv-on-desk #'%pcu-check-step)))
           ;; the disk first: a start between the two finds the new system running, not one that did not start
           (%lv-on-desk (lambda ()
                          (pc-slot-try)
                          (%lv-state-write :system (list :build build :sha256 (getf r :sha256) :slot slot :from *lv-build* :stage :ready))))
           (%lvs-stage :ready)
           (t4-log "updates: build ~D's system is in version ~D, for the next start" build slot))
      (setq *pcu-writer* nil *lvs-wanted* nil)          ; half a system is asked for again by itself: %LVS-LOOK
      (unless (eq (getf *lvs* :stage) :ready) (%lvs-stage :found)))))

;;; ---- a start that fails --------------------------------------------------------------------------------------------
(defun kiln-t420-start ()
  "The desk, as the core starts it (kiln t420).  A version on trial whose desk dies on its way up restarts the
   machine, which gives the one before it; the good version stays where it died, with a REPL, or it would do so for ever.
   Whatever is wrong with this system can be wrong with its conditions and types, or with bringing in a function that
   has not run yet: so no handler, which asks what the error is, and all of it here."
  (if (nth-value 1 (pc-slot-running))
      (let ((up nil))
        (unwind-protect (setq up (not (eq (kiln-t420-main) :no-vbe)))
          (unless up
            ;; nothing is saved: the disk is the other version's
            (unwind-protect (format t "~&This system did not start here.  Starting the one before it.~%")
              (modus-int::%sleep-ms 3000)
              (modus-int::io-out-byte #xCF9 2) (modus-int::%sleep-ms 50) (modus-int::io-out-byte #xCF9 6)
              (modus-int::%sleep-ms 500) (modus-int::io-out-byte #x64 #xFE)))))
      (kiln-t420-main)))

;;; A heap with no room left for the error that says so: the desk could only stand still.  Modus starts the
;;; machine again instead, and the desk comes back with the windows it had.
(let ((s (find-symbol "*HEAP-FULL-RESTART*" "MODUS-INT")))
  (when s (setf (symbol-value s) t)))

;;; ---- each start ----------------------------------------------------------------------------------------------------
(defun %lvs-on-trial-p ()
  "Is this start the first of the system that was to start?"
  (let ((s (getf *lv-state* :system)))
    (and s (eql (getf s :build) *lv-build*) (eql (getf s :slot) (pc-slot-running)))))

(defun %lvs-boot ()
  "The new system's first start: nothing kept is installed, for it was kept over another image, or thrown away yet."
  (when (%lvs-on-trial-p)
    ;; PC-UPDATE.LISP would call it good after a minute whatever happened in it
    (setq *lvs-settled* t *lvs-trial* t *pcu-kept* t *lv-doing* :trial *lv-trial-at* (get-internal-real-time) *lv-trial-errors* *kiln-loop-errors*)
    (%lv-say "build ~D, a new system, is on trial" *lv-build*)
    :system))

(defun %lvs-settle ()
  "Once each start, and not only by PC-LIVE-BOOT: the version gone back to has the PC-LIVE-BOOT it was made with."
  (unless *lvs-settled*
    (setq *lvs-settled* t)
    (let ((s (getf *lv-state* :system)) (b (getf *lv-state* :before)) (slot (pc-slot-running)))
      (cond ((and s slot (eq (getf s :stage) :ready) (/= slot (getf s :slot)))
             (cond ((eql 1 (or (getf s :tries) 1))
                    (%lv-say "build ~D's system did not get through its first minute: once more at the next start" (getf s :build))
                    (pc-slots-find) (pc-slot-try)
                    (%lv-state-write :system (list* :tries 2 s))
                    (setq *lvs* (list :build (getf s :build) :stage :ready)))
                   (t (%lv-say "build ~D's system does not start here: this is the one before it" (getf s :build))
                      (%lv-state-write :system nil :bad-systems (adjoin (getf s :build) (getf *lv-state* :bad-systems))))))
            ;; something else was put there meanwhile, and runs
            ((and s slot (= slot (getf s :slot))) (%lv-state-write :system nil))
            ((and b (eql slot (getf b :slot))) (%lv-state-write :before nil :good (or (getf *lv-state* :good) (getf b :good))))))))

(defun %lvs-passed ()
  "The new system has run for its minute."
  (let ((s (getf *lv-state* :system)))
    (setq *lvs-trial* nil *pcu-kept* nil)
    (%pcu-keep)
    (%lv-state-write :system nil :good nil :prior nil :try nil
                     :before (list :slot (- 3 (getf s :slot)) :build (getf s :from) :good (getf *lv-state* :good)))
    (%lv-sweep)
    (%lv-say "build ~D, a new system, is in place" *lv-build*)))

(defun %lvs-failed (why)
  "The new system does not work: the old one is still the good one, so a restart is all it takes."
  (%lv-say "build ~D's system does not work here (~A): starting the one before it" *lv-build* why)
  (%lv-state-write :system nil :bad-systems (adjoin *lv-build* (getf *lv-state* :bad-systems))))

(defun %lvs-back-to ()
  "The build of the version that ran before, with what was kept over it, or NIL."
  (let ((b (getf *lv-state* :before)))
    (and b (eql (getf b :slot) (let ((r (pc-slot-running))) (and r (- 3 r)))) (null (getf *lv-state* :system))
         (or (getf (getf b :good) :build) (getf b :build)))))

(defun %lvs-back ()
  "The version before, at a restart now."
  (let ((b (getf *lv-state* :before)))
    (%lv-say "back to build ~D: restarting" (%lvs-back-to))
    (pc-slots-find) (pc-slot-try)
    (%lv-state-write :good (getf b :good) :before nil :bad-systems (adjoin *lv-build* (getf *lv-state* :bad-systems)))
    (pc-restart)))

;;; ---- the window ----------------------------------------------------------------------------------------------------------
(defun %lvs-programs-p ()
  "Is a program of Linux's or Windows's open?  It would end with a restart."
  (and *kiln-desk* (%wm-desk-p *kiln-desk*)
       (some (lambda (s) (eql 0 (search "space/" (or (ignore-errors (%wm-call "SURF-LABEL" s)) "")))) (%wm-call "WM-SURFACES" *kiln-desk*))))

(defun %lvs-given-up (here)
  "The newest system given up here, if nothing newer than its build is in place; HERE is what is."
  (let ((n (reduce #'max (getf *lv-state* :bad-systems) :initial-value 0)))
    (and (> n *lv-build*) (>= n here) n)))

(defun %lvs-again ()
  "The system given up is wanted after all."
  (let ((n (%lvs-given-up 0)))
    (when n
      (%lv-state-write :bad-systems (remove n (getf *lv-state* :bad-systems)))
      (setq *lvs* nil *lvs-wanted* n *lv-looked* nil *lv-ask* t))))

(defun %lvs-rows (here)
  "((HEIGHT KIND . DATA) ...) for %LV-ROWS; HERE is the build it shows."
  (let ((build (getf *lvs* :build)))
    (ecase (getf *lvs* :stage)
      ((nil) (when (%lvs-given-up here)
               `((26 :head "New system")
                 (20 :text ,(format nil "Build ~D has one, which is not used here" (%lvs-given-up here)))
                 (22 :dim "It did not start, or somebody went back from it")
                 (34 :buttons ("Try it again" :again)))))
      (:found `((26 :head "New system")
                (20 :text ,(format nil "Build ~D also has a new system, for the next start" build))
                ,@(if (eql build *lvs-wanted*)
                      '((56 :dim "Asking for it..."))
                      '((22 :dim "It takes the place of the older version on this disk")
                        (34 :buttons ("Get it" :system))))))
      (:fetching `((26 :head "New system")
                   (20 :text ,(format nil "Build ~D: ~D of ~D parts are on the disk" build (or (getf *lvs* :done) 0) (or (getf *lvs* :of) 0)))
                   ;; as high as the others, so that no button moves under the hand that asked for it
                   (56 :dim "It starts next time; the desk goes on meanwhile")))
      (:ready `((26 :head "New system")
                (20 :text ,(format nil "Build ~D is on the disk and starts next time" build))
                ,@(when (eq (%lv-mode) :auto) `((22 :dim ,(%lv-by-itself))))
                (22 :dim ,(cond ((%lvs-programs-p) "Linux and Windows programs end at a restart; the desk's windows come back")
                                ((fboundp 'pc-session-p) "The desk's windows come back after a restart")
                                (t "Windows that are open close at a restart")))
                (34 :buttons ("Restart now" :restart)))))))
