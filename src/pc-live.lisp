;;;; pc-live.lisp -- releases of this desk found, checked and taken while it runs.
;;;;
;;;; A RELEASE is one signed event (cl-nostr/release says what is in it and whose are taken): the name
;;;; this desk's releases have, *LV-CHANNEL*, a build number, and the SHA-256 of a peas.set, which names
;;;; every pea of the desk by its own SHA-256 (modus lib/pea-net.lisp).  So one signature vouches for all
;;;; of it, wherever the bytes come from.  kiln t420 --update makes the peas, kiln/boot/release.lisp the event.
;;;;
;;;; SETTINGS (Updates on the desk's menu; or the data volume's settings.lisp, or CONFIG.TXT):
;;;;   :updates        :off, :ask (found and fetched; you say when) or :auto     updates = ask
;;;;   :update-owners  whose releases, and whose lists of releasers: npubs       update-owners = npub1...
;;;;   :update-relays  where they are looked for; else :relays                   update-relays = wss://...
;;;;   :update-signers how many different keys must have released the same       update-signers = 2
;;;;   :update-root    :yes: also the key this system's image was made with      update-root = yes
;;;; Nothing is asked of anybody until they name a key and a relay: this file names neither.  An owner is a
;;;; key, not a name@domain: whoever has the domain could then change whose code runs here.
;;;;
;;;; ON A THREAD: the looking, the fetching, the hashes and the signatures.  ON THE DESK'S, in one go: the
;;;; peas installed, in dependency order, the structures alive brought up to their new slots (modus
;;;; lib/live-structs.lisp).  The desk stands still meanwhile.
;;;;
;;;; WHAT IS TAKEN: every pea whose source differs, and every one here that was built against one of
;;;; those (PEA-DEPENDENTS).  HOW, by what is in them:
;;;;   :LIVE    as above.
;;;;   :START   a structure's slots MOVE: code already here -- a window's functions, a thread's loop -- has
;;;;            the old places in it.  Kept, and installed by the next start, before there is any such code.
;;;;   :IMAGE   they need functions of a newer modus than this one: a new system, which the release may bring too
;;;;            (pc-live-system.lisp).
;;;;
;;;; KEPT in /UPDATES on the data volume: the peas, and STATE1.LSP and STATE2.LSP, written in turn, so one
;;;; is whole whenever the power goes.  Every start installs what is kept over its image (PC-LIVE-BOOT).
;;;; An update is on TRIAL until the desk has run with it for a minute; a trial that a start finds not
;;;; passed twice is dropped, and what was good before is installed instead.  While the desk runs, one that makes its
;;;; loop fail is marked bad and the machine restarts without it.  A bad one is not taken again.  The good one before
;;;; the last is kept too, for whoever finds out later (PC-LIVE-BACK).

(in-package :cl-user)

(defvar *lv-channel* nil "The name this desk's releases have, or NIL: it has none (kiln t420 --channel).")
(defvar *lv-build* 0 "The build this image is (kiln t420 --build).")
(defvar *lv-root* nil "The public key that signs this image's releases, 64 hex digits, or NIL.")

(defvar *lv-core* nil "What this image was made of below its peas, a string of kiln t420's, or NIL: it does not say.")
(defvar *lv-state* nil "What is kept (the newest of the STATE files), a plist.")
(defvar *lv-image* nil "((PEA . SOURCE-ID) ...) as the image came, before anything kept was installed.")
(defvar *lv-doing* :idle ":IDLE, :LOOKING, :FETCHING, :READY, :APPLYING, :TRIAL, or :RESTART (kept, for the next start).")
(defvar *lv-note* "" "The last thing there was to say, for the window.")
(defvar *lv-offer* nil "What was fetched: (:build N :sha256 S :how H :why W :run (PEA ...) :keep ((NAME . SHA) ...)).")
(defvar *lv-looked* nil "The build whose set was last searched for a new system.")
(defvar *lv-thread* nil)
(defvar *lv-ask* nil "Set, the thread looks now.")
(defvar *lv-beat* 0 "Passes of the desk's idle hook, for whoever wonders whether it is alive.")
(defvar *lv-trial-at* nil "When the trial began (internal real time), and *LV-TRIAL-ERRORS* the loop's errors then.")
(defvar *lv-trial-errors* 0)
(defvar *lv-last* nil "What the last update here did: (:build N :ms M :peas K :structs (...)).")
;; the whole system of a release: pc-live-system.lisp
(defvar *lvs* nil "The system there is to have: (:build N :release R :system S :stage :found, :fetching or :ready :done K :of N).")
(defvar *lvs-wanted* nil "The build somebody asked to have fetched.")
(defvar *lvs-trial* nil "Whether what is on trial is the whole system.")
(defvar *lvs-settled* nil "Whether this start has been compared with what was to start.")
(defvar *lv-version* 0 "Counts changes of what the window shows.")
(defparameter *lv-every* 3600 "Seconds between looks.")
(defparameter *lv-trial* 60 "Seconds the desk must run with an update.")
(defparameter *lv-dir* "/UPDATES/")

(defun %lv-say (fmt &rest args)
  (setq *lv-note* (apply #'format nil fmt args))
  (incf *lv-version*)
  (t4-log "updates: ~A" *lv-note*))
(defun %lv-now (doing) (setq *lv-doing* doing) (incf *lv-version*))

;;; ---- settings ------------------------------------------------------------------------------------------------
(defun %lv-setting (key)
  "KEY from the settings file, else from CONFIG.TXT.  Any thread may ask: only the desk's can read the file."
  (let ((v (%lv-on-desk (lambda () (t4-setting key))))
        (c (and (fboundp 'pc-config) (funcall 'pc-config (string-downcase (symbol-name key))))))
    (cond (v v)
          ((null c) nil)
          ((member key '(:updates :update-root)) (find c '(:off :ask :auto :yes :no) :test #'string-equal))
          ((eq key :update-signers) (ignore-errors (parse-integer c)))
          (t (%t4r-words c)))))
(defun %lv-mode () (let ((m (%lv-setting :updates))) (if (member m '(:ask :auto)) m :off)))
(defun %lv-hex (key)
  "A public key, npub or hex, as 64 hex digits, or NIL."
  (ignore-errors (let ((h (string-downcase (cl-nostr.bech32:pubkey-hex key))))
                   (and (= 64 (length h)) (every (lambda (c) (digit-char-p c 16)) h) h))))
(defun %lv-list (v) (if (listp v) v (list v)))
(defun %lv-owners ()
  (remove nil (mapcar #'%lv-hex (%lv-list (or (%lv-setting :update-owners) (%lv-on-desk (lambda () (t4-remote-setting :owner))))))))
(defun %lv-relays () (%lv-list (or (%lv-setting :update-relays) (%lv-on-desk (lambda () (t4-remote-setting :relays))))))
(defun %lv-trust ()
  "Whose releases are taken: the settings, and the owners' lists kept from before."
  (cl-nostr.release:make-trust :owners (%lv-owners) :root (and (eq (%lv-setting :update-root) :yes) *lv-root*)
                               :signers (max 1 (or (%lv-setting :update-signers) 1))
                               :lists (loop for j in (getf *lv-state* :lists)
                                            for e = (ignore-errors (cl-nostr.event:json->event j)) when e collect e)))
(defun pc-live-signed-p (pea)
  "May PEA, which somebody on the network offers, be installed?  Where :update-owners names nobody, yes."
  (or (null (%lv-setting :update-owners))
      (and (intersection (pea-signers pea) (cl-nostr.release:trust-keys (%lv-trust)) :test #'string=) t)))
(defun %lv-wants ()
  "What is missing before anything can be looked for, in words, or NIL."
  (cond ((null *lv-channel*) "this system was not made to be updated")
        ((not (t4-data-kept-p)) "there is no disk to keep updates on")
        ((and (null (%lv-owners)) (not (and *lv-root* (eq (%lv-setting :update-root) :yes)))) "nobody's releases are trusted yet: name an owner")
        ((null (%lv-relays)) "no relay is named to look on")))

;;; ---- what is kept --------------------------------------------------------------------------------------------
;;; The desk's thread owns the disk; the updates' thread asks it.
(defun %lv-on-desk (thunk)
  (if (%t4fs-thread-p)
      (progn (unless *t4h-lock* (setq *t4h-lock* (sb-thread:make-mutex :name "ssh jobs")))
             (%t4h-desk thunk))
      (funcall thunk)))
(defun %lv-state-file (seq) (format nil "~ASTATE~D.LSP" *lv-dir* (+ 1 (mod seq 2))))
(defun %lv-state-read ()
  "The newest whole state on the disk, or NIL."
  (let ((best nil))
    (dolist (n '(0 1) best)
      (let ((x (ignore-errors (let ((text (t4-data-read-string (%lv-state-file n))) (*read-eval* nil) (*package* (find-package :keyword)))
                                (and text (read-from-string text))))))
        (when (and (consp x) (eql (getf x :lv) 1) (eq (getf x :end) t) (integerp (getf x :seq))
                   (or (null best) (> (getf x :seq) (getf best :seq))))
          (setq best x))))))
(defun %lv-state-write (&rest changes)
  "The state with CHANGES (a plist), on the disk before this answers."
  (%lv-on-desk
   (lambda ()
     (let ((s (list :lv 1 :seq (+ 1 (or (getf *lv-state* :seq) 0)))))
       (dolist (k '(:good :prior :try :bad :lists :system :before :bad-systems))
         (let ((v (getf changes k '%none)))
           (setq s (append s (list k (if (eq v '%none) (getf *lv-state* k) v))))))
       (setq s (append s '(:end t)))
       (unless (t4-data-list *lv-dir*) (ignore-errors (t4-data-mkdir (string-right-trim "/" *lv-dir*))))
       (t4-data-write (%lv-state-file (getf s :seq))
                      (let ((*package* (find-package :keyword)) (*print-pretty* nil)) (prin1-to-string s)))
       (when (fboundp 'pc-disk-sync) (funcall 'pc-disk-sync))
       (setq *lv-state* s)))))
(defun %lv-file (sha) (concatenate 'string *lv-dir* (subseq sha 0 32) ".pea"))
(defun %lv-sha (octets) (%pea-hex (pea-sha256 octets)))
(defun %lv-sweep ()
  "Peas of neither the good update, the one before it nor the trial go."
  (let ((want (mapcar (lambda (x) (file-namestring (%lv-file (cdr x))))
                      (append (getf (getf *lv-state* :good) :peas) (getf (getf *lv-state* :prior) :peas)
                              (getf (getf *lv-state* :try) :peas) (getf (getf (getf *lv-state* :before) :good) :peas)))))
    (dolist (e (ignore-errors (t4-data-list *lv-dir*)))
      (let ((n (first e)))
        (when (and (not (second e)) (search ".pea" (string-downcase n)) (not (member n want :test #'string-equal)))
          (ignore-errors (t4-data-delete (concatenate 'string *lv-dir* n))))))))

;;; ---- what a set means here -----------------------------------------------------------------------------------
(defun %lv-set-read (octets)
  (let ((m (let ((*package* (find-package "KEYWORD")) (*read-eval* nil) (*read-base* 10))
             (read-from-string (%pea-string-of-octets octets)))))
    (unless (and (consp m) (eql (getf m :pea-set) 1) (listp (getf m :peas)) (or (getf m :peas) (getf m :system))) (error "it is no set of peas this desk reads"))
    (dolist (e (getf m :peas) m)
      (unless (and (stringp (getf e :name)) (%lv-hex-p (getf e :sha256)) (stringp (getf e :id)) (stringp (getf e :source-id))
                   (integerp (getf e :size)) (< 0 (getf e :size) 67108864))
        (error "its set is damaged")))))
(defun %lv-hex-p (s) (and (stringp s) (= 64 (length s)) (every (lambda (c) (find c "0123456789abcdef")) s)))

(defun %lv-differ (set from)
  "The entries of SET to install, in its order, over peas FROM, ((NAME . SOURCE-ID) ...): those that differ,
   those FROM lacks that they need, and those of FROM that need one of these.  An error where SET cannot say
   all of that: half an update is none."
  (let* ((peas (getf set :peas)) (take nil))
    (labels ((entry (n) (find n peas :key (lambda (e) (getf e :name)) :test #'string=))
             (have (n) (cdr (assoc n from :test #'string=)))
             (add (e)
               (unless (member e take)
                 (push e take)
                 (dolist (d (getf e :depends-on))
                   (unless (have d) (add (or (entry d) (error "it needs ~A, which it does not bring" d))))))))
      (dolist (e peas)
        (let ((h (have (getf e :name)))) (when (and h (string/= h (getf e :source-id))) (add e))))
      (when take
        (loop
          (let ((n (length take)))
            (dolist (e peas)
              (when (and (have (getf e :name))
                         (some (lambda (d) (member d take :key (lambda (x) (getf x :name)) :test #'string=)) (getf e :depends-on)))
                (add e)))
            (when (= n (length take)) (return))))
        ;; what is here, needs one of them, and is not in the set at all (a pea from the card)
        (dolist (n (pea-dependents (mapcar (lambda (e) (getf e :name)) take)))
          (when (and (have n) (not (entry n))) (error "~A is here, needs what it changes, and is not in it" n))))
      (remove-if-not (lambda (e) (member e take)) peas))))

(defun %lv-peas-here ()
  (let ((out nil))
    (when *pea-installed* (maphash (lambda (n i) (push (cons n (getf i :source-id)) out)) *pea-installed*))
    out))

(defun %lv-how (peas)
  "(values HOW WHY) for PEAS, parsed."
  (let ((how :live) (why nil) (class (pea-image-class t)))
    (dolist (p peas)
      (let ((l (find-if (lambda (l) (and (not (eq (getf l :kind) :source)) (equal (getf l :class) class))) (pea-layers p))))
        (cond ((null l) (return-from %lv-how (values :image (format nil "~A is not compiled for this system" (pea-name p)))))
              ((pea-missing-needs (getf l :needs))
               (return-from %lv-how (values :image (format nil "~A needs a newer system (~{~A~^, ~})" (pea-name p) (pea-missing-needs (getf l :needs)))))))
        (multiple-value-bind (changes told) (pea-struct-changes p)
          (let ((m (remove :moves changes :key #'third :test-not #'eq)))
            (cond ((not told) (setq how :start why (format nil "~A does not say what structures it has" (pea-name p))))
                  (m (setq how :start why (format nil "the slots of ~{~A~^, ~} move" (mapcar #'second m)))))))))
    (when (and (eq how :live) (not (modus-int::%become-p)))
      (setq how :start why "this system cannot replace what is alive"))
    (values how why)))

;;; ---- looking, on the thread ------------------------------------------------------------------------------------
(defun %lv-events (filters)
  (and filters
       (let ((pool (cl-nostr.pool:make-pool (%lv-relays) :timeout 10)))
         (unwind-protect (or (cl-nostr.pool:fetch-events pool filters :timeout 8)
                             ;; nothing, from nobody: not "there is nothing newer", and asked again sooner
                             (let ((out (cl-nostr.pool:pool-unreachable pool)))
                               (when (and out (= (length out) (length (%lv-relays)))) (error "~{~A~^, ~} did not answer" out))))
           (ignore-errors (cl-nostr.pool:close-pool pool))))))

(defun %lv-newest-here ()
  (max *lv-build* (or (getf (getf *lv-state* :good) :build) 0) (or (getf (getf *lv-state* :try) :build) 0)
       (reduce #'max (getf *lv-state* :bad) :initial-value 0)))

(defun %lv-find ()
  "The newest release there is above this image, or NIL and why not."
  (let* ((trust (%lv-trust)) (kept (length (cl-nostr.release:trust-lists trust))) (new nil))
    (dolist (e (%lv-events (cl-nostr.release:release-filters trust *lv-channel*)))
      (when (cl-nostr.release:trust-list trust e) (setq new t)))
    ;; kept before it is believed: a restart must not bring back somebody it struck out
    (when (or new (/= kept (length (getf *lv-state* :lists))))
      (%lv-state-write :lists (mapcar (lambda (x) (cl-nostr.event:event->json (cdr x))) (cl-nostr.release:trust-lists trust))))
    (cl-nostr.release:choose-release
     trust *lv-channel* (%lv-events (nth-value 1 (cl-nostr.release:release-filters trust *lv-channel*)))
     :above *lv-build*)))

(defun %lv-blob (sha servers size)
  "The octets that hash to SHA, from the disk or one of SERVERS."
  (or (let ((v (ignore-errors (%lv-on-desk (lambda () (t4-data-read (%lv-file sha))))))) (and v (string= sha (%lv-sha v)) v))
      (let ((why nil))
        (dolist (s servers (error "~A" (or why "no server has it")))
          (let ((v (handler-case (cl-nostr.blossom::fetch-bytes
                                  (cl-nostr.blossom:blossom-fetch (cl-nostr.blossom:blossom-url s sha) :expect sha))
                     (error (e) (setq why (format nil "~A: ~A" s e)) nil))))
            (cond ((null v))
                  ((and size (/= size (length v))) (setq why (format nil "~A gives ~D bytes for ~D" s (length v) size)))
                  ((string/= sha (%lv-sha v)) (setq why (format nil "~A gives something else" s)))
                  (t (return v))))))))

(defun %lv-room ()
  "Octets free on the data volume, by its own count, or NIL: not known."
  (ignore-errors
   (let* ((v (getf *t4-data* :volume)) (n (%t4fs-fs "%FAT-READ-LE" v (+ (%t4fs-fs "%FAT-FSINFO" v) #x1E8) 4)))
     (and (< n #xFFFFFFFF) (* n (%t4fs-fs "%FAT-CLUSTER-BYTES" v))))))
(defun %lv-make-room (build keep)
  "On the desk's thread: an error unless the data volume can take the peas KEEP.  The build before the good one goes
   first, if that is what it takes."
  (flet ((short ()
           (let ((there (mapcar #'first (ignore-errors (t4-data-list *lv-dir*)))) (room (%lv-room)))
             (and room
                  (let ((need (+ 1000000 (loop for e in keep unless (member (file-namestring (%lv-file (getf e :sha256))) there :test #'string-equal)
                                               sum (getf e :size)))))
                    (and (> need room) (list (ceiling need 1000000) (floor room 1000000))))))))
    (when (and (short) (getf *lv-state* :prior)) (%lv-state-write :prior nil) (%lv-sweep))
    (let ((s (short))) (when s (error "build ~D needs ~D MB, and the data volume has ~D MB free" build (first s) (second s))))))
(defun %lv-set (r) "Release R's set." (%lv-set-read (%lv-blob (getf r :sha256) (getf r :servers) (getf r :size))))
(defun %lv-fetch (r)
  "Release R's peas that matter here, checked and kept; *LV-OFFER*.  R's set."
  (let* ((servers (getf r :servers)) (set (%lv-set r)))
    ;; a system alone: kiln makes such for a machine whose desk takes no peas while it runs
    (when (null (getf set :peas)) (setq *lv-offer* nil) (return-from %lv-fetch set))
    (%lv-fetch-peas r set servers)))
(defun %lv-fetch-peas (r set servers)
  (let* ((run (%lv-differ set (%lv-peas-here))) (keep (%lv-differ set *lv-image*)) (n 0) (parsed nil))
    (%lv-on-desk (lambda () (%lv-make-room (getf r :build) keep)))
    (dolist (e (getf set :peas))
      (when (or (member e run) (member e keep))
        (incf n)
        (%lv-say "build ~D: ~A (~D of ~D)" (getf r :build) (getf e :name) n (length (union run keep)))
        (let* ((sha (getf e :sha256)) (v (%lv-blob sha servers (getf e :size))) (p (pea-from-octets v)))
          (unless (and (equal (pea-name p) (getf e :name)) (equal (pea-id p) (getf e :id)) (equal (pea-source-id p) (getf e :source-id)))
            (error "its ~A is another" (getf e :name)))
          (when (member e keep)
            (%lv-on-desk (lambda ()
                           (unless (t4-data-list *lv-dir*) (ignore-errors (t4-data-mkdir (string-right-trim "/" *lv-dir*))))
                           (unless (eql (length v) (third (find (file-namestring (%lv-file sha)) (t4-data-list *lv-dir*)
                                                                :key #'first :test #'string-equal)))
                             (t4-data-write (%lv-file sha) v)))))
          (when (member e run) (push p parsed)))))
    (setq parsed (nreverse parsed))
    (multiple-value-bind (how why) (%lv-how parsed)
      (setq *lv-offer* (list :build (getf r :build) :sha256 (getf r :sha256) :text (getf r :text) :by (getf r :by)
                             :how how :why why :run parsed
                             :keep (mapcar (lambda (e) (cons (getf e :name) (getf e :sha256))) keep))))
    set))

(defun %lv-rest () (%lv-now (if (member (getf *lv-offer* :how) '(:live :start)) :ready :idle)))
(defun %lv-look ()
  "One look: a release found is fetched, and what can be done with it said; then the system it may bring."
  (%lv-now :looking)
  (multiple-value-bind (r why) (%lv-find)
    (let ((set nil))
      (cond ((or (null r) (<= (getf r :build) (max (%lv-newest-here) (or *lv-looked* 0) (or (getf *lv-offer* :build) 0))))
             (%lv-rest)
             (unless *lv-offer*
               (let* ((new (max (%lv-newest-here) (or *lv-looked* 0))) (left (and (null why) (member new (getf *lv-state* :bad)))))
                 (%lv-say "~:[build ~D is the newest there is~;a release was refused: ~A~]~:[~; and was not kept here~]" why (or why new) left))))
            (t (%lv-now :fetching)
               (setq set (%lv-fetch r))
               (let ((o *lv-offer*))
                 (case (if (getf set :peas) (getf o :how) :system)
                   (:system (%lv-now :idle) (%lv-say "build ~D is a new system" (getf r :build)))
                   (:image (%lv-now :idle) (%lv-say "build ~D needs a new system on the disk: ~A" (getf o :build) (getf o :why)))
                   (t (%lv-now :ready)
                      (%lv-say "build ~D is ready~@[, for the next start: ~A~]" (getf o :build) (and (eq (getf o :how) :start) (getf o :why))))))))
      (when (and r (or set (eq (getf *lvs* :stage) :found) (not (eql (getf r :build) *lv-looked*))))
        (%lvs-look r (or set (%lv-set r)) (and (eql (getf r :build) (getf *lv-offer* :build)) (getf *lv-offer* :how)))
        (setq *lv-looked* (getf r :build))))))

(defun %lv-worker ()
  (let ((next 0))
    (loop
      (modus-int::%sleep-ms 500)
      (let ((now (get-universal-time)))
        (when (and (not (member *lv-doing* '(:applying :trial)))
                   (or *lv-ask* (>= now next)))
          (let* ((off (and (eq (%lv-on-desk #'%lv-mode) :off) (not *lv-ask*))) (wants (and (not off) (%lv-on-desk #'%lv-wants))))
            (setq *lv-ask* nil next (+ now (if off 60 *lv-every*)))      ; the settings are a file: not asked twice a second
            (cond
              (off nil)
              (wants
                (%lv-say "~A" wants))
              (t (handler-case (%lv-look)
                   (error (e) (%lv-rest) (setq next (+ now 600)) (%lv-say "it did not come: ~A" e)))))))))))

;;; ---- taking it, on the desk's thread ---------------------------------------------------------------------------
(defun %lv-try (o) (list :over *lv-build* :build (getf o :build) :sha256 (getf o :sha256) :peas (getf o :keep) :tries 0))

(defun %lv-menu-refresh (named)
  "The desk's menu opens the new functions where it had the old ones of the same name."
  (when (and *kiln-desk* (%wm-desk-p *kiln-desk*))
    (dolist (a (%wm-call "WM-APPS" *kiln-desk*))
      (let* ((name (cdr (assoc (second a) named))) (f (and name (modus-int::live-function-now name)))) (when f (setf (second a) f))))))

(defun %lv-install (peas)
  "PEAS, in this order, over what is here."
  (let ((hooks (copy-list *kiln-desk-setup-hooks*)))
    (dolist (p peas)
      (pea-vouch (pea-id p))            ; the set's hash, which the release signs, vouches for these bytes
      (pea-install-in-memory p :quiet t)
      (pea-preload-clear))
    (set-difference *kiln-desk-setup-hooks* hooks)))

(defun pc-live-apply ()
  "Take what is ready, now.  On the desk's thread."
  (let ((o *lv-offer*))
    (unless (and o (member (getf o :how) '(:live :start))) (error "no update is ready"))
    (%lv-state-write :try (%lv-try o))
    (when (eq (getf o :how) :start)
      (%lv-now :restart)
      (%lv-say "build ~D will be in place at the next start" (getf o :build))
      (return-from pc-live-apply :start))
    (%lv-now :applying)
    (%lv-state-write :try (let ((x (copy-list (%lv-try o)))) (setf (getf x :tries) 1) x))
    (let* ((t0 (get-internal-real-time))
           ;; an update has this file in it too: what is called after it, with what was made before it, is
           ;; this version's
           (finish #'modus-int::live-structs-finish) (refresh #'%lv-menu-refresh)
           (named (modus-int::live-function-names (and (%wm-desk-p *kiln-desk*) (mapcar #'second (%wm-call "WM-APPS" *kiln-desk*)))))
           (before (modus-int::live-structs-begin))
           (new-hooks (%lv-install (getf o :run)))
           (structs (funcall finish before)))
      (funcall refresh named)
      (dolist (f new-hooks)
        (handler-case (funcall f *kiln-desk* (car *kiln-desk-size*) (cdr *kiln-desk-size*))
          (serious-condition (e) (t4-log "updates: setup hook ~A: ~A" f e))))
      (when (and (%wm-desk-p *kiln-desk*) (%wm-sym "WM-REDRAW")) (%wm-call "WM-REDRAW" *kiln-desk*))
      (setq *lv-last* (list :build (getf o :build) :peas (length (getf o :run)) :structs structs
                            :ms (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))
            *lv-offer* nil
            *lv-trial-errors* *kiln-loop-errors* *lv-trial-at* (get-internal-real-time))
      (%lv-now :trial)
      (%lv-say "build ~D is in place (~D libraries, ~,1F s)" (getf *lv-last* :build) (getf *lv-last* :peas) (/ (getf *lv-last* :ms) 1000.0))
      :live)))

(defun %lv-bad (why)
  "The trial failed: never again, and start without it."
  (let ((try (getf *lv-state* :try)))
    (setq *lv-trial-at* nil)
    (cond (*lvs-trial* (%lvs-failed why))
          (t (%lv-say "build ~D does not work here (~A): starting without it" (getf try :build) why)
             (%lv-state-write :try nil :bad (adjoin (getf try :build) (getf *lv-state* :bad)))))
    ;; PC-RESTART may be of what does not work: the reset port alone then
    (ignore-errors (pc-restart))
    (modus-int::io-out-byte #xCF9 2) (modus-int::io-out-byte #xCF9 6)))

(defun %lv-back-to ()
  "The build there would be without the one in place, or NIL: it is the image's own."
  (if (getf *lv-state* :good)
      (and (null (getf *lv-state* :try)) (or (getf (getf *lv-state* :prior) :build) *lv-build*))
      (%lvs-back-to)))
(defun pc-live-back ()
  "The build in place out, for good, and the one before it in: by a restart."
  (let ((good (getf *lv-state* :good)))
    (when (and (null good) (%lvs-back-to)) (return-from pc-live-back (%lvs-back)))
    (when (%lv-back-to)
      (%lv-say "back to build ~D: restarting" (%lv-back-to))
      (%lv-state-write :good (getf *lv-state* :prior) :prior nil :bad (adjoin (getf good :build) (getf *lv-state* :bad)))
      (pc-restart))))

(defun %lv-trial-tick ()
  (when *lv-trial-at*
    (let ((errors (- *kiln-loop-errors* *lv-trial-errors*))
          (s (floor (- (get-internal-real-time) *lv-trial-at*) internal-time-units-per-second)))
      (cond ((> errors 20) (%lv-bad (format nil "~D errors in ~D s" errors s)))
            ((>= s *lv-trial*)
             (setq *lv-trial-at* nil)
             (let ((try (getf *lv-state* :try)))
               (cond (*lvs-trial* (%lvs-passed))
                     (t (when try (%lv-state-write :good try :prior (getf *lv-state* :good) :try nil) (%lv-sweep))
                        (%lv-say "build ~D is in place" (getf try :build))
                        (setq *lv-ask* t)))     ; it may have a system too
               (%lv-now :idle)))))))

(defvar *lv-quiet-at* 0 "When the desk was last seen busy (internal real time).")
(defun %lv-quiet-p ()
  "Nobody's hand on the desk for ten seconds: no button held, no pointer or key."
  (let ((now (get-internal-real-time)) (at (and (boundp '*kiln-input-at*) (symbol-value '*kiln-input-at*))))
    (> (- now (or at 0)) (* 10 internal-time-units-per-second))))

(defparameter *lv-alone* 300 "Seconds without a hand or a sound before the desk restarts by itself.")
(defvar *lv-heard-at* 0 "When something last sounded, by the look at it each second (internal real time).")
(defun %lv-sounding-p ()
  "Does the desk's mixer play anything now?  (A player that stands, or a silence, is not a sound.)"
  (let ((m (and (find-package "GLASS.DESK") (find-symbol "*MEDIA-MIXER*" "GLASS.DESK"))))
    (and m (boundp m) (symbol-value m) (> (glass:mix-level (glass:mixer-default-mix (symbol-value m))) 0.001d0))))
(defun %lv-unsaved-p ()
  "Does Lem have a file changed and not written?  (Its text is not kept with its window.)"
  (let ((f (and (find-package "LEM-CORE") (find-symbol "ANY-MODIFIED-BUFFER-P" "LEM-CORE"))))
    (and f (fboundp f) (handler-case (funcall f) (error () nil)))))
(defun %lv-there (s) (and (boundp s) (symbol-value s)))
(defun %lv-held-p ()
  "What keeps the desk from restarting by itself now, in words for the window, or NIL: nothing is open that a
   restart would end, and nobody has touched it or listened to it for *LV-ALONE*."
  (let ((now (get-internal-real-time)) (alone (* *lv-alone* internal-time-units-per-second)))
    (cond ((%lvs-programs-p) "when no Linux or Windows program is open")
          ((%lv-unsaved-p) "when the editor's files are saved")
          ((or (%lv-there '*film*) (%lv-there '*film-wanted*)) "when the recording is done")
          ((or (< (- now *lv-heard-at*) alone) (< (- now *kiln-input-at*) alone)) "once it has been left alone for a while"))))
(defun %lv-by-itself () (format nil "The desk restarts by itself ~A" (or (%lv-held-p) "now")))
(defun %lv-restart-tick ()
  "With updates = auto, what waits for a start gets one: a new system that is on the disk, or libraries that
   can only be put in at a start.  Each second."
  (when (zerop (mod *lv-beat* 60))
    (when (%lv-sounding-p) (setq *lv-heard-at* (get-internal-real-time)))
    (when (and (eq (%lv-mode) :auto)
               (or (and (eq *lv-doing* :restart) (not (eq (getf *lvs* :stage) :fetching)))
                   (and (eq *lv-doing* :idle) (eq (getf *lvs* :stage) :ready)))
               (not (%lv-held-p)))
      (%lv-say "restarting into build ~D" (if (eq *lv-doing* :restart) (getf (getf *lv-state* :try) :build) (getf *lvs* :build)))
      (when (and (fboundp 'pc-session-p) (pc-session-p)) (ignore-errors (pc-session-save)))
      (pc-restart))))

(defun pc-live-tick ()
  "An idle hook of the desk's."
  (incf *lv-beat*)
  (%lvs-settle)
  (%lv-trial-tick)
  (when (and (null *lv-thread*) *lv-channel* (integerp (first *t4-ip*)) (>= (t4-entropy-ready) 100))
    (setq *lv-thread* (sb-thread:make-thread (lambda () (handler-case (%lv-worker) (error (e) (t4-log "updates: the thread ended: ~A" e))))
                                             :name "updates")))
  (when (and (eq *lv-doing* :ready) *lv-offer* (zerop (mod *lv-beat* 60)) (%lv-quiet-p) (eq (%lv-mode) :auto))
    (handler-case (pc-live-apply)
      (serious-condition (e) (%lv-bad e))))
  (%lv-restart-tick))

;;; ---- at the start -------------------------------------------------------------------------------------------------
(defun %lv-kept-peas (u)
  "Update U's peas from the disk, each what its hash says, or an error."
  (mapcar (lambda (x)
            (let ((v (t4-data-read (%lv-file (cdr x)))))
              (unless (and v (string= (cdr x) (%lv-sha v))) (error "its ~A is not whole on the disk" (car x)))
              (pea-from-octets v)))
          (getf u :peas)))

(defun pc-live-boot ()
  "Install what is kept over this image: the trial, if it has a try left, else the good one."
  (setq *lv-image* (%lv-peas-here))
  (when (t4-data-kept-p)
    (setq *lv-state* (%lv-state-read))
    (when (%lvs-boot) (return-from pc-live-boot :system))
    (let ((good (getf *lv-state* :good)) (try (getf *lv-state* :try)))
      (when *lv-state*
        ;; what was kept over another image is not for this one; one as new as what is kept has it in it
        (flet ((other (u) (and (getf u :over) (/= (getf u :over) *lv-build*))))
          (when (other good) (setq good nil) (%lv-state-write :good nil :prior nil))
          (when (other try) (setq try nil) (%lv-state-write :try nil)))
        (when (and good (<= (getf good :build) *lv-build*)) (setq good nil) (%lv-state-write :good nil :prior nil))
        (when (and try (<= (getf try :build) *lv-build*)) (setq try nil) (%lv-state-write :try nil))
        (when (and try (>= (getf try :tries) 2))
          (%lv-say "build ~D did not pass its trial: left out" (getf try :build))
          (%lv-state-write :try nil :bad (adjoin (getf try :build) (getf *lv-state* :bad)))
          (setq try nil))
        (flet ((install (u)
                 (handler-case
                     (let ((t0 (get-internal-real-time)) (peas (%lv-kept-peas u)))
                       (%lv-install peas)
                       (%lv-say "build ~D is in place: ~D libraries, ~D ms" (getf u :build) (length peas)
                                (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))
                       t)
                   (serious-condition (e) (%lv-say "build ~D: ~A" (getf u :build) e) nil))))
          (when try
            (%lv-state-write :try (let ((x (copy-list try))) (setf (getf x :tries) (+ 1 (getf try :tries))) x))
            (if (install (getf *lv-state* :try))
                (progn (setq *lv-doing* :trial *lv-trial-at* (get-internal-real-time)) (return-from pc-live-boot :try))
                ;; some of it may be in: only a start is without it
                (%lv-bad "it did not install")))
          (when good (install good) :good))))))

;;; ---- the window ------------------------------------------------------------------------------------------------------
(defun %lv-key-name (hex) (let ((n (cl-nostr.bech32:npub-encode hex))) (format nil "~A...~A" (subseq n 0 12) (subseq n (- (length n) 6)))))

(defun %lv-rows ()
  "The window's rows: (Y KIND . DATA)."
  (let* ((mode (%lv-mode)) (wants (%lv-wants)) (o *lv-offer*) (y 14) (out nil)
         (build (max *lv-build* (or (getf (getf *lv-state* :good) :build) 0) (if (eq *lv-doing* :trial) (or (getf (getf *lv-state* :try) :build) 0) 0))))
    (flet ((row (h kind &rest data) (push (list* y kind data) out) (incf y h)))
      (row 24 :head (format nil "Build ~D~@[ of ~A~]" build *lv-channel*))
      (row 30 :text (if (and wants (eq *lv-doing* :idle)) (concatenate 'string (string-upcase (subseq wants 0 1)) (subseq wants 1))
                        (if (plusp (length *lv-note*)) (concatenate 'string (string-upcase (subseq *lv-note* 0 1)) (subseq *lv-note* 1)) "Not looked yet")))
      (case *lv-doing*
        (:ready (row 34 :buttons (list (if (eq (getf o :how) :live) "Update now" "Use at next start") :apply)))
        (:restart (when (eq mode :auto) (row 22 :dim (%lv-by-itself)))
                  (row 34 :buttons (list "Restart now" :restart)))
        (:idle (let ((back (%lv-back-to)))
                 (when (or back (not wants))
                   (apply #'row 34 :buttons (append (unless wants (list (list "Look now" :look)))
                                                    (when back (list (list (if (eql back build) "Go back to the system before" (format nil "Go back to build ~D" back)) :back))))))))
        (t (row 34 :gap)))                       ; as high as the buttons: nothing moves under the hand
      (when (and o (plusp (length (getf o :text)))) (row 22 :dim (getf o :text)))
      (dolist (r (%lvs-rows build)) (apply #'row r))
      (row 26 :head "New releases")
      (row 34 :choice mode (list "Ignore" :off) (list "Fetch, then ask" :ask) (list "Use by themselves" :auto))
      (row 26 :head "Trusted")
      (let ((trust (ignore-errors (%lv-trust))))
        (dolist (k (and trust (cl-nostr.release:trust-keys trust)))
          (let ((w (cl-nostr.release:trust-why trust k)))
            (row 18 :text (format nil "~A  ~A" (%lv-key-name k) (cond ((eq w :owner) "owner") ((eq w :root) "made this system") (t "on an owner's list"))))))
        (unless (and trust (cl-nostr.release:trust-keys trust)) (row 18 :dim "Nobody"))
        (row 8 :gap))
      (when *lv-root* (row 30 :choice (if (eq (%lv-setting :update-root) :yes) :yes :no)
                           (list "The key that made this system" :yes) (list "Not that key" :no)))
      (when (fboundp 'pc-session-p)
        (row 26 :head "After a restart")
        (row 34 :choice (if (pc-session-p) :windows :fresh) (list "Open the same windows" :windows) (list "Start afresh" :fresh))))
    (nreverse out)))

(defun %lv-do (what)
  (case what
    (:look (setq *lv-ask* t))
    (:apply (setq *lv-ask* nil)
     (handler-case (pc-live-apply) (serious-condition (e) (%lv-bad e))))
    (:system (setq *lvs-wanted* (getf *lvs* :build) *lv-ask* t))
    (:again (%lvs-again))
    (:restart (pc-restart))
    (:back (pc-live-back))
    ((:off :ask :auto) (unless (t4-setting-keep :updates what) (%lv-say "the setting could not be kept")) (unless (eq what :off) (setq *lv-ask* t)))
    ((:windows :fresh) (unless (t4-setting-keep :session (if (eq what :windows) :on :off)) (%lv-say "the setting could not be kept")))
    ((:yes :no) (unless (t4-setting-keep :update-root what) (%lv-say "the setting could not be kept"))))
  (incf *lv-version*))

(defun pc-updates-app (fb)
  (let ((shown -1) (look nil) (hot nil) (down nil) (dirty t))
    (flet ((draw ()
             (glass:fb-fill fb (glass:look :paper))
             (setq hot nil)
             (dolist (r (%lv-rows))
               (destructuring-bind (y kind . data) r
                 (flet ((button (x label what on)
                          (let ((w (+ 24 (ceiling (glass:text-width label :size 12)))))
                            (glass:fb-button fb x y w 24 label :on on)
                            (push (list x y w 24 what) hot)
                            (+ x w 8))))
                   (ecase kind
                     (:head (glass:fb-text fb 16 y (first data) :size 15 :color (glass:look :ink)))
                     (:text (glass:fb-text fb 16 y (first data) :size 13 :color (glass:look :soft)))
                     (:dim (glass:fb-text fb 16 y (first data) :size 12 :color (glass:look :dim)))
                     (:gap)
                     (:buttons (let ((x 16)) (dolist (b data) (setq x (button x (first b) (second b) nil)))))
                     (:choice (let ((x 16)) (dolist (b (rest data)) (setq x (button x (first b) (second b) (eq (second b) (first data)))))))))))))
      (values (lambda (d ks) (declare (ignore d ks)) nil)
              (lambda (mask x y)
                (let ((click (and (logbitp 0 mask) (not down))))
                  (setq down (logbitp 0 mask))
                  (when click
                    (let ((b (find-if (lambda (b) (and (<= (first b) x (+ (first b) (third b))) (<= (second b) y (+ (second b) (fourth b))))) hot)))
                      (when b (%lv-do (fifth b)) (setq dirty t))))))
              (lambda ()
                (when (or dirty (/= shown *lv-version*) (not (eq look glass:*look*)))
                  (setq shown *lv-version* look glass:*look* dirty nil)
                  (draw)
                  t))
              nil nil
              (lambda (w h) (glass:fb-resize fb w h (glass:look :paper)) (setq dirty t))
              nil))))

(defun %lv-on-desk-setup (desk dw dh)
  (when *lv-channel*
    (%kiln-desk-register-app desk "Updates" #'pc-updates-app :width (min dw 520) :height (min (- dh 60) 500))))
(pushnew '%lv-on-desk-setup *kiln-desk-setup-hooks*)
(pushnew 'pc-live-tick *t4-idle-hooks*)
