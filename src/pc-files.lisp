;;;; pc-files.lisp -- the boot card's own files: CONFIG.TXT and PEAS/.
;;;;
;;;; The card (or stick, or disk) is one FAT32 partition anybody's computer opens.  Beside the
;;;; kernel and the desk's core it can hold
;;;;
;;;;   PEAS/*.PEA    libraries and apps (modus lib/pea.lisp), installed at the desk's start, in the
;;;;                 order their dependencies ask for.  Copy one there and it is in the desk.
;;;;   CONFIG.TXT    settings, "name = value" a line.  A # at the start of a line or after a space
;;;;                 begins a comment; inside a word (a password) it is a # like any other.
;;;;
;;;; The first stage (modus boot/efi-first/first.c) reads them through the firmware before the
;;;; kernel starts, so this works where the desk has no driver for the disk it booted from; the
;;;; desk finds them in memory by the table at #x1D288.
;;;;
;;;; Where the desk does drive its boot disk (the T420's), it also writes there: LOG.TXT, what this
;;;; start logged, and SEED.BIN, the next start's randomness (t420-entropy.lisp).  IT NEVER CHANGES
;;;; THE FILESYSTEM: kiln makes those files at their full size, PC-CARD-FIND looks up where they lie,
;;;; and PC-CARD-WRITE writes inside them or not at all.  A disk without them is somebody else's.
;;;; (COMMAND.BIN is the rig's command channel, t420.lisp %T4-CMD-POLL; WIFI.BIN the 6205's firmware.)
;;;;
;;;; A PEA ON THE CARD IS TRUSTED as the kernel and the core beside it are: whoever can put one
;;;; there could replace those.  Its compiled layer is used unsigned.  One that does not install is
;;;; left out, said in the log and in the Startup window, and the desk comes up without it.

(defvar *pcf-files* nil "((PATH ADDRESS BYTES) ...): what the first stage read.")
(defvar *pcf-config* nil "((NAME . VALUE) ...), strings, from CONFIG.TXT.")
(defvar *pcf-peas* nil "The names of the peas installed from the card.")
(defvar *pcf-report* nil "((KIND WHAT NOTE) ...) for the Startup window; KIND :OK, :SKIP or :FAIL.")

(defun %pcf-say (kind what note)
  (setq *pcf-report* (append *pcf-report* (list (list kind what note))))
  (t4-log "card: ~A: ~A" what note))

(defun %pcf-table ()
  "The first stage's table, or NIL (another loader, or no files)."
  (when (and (= (mem-ref #x1D280 :u32) #x454C4946) (zerop (mem-ref #x1D28C :u32)))
    (let ((at (mem-ref #x1D288 :u32)) (out nil))
      (when (and (> at #x100000) (= (mem-ref at :u32) #x55444F4D) (= (mem-ref (+ at 4) :u32) #x4C494653))
        (dotimes (i (min 63 (mem-ref (+ at 8) :u32)) (nreverse out))
          (let ((e (+ at (* 128 (+ i 1)))))
            (push (list (with-output-to-string (s)
                          (dotimes (k 111) (let ((c (mem-ref (+ e 16 k) :u8)))
                                             (if (zerop c) (return) (write-char (code-char c) s)))))
                        (mem-ref e :u32) (mem-ref (+ e 8) :u32))
                  out)))))))

(defun %pcf-octets (file)
  (let* ((n (third file)) (a (second file)) (v (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n v) (setf (aref v i) (mem-ref (+ a i) :u8)))))

(defun %pcf-trim (s) (string-trim '(#\Space #\Tab #\Return) s))

(defun %pcf-comment (s)
  (loop for i = (position #\# s) then (position #\# s :start (+ i 1))
        while i
        do (when (or (zerop i) (find (char s (- i 1)) '(#\Space #\Tab))) (return i))))

(defun %pcf-parse (text)
  "CONFIG.TXT's settings, the names in lower case.  A line that is not one is reported."
  (let ((out nil) (line 0) (start 0) (n (length text)))
    (loop
      (when (> start n) (return (nreverse out)))
      (let* ((end (or (position #\Newline text :start start) n)) (raw (subseq text start end))
             (s (%pcf-trim (subseq raw 0 (or (%pcf-comment raw) (length raw)))))
             (eq (position #\= s)))
        (incf line)
        (cond ((zerop (length s)))
              ((null eq) (%pcf-say :fail "CONFIG.TXT" (format nil "line ~D is not \"name = value\"" line)))
              (t (push (cons (string-downcase (%pcf-trim (subseq s 0 eq))) (%pcf-trim (subseq s (+ eq 1)))) out)))
        (setq start (+ end 1))))))

(defun pc-config (name) "CONFIG.TXT's value of NAME, a string, or NIL."
  (cdr (assoc name *pcf-config* :test #'string=)))

(defun %pcf-number (s)
  "S as an integer or a decimal fraction in quarters (time zones: 5.5, -3.5, 5.75), or NIL."
  (let* ((neg (and (plusp (length s)) (char= (char s 0) #\-)))
         (b (if (and (plusp (length s)) (find (char s 0) "+-")) 1 0))
         (dot (or (position #\. s) (length s)))
         (w (ignore-errors (parse-integer s :start b :end dot)))
         (f (if (>= (+ dot 1) (length s)) 0
                (cdr (assoc (subseq s (+ dot 1)) '(("0" . 0) ("25" . 1/4) ("5" . 1/2) ("50" . 1/2) ("75" . 3/4)) :test #'string=)))))
    (when (and w f (<= 0 w)) (if neg (- (+ w f)) (+ w f)))))

(defun %pcf-apply (name v)
  "Act on one setting.  What was done, or NIL when the value is no good, or :UNKNOWN."
  (cond ((string= name "time-zone")             ; hours from UTC, east positive; CL counts west
         (let ((z (%pcf-number v)))
           (when (and z (<= -12 z 14)) (setq *kiln-time-zone* (- z)) (format nil "UTC~:[~;+~]~A" (>= z 0) v))))
        ((string= name "time-server")
         (cond ((member v '("" "none") :test #'string-equal) (setq *t4-ntp-server* nil) "none: the machine's clock")
               ((every (lambda (c) (or (alphanumericp c) (find c ".-"))) v) (setq *t4-ntp-server* v) v)))
        ((string= name "windows")               ; applied by %PCF-ON-DESK
         "the first windows")
        ((string= name "yuv")                   ; t420-desk.lisp *T4-YUV*
         (cond ((string-equal v "yes") (setq *t4-yuv* t) "the desk in Y'CbCr")
               ((string-equal v "no") (setq *t4-yuv* nil) "the desk in X8R8G8B8")))
        ((string= name "scale")                 ; t420-x64.lisp %T4-SCREEN-SCALE
         (cond ((string-equal v "auto") (setq *t4-scale-asked* nil) "by the panel")
               ((member v '("1" "2" "3") :test #'string=)
                (setq *t4-scale-asked* (parse-integer v)) "screen pixels to a point of the desk")))
        ((string= name "nvidia")                ; pc-kepler-desk.lisp
         (cond ((string-equal v "yes") (setf (symbol-value '*t4-nvidia*) t) "an NVIDIA card's own driver")
               ((string-equal v "no") (setf (symbol-value '*t4-nvidia*) nil) "the screen as the firmware left it")
               ;; a card from Turing on, which NVIDIA's own firmware runs (pc-nv-run.lisp), as far as
               ((string-equal v "rom") "find the card, read and send its ROM")
               ((string-equal v "boot") "boot GSP-RM")
               ((string-equal v "ce") "boot GSP-RM and test the copy engine")
               ((string-equal v "bringup") "boot GSP-RM, test the copy engine and its 2D")
               ((string-equal v "disp") "boot GSP-RM, test 2D and the display's modes")
               ((string-equal v "desk") "boot GSP-RM, test 2D, show the desk on the card's screen")))
        ((string= name "nvidia-mode")          ; pc-nv-run.lisp: a mode to set, else the firmware's
         (and (position #\x v :test #'char-equal) (format nil "the card's screen in ~A" v)))
        ((string= name "nvidia-down")          ; pc-nv-run.lisp: NV-DOWN that long after bring-up
         (and (ignore-errors (parse-integer v)) (format nil "the card shut down ~A s after bring-up" v)))
        ((string= name "monitor")               ; t420-dvi.lisp
         (cond ((string-equal v "yes") (setf (symbol-value '*t4-dvi*) t) "a second screen shows the desk too")
               ((string-equal v "no") (setf (symbol-value '*t4-dvi*) nil) "a second screen is left alone")))
        ((string= name "look")                  ; pc-look.lisp
         (cond ((string-equal v "dark") "light on dark") ((string-equal v "light") "black on white, as OpenWindows")))
        ((string= name "peas")
         (cond ((string-equal v "yes") "installed") ((string-equal v "no") "left alone")))
        ((string= name "volumes") "partitions of the boot disk to mount")      ; pc-volumes.lisp
        ((string= name "screenshots")          ; pc-screenshot.lisp
         (and (plusp (length v)) (char= #\/ (char v 0)) (format nil "pictures of the screen go to ~A" v)))
        ((string= name "ssh")                   ; pc-update.lisp reads these two
         (cond ((string-equal v "yes") "a server, for the keys named here") ((string-equal v "no") "off")))
        ((string= name "ssh-key") (if (search "ssh-ed25519 " v) "a key that may come in" nil))
        ((string= name "session")               ; pc-session.lisp
         (cond ((string-equal v "on") "the open windows come back after a restart") ((string-equal v "off") "every start is afresh")))
        ;; pc-live.lisp reads these: what to do with new releases, whose, where, how many must agree, and the image's own key
        ((string= name "updates")
         (cond ((string-equal v "off") "no new releases are looked for") ((string-equal v "ask") "new releases are fetched, and you say when")
               ((string-equal v "auto") "new releases are used by themselves")))
        ((string= name "update-owners")
         (let ((w (%t4r-words v))) (and w (fboundp '%lv-hex) (every '%lv-hex w) (format nil "~D key~:P whose releases are trusted" (length w)))))
        ((string= name "update-relays")
         (let ((w (%t4r-words v))) (and w (every (lambda (u) (or (eql 0 (search "wss://" u)) (eql 0 (search "ws://" u)))) w) "where releases are looked for")))
        ((string= name "update-signers")
         (let ((n (ignore-errors (parse-integer v)))) (and n (plusp n) (format nil "~D keys must have released the same" n))))
        ((string= name "update-root")
         (cond ((string-equal v "yes") "the key that made this system is trusted for updates") ((string-equal v "no") "that key is not trusted for updates")))
        ((rassoc name *t4r-names* :test #'string=)      ; t420-remote.lisp reads them
         (let ((k (car (rassoc name *t4r-names* :test #'string=))))
           (when (%t4r-parse k v) (if (eq k :remote) (if (string-equal v "yes") "on" "off") "for remote access"))))
        (t :unknown)))

(defun pc-config-take (text)
  "TEXT is CONFIG.TXT's: its settings become PC-CONFIG's, and each is acted on."
  (setq *pcf-config* (%pcf-parse text))
  (dolist (c *pcf-config*)
    (let ((r (handler-case (%pcf-apply (car c) (cdr c)) (error () nil))))
      (cond ((null r) (%pcf-say :fail (car c)
                                ;; never a TURN server's password in the log or on the screen
                                (if (string= (car c) "remote-turn")
                                    "needs turn:host:port, a user and a password, with spaces between"
                                    (format nil "cannot use ~S" (cdr c)))))
            ((eq r :unknown) (%pcf-say :skip (car c) "not a setting this desk knows"))
            (t (%pcf-say :ok (car c) r))))))

(defun pc-files-config ()
  "Read the table and CONFIG.TXT, and act on it: early in the desk's start, before the clock."
  (setq *pcf-report* nil *pcf-peas* nil *pcf-config* nil *pcf-files* (%pcf-table))
  (let ((f (find "CONFIG.TXT" *pcf-files* :key #'first :test #'string-equal)))
    (when f (pc-config-take (map 'string #'code-char (%pcf-octets f))))))

(defun %pcf-install (pea file)
  (let ((t0 (get-internal-real-time)) (r nil))
    (pea-vouch (pea-id pea))
    (setq r (pea-install-in-memory pea))
    (pea-preload-clear)
    (pushnew (pea-name pea) *pcf-peas* :test #'equal)
    (%pcf-say :ok file (format nil "~A installed in ~D ms, ~:[from source~;~:*~D compiled file~:P~]" (pea-name pea)
                               (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second)
                               (let ((k (getf r :layer-files))) (and k (plusp k) k))))))

(defun pc-files-peas ()
  "Install PEAS/*.PEA: each once what it depends on is here, so their names need no order."
  (if (and (pc-config "peas") (string-equal (pc-config "peas") "no"))
      (dolist (f *pcf-files*) (when (search "PEAS/" (string-upcase (first f))) (%pcf-say :skip (first f) "CONFIG.TXT: peas = no")))
      (pc-install-peas (loop for f in *pcf-files*
                             when (eql 0 (search "PEAS/" (string-upcase (first f))))
                               collect (let ((f f)) (cons (first f) (lambda () (%pcf-octets f))))))))

(defun pc-install-peas (files)
  "Install the peas FILES, each (NAME . THUNK giving its octets), each once what it depends on is
   here; what became of each goes in the Startup report."
  (let ((todo nil) (hooks (copy-list *kiln-desk-setup-hooks*)) (calls (or modus-int::*jit-bridge-count* 0)))
    (dolist (f files)
      (handler-case
          (let ((p (pea-from-octets (funcall (cdr f)))))
            (if (equal (getf (pea-installed (pea-name p)) :source-id) (pea-source-id p))
                (%pcf-say :skip (first f) (format nil "~A is in the desk already" (pea-name p)))
                (push (cons p (first f)) todo)))
        (serious-condition (c) (%pcf-say :fail (first f) (format nil "not taken: ~A" c)))))
    (setq todo (nreverse todo))
    (loop
      (let ((x (find-if (lambda (x) (every #'pea-installed (pea-depends-on (car x)))) todo)))
        (unless x (return))
        (setq todo (remove x todo))
        (handler-case (%pcf-install (car x) (cdr x))
          (serious-condition (c) (%pcf-say :fail (cdr x) (format nil "~A" c))))))
    (dolist (x todo)
      (%pcf-say :fail (cdr x) (format nil "needs ~{~A~^, ~}" (remove-if #'pea-installed (pea-depends-on (car x))))))
    ;; the calls in what came, to what came after them, go straight from now on (modus mvm-eval SETTLING)
    (when (fboundp 'modus-int::%jit-settle-bridges) (funcall 'modus-int::%jit-settle-bridges calls))
    ;; an app installed after the desk is up (Lem's Editor) registers itself through a setup hook,
    ;; which the desk ran at its start: run the new ones now
    (when (and *kiln-desk* *kiln-desk-size*)
      (dolist (f *kiln-desk-setup-hooks*)
        (unless (member f hooks)
          (handler-case (funcall f *kiln-desk* (car *kiln-desk-size*) (cdr *kiln-desk-size*))
            (serious-condition (e) (%pcf-say :fail (format nil "~A" f) (format nil "~A" e)))))))))

;;; THE SHELF: peas on the network -- each Blossom server of the settings (t420-shares.lisp),
;;; mounted at /Volumes/NAME, offers its *.pea.  A pea's name, what it needs and whether it has a
;;; layer this desk can use are read once per file: a Blossom file is named by its hash, so what was
;;; read stays true.
(defvar *pcf-shelf-seen* (make-hash-table :test 'equal)
  "file name -> (NAME SOURCE-ID DEPENDS-ON LAYER): LAYER, whether it has a layer this desk can use.")
(defvar *pcf-shelf* nil "The last PEA-AVAILABLE, for the Startup window.")

(defun %pcf-read-file (path)
  (with-open-file (s path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))

(defun pea-available ()
  "The peas the Blossom servers in the settings offer, each a plist: :NAME, :STATE (:INSTALLED,
   :AVAILABLE, or :NEWER when the desk has another build of it), :NEEDS (names not in the desk),
   :LAYER (it has a layer this desk can use, so it installs without compiling), :SERVER and :FILE.
   Mounts each server first; one that cannot be reached is left out."
  (let ((out nil))
    (dolist (server (remove-if-not (lambda (s) (getf s :url)) (t4-share-servers)))
      (let ((at (ignore-errors (t4-share-mount server))))
        (when at
          (dolist (p (ignore-errors (directory (concatenate 'string at "/*.pea"))))
            (let* ((file (namestring p)) (key (file-namestring p))
                   (info (or (gethash key *pcf-shelf-seen*)
                             (let ((pea (ignore-errors (pea-from-octets (%pcf-read-file p)))))
                               (when pea
                                 (setf (gethash key *pcf-shelf-seen*)
                                       (list (pea-name pea) (pea-source-id pea) (pea-depends-on pea)
                                             (and (ignore-errors (pea-usable-layers pea)) t))))))))
              (when info
                (destructuring-bind (name id deps &optional layer) info
                  (let ((have (pea-installed name)))
                    (push (list :name name
                                :state (cond ((null have) :available)
                                             ((equal (getf have :source-id) id) :installed)
                                             (t :newer))
                                :needs (remove-if #'pea-installed deps)
                                :layer layer
                                :server (getf server :name) :file file
                                :at (or (ignore-errors (file-write-date p)) 0))
                          out)))))))))
    ;; one build of each name: one with a layer this desk can use before one without (a server
    ;; keeps every build it was given, and a build for other machines would compile here), then
    ;; the newest upload
    (let ((best (make-hash-table :test 'equal)))
      (dolist (e out)
        (let ((b (gethash (getf e :name) best)))
          (when (or (null b)
                    (and (getf e :layer) (not (getf b :layer)))
                    (and (eq (getf e :layer) (getf b :layer)) (> (getf e :at) (getf b :at))))
            (setf (gethash (getf e :name) best) e))))
      (setq out nil)
      (maphash (lambda (k e) (declare (ignore k)) (push e out)) best))
    (setq *pcf-shelf* (sort out #'string< :key (lambda (x) (getf x :name))))))

(defun %pcf-network-octets (file)
  "The pea FILE of a server's, or an error: once the desk's settings name whose software it takes (:update-owners,
   pc-live.lisp), a pea from the network must be signed by one of them.  Before that, the servers the settings name are believed."
  (let ((v (%pcf-read-file file)))
    (if (or (not (fboundp 'pc-live-signed-p)) (funcall 'pc-live-signed-p (pea-from-octets v)))
        v
        (error "not signed by anybody this system takes software from"))))

(defun pea-get (name)
  "Install pea NAME from the network, and the peas it needs that the network has.  What became of
   each, as the Startup window reports it."
  (let* ((shelf (or *pcf-shelf* (pea-available))) (want nil))
    (labels ((add (n)
               (let ((e (find n shelf :key (lambda (x) (getf x :name)) :test #'string-equal)))
                 (cond ((pea-installed n))
                       ((null e) (error "no pea ~A on the network" n))
                       ((member e want))
                       (t (push e want) (mapc #'add (getf e :needs)))))))
      (add name))
    (let ((before *pcf-report*))
      (pc-install-peas (mapcar (lambda (e) (let ((f (getf e :file))) (cons (format nil "~A: ~A" (getf e :server) (getf e :name))
                                                                  (lambda () (%pcf-network-octets f)))))
                               (reverse want)))
      (pea-available)
      (ldiff *pcf-report* before))))

;;; STARTUP: what was on the card and what became of it, and every pea this desk is made of, on the
;;; desk where its owner looks.
(defun %pcf-rows (columns)
  "What the window says, top to bottom: (HEIGHT KIND . DATA)."
  (let ((out (list (list 28 :head (if (some (lambda (r) (search ": " (second r))) *pcf-report*)   ; "SERVER: name", from the network
                                      "On the card and the network"
                                      "On the card"))))
        (peas nil))
    (unless *pcf-report* (push (list 24 :note "No CONFIG.TXT and nothing in PEAS") out))
    (dolist (r *pcf-report*) (push (list* 38 :report r) out))
    (when *pea-installed*
      (maphash (lambda (name i) (push (list name (getf i :source-id) (and (member name *pcf-peas* :test #'equal) t)) peas))
               *pea-installed*))
    (setq peas (sort peas #'string< :key #'first))
    (push (list 34 :head (format nil "Peas loaded: ~D" (length peas))) out)
    (push (list 22 :note (format nil "each with the start of its source's hash~:[~;; green: not built into the image~]" (find-if #'third peas))) out)
    (loop while peas
          do (push (list* 17 :peas (loop repeat columns while peas collect (pop peas))) out))
    (when (some (lambda (s) (getf s :url)) (ignore-errors (t4-share-servers)))
      (push (list 34 :head "On the network") out)
      (push (list 26 :button (if *pcf-shelf* "Look again" "Look for peas") :look) out)
      (dolist (e *pcf-shelf*) (push (list 20 :avail e) out)))
    (nreverse out)))

(defun %pcf-app (fb)
  (let ((shown nil) (count -1) (rows nil) (top 0) (dirty t) (column 168) (pressed nil))
    (labels ((row-at (y0)                  ; the row drawn at Y0, as the draw loop lays them out
               (let ((y 12))
                 (dolist (r (nthcdr top rows))
                   (when (< y0 (+ y (first r))) (return (and (>= y0 y) r)))
                   (incf y (first r)))))
             (last-top ()               ; the first row to show when the last one is at the bottom
               (let ((room (- (glass:fb-height fb) 18)) (n (length rows)))
                 (dolist (r (reverse rows) n)
                   (when (minusp (decf room (first r))) (return n))
                   (decf n))))
             (scroll-by (d)
               (let ((new (max 0 (min (last-top) (+ top d)))))
                 (unless (= new top) (setq top new dirty t))))
             (text (x y s size color) (glass:fb-text fb x y s :size size :color color))
             (draw (r y)
               (destructuring-bind (height kind . data) r
                 (ecase kind
                   (:head (text 14 (+ y (- height 28) 2) (first data) 16 (glass:look :ink)))
                   (:note (text 14 y (first data) 12 (glass:look :dim)))
                   (:report
                    (text 14 y (second data) 13 (ecase (first data) (:ok (glass:look :good)) (:skip (glass:look :dim)) (:fail (glass:look :bad))))
                    (let ((s (substitute #\Space #\Newline (third data))))
                      (text 14 (+ y 16) (subseq s 0 (min 90 (length s))) 12 (glass:look :soft))))
                   (:button
                    (glass:fb-button fb 14 (+ y 1) 140 22 (first data)))
                   (:avail
                    (let* ((e (first data)) (st (getf e :state)))
                      (text 14 y (getf e :name) 13 (if (eq st :installed) (glass:look :dim) (glass:look :ink)))
                      (text 200 (+ y 1)
                            (case st
                              (:installed "installed")
                              (:newer "another build is in the desk")
                              (t (format nil "click to install~@[, with ~{~A~^, ~}~]" (getf e :needs))))
                            12 (if (eq st :available) (glass:look :good) (glass:look :dim)))))
                   (:peas
                    (let ((x 14))
                      (dolist (p data)
                        (destructuring-bind (name id card) p
                          (let ((e (text x y name 12 (if card (glass:look :good) (glass:look :ink)))))
                            (when id (text (+ (max (round e) (+ x 4)) 6) (+ y 1) (subseq id 0 (min 6 (length id))) 10 (glass:look :dim)))))
                        (incf x column))))))))
      (values (lambda (down ks)
                (when down
                  (case ks (#xff54 (scroll-by 1)) (#xff52 (scroll-by -1)) (#xff56 (scroll-by 10)) (#xff55 (scroll-by -10)))))
              (lambda (mask x y)
                (declare (ignore x))
                (let ((click (and (logbitp 0 mask) (not pressed))))
                  (setq pressed (logbitp 0 mask))
                  (cond ((logbitp 3 mask) (scroll-by -2)) ((logbitp 4 mask) (scroll-by 2))
                        (click
                         (let ((r (row-at y)))
                           (when r
                             (case (second r)
                               (:button (ignore-errors (pea-available)) (setq rows nil dirty t))
                               (:avail (when (eq (getf (third r) :state) :available)   ; not over a loaded library
                                         (handler-case (pea-get (getf (third r) :name))
                                           (error (c) (%pcf-say :fail (getf (third r) :name) (format nil "~A" c))))
                                         (setq rows nil dirty t))))))))))
              (lambda ()
                (let ((n (if *pea-installed* (hash-table-count *pea-installed*) 0)))
                  (unless (and (eq shown *pcf-report*) (= n count) rows)
                    (setq shown *pcf-report* count n dirty t
                          rows (%pcf-rows (max 1 (floor (- (glass:fb-width fb) 14) column)))
                          top (min top (last-top)))))
                (when dirty
                  (setq dirty nil)
                  (glass:fb-fill fb (glass:look :paper))
                  (let ((y 12) (end (- (glass:fb-height fb) 4)))
                    (dolist (r (nthcdr top rows))
                      (when (> (+ y (first r)) end) (return))
                      (draw r y)
                      (incf y (first r))))
                  t))
              nil nil
              (lambda (w h) (glass:fb-resize fb w h (glass:look :paper)) (setq rows nil dirty t))
              t))))

(defun %pcf-split (s)
  (let ((out nil) (a 0))
    (loop (let ((c (position #\, s :start a)))
            (push (%pcf-trim (subseq s a (or c (length s)))) out)
            (if c (setq a (+ c 1)) (return (remove "" (nreverse out) :test #'string=)))))))

(defun %pcf-on-desk (desk dw dh)
  (%kiln-desk-register-app desk "Startup" #'%pcf-app :width (min dw 530) :height (min (- dh 60) 540))
  (when (pc-config "windows") (setq *kiln-desk-first-windows* (%pcf-split (pc-config "windows"))))
  (when (find :fail *pcf-report* :key #'first)
    (setq *kiln-desk-first-windows*             ; once, on top, also when "windows" names it
          (append (remove "Startup" *kiln-desk-first-windows* :test #'equalp) (list "Startup")))))
;; last, after the desk's own first windows are chosen (t420-settings.lisp)
(setq *kiln-desk-setup-hooks* (append (remove '%pcf-on-desk *kiln-desk-setup-hooks*) (list '%pcf-on-desk)))

;;; ---- the files the desk writes, on the disk it booted from ------------------------------------
(defvar *pcf-extents* nil "((NAME LBA SECTORS BYTES) ...): the root directory's files PC-CARD-FIND knows.")

(defun %pcf-sector (lba)
  "Sector LBA of the disk as octets, or an error."
  (unless (t4d-read lba 1) (error "sector ~D unreadable" lba))
  (let ((v (make-array 512 :element-type '(unsigned-byte 8))))
    (dotimes (i 512 v) (setf (aref v i) (mem-ref (+ #x30000 i) :u8)))))
(defun %pcf-u16 (v i) (+ (aref v i) (* 256 (aref v (+ i 1)))))
(defun %pcf-u32 (v i) (+ (%pcf-u16 v i) (* 65536 (%pcf-u16 v (+ i 2)))))

(defun %pcf-partition ()
  "(values FIRST END) of the EFI System Partition, from the GPT; NIL without one.  On a disk pc-disk.lisp
   took: of the partition the desk was booted from, which that file has checked."
  (when (and *t4d* (getf *t4d* :own))
    (let ((p (funcall 'pc-boot-partition)))
      (return-from %pcf-partition (values (second p) (+ (second p) (third p))))))
  (let ((h (%pcf-sector 1)))
    (when (loop for c across "EFI PART" for i from 0 always (= (aref h i) (char-code c)))
      (let ((v (%pcf-sector (%pcf-u32 h 72))))
        (dotimes (k 4)
          (let ((e (* k 128)))
            (when (loop for b in '(#x28 #x73 #x2A #xC1 #x1F #xF8 #xD2 #x11) for i from 0 always (= (aref v (+ e i)) b))
              (return (values (%pcf-u32 v (+ e 32)) (+ 1 (%pcf-u32 v (+ e 40))))))))))))

(defparameter *pcf-names* '(("LOG     TXT" . :log) ("SEED    BIN" . :seed) ("COMMAND BIN" . :command)
                            ("WIFI    BIN" . :wifi) ("DATA    IMG" . :data)))

(defun %pcf-find ()
  "*PCF-EXTENTS* from the partition's root directory: each known file that is one run of sectors."
  (multiple-value-bind (p0 p1) (%pcf-partition)
    (unless p0 (return-from %pcf-find nil))
    (let* ((b (%pcf-sector p0)) (spc (aref b 13)) (fat (+ p0 (%pcf-u16 b 14)))
           (data (+ fat (* (aref b 16) (%pcf-u32 b 36)))) (out nil) (cached nil) (cv nil))
      (unless (and (= (%pcf-u16 b 11) 512) (plusp spc) (plusp (%pcf-u32 b 36)) (= (%pcf-u16 b 510) #xAA55))
        (return-from %pcf-find nil))
      (labels ((lba (c) (+ data (* spc (- c 2))))
               (next (c) (let ((s (+ fat (floor c 128))))
                           (unless (eql s cached) (setq cv (%pcf-sector s) cached s))
                           (logand (%pcf-u32 cv (* 4 (mod c 128))) #x0FFFFFFF)))
               (one-run-p (c clusters)          ; CLUSTERS of them from C, each the one after
                 (dotimes (k (- clusters 1) t)
                   (unless (= (next (+ c k)) (+ c k 1)) (return nil)))))
        (let ((c (%pcf-u32 b 44)) (steps 0))
          (loop
            (when (or (< c 2) (>= c #x0FFFFFF8) (> (incf steps) 64)) (return))
            (dotimes (s spc)
              (let ((v (%pcf-sector (+ (lba c) s))))
                (dotimes (k 16)
                  (let ((e (* 32 k)))
                    (unless (or (member (aref v e) '(0 #xE5)) (logtest (aref v (+ e 11)) #x18))
                      (let* ((name (map 'string #'code-char (subseq v e (+ e 11))))
                             (kind (cdr (assoc name *pcf-names* :test #'string=)))
                             (c0 (+ (* 65536 (%pcf-u16 v (+ e 20))) (%pcf-u16 v (+ e 26)))) (size (%pcf-u32 v (+ e 28))))
                        (when (and kind (plusp size) (>= c0 2))
                          (let ((sectors (ceiling size 512)))
                            (if (and (<= (+ (lba c0) sectors) p1) (one-run-p c0 (ceiling sectors spc)))
                                (push (list kind (lba c0) sectors size) out)
                                (t4-log "card: ~A is in pieces: not used" name))))))))))
            (setq c (next c)))))
      out)))

(defun pc-card-find ()
  "Where the desk's files are on the disk T4D-READ reads, the LBAs the rest of the desk uses set from
   them.  T when it is the desk's own disk: LOG.TXT and SEED.BIN there, and the seed kiln's.  On a disk
   pc-disk.lisp has checked is the one booted from, LOG.TXT is enough: a public image has no seed
   (everybody's would be the same), and its desk goes without."
  (setq *pcf-extents* (handler-case (%pcf-find) (error (e) (t4-log "card: ~A" e) nil)))
  (flet ((at (kind) (cdr (assoc kind *pcf-extents*))))
    (when (and (at :log) (= (second (at :log)) 2560)
               (if (at :seed)
                   (let ((v (ignore-errors (%pcf-sector (first (at :seed))))))
                     (and v (loop for c in '(84 52 83 69 69 68 0 0) for i from 0 always (= (aref v i) c))))
                   (and *t4d* (getf *t4d* :own))))
      (setq *t4-log-lba* (first (at :log)) *t4-log-text* t *t4-seed-lba* (first (at :seed)))
      (setq *t4-cmd-lba* (first (at :command))) ; no COMMAND.BIN: NIL, no command channel
      (when (at :wifi) (setq *t4i-fw-lba* (first (at :wifi)) *t4i-fw-bytes* (third (at :wifi))))
      t)))

(defvar *pcf-refused* 0 "Writes PC-CARD-WRITE refused.")
(defun pc-card-write (lba nsec)
  "T4D-WRITE, inside LOG.TXT or SEED.BIN; anything else is refused, NIL."
  (if (some (lambda (x) (and (member (first x) '(:log :seed)) (<= (second x) lba)
                             (<= (+ lba nsec) (+ (second x) (third x)))))
            *pcf-extents*)
      (t4d-write lba nsec)
      (progn (setq *pcf-refused* (+ 1 *pcf-refused*)) nil)))

;;; MEDIA/: Media's folder, read by the first stage like PEAS/ (up to 256 MB in all), because on
;;; most machines (the Macs) the desk drives no disk and so could not read it itself.  Where the
;;; desk has no data volume of its own, t420-data.lisp shows these as a read-only /Media/.

(defun %pcf-media-files ()
  (remove-if-not (lambda (f) (eql 0 (search "MEDIA/" (string-upcase (first f))))) *pcf-files*))

(defun pc-files-media (path)
  "For PATH (absolute, no trailing slash): :DIR for /Media itself, the first stage's entry
   (PATH ADDRESS BYTES) for a file in it, NIL for anything else -- or when the card has none."
  (let ((files (%pcf-media-files)))
    (when files
      (cond ((string-equal path "/Media") :dir)
            ((and (> (length path) 7) (string-equal "/Media/" path :end2 7))
             (find (subseq path 1) files :key #'first :test #'string-equal))))))

(defun pc-files-media-names ()
  "The names of the files in MEDIA/, in the order the first stage read them (by name)."
  (mapcar (lambda (f) (subseq (first f) 6)) (%pcf-media-files)))

(defun pc-files-media-octets (file)
  "The bytes of FILE, an entry PC-FILES-MEDIA answered."
  (%pcf-octets file))
