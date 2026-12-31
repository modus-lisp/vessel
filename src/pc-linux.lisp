;;;; pc-linux.lisp -- Linux programs in windows of the x64 desk, with no Linux under it: Claude Code, or a shell;
;;;; and Windows programs, by a Wine that is such a program.
;;;;
;;;; The programs are those made for Linux/x86-64.  They run in ring 3, each in a space of its own
;;;; (modus net/x64-spaces.lisp) and each of their system calls is answered by a Lisp function (modus
;;;; net/x64-linux.lisp).  This file is what a desk adds: memory above 4 GB for it, a thread, the desk's
;;;; TCP and name servers, two files on the desk's partition, and a glass-term window.
;;;;
;;;; THE DISK.  LINUX.IMG is an archive of the programs (kiln/bin/desk-linux makes it), read once.
;;;; LINUX.DAT is where /home and /work stay: the settings, the conversations, and THE LOGIN, which whoever
;;;; can read this disk has.  Each must be one run of clusters, as the desk's versions are.  Without them
;;;; there is no "space/linux" on the menu.  WINDOWS.IMG, beside them, is another such archive, with Wine in it
;;;; (kiln/bin/desk-windows makes it), for "space/windows".
;;;;
;;;; LINUX.STO, if there is one (make-store), is where the contents of all but small files are.  Then nothing
;;;; is read at the start: the archives' files too are read by the page, and /spaces/KEY/system in what is
;;;; kept is the environment's whole file system, with what apk installed.  LINUX.DAT belongs to it from
;;;; then on; one is of no use without the other.
;;;;
;;;; ENVIRONMENTS (*PCL-SPACES*).  Each has programs, a file system, settings and hosts of its own, and they run
;;;; side by side; no process of one sees one of another's.  All that is kept is in LINUX.DAT: /home and /work
;;;; there are Linux's, /spaces/windows has Windows' /home and /wine, whose drive_c is C:.
;;;;
;;;; THE MENU.  The desk's menu has each environment, and that one's menu its programs: what is always there, and what
;;;; packages brought, by their .desktop files (%PCL-APPS), a few seconds after apk is done; it is kept, so it is
;;;; there before anything was started.  A program for a terminal gets a console (PCLCON), one with windows of
;;;; its own (PCLGUEST) a word at the bottom of the screen until the first opens, or about why none did.  All programs of an
;;;; environment live in one session of modus's, whoever started them.  A console's window can be closed while its program
;;;; goes on; the menu shows it again.
;;;;
;;;; A WINDOW is called "space/linux: " and what the program calls itself (the shell: its directory).  The
;;;; button in a console's title bar turns it over to the environment's settings (%PCL-PANEL), which the menu has too: what runs, the
;;;; hosts they can reach, a proxy to reach them through, memory, and what is kept.  They are the desk's, on its data
;;;; volume (:LINUX), a proxy's password too; no program sees them.
;;;;
;;;; WHO DOES WHAT.  The program and all that answers it are on one thread; the disk, the window and the
;;;; terminal's cells belong to the desk's thread (%PCL-TICK, a wait hook).  Between them: the keys and the
;;;; screen's bytes under a lock, and one job at a time for the disk.
;;;;
;;;; SIGNING IN.  The address Claude Code shows is also there as a QR code, for a phone.  The code that page
;;;; gives is typed, or sent by whoever may log in here: ssh desk '(claude-type "CODE")'.
;;;;
;;;; WHAT IT REACHES.  The hosts of the settings (at first *PCL-HOSTS*) by HTTPS, and nobody else: not the
;;;; local network, not the desk's own servers, no file of the desk's.  With a proxy it is the same hosts,
;;;; by tunnels the desk asks the proxy for (%PCL-CONNECT); if the proxy makes none, nothing goes around it.

;;; ---- the desk's network for a program --------------------------------------------------------------
(in-package :modus-int)

(defvar *pcl-late* nil "((FUNCTION . deadline-ms) ...): connections the program closed that still have something to send.")
(defun %pcl-pump ()
  (net-pump)
  (when *pcl-late*
    (setq *pcl-late* (remove-if (lambda (x) (or (funcall (car x)) (> (%now-ms) (cdr x)))) *pcl-late*))))
(defun %pcl-u32 () (reduce (lambda (a b) (logior (ash a 8) b)) (sp-entropy 4)))
;;; THROUGH A PROXY the desk makes the tunnel, not the program: a program connects to a host as it always does,
;;; and hears that it is connected once the proxy has said 200 to our CONNECT.  So the list of hosts holds as
;;; before, no program sees the proxy's password, and the proxy, not this network, finds the hosts' addresses:
;;; each host has a made-up one here (198.18.0.0/15, kept for tests), which only stands for its name.
(defstruct (pclway (:conc-name pcy-))
  "How the programs of an environment reach others."
  (net nil)                                        ; modus's LXNET: the hosts
  (proxy nil)                                      ; (ADDRESS PORT AUTHORIZATION): where connections go, or NIL: to the hosts themselves
  (said nil))                                      ; why the proxy made no tunnel, the last time it did not
(defun %pcl-ascii (s) (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))
(defun %pcl-tunnel (way ip port)
  "The request for a tunnel to the host IP stands for."
  (let ((host (car (find-if (lambda (h) (member ip (cdr h))) (lxw-hosts (pcy-net way))))) (crlf (coerce '(#\Return #\Newline) 'string)))
    (%pcl-ascii (format nil "CONNECT ~A:~D HTTP/1.1~AHost: ~A:~D~A~@[Proxy-Authorization: Basic ~A~]~A" host port crlf host port crlf
                        (third (pcy-proxy way)) (if (third (pcy-proxy way)) (concatenate 'string crlf crlf) crlf)))))
(defun %pcl-answer (head)
  "What the octets HEAD, a proxy's answer so far, come to: NIL, not whole yet; or T, a tunnel, and where its octets
   begin; or :NO and the reason."
  (let ((end (search #(13 10 13 10) head)))
    (if (null end) (if (> (length head) 16384) (values :no "an answer that is not HTTP") nil)
        (let* ((line (map 'string #'code-char (subseq head 0 (position 13 head)))) (sp (position #\Space line)))
          (cond ((not (and sp (> (length line) (+ sp 3)) (string= "HTTP/1." (subseq line 0 (min 7 (length line)))))) (values :no "an answer that is not HTTP"))
                ((char= #\2 (char line (+ sp 1))) (values t (+ end 4)))
                (t (values :no (remove-if-not (lambda (c) (< 31 (char-code c) 127)) (subseq line (+ sp 1) (min (length line) (+ sp 70)))))))))))
(defun %pcl-connect (f ip port way)
  "A connection of the desk's for the socket F of a program: see LXN-CONNECT.  It never waits."
  (let ((ask (and (pcy-proxy way) (%pcl-tunnel way ip port))) (head nil)      ; HEAD: the proxy's answer so far, once asked
        (c (make-instance 'tcp-conn :lport (+ 49152 (setq *tcp-port-next* (logand (+ *tcp-port-next* 1) #x3FFF)))
                                    :rip (if (pcy-proxy way) (first (pcy-proxy way)) ip) :rport (if (pcy-proxy way) (second (pcy-proxy way)) port) :state :syn-sent :snd-nxt (%pcl-u32)))
        (unsent nil) (waiting 0) (since (%now-ms)))
    (setf (lxf-busy f) t)
    (with-net-lock (push c *tcp-conns*) (%tcp-emit c #x02))
    (flet ((push-out ()
             (loop while (and unsent (member (tc-state c) '(:established :close-wait))
                              (< (logand (- (tc-snd-nxt c) (tc-snd-una c)) #xFFFFFFFF) (min 32768 (max 1460 (tc-peer-window c)))))
                   do (let ((b (pop unsent))) (setq waiting (- waiting (length b))) (with-net-lock (%tcp-emit c #x18 b 0 (length b))))))
           (say-goodbye ()
             (with-net-lock
               (case (tc-state c)
                 (:established (%tcp-emit c #x11) (setf (tc-state c) :fin-wait))
                 (:close-wait (%tcp-emit c #x11) (setf (tc-state c) :last-ack))
                 (:syn-sent (setf (tc-state c) :closed)))))
           (gone () (when (lxf-busy f) (setf (lxf-err f) 111 (lxf-busy f) nil)) (lx-hang-up f)))
      (lambda (f what bytes)
        (case what
          (:poll (block %pcl-poll
           (%pcl-pump) (push-out)
           (when (and (lxf-busy f) (eq (tc-state c) :syn-sent) (> (- (%now-ms) since) 20000)) (setf (tc-state c) :closed))
           (when (and (lxf-busy f) (member (tc-state c) '(:established :close-wait)))
             (when (and ask (null head)) (setq head (vector)) (with-net-lock (%tcp-emit c #x18 ask 0 (length ask))))
             (when (and ask (plusp (fill-pointer (tc-rx c)))) (setq head (concatenate '(simple-array (unsigned-byte 8) (*)) head (tcpc-read c :timeout-ms 0))))
             (multiple-value-bind (ok more) (if ask (%pcl-answer head) t)
               (when (and (null ok) (or (tc-rx-eof c) (> (- (%now-ms) since) 40000))) (setq ok :no more "no answer"))
               (case ok
                 ((nil))
                 (:no (setf (pcy-said way) more) (say-goodbye) (gone) (return-from %pcl-poll nil))
                 (t (setf (lxf-busy f) nil) (lx-news f)
                    (when ask (setq ask nil) (setf (pcy-said way) nil) (when (> (length head) more) (lx-give f (subseq head more))) (setq head nil))))))
           (unless (lxf-busy f)
             (when (and (plusp (fill-pointer (tc-rx c))) (< (reduce #'+ (mapcar #'length (lxf-data f))) 200000)) (lx-give f (tcpc-read c :timeout-ms 0)))
             (when (and (tc-rx-eof c) (zerop (fill-pointer (tc-rx c))) (not (lxf-eof f))) (lx-hang-up f)))
           (cond ((not (eq (tc-state c) :closed)) t) (t (unless (lxf-eof f) (gone)) nil))))
          (:send (cond ((lxf-busy f) -11)
                       ((not (member (tc-state c) '(:established :close-wait))) -32)
                       ((> waiting 200000) -11)
                       (t (let ((n (length bytes)) (l nil))
                            (loop with k = (tc-mss c) for i from 0 below n by k do (push (subseq bytes i (min n (+ i k))) l))
                            (setq unsent (append unsent (nreverse l)) waiting (+ waiting n))
                            (push-out) n))))
          (:room (<= waiting 200000))
          (:close (if (null unsent) (say-goodbye)
                      (push (cons (lambda () (push-out) (when (or (null unsent) (eq (tc-state c) :closed)) (say-goodbye) t)) (+ (%now-ms) 30000)) *pcl-late*))
                  nil))))))
(defun %pcl-resolve (name)
  (dotimes (try 4 (error "no address for ~A: is the network up?" name))
    (let ((ip (bare-dns-lookup name))) (when ip (return (list ip))))))

;;; ---- the desk's side -------------------------------------------------------------------------------
(in-package :cl-user)

(defparameter *pcl-hosts* '("api.anthropic.com" "platform.claude.com") "What Claude Code needs for work and to log in.")
(defstruct (pcspace (:conc-name pcs-))
  "An environment: files, a network and settings that all programs in it have in common."
  (key nil) (name "") (archive nil) (put "")       ; "space/linux", the title's beginning; its file's key among *PCU-NAMES*, and name
  (programs nil) (hosts nil) (env nil)             ; what is always in its menu: (KEY NAME KIND PATH ARGUMENT ...) each, KIND being :CONSOLE, or :WINDOW for one that opens its own; whom it may reach at first
  (cwd "/home")                                    ; where a program starts
  (shares nil)                                     ; (its directory . where that is in what is kept)
  (set nil)                                        ; the settings: a plist, :HOSTS (who can be reached, by HTTPS), :MB (memory for all programs: Linux's counts) and :PROXY (NIL, or [user:password@]host:port)
  (at nil) (got 0) (tree nil)                      ; the archive's address, how many sectors of it were read, the files
  (state nil)                                      ; NIL: nothing was started in it yet; else see %PCL-STEP
  (linux nil)                                      ; its session, once it is there: modus's LINUX-SESSION
  (next nil)                                       ; what the settings want done: :RESTART, :SIGN-OUT or :ERASE
  (net nil) (way nil) (lost nil)                   ; the network, a function; its PCLWAY; hosts that no address was found for
  (consoles nil)                                   ; PCLCONs, the one opened last first; changed on the desk's thread only
  (starts nil) (guests nil)                        ; programs with windows of their own: those to start, the oldest first; PCLGUESTs that run
  (apps nil) (sum nil) (looks 0)                   ; programs that were installed, as in PROGRAMS, by their .desktop files; those files' sum; how often they were read for one that was not whole
  (droid nil) (why nil)                            ; pc-android.lisp's, of one that is a whole Android; what was wrong when STATE is :SORRY
  (menu nil) (hits nil))                           ; the desk's menu of it; what can be pressed in the settings drawn last: ((KIND ARGUMENT) X Y WIDTH HEIGHT) each
(defstruct (pclcon (:conc-name pcc-))
  "A console: a window with a terminal, and the program in it, which stays when the window is closed."
  (space nil) (program nil)                        ; the PCSPACE; (KEY NAME KIND PATH ARGUMENT ...)
  (tm nil) (keys nil) (used nil) (size nil) (out nil)    ; the terminal; strings typed, newest first; whether this program was given any; (COLUMNS . ROWS) when the program must hear of a new size; vectors for the screen, newest first
  (url nil) (qr nil)                               ; the address to sign in at, while the screen shows one; (ADDRESS . its QR code), the last one drawn
  (called nil)                                     ; (what the program calls itself . the window's title for it)
  (state :start)                                   ; see %PCL-STEP
  (lx nil) (since 0) (went-on nil) (past t)        ; its first process while it runs; when it started; whether it went on with the last conversation; whether the next is to
  (surf nil))                                      ; its window, or NIL
(defstruct (pclguest (:conc-name pcg-)) "A program with windows of its own." (program nil) (lx nil) (said nil))    ; SAID: the end of what it wrote
(defvar *pcl-spaces*
  (list (make-pcspace :key :linux :name "space/linux" :archive :linux-programs :put "LINUX.IMG" :hosts *pcl-hosts*
                      :programs '((:claude "Claude Code" :console "/bin/claude") (:shell "Shell" :console "/bin/bash"))
                      :cwd "/work" :shares '(("/home" . "/home") ("/work" . "/work"))
                      :env '("SHELL=/bin/bash" "PS1=\\[\\e]0;\\w\\a\\]\\w\\$ "     ; the shell's window is called what its directory is
                             "DISABLE_AUTOUPDATER=1" "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1"))
        (make-pcspace :key :windows :name "space/windows" :archive :windows-programs :put "WINDOWS.IMG"
                      :programs '((:cmd "Command Prompt" :console "/usr/bin/wine" "cmd") (:files "Files" :window "/usr/bin/wine" "winefile")
                                  (:notepad "Notepad" :window "/usr/bin/wine" "notepad") (:regedit "Registry Editor" :window "/usr/bin/wine" "regedit"))
                      :cwd "/wine/drive_c"
                      :shares '(("/home" . "/spaces/windows/home") ("/wine" . "/spaces/windows/wine"))
                      :env '("USER=user" "WINEPREFIX=/wine" "WINEDEBUG=-all" "WINEDLLOVERRIDES=mscoree,mshtml="))))
;;; Those two are always there; others are made by who uses the desk, each like one of the two: the same programs at first,
;;; and files, a login, a network and settings of its own.  The setting :SPACES has (NAME LIKE SHARED ...) for each, LIKE being
;;; :LINUX or :WINDOWS, SHARED the directories that it has in common with that one.
(defun %pcl-like (s) "Which of the first ones S is like: :LINUX, :WINDOWS or :ANDROID." (case (pcs-archive s) (:linux-programs :linux) (:windows-programs :windows) (t :android)))
(defun %pcl-added-p (s) (not (member (pcs-key s) '(:linux :windows :android))))
(defun %pcl-more-space (name like shared)
  "An environment called space/NAME."
  (let* ((s (find like *pcl-spaces* :key #'pcs-key)) (key (concatenate 'string "SPACE-" (string-upcase name))) (own (concatenate 'string "/spaces/" (string-downcase key))))
    (make-pcspace :key (intern key :keyword) :name (concatenate 'string "space/" name) :archive (pcs-archive s) :put (pcs-put s) :programs (pcs-programs s) :hosts (pcs-hosts s) :env (pcs-env s) :cwd (pcs-cwd s)
                  :shares (loop for (path . at) in (pcs-shares s) collect (cons path (if (member path shared :test #'equal) at (concatenate 'string own path)))))))
(defun %pcl-space-name-p (s)
  (and (stringp s) (<= 1 (length s) 20) (every (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9) (char= c #\-))) s) (char/= #\- (char s 0))
       (not (member s '("linux" "windows" "android") :test #'string=))))
(defun %pcl-mine-p (s path)
  "Whether what is kept at PATH is S's alone, and not another's that it shares."
  (let ((own (concatenate 'string "/spaces/" (string-downcase (symbol-name (pcs-key s))) "/")))
    (or (not (%pcl-added-p s)) (and (> (length path) (length own)) (string= own (subseq path 0 (length own)))))))
(defun %pcl-shared (s) "What S has in common with the one it is like: (directory ...)." (loop for (path . at) in (pcs-shares s) unless (%pcl-mine-p s at) collect path))
(defvar *pcl* (first *pcl-spaces*) "The environment at hand; Linux's, for who does not say.")
(defvar *pcl-con* nil "The console at hand; for who does not say, the one of *PCL* that was opened last.")
(defun %pcl-con () (if (and *pcl-con* (eq *pcl* (pcc-space *pcl-con*))) *pcl-con* (first (pcs-consoles *pcl*))))
(defmacro %pcl-with ((console) &body body) `(let* ((*pcl-con* ,console) (*pcl* (pcc-space *pcl-con*))) ,@body))
(defun pcs-tm (s) "The terminal of the console of S that was opened last." (let ((c (first (pcs-consoles s)))) (and c (pcc-tm c))))
(define-symbol-macro *pcl-programs* (pcs-programs *pcl*))
(define-symbol-macro *pcl-set* (pcs-set *pcl*))
(define-symbol-macro *pcl-tree* (pcs-tree *pcl*))
(define-symbol-macro *pcl-linux* (pcs-linux *pcl*))
(define-symbol-macro *pcl-next* (pcs-next *pcl*))
(define-symbol-macro *pcl-lost* (pcs-lost *pcl*))
(define-symbol-macro *pcl-hits* (pcs-hits *pcl*))
(define-symbol-macro *pcl-tm* (pcc-tm (%pcl-con)))
(define-symbol-macro *pcl-keys* (pcc-keys (%pcl-con)))
(define-symbol-macro *pcl-size* (pcc-size (%pcl-con)))
(define-symbol-macro *pcl-url* (pcc-url (%pcl-con)))
(define-symbol-macro *pcl-qr* (pcc-qr (%pcl-con)))
(define-symbol-macro *pcl-called* (pcc-called (%pcl-con)))
(defun %pcl-get (key) (getf *pcl-set* key))
(defun %pcl-host-p (s)
  "Whether S can be a host's name."
  (and (stringp s) (<= 3 (length s) 253) (find #\. s) (some #'alpha-char-p s)
       (every (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9) (find c "-."))) s)
       (not (find (char s 0) "-.")) (not (find (char s (1- (length s))) "-.")) (not (search ".." s))))
(defun %pcl-proxy-parts (s)
  "(HOST PORT USER:PASSWORD) of the proxy S, [http://][user:password@]host:port; NIL when it is not one."
  (when (stringp s)
    (let* ((s (if (and (> (length s) 7) (string-equal "http://" (subseq s 0 7))) (string-right-trim "/" (subseq s 7)) s))
           (at (position #\@ s :from-end t)) (host (string-downcase (if at (subseq s (1+ at)) s))) (colon (position #\: host))
           (port (and colon (< (1+ colon) (length host) (+ colon 7)) (every #'digit-char-p (subseq host (1+ colon))) (parse-integer host :start (1+ colon))))
           (name (and colon (subseq host 0 colon))))
      (and port (< 0 port 65536) (or (%pcl-host-p name) (%pcl-quad name) (and (plusp (length name)) (every #'alphanumericp name)))
           (or (null at) (find #\: s :end at)) (every (lambda (c) (< 32 (char-code c) 127)) s)
           (list name port (and at (subseq s 0 at)))))))
(defun %pcl-quad (s)
  "The number of an address like 10.0.0.1, or NIL."
  (let ((l (loop for a = 0 then (1+ b) for b = (position #\. s :start a) collect (subseq s a b) while b)))
    (and (= (length l) 4) (every (lambda (x) (and (<= 1 (length x) 3) (every #'digit-char-p x) (< (parse-integer x) 256))) l)
         (reduce (lambda (a b) (+ (* 256 a) b)) (mapcar #'parse-integer l)))))
(defun %pcl-hidden (s)
  "The proxy S, or as much of it as is typed, with no password to be read in it."
  (let* ((from (if (search "://" s) (+ 3 (search "://" s)) 0)) (at (position #\@ s :from-end t)) (colon (position #\: s :start from)) (end (or at (length s))))
    (if (or (null colon) (>= colon end) (and (null at) (every #'digit-char-p (string-right-trim "/" (subseq s (1+ colon)))))) s
        (concatenate 'string (subseq s 0 (1+ colon)) (make-string (- end colon 1) :initial-element #\*) (subseq s end)))))
(defun %pcl-base64 (s)
  (let ((abc "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/") (n (length s)))
    (with-output-to-string (o)
      (loop for i from 0 below n by 3
            do (let ((v (loop for k from 0 below 3 sum (ash (if (< (+ i k) n) (char-code (char s (+ i k))) 0) (- 16 (* 8 k))))))
                 (dotimes (k 4) (write-char (if (<= (+ i k) n) (char abc (ldb (byte 6 (- 18 (* 6 k))) v)) #\=) o)))))))
(defun %pcl-settings ()
  "On the desk's thread: the environments' settings from the data volume, what is missing or makes no sense there being the usual."
  (dolist (*pcl* *pcl-spaces*)
    (unless *pcl-set*
      (let* ((s (t4-setting (pcs-key *pcl*))) (s (and (listp s) (evenp (length s)) s)) (hosts (getf s :hosts :none)))
        (setq *pcl-set* (list :hosts (if (listp hosts) (remove-if-not '%pcl-host-p hosts) (copy-list (pcs-hosts *pcl*)))
                              :mb (if (member (getf s :mb) '(1024 2048 3072)) (getf s :mb) 2048)
                              :others (eq t (getf s :others)) :fine (eq t (getf s :fine))
                              :proxy (and (%pcl-proxy-parts (getf s :proxy)) (getf s :proxy))))))))
(defun %pcl-set (key value)
  "Whether the data volume keeps it."
  (setq *pcl-set* (let ((s (copy-list *pcl-set*))) (setf (getf s key) value) s))
  (t4-setting-keep (pcs-key *pcl*) *pcl-set*))
(defvar *pcu-names*) (defvar *pcu*)
(dolist (n '(("LINUX   IMG" . :linux-programs) ("LINUX   DAT" . :linux-files) ("LINUX   STO" . :linux-store) ("WINDOWS IMG" . :windows-programs))) (pushnew n *pcu-names* :key #'cdr))

(defvar *pcl-lock* nil)
(defvar *pcl-job* nil "(THUNK DONE VALUE ERROR): what the thread waits for the desk to do.")
(defvar *pcl-thread* nil)
(defvar *pcl-kept* nil "What LINUX.DAT has, a tree, once read.")
(defvar *pcl-rest-ms* 1)
(defvar *pcl-word* nil "(PLATE . UNTIL): some words at the bottom of the screen, WM-NOTICE's function.")
(defvar *pcq-hold* nil "The window that holds the pointer: a PCQHOLD, or NIL.  The desk's thread only.")
(defvar *pcq-news* nil "True while there are notes or questions of programs on the desk, or were a moment ago (pc-linux-ask.lisp).")

(defmacro %pcl-locked (&body body) `(sb-thread:with-mutex (*pcl-lock*) ,@body))
(defvar *pcl-desk-thread* nil "The desk's thread, once it has ticked.")
(defun %pcl-desk (thunk)
  "THUNK's value, run on the desk's thread, which has the disk; its error signalled here.  That thread itself
   (a command over SSH) does it at once: it would wait for itself.  The environment at hand is the same there."
  (when (eq sb-thread:*current-thread* *pcl-desk-thread*) (return-from %pcl-desk (funcall thunk)))
  (let ((job (list (let ((s *pcl*) (c *pcl-con*)) (lambda () (let ((*pcl* s) (*pcl-con* c)) (funcall thunk)))) nil nil nil)))
    (setq *pcl-job* job)
    ;; the desk's turn, now: to sleep even a moment is to sleep till the clock's next tick, and a program that starts reads
    ;; its files a thousand times
    (let ((late (+ (get-internal-real-time) (floor internal-time-units-per-second 250))))
      (loop until (second job) do (if (< (get-internal-real-time) late) (sb-thread:thread-yield) (modus-int::%sleep-ms 1))))
    (if (fourth job) (error "~A" (fourth job)) (third job))))
(defparameter *pcl-sign-in* (map 'vector #'char-code "/oauth/authorize?"))
(defun %pcl-look (v)
  "An address to sign in at in the bytes V, which is one piece of the screen's."
  (let ((at (and (> (length v) 60) (search *pcl-sign-in* v))))
    (when at
      (flet ((plain (i) (< 32 (aref v i) 127)))
        (let* ((a (loop for i from at downto (max 0 (- at 60)) when (and (= (aref v i) 104) (= (aref v (+ i 1)) 116) (= (aref v (+ i 4)) 115)) return i))
               (b (loop for i from at below (length v) while (plain i) finally (return i))))
          (when (and a (< b (length v))) (setq *pcl-url* (map 'string #'code-char (subseq v a b)))))))))
(defun %pcl-draw-qr (tm fb)
  "The address as a QR code in the lower right corner, for a phone; T.  It goes when the screen has the address no more."
  (unless (equal (car *pcl-qr*) *pcl-url*) (setq *pcl-qr* (cons *pcl-url* (vessel-qr:qr-matrix *pcl-url* :ecc :m))))
  (cond ((some (lambda (line) (search "/oauth/authorize" line)) (glass-term::terminal-text tm))
         (let* ((m (cdr *pcl-qr*)) (n (array-dimension m 0)) (k 4) (side (* k (+ n 8))) (x (- (glass:fb-width fb) side)) (y (- (glass:fb-height fb) side)))
           (when (and (>= x 0) (>= y 0))
             (glass:fb-rect fb x y side side #xFFFFFF)
             (dotimes (r n) (dotimes (c n) (when (= 1 (aref m r c)) (glass:fb-rect fb (+ x (* k (+ c 4))) (+ y (* k (+ r 4))) k k 0))))))
         t)
        (t (setq *pcl-url* nil) (setf (glass-term::terminal-drawn-chars tm) nil) nil)))
(defun %pcl-console-wants-p (c) (case (pcc-state c) ((:start :end) t) ((:ask :sorry) (pcc-keys c)) (t nil)))
(defun %pcl-wants-p (s)
  "Whether the environment S has something for the programs' thread to do, besides running."
  (case (pcs-state s) ((nil) nil) (:sorry (or (pcs-next s) (pcs-starts s) (some #'pcc-keys (pcs-consoles s))))
        (:up (or (pcs-next s) (pcs-starts s) (%pca-wants-p s) (some #'%pcl-console-wants-p (pcs-consoles s)))) (t t)))
(defun %pcl-tick ()
  "On the desk's thread, every millisecond or so: the job, and what the programs wrote into the terminals."
  (setq *pcl-desk-thread* sb-thread:*current-thread*)
  (when (some #'%pcl-wants-p *pcl-spaces*) (setq modus-int::*lx-stop* t))
  (when *pcq-news* (%pcq-show))                                            ; pc-linux-ask.lisp
  (%pcq-clipboard)
  (when *pcq-hold* (%pcq-hold-tick))
  (when (and *pcl-word* (> (get-internal-real-time) (cdr *pcl-word*))) (%pcl-word nil))
  (let ((job *pcl-job*))
    (when job
      (setq *pcl-job* nil)
      (handler-case (setf (third job) (funcall (first job)))
        (error (e) (setf (fourth job) (or (ignore-errors (princ-to-string e)) "an error"))))
      (setf (second job) t)))
  (dolist (s *pcl-spaces*)
    (dolist (c (pcs-consoles s))
      (when (pcc-out c)
        (%pcl-with (c)
          (let ((l (nreverse (%pcl-locked (shiftf (pcc-out c) nil)))) (tm (pcc-tm c)))
            (dolist (v l) (%pcl-look v) (dotimes (i (length v)) (glass-term::feed-byte tm (aref v i))))))))))
(defun %pcl-word (text &optional (seconds 8))
  "On the desk's thread: TEXT at the bottom of the screen for some SECONDS, in the place of what was there; NIL: nothing."
  (when *pcl-word* (funcall (car (shiftf *pcl-word* nil)) nil))
  (when (and text (typep *kiln-desk* 'glass.wm::wm))
    (setq *pcl-word* (cons (glass.wm:wm-notice *kiln-desk* (if (> (length text) 120) (concatenate 'string (subseq text 0 117) "...") text))
                           (+ (get-internal-real-time) (* seconds internal-time-units-per-second)))))
  nil)

(defun %pcl-write (v)
  "V for the screen of the console at hand; when it is not about one, of all of the environment."
  (%pcl-locked (dolist (c (if *pcl-con* (list *pcl-con*) (pcs-consoles *pcl*))) (push v (pcc-out c)))) (length v))
(defun %pcl-say (fmt &rest args)
  (%pcl-write (map '(simple-array (unsigned-byte 8) (*)) #'char-code (apply #'format nil fmt args))))
(defun %pcl-line (fmt &rest args) (%pcl-say "~C[2K~C~A~C~C" (code-char 27) #\Return (apply #'format nil fmt args) #\Return #\Newline))
(defun %pcl-typed ()
  "What was typed into the console at hand, as bytes, or NIL."
  (when *pcl-keys*
    (setf (pcc-used *pcl-con*) t)
    (glass-term::%utf8-octet-string (apply #'concatenate 'string (nreverse (%pcl-locked (shiftf *pcl-keys* nil)))))))
(defun %pcl-pixels ()
  "The terminal's size in pixels, for programs that draw pictures (sixel)."
  (list (* (glass-term::terminal-cols *pcl-tm*) (glass-term::terminal-cell-w *pcl-tm*)) (* (glass-term::terminal-rows *pcl-tm*) (glass-term::terminal-cell-h *pcl-tm*))))
(defun %pcl-read ()
  "For the program's terminal: keys, after word of a new size."
  (let ((size (shiftf *pcl-size* nil)))
    (when (and size (pcc-lx *pcl-con*)) (let ((p (%pcl-pixels))) (modus-int::linux-resize (pcc-lx *pcl-con*) (car size) (cdr size) (first p) (second p)))))
  (let ((s (%pcl-typed))) (and s (map 'vector #'char-code s))))
(defun claude-type (string)
  "Type STRING into the console at hand: a code that was sent to this desk some other way, say."
  (%pcl-locked (push string *pcl-keys*)) (length string))

;;; ---- the disk ---------------------------------------------------------------------------------------
(defun %pcl-file (kind)
  "The file KIND, or NIL.  They are looked for once: who makes one looks again."
  (unless *pcu* (pc-slots-find)) (assoc kind *pcu*))
(defun %pcl-transfer (what lba sectors address)
  "On the desk's thread: SECTORS at LBA of the disk from or to ADDRESS."
  (loop while (> sectors 0)
        do (let* ((n (min sectors 1024)) (went (if (> n 8) (%pcd-straight what lba n address) :no)))
             (when (null went) (error "sector ~D was not ~A" lba (if (eq what :read) "read" "written")))
             (when (eq :no went) (setq n (min sectors 64)))
             (case (if (eq :no went) what :done)
               (:read (unless (%pcd-read lba n) (error "sector ~D was not read" lba)) (modus-int::sp-copy address #x30000 (* 512 n)))
               (:write (modus-int::sp-copy #x30000 address (* 512 n)) (unless (%pcd-write lba n) (error "sector ~D was not written" lba))))
             (incf lba n) (incf address (* 512 n)) (decf sectors n))))
(defun %pcl-disk (file)
  "LINUX.DAT as modus's x64-linux-disk.lisp wants a disk: it cannot reach a sector outside it."
  (destructuring-bind (kind start sectors &rest r) file
    (declare (ignore kind r))
    (lambda (what &optional lba n address)
      (ecase what
        ((:read :write)
         (unless (and (>= lba 0) (> n 0) (<= (+ lba n) sectors)) (error "outside LINUX.DAT"))
         (loop while (> n 0)                                   ; the desk draws between two pieces
               do (let ((k (min n 1024)) (l (+ start lba)) (a address))
                    (%pcl-desk (lambda ()
                                 (if (eq what :read) (%pcl-transfer :read l k a)
                                     (%pcu-writing (list (list start sectors)) (%pcl-transfer :write l k a)))))
                    (decf n k) (incf lba k) (incf address (* 512 k)))))
        (:flush (%pcl-desk (lambda () (or (pc-disk-sync) (error "the disk did not flush")))))
        (:wait t)
        (:size sectors)))))

;;; ---- the two files, over the network -------------------------------------------------------------------
;;;     ssh desk put-linux N   N bytes from standard input: LINUX.IMG, made when the disk has none
;;;     ssh desk put-windows N the same for WINDOWS.IMG
;;;     ssh desk make-state    LINUX.DAT, 256 MB of zeroes; one that is there stays as it is
;;;     ssh desk make-store N  LINUX.STO, N MB (2048) for what programs write, the next start uses it: all of an
;;;                            environment's files stay then, those apk installs too
;;; The one thing in the desk that writes the FAT.  *PCD-ALSO* names the sectors, one step at a time, and
;;; each step that takes a cluster or a name looks once more that it is free.  A chain is on the disk, in
;;; every copy of the FAT, before a name refers to it: a power cut leaves lost clusters at worst.
(defun %pcl-fat ()
  "On the desk's thread: (FAT-LBA FAT-SECTORS FATS DATA-LBA SECTORS-PER-CLUSTER CLUSTERS ROOT FSINFO-LBA)."
  (multiple-value-bind (p0 p1) (%pcf-partition)
    (let* ((b (%pcf-sector p0)) (spc (aref b 13)) (fat (+ p0 (%pcf-u16 b 14))) (n (aref b 16)) (size (%pcf-u32 b 36))
           (data (+ fat (* n size))) (end (min p1 (+ p0 (%pcf-u32 b 32)))))
      (unless (and (= (%pcf-u16 b 11) 512) (= (%pcf-u16 b 22) 0) (<= 1 n 2) (> size 0) (> spc 0) (< data end))
        (error "the partition is not FAT32"))
      (list fat size n data spc (min (floor (- end data) spc) (- (* 128 size) 2)) (%pcf-u32 b 44) (+ p0 (%pcf-u16 b 48))))))
(defun %pcl-fat-read (lba n) (unless (%pcd-read lba n) (error "sector ~D was not read" lba)))
(defun %pcl-fat-write (lba n)
  (%pcu-writing (list (list lba n)) (unless (%pcd-write lba n) (error "sector ~D was not written" lba))))
(defun %pcl-fat-sync () (unless (pc-disk-sync) (error "the disk did not flush")))
(defun %pcl-free-run (f want)
  "The first of WANT free clusters in a row."
  (let ((fat (first f)) (end (+ (sixth f) 2)) (start nil) (c 0))
    (loop while (< c end)
          do (let ((found (%t4h-desk (lambda ()
                                       (%pcl-fat-read (+ fat (floor c 128)) (min 64 (ceiling (- end c) 128)))
                                       (loop for i from 0 below (min 8192 (- end c))
                                             do (if (zerop (logand (mem-ref (+ #x30000 (* 4 i)) :u32) #x0FFFFFFF))
                                                    (progn (unless start (setq start (+ c i))) (when (= (- (+ c i 1) start) want) (return start)))
                                                    (setq start nil)))))))
               (when found (return-from %pcl-free-run found))
               (incf c 8192)))
    (error "this disk has no ~D MB free in one piece" (floor (* want (fifth f)) 2048))))
(defun %pcl-chain (f start count)
  "Clusters START..: one chain, in every copy of the FAT."
  (let ((last (+ start count -1)) (c start))
    (loop while (<= c last)
          do (let* ((s (floor c 128)) (n (min 32 (- (1+ (floor last 128)) s))) (from c) (to (min last (+ (* 128 (+ s n)) -1))))
               (%t4h-desk (lambda ()
                            (%pcl-fat-read (+ (first f) s) n)
                            (loop for k from from to to for a = (+ #x30000 (* 4 (- k (* 128 s))))
                                  do (unless (zerop (logand (mem-ref a :u32) #x0FFFFFFF)) (error "cluster ~D was taken meanwhile" k))
                                     (setf (mem-ref a :u32) (if (= k last) #x0FFFFFFF (1+ k))))
                            (dotimes (i (third f)) (%pcl-fat-write (+ (first f) s (* i (second f))) n))))
               (setq c (1+ to))))
    (%t4h-desk (lambda ()                                       ; how much is free: not known any more
                 (%pcl-fat-read (eighth f) 1)
                 (when (and (= (mem-ref #x30000 :u32) #x41615252) (= (mem-ref #x301E4 :u32) #x61417272))
                   (setf (mem-ref #x301E8 :u32) #xFFFFFFFF (mem-ref #x301EC :u32) #xFFFFFFFF)
                   (%pcl-fat-write (eighth f) 1))
                 (%pcl-fat-sync)))))
(defun %pcl-name (f name start)
  "On the desk's thread: NAME (eleven characters) for the chain at START, 0 bytes long, in the root directory."
  (let ((c (seventh f)) (steps 0))
    (loop
      (when (or (< c 2) (>= c #x0FFFFFF8) (> (incf steps) 64)) (error "the root directory is full"))
      (dotimes (s (fifth f))
        (let ((lba (+ (fourth f) (* (fifth f) (- c 2)) s)))
          (%pcl-fat-read lba 1)
          (dotimes (k 16)
            (let ((e (+ #x30000 (* 32 k))))
              (when (member (mem-ref e :u8) '(0 #xE5))
                (dotimes (i 32) (setf (mem-ref (+ e i) :u8) (if (< i 11) (char-code (char name i)) 0)))
                (setf (mem-ref (+ e 11) :u8) #x20 (mem-ref (+ e 24) :u16) #x5D9D           ; a date it must have: 2026-12-29
                      (mem-ref (+ e 20) :u16) (ash start -16) (mem-ref (+ e 26) :u16) (logand start #xFFFF))
                (%pcl-fat-write lba 1)
                (%pcl-fat-sync)
                (return-from %pcl-name t))))))
      (setq c (logand #x0FFFFFFF (%pcf-u32 (%pcf-sector (+ (first f) (floor c 128))) (* 4 (mod c 128))))))))
(defun %pcl-place (kind bytes)
  "The file KIND of *PCU-NAMES* with room for BYTES, made when there is none: as *PCU* has it."
  (or (%t4h-desk (lambda () (%pcl-file kind)))
      (let* ((f (%t4h-desk '%pcl-fat)) (count (ceiling bytes (* 512 (fifth f)))) (start (%pcl-free-run f count)))
        (%pcl-chain f start count)
        (%t4h-desk (lambda () (%pcl-name f (car (rassoc kind *pcu-names*)) start) (pc-slots-find)))
        (or (%t4h-desk (lambda () (%pcl-file kind))) (error "~A was made and is not there" kind)))))
(defun %pcl-put-archive (chan bytes kind name)
  (when *pcl-thread* (error "the window was opened since the start: restart first"))
  (unless (< 4096 bytes 2000000000) (error "~D bytes cannot be ~A" bytes name))
  (let* ((file (%pcl-place kind (+ bytes 67108864))) (piece 131072) (t0 (get-internal-real-time))
         (buf (make-array piece :element-type '(unsigned-byte 8))) (at 0) (a 1) (b 0))
    (when (> bytes (* 512 (third file))) (error "~D bytes do not fit its place on the disk" bytes))
    (%t4h-desk (lambda () (%pcu-size file 0)))
    (loop while (< at bytes)
          do (let ((n (min piece (- bytes at))) (from at))
               (conch::chan-read-into chan buf 0 n)
               (%t4h-desk (lambda () (%pcu-write file from buf n)))
               (incf at n)))
    (loop for s from 0 below bytes by 1048576                    ; read back: the sum the sender compares
          do (let ((s s)) (%t4h-desk (lambda () (loop for q from s below (min bytes (+ s 1048576)) by 32768
                                                      do (let ((n (min 32768 (- bytes q))))
                                                           (%pcl-fat-read (+ (second file) (floor q 512)) (ceiling n 512))
                                                           (loop for i fixnum from 0 below n do (setq a (+ a (mem-ref (+ #x30000 i) :u8)) b (+ b a)))
                                                           (setq a (mod a 65521) b (mod b 65521))))))))
    (%t4h-desk (lambda () (%pcu-size file bytes)))
    (%t4h-say chan "~A: ~D bytes, adler32 ~D, ~D s~%" name bytes (+ (* 65536 b) a) (round (- (get-internal-real-time) t0) internal-time-units-per-second))
    0))
(defun %pcl-make-state (chan)
  (let ((old (%t4h-desk (lambda () (%pcl-file :linux-files)))))
    (if (and old (> (fourth old) 0))
        (%t4h-say chan "LINUX.DAT is there: ~D bytes, left as it is~%" (fourth old))
        (let ((file (%pcl-place :linux-files 268435456)))
          (loop for s from 0 below 524288 by 2048
                do (let ((s s)) (%t4h-desk (lambda () (dotimes (i 8192) (setf (mem-ref (+ #x30000 (* 4 i)) :u32) 0))
                                             (dotimes (k 32) (%pcl-fat-write (+ (second file) s (* 64 k)) 64))))))
          (%t4h-desk (lambda () (%pcl-fat-sync) (%pcu-size file 268435456)))
          (%t4h-say chan "LINUX.DAT: made, 268435456 bytes~%"))))
  0)
(defun %pcl-make-store (chan &optional (n "2048"))
  (let ((mb (parse-integer n)) (old (%t4h-desk (lambda () (%pcl-file :linux-store)))))
    (cond ((and old (> (fourth old) 0)) (%t4h-say chan "LINUX.STO is there: ~D bytes, left as it is~%" (fourth old)))
          ((not (<= 64 mb 4000)) (error "64 to 4000 MB"))
          (t (let* ((file (%pcl-place :linux-store (* mb 1048576))) (bytes (min (* mb 1048576) (* 512 (third file)))))
               (%t4h-desk (lambda ()                               ; its first page says that it is a store: none yet
                            (dotimes (i 8192) (setf (mem-ref (+ #x30000 (* 4 i)) :u32) 0))
                            (%pcl-fat-write (second file) 64) (%pcl-fat-sync) (%pcu-size file bytes)))
               (%t4h-desk (lambda () (mapc '%pcl-menu-now *pcl-spaces*)))          ; now there can be more of them
               (%t4h-say chan "LINUX.STO: made, ~D bytes~:[~;; used from the desk's next start on~]~%" bytes *pcl-at*)))))
  0)
(defun %pcl-ssh-put (chan &optional (n "0")) (%pcl-put-archive chan (parse-integer n) :linux-programs "LINUX.IMG"))
(defun %pcl-ssh-put-windows (chan &optional (n "0")) (%pcl-put-archive chan (parse-integer n) :windows-programs "WINDOWS.IMG"))
(defun %pcl-ssh-put-android (chan &optional (n "0")) (%pcl-put-archive chan (parse-integer n) :android-programs "ANDROID.IMG"))
(dolist (c '(("put-linux" . %pcl-ssh-put) ("put-windows" . %pcl-ssh-put-windows) ("put-android" . %pcl-ssh-put-android) ("make-state" . %pcl-make-state) ("make-store" . %pcl-make-store)))
  (setq *t4h-commands* (cons c (remove (car c) *t4h-commands* :key #'car :test #'string=))))

;;; ---- memory and files --------------------------------------------------------------------------------
(defun %pcl-pool-mb ()
  "MB for the programs of all environments: the setting's, and what a whole Android wants besides, if there is one."
  (+ (getf (pcs-set (first *pcl-spaces*)) :mb) (if (and *pcl-store* (%pcl-desk (lambda () (%pcl-file :android-programs)))) 3072 0)))
(defun %pcl-memory (bytes)
  "Room for archives of BYTES at the top of the largest free RAM above 4 GB, and the programs' memory below
   it: the archives' address.  pc-nv.lisp takes its 256 MB from the bottom."
  (let ((lo 0) (hi 0) (mb #x100000))
    (dolist (r (%pc-memmap))
      (destructuring-bind (type a b) r
        (when (= type 7) (let ((a (max a (ash 1 32)))) (when (> (- b a) (- hi lo)) (setq lo a hi b))))))
    (let* ((big (* 2 mb)) (top (* big (floor hi big))) (at (- top (* big (ceiling bytes big))))
           (from (max (* big (ceiling (+ lo (* 256 mb)) big)) (- at (* mb (%pcl-pool-mb))))))
      (when (< (- at from) (* 700 mb)) (error "Linux programs need 1.5 GB of memory above the first 4: this machine has ~D MB" (floor (- hi lo) mb)))
      (setq modus-int::*sp-pool-lo* (modus-int::sp-map-ram from top) modus-int::*sp-pool-hi* at)
      at)))
(defvar *pcl-lent* nil "The desk's fonts as LINUX-LEND has them: one copy, for all environments.")
(defun %pcl-fonts ()
  "The desk's own fonts, (NAME . bytes) each."
  (append (loop for (family name) in '((:sans "Sans") (:serif "Serif") (:mono "Mono"))
                nconc (loop for (weight style what) in '((:regular :roman "Regular") (:bold :roman "Bold") (:regular :italic "Italic") (:bold :italic "BoldItalic"))
                            for f = (gethash (list family weight style) scribe::*font-cache*)
                            when (scribe::font-p f) collect (cons (format nil "Liberation~A-~A.ttf" name what) (scribe::font-data f))))
          (let ((f (gethash "Twemoji.ttf" scribe::*fallback-cache*))) (when (scribe::font-p f) (list (cons "Twemoji.ttf" (scribe::font-data f)))))))
(defun %pcl-lend (fonts at)
  "Put FONTS at the address AT."
  (setq *pcl-lent* (loop for (name . data) in fonts for n = (length data) for end = (* 4096 (ceiling n 4096))
                         do (modus-int::sp-zero (+ at (- end 4096)) 4096)
                            (loop for i from 0 below n do (setf (mem-ref (+ at i) :u8) (aref data i)))
                         collect (list name at n) do (incf at end))))
(defvar *pcl-at* nil "The archives' address, once they have one.")
(defvar *pcl-store* nil "LINUX.STO as *PCU* has it, if it was there when the first window was opened: no archive is read then, but by the page.")
(defun %pcl-prepare ()
  "Once: the memory, with a place in it for each archive on the disk."
  (when (< (t4-entropy-ready) 100) (error "this machine has not gathered enough randomness yet: move the mouse a while, then Enter"))
  (setq modus-int::*sp-entropy* (lambda (n) (modus-int::%modus-hardware-entropy n))
        modus-int::*lx-rest* '%pcl-rest)
  ;; not the ports of before a restart by force: the other side may still have those connections
  (setq *tcp-port-next* (logand (%pcl-u32) #x3FFF))
  (setq *pcl-store* (let ((f (%pcl-desk (lambda () (%pcl-file :linux-store))))) (and f (> (fourth f) 0) f)))
  (let* ((big 2097152) (rooms (mapcar (lambda (s) (let ((f (if (or *pcl-store* (pcs-droid s)) nil (%pcl-desk (lambda () (%pcl-file (pcs-archive s))))))) (if (and f (> (fourth f) 4096)) (* big (ceiling (fourth f) big)) 0))) *pcl-spaces*))
         (fonts (%pcl-fonts)) (at (%pcl-memory (reduce #'+ fonts :key (lambda (f) (* 4096 (ceiling (length (cdr f)) 4096))) :initial-value (reduce #'+ rooms)))))
    (setq *pcl-at* at)
    (loop for s in *pcl-spaces* for room in rooms when (> room 0) do (setf (pcs-at s) at) (incf at room))
    (%pcl-lend fonts at)
    (modus-int::sp-init)))
(defun %pcl-read-kept ()
  "What is kept, once."
  (unless *pcl-kept*
    (setq modus-int::*lxd-other* (%pcl-disk (%pcl-desk (lambda () (%pcl-file :linux-files))))
          modus-int::*lxs-disk* (and *pcl-store* (%pcl-disk *pcl-store*)))
    (let* ((tree (modus-int::linux-tree nil)) (kept (modus-int::linux-keep tree '("/home" "/work" "/spaces"))))
      (%pcl-line "~D files from the last time." (first kept))
      (setq *pcl-kept* tree))))

;;; With a store an environment has a whole file system of its own that stays, /spaces/KEY/system: the
;;; archive's files at first, each read when it is used, and whatever became of them.  Another archive on
;;; the disk begins it anew: programs of the one and libraries of the other would not fit together.
(defun %pcl-own (what) (format nil "/spaces/~A/~A" (string-downcase (symbol-name (pcs-key *pcl*))) what))
(defun %pcl-words (tree path)
  "The lines of the small file PATH."
  (let ((n (modus-int::lx-walk tree (modus-int::lx-parts path) t)))
    (and n (eq (modus-int::lxn-kind n) :file) (< 0 (modus-int::lxn-size n) 65536)
         (let ((s (map 'string #'code-char (modus-int::lx-node-bytes n 0 (modus-int::lxn-size n)))))
           (loop for a = 0 then (1+ b) while (< a (length s)) for b = (or (position #\Newline s :start a) (length s)) when (< a b) collect (subseq s a b))))))
(defun %pcl-read-tree (&optional anew)
  "The environment's file system; ANEW: as its archive has it, whatever it was."
  (let ((file (%pcl-desk (lambda () (%pcl-file (pcs-archive *pcl*))))) (number (if (eq :linux (%pcl-like *pcl*)) 1 2)) (system (%pcl-own "system")) (stamp (%pcl-own "stamp")) (had nil))
    (unless (and file (> (fourth file) 4096) (%pcl-desk (lambda () (%pcl-file :linux-files)))) (error "~A and LINUX.DAT are not both on this disk" (pcs-put *pcl*)))
    (setq modus-int::*lxs-bases* (cons (cons number (%pcl-disk file)) (remove number modus-int::*lxs-bases* :key #'car)))
    (%pcl-read-kept)
    (let ((is (format nil "~D ~D" (fourth file) (modus-int::linux-base-sum number))))
      (multiple-value-bind (old dir name) (modus-int::lx-walk *pcl-kept* (modus-int::lx-parts system) nil)
        (when (and old (or anew (not (equal is (first (%pcl-words *pcl-kept* stamp))))))
          (setq had (%pcl-words old "/etc/apk/world"))
          (modus-int::lx-kept :unname dir name) (remhash name (modus-int::lxn-kids dir))))
      (modus-int::linux-kept-directory *pcl-kept* (%pcl-own ""))
      (multiple-value-bind (tree new) (modus-int::linux-root *pcl-kept* system (lambda () (modus-int::linux-base number)))
        (when new
          (modus-int::linux-kept-file *pcl-kept* stamp is)
          (let ((more (set-difference had (%pcl-words tree "/etc/apk/world") :test #'equal)))
            (unless anew (when had (%pcl-line "~A is another one: the programs begin with it." (pcs-put *pcl*))))
            (when more (%pcl-line "To have again what was added:  apk add~{ ~A~}" more))))
        (%pcl-line "")
        (%pcl-files tree)
        t))))
(defun %pcl-read-programs ()
  "Half a MB more of the environment's archive; at its end, its files.  Whether that was the end."
  (when (pcs-droid *pcl*) (return-from %pcl-read-programs (%pca-read)))
  (when *pcl-store* (return-from %pcl-read-programs (%pcl-read-tree)))
  (let* ((file (%pcl-desk (lambda () (%pcl-file (pcs-archive *pcl*))))) (at (pcs-at *pcl*)) (s (pcs-got *pcl*)) (bytes (if file (fourth file) 0)) (sectors (ceiling bytes 512)))
    (when (and (null at) (> bytes 4096)) (error "~A came after the first of these windows was opened: restart the desk" (pcs-put *pcl*)))
    (unless (and at (> bytes 4096) (%pcl-desk (lambda () (%pcl-file :linux-files)))) (error "~A and LINUX.DAT are not both on this disk" (pcs-put *pcl*)))
    (when (< s sectors)
      (%pcl-desk (lambda () (%pcl-transfer :read (+ (second file) s) (min 1024 (- sectors s)) (+ at (* 512 s)))))
      (setf (pcs-got *pcl*) (setq s (min sectors (+ s 1024))))
      (let ((p (floor (* 100 s) sectors))) (when (> p (floor (* 100 (max 0 (- s 1024))) sectors)) (%pcl-say "~CReading the programs: ~D%" #\Return p))))
    (when (>= s sectors)
      (modus-int::sp-zero (+ at bytes) (- (* 4096 (ceiling bytes 4096)) bytes))
      (%pcl-read-kept)
      (%pcl-line "") (%pcl-files) t)))
(defun %pcl-files (&optional tree)
  "The environment's tree: its archive's files, or TREE, and in it the directories that are kept."
  (let ((tree (or tree (modus-int::linux-tree (modus-int::linux-archive (pcs-at *pcl*))))))
    (loop for (path . at) in (pcs-shares *pcl*) do (modus-int::linux-share tree path *pcl-kept* at))
    (when *pcl-lent* (modus-int::linux-lend tree "/usr/share/fonts/modus" *pcl-lent*))
    (modus-int::linux-directory tree "/run/modus" #o700)                  ; where the windows' server is, and the bus
    (modus-int::linux-directory tree "/run/dbus" #o755)
    (setq *pcl-tree* tree)))

;;; ---- the thread --------------------------------------------------------------------------------------
(defun %pcl-rest (ns)
  "Nothing in the programs can go on, for NS so far: sleep, longer the longer it lasts, but
   look at once at a key, and not past what they have the clock wake them for."
  (let ((end (cond ((< ns 50000000) 1) ((< ns 1000000000) 4) (t 10))))
    (loop repeat end until (or modus-int::*lx-stop* (>= (modus-int::lx-ns nil) modus-int::*lx-soon*) (some (lambda (s) (some (lambda (c) (or (pcc-keys c) (pcc-size c))) (pcs-consoles s))) *pcl-spaces*) (modus-int::wl-news-p) (modus-int::android-news-p) modus-int::*db-news* modus-int::*snd-news*) do (modus-int::%sleep-ms 1))))
(defun %pcl-past-p ()
  "Whether there is a conversation to go on with."
  (let ((n (modus-int::lx-walk *pcl-tree* (modus-int::lx-parts "/home/.claude/projects/-work") nil)))
    (and n (modus-int::lxn-kids n)
         (loop for k being the hash-keys of (modus-int::lxn-kids n)
               thereis (and (> (length k) 6) (string= ".jsonl" (subseq k (- (length k) 6))))))))
(defvar *pcl-env* nil "More of the programs' environment, NAME=VALUE each, for a test.")
(defvar *pcl-net* nil "In place of the desk's network, for a test.")
(defun %pcl-under-p (name)
  "Whether NAME is one of the settings' hosts, or a subdomain of one."
  (some (lambda (h) (let ((at (- (length name) (length h)))) (and (>= at 0) (string= h (subseq name at)) (or (= at 0) (char= #\. (char name (- at 1)))))))
        (%pcl-get :hosts)))
(defun %pcl-net ()
  "The environment's network, one for all its programs: (values NET LOOK).  LOOK makes it what the settings are now, which
   may have changed since the programs started, and answers NIL when their proxy cannot be found: nobody is reached then."
  (let* ((s *pcl*) (made 0) (way (modus-int::make-pclway)) (whom nil) (net nil) (proxy :none) (hosts :none) (tried nil))
    (labels ((address (h)                                    ; its addresses.  Behind a proxy, which asks for itself, one that stands for it
               (if (modus-int::pcy-proxy way) (list (+ #xC6120000 (incf made)))
                   (let ((last (assoc h tried :test #'string=)) (now (get-internal-real-time)))
                     (unless (and last (< (- now (cdr last)) (* 10 internal-time-units-per-second)))       ; nobody waits for the same answer again and again
                       (let ((l (handler-case (if last (let ((ip (modus-int::bare-dns-lookup h :timeout-ms 1000))) (and ip (list ip))) (modus-int::%pcl-resolve h)) (error () nil))))
                         (setq tried (remove last tried))
                         (if l (setf (pcs-lost s) (remove h (pcs-lost s) :test #'string=))
                             (progn (push (cons h (get-internal-real-time)) tried) (when (member h (%pcl-get :hosts) :test #'string=) (pushnew h (pcs-lost s) :test #'string=))))
                         l)))))
             (use (p)
               (setq hosts :none tried nil)
               (setf (pcs-lost s) nil (modus-int::lxw-hosts whom) nil (modus-int::pcy-said way) nil (modus-int::pcy-proxy way) nil)
               (let ((parts (%pcl-proxy-parts p)))
                 (cond ((null p) (setq proxy nil))
                       (parts (let ((ip (or (%pcl-quad (first parts)) (handler-case (first (modus-int::%pcl-resolve (first parts))) (error () nil)))))
                            (if ip (setf proxy p (modus-int::pcy-proxy way) (list ip (second parts) (and (third parts) (%pcl-base64 (third parts)))))
                                (setf proxy :none (modus-int::pcy-said way) "nothing, it has no address")))))))
             (look ()
               (let ((*pcl* s))
                 (unless (equal proxy (%pcl-get :proxy)) (use (%pcl-get :proxy)))
                 (let ((want (%pcl-get :hosts)) (now (modus-int::lxw-hosts whom)))
                   (cond ((eq proxy :none) nil)
                         ((equal hosts want) t)
                         (t (setq hosts want)
                            (setf (pcs-lost s) (remove-if-not (lambda (h) (member h want :test #'string=)) (pcs-lost s))
                                  ;; all but the usual ones, and one without an address, are looked up when a program wants them
                                  (modus-int::lxw-hosts whom)
                                  (append (loop for h in want for x = (or (assoc h now :test #'string=) (and (member h (pcs-hosts s) :test #'string=) (cons h (address h)))) when (cdr x) collect x)
                                          (remove-if-not (lambda (x) (and (%pcl-under-p (car x)) (not (member (car x) want :test #'string=)))) now)))
                            t))))))
      (multiple-value-setq (net whom) (modus-int::linux-outside nil :connect (lambda (f ip port) (modus-int::%pcl-connect f ip port way)) :resolve (lambda (h) (declare (ignore h)) nil)))
      (setf (modus-int::pcy-net way) whom (pcs-way s) way (pcs-lost s) nil
            (modus-int::lxw-more whom) (lambda (name) (let ((*pcl* s)) (and (%pcl-host-p name) (%pcl-under-p name) (< (length (modus-int::lxw-hosts whom)) 2000) (address name)))))
      (values (lambda (f ip port) (and (look) (funcall net f ip port))) #'look))))

;;; ---- what is installed ---------------------------------------------------------------------------------
;;; A package with a program for a desk has a file about it, NAME.desktop: what it is called, and how it is
;;; started.  Those programs are in the desk's menu of the environment, with nothing more to do.  Packages are
;;; not believed: a name is cut to what a menu can have, and stands among those of its own environment.
(defun %pcl-shown (s most)
  "The text S, bytes of UTF-8, as a menu or a plate can have it."
  (let ((s (string-trim " " (remove-if-not (lambda (c) (< 31 (char-code c) #x250)) (%pcq-see s))))) (subseq s 0 (min most (length s)))))
(defun %pcl-desktop-sum (node &optional (depth 0))
  "Another number when something in the directory NODE is another."
  (let ((sum 0))
    (when (and node (modus-int::lxn-kids node) (< depth 5))
      (loop for n being the hash-values of (modus-int::lxn-kids node)
            do (setq sum (logand #xFFFFFFFFFFF (+ sum 1 (modus-int::lxn-mtime n) (* 7 (modus-int::lxn-size n)) (if (modus-int::lxn-kids n) (%pcl-desktop-sum n (1+ depth)) 0))))))
    sum))
(defun %pcl-desktop-paths (dir &optional (depth 0))
  "The .desktop files in DIR and below, 300 at most."
  (let ((node (modus-int::lx-walk *pcl-tree* (modus-int::lx-parts dir) t)) (l nil))
    (when (and node (modus-int::lxn-kids node) (< depth 5))
      (loop for k being the hash-keys of (modus-int::lxn-kids node) using (hash-value n)
            for path = (concatenate 'string dir "/" k) while (< (length l) 300)
            do (cond ((modus-int::lxn-kids n) (setq l (append (%pcl-desktop-paths path (1+ depth)) l)))
                     ((and (> (length k) 8) (string= ".desktop" (subseq k (- (length k) 8)))) (push path l)))))
    l))
(defun %pcl-exec-words (s name)
  "The words of an Exec line as the Desktop Entry Specification has them, without what stands for files to open."
  (let ((plain (with-output-to-string (o)                   ; a string's own escapes come first
                 (loop with i = 0 while (< i (length s))
                       do (let ((c (char s i)) (d (and (< (1+ i) (length s)) (char s (1+ i)))))
                            (cond ((and (char= c #\\) d) (write-char (case d (#\s #\Space) (#\n #\Newline) (#\t (code-char 9)) (#\r #\Return) (t d)) o) (unless (find d "sntr\\") (write-char c o)) (incf i 2))
                                  (t (write-char c o) (incf i)))))))
        (l nil) (word nil) (some nil) (quoted nil) (i 0))
    (flet ((done () (when some (push (coerce (reverse word) 'string) l)) (setq word nil some nil)))
      (loop while (< i (length plain))
            do (let ((c (char plain i)) (d (and (< (1+ i) (length plain)) (char plain (1+ i)))))
                 (cond ((and (char= c #\\) d) (push d word) (setq some t) (incf i))
                       ((char= c #\") (setq quoted (not quoted) some t))
                       ((and (not quoted) (find c '(#\Space #\Newline #\Return))) (done))
                       ((and (char= c #\%) d)
                        (case d (#\% (push d word) (setq some t)) (#\c (setq some t) (loop for x across name do (push x word))))
                        (incf i))
                       (t (push c word) (setq some t)))
                 (incf i)))
      (done))
    (and (not quoted) (nreverse l))))
(defun %pcl-program-path (name)
  "Where the program NAME is, or NIL."
  (flet ((there (path) (let ((n (modus-int::lx-walk *pcl-tree* (modus-int::lx-parts path) t))) (and n (eq :file (modus-int::lxn-kind n)) path))))
    (cond ((string= name "") nil) ((char= #\/ (char name 0)) (there name))
          (t (some (lambda (d) (there (concatenate 'string d "/" name))) '("/usr/local/bin" "/usr/bin" "/bin" "/usr/local/sbin" "/usr/sbin" "/sbin"))))))
(defun %pcl-desktop (path key)
  "What the .desktop file PATH says: an entry like those of PCS-PROGRAMS; or NIL, it is not for a menu; or :LATER, its program is not there."
  (let ((l nil) (in nil))
    (dolist (line (%pcl-words *pcl-tree* path))
      (cond ((char= #\[ (char line 0)) (setq in (string= "[Desktop Entry]" (string-right-trim '(#\Space #\Return) line))))
            ((and in (char/= #\# (char line 0)))
             (let ((at (position #\= line))) (when at (push (cons (string-right-trim " " (subseq line 0 at)) (string-trim '(#\Space #\Return) (subseq line (1+ at)))) l))))))
    (flet ((says (k) (cdr (assoc k l :test #'string=))) (yes (k) (equal "true" (cdr (assoc k l :test #'string=)))))
      (when (and (equal "Application" (says "Type")) (says "Name") (says "Exec") (not (yes "NoDisplay")) (not (yes "Hidden")) (null (says "OnlyShowIn")))
        (let* ((name (%pcl-shown (says "Name") 40)) (words (%pcl-exec-words (says "Exec") (says "Name"))) (program (and words (%pcl-program-path (first words)))))
          (cond ((or (string= name "") (null words) (> (length words) 40)) nil)
                ((or (null program) (and (says "TryExec") (null (%pcl-program-path (says "TryExec"))))) :later)
                (t (list* key name (if (yes "Terminal") :console :window) program (rest words)))))))))
(defun %pcl-apps ()
  "On the programs' thread: what is installed now; and whether all was there."
  (let ((seen nil) (l nil) (whole t))
    (dolist (dir '("/home/.local/share/applications" "/usr/local/share/applications" "/usr/share/applications"))      ; the first with a name has it
      (dolist (path (%pcl-desktop-paths dir))
        (let ((key (substitute #\- #\/ (subseq path (1+ (length dir))))))
          (unless (member key seen :test #'string=)
            (push key seen)
            (let ((e (handler-case (%pcl-desktop path key) (error () nil)))) (case e ((nil)) (:later (setq whole nil)) (t (push e l))))))))
    (values (sort l (lambda (a b) (string-lessp (second a) (second b)))) whole)))
(defun %pcl-look-for-apps ()
  "The desk's menu follows the environment's files."
  (when (and (eq :up (pcs-state *pcl*)) (pcs-droid *pcl*)) (%pca-turn))
  (when (and (eq :up (pcs-state *pcl*)) (not (pcs-droid *pcl*)))
    (let* ((s *pcl*) (sum (loop for d in '("/home/.local/share/applications" "/usr/local/share/applications" "/usr/share/applications") for i from 1
                                sum (* i (%pcl-desktop-sum (modus-int::lx-walk *pcl-tree* (modus-int::lx-parts d) t))))))
      (unless (eql sum (pcs-sum s))
        (multiple-value-bind (apps whole) (%pcl-apps)
          ;; a package comes a file at a time, its program after the word of it: look again, for a while
          (if (or whole (>= (pcs-looks s) 20)) (setf (pcs-sum s) sum (pcs-looks s) 0) (setf (pcs-sum s) nil (pcs-looks s) (1+ (pcs-looks s))))
          (unless (equal apps (pcs-apps s))
            (%pcl-desk (lambda () (setf (pcs-apps s) apps) (t4-setting-keep (%pcl-apps-key s) apps) (%pcl-menu-now s)))))))))
(defun %pcl-apps-key (s) (intern (concatenate 'string (symbol-name (pcs-key s)) "-APPS") :keyword))
(defparameter *pcl-tweaks* '(("chromium" "--ozone-platform=wayland" "--no-sandbox" "--disable-gpu" "--disable-dev-shm-usage"))
  "What programs need to be told here: (how the program's name begins . more arguments).")

;;; ---- programs come and go ------------------------------------------------------------------------------
(defun %pcl-session ()
  "What the environment's programs live in, from its first to a :NEXT."
  (%pcl-wayland *kiln-desk*)
  (setq modus-int::*snd-host* (and glass.desk::*media-mixer* '%pcq-sound))      ; no speaker, no sound
  (setf (pcs-net *pcl*) nil (pcs-sum *pcl*) nil (pcs-looks *pcl*) 0)
  (if (pcs-droid *pcl*) (%pca-session) (setq *pcl-linux* (modus-int::linux-session *pcl-tree*))))
(defun %pcl-run (program &rest how)
  "Start PROGRAM, an entry of the menu's: its first process."
  (let ((s *pcl*) (path (fourth program)))
    (unless (or *pcl-net* (pcs-net s)) (setf (pcs-net s) (multiple-value-list (%pcl-net))))
    (when (and (pcs-net s) (null (funcall (second (pcs-net s))))) (error "no address for the proxy, ~A" (first (%pcl-proxy-parts (%pcl-get :proxy)))))
    ;; the others are of use without a network
    (when (and (eq (first program) :claude) (pcs-net s) *pcl-lost* (every (lambda (h) (member h *pcl-lost* :test #'string=)) (intersection *pcl-hosts* (%pcl-get :hosts) :test #'string=))) (error "no address for ~A: is the network up?" (first *pcl-lost*)))
    (apply #'modus-int::linux-add *pcl-linux* path
           (append (cddddr program)
                   (rest (find-if (lambda (x) (let* ((name (subseq path (1+ (or (position #\/ path :from-end t) -1)))) (n (length (first x)))) (and (>= (length name) n) (string= (first x) (subseq name 0 n))))) *pcl-tweaks*))
                   (getf how :more))
           :cwd (pcs-cwd s) :limit 1000 :net (or *pcl-net* (first (pcs-net s))) (if (getf how :tty) :tty :out) (or (getf how :tty) (getf how :out))
           :env (append *pcl-env* (pcs-env s) '("XDG_RUNTIME_DIR=/run/modus" "WAYLAND_DISPLAY=wayland-0" "XDG_SESSION_TYPE=wayland" "ELECTRON_OZONE_PLATFORM_HINT=wayland" "DBUS_SESSION_BUS_ADDRESS=unix:path=/run/modus/bus"
                                                "PULSE_SERVER=unix:/run/modus/pulse" "PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin" "HOME=/home"
                                                "TERM=xterm-256color" "COLORTERM=truecolor" "FORCE_COLOR=3" "LANG=C.UTF-8"))
           nil)))
(defun %pcl-start ()
  "Start the program of the console at hand."
  (let* ((c *pcl-con*) (program (pcc-program c)) (pixels (%pcl-pixels))
         (past (setf (pcc-went-on c) (and (eq (first program) :claude) (pcc-past c) (%pcl-past-p)))))
    (setf (glass-term::terminal-title (pcc-tm c)) nil (pcc-used c) nil (pcc-since c) (get-internal-real-time)
          (pcc-lx c) (%pcl-run program :more (if past (list "--continue") nil)
                               :tty (list (glass-term::terminal-cols (pcc-tm c)) (glass-term::terminal-rows (pcc-tm c))
                                          (lambda () (%pcl-with (c) (%pcl-read))) (lambda (v) (%pcl-with (c) (%pcl-write v))) (first pixels) (second pixels)))
          (pcc-state c) :run)))
(defun %pcl-start-guest (program)
  "Start a program that has windows of its own."
  (let ((g (make-pclguest :program program)))
    (handler-case
        (progn
          (setf (pcg-lx g) (%pcl-run program :out (lambda (v) (setf (pcg-said g) (let ((all (concatenate '(vector (unsigned-byte 8)) (pcg-said g) v))) (subseq all (max 0 (- (length all) 4000))))) (length v))))
          (push g (pcs-guests *pcl*)))
      (error (e) (let ((why (or (ignore-errors (princ-to-string e)) "an error"))) (%pcl-sorry program why))))))
(defun %pcl-sorry (program why)
  (let ((text (format nil "~A: ~A does not run: ~A" (pcs-name *pcl*) (second program) why))) (t4-log "~A" text) (%pcl-desk (lambda () (%pcl-word text 12)))))
(defun %pcl-guest-ended (g how)
  (setf (pcs-guests *pcl*) (remove g (pcs-guests *pcl*)))
  (t4-log "~A: ~A ended: ~S" (pcs-name *pcl*) (second (pcg-program g)) how)
  (if (equal how '(:exit 0)) (%pcl-desk (lambda () (%pcl-word nil)))
    (let* ((said (map 'string #'code-char (pcg-said g))) (end (position-if (lambda (c) (< 32 (char-code c) 127)) said :from-end t))
           (last (and end (subseq said (let ((p (position #\Newline said :end end :from-end t))) (if p (1+ p) 0)) (1+ end)))))
      (loop for a = 0 then (1+ b) for b = (and (< a (length said)) (or (position #\Newline said :start a) (length said))) while b
            when (< a b) do (t4-log "  ~A" (%pcl-shown (subseq said a b) 200)))
      (%pcl-sorry (pcg-program g) (if last (%pcl-shown last 80) (format nil "it ended, ~S" (second how)))))))
(defun %pcl-paths (&rest dirs)
  "The paths of all that is in DIRS."
  (loop for d in dirs for n = (modus-int::lx-walk *pcl-tree* (modus-int::lx-parts d) nil)
        nconc (when (and n (modus-int::lxn-kids n))
                (loop for k being the hash-keys of (modus-int::lxn-kids n) collect (concatenate 'string d "/" k)))))
(defun %pcl-own-shares () "The directories that are kept, but those that are another's too." (set-difference (mapcar #'car (pcs-shares *pcl*)) (%pcl-shared *pcl*) :test #'equal))
(defun %pcl-remove (s)
  "On the programs' thread, none of S's running: the environment S and all that was kept of it are no more."
  (%pcl-desk (lambda () (%pcl-word (format nil "Removing ~A and its files..." (pcs-name s)) 600)))
  (modus-int::linux-forget *pcl-kept* (list (concatenate 'string "/spaces/" (string-downcase (symbol-name (pcs-key s))))))
  (%pcl-desk (lambda ()
               (setq *pcl-spaces* (remove s *pcl-spaces*))
               (%pcl-keep-spaces) (t4-setting-keep (pcs-key s) nil) (t4-setting-keep (%pcl-apps-key s) nil)
               (dolist (c (pcs-consoles s)) (setf (pcc-state c) :over) (let ((w (%pcl-window-of c))) (when w (glass.wm::wm-close *kiln-desk* w))))
               (setf (pcs-consoles s) nil (pcs-tree s) nil (pcs-state s) nil (pcs-menu s) nil (pcs-starts s) nil (glass.wm::wm-actions *kiln-desk*) (remove (pcs-name s) (glass.wm::wm-actions *kiln-desk*) :key #'car :test #'string=))
               (%pcl-word (format nil "~A is no more." (pcs-name s))))))
(defun %pcl-chore (what)
  "On the programs' thread, none of this environment's running: what the settings asked for."
  (when (member what '(:sign-out :erase))
    (%pcl-say "~C[2J~C[H" (code-char 27) (code-char 27))
    (%pcl-line (if (eq what :erase) "Erasing ~{~A~^ and ~}~A..." "Erasing the login...") (%pcl-own-shares) (if *pcl-store* ", and programs that were added" ""))
    (modus-int::linux-forget *pcl-tree*
      (if (eq what :erase) (apply #'%pcl-paths (%pcl-own-shares))
          ;; where Claude Code keeps it, or a key made with it
          (cons "/home/.claude/.credentials.json"
                (remove-if-not (lambda (p) (search "/.claude.json" p)) (%pcl-paths "/home" "/home/.claude" "/home/.claude/backups")))))
    (when (eq what :erase) (cond ((pcs-droid *pcl*) (%pca-erase)) (*pcl-store* (%pcl-read-tree t)) (t (%pcl-files))))                                  ; as it was at first
    (%pcl-line "Done.")))
(defun %pcl-calm ()
  "The screen of the console at hand as a program finds it, whatever the last one made of it."
  (%pcl-say "~C[?1049l~C[?25h~C[?1000l~C[?1002l~C[?1003l~C[?1006l~C[?2004l~C[0m" #1=(code-char 27) #1# #1# #1# #1# #1# #1# #1#))
(defun %pcl-all-over ()
  "End everything in the environment."
  (when *pcl-linux* (let ((lx (shiftf *pcl-linux* nil))) (modus-int::linux-stop lx) (modus-int::db-forget lx)))
  (%pca-over *pcl*)
  (setf (pcs-guests *pcl*) nil)
  (dolist (c (pcs-consoles *pcl*)) (setf (pcc-lx c) nil) (%pcl-with (c) (%pcl-calm) (%pcl-line ""))))
(defun %pcl-ended (how)
  "The program of the console at hand ended: what now?"
  (let* ((c *pcl-con*) (program (pcc-program c)) (claude (eq (first program) :claude)) (ran (- (get-internal-real-time) (pcc-since c))))
    (setf (pcc-lx c) nil)
    (%pcl-calm)
    (t4-log "~A: ~A ended: ~S" (pcs-name *pcl*) (second program) how)
    (cond ((and (pcc-went-on c) (not (equal how '(:exit 0))) (< ran (* 5 internal-time-units-per-second)))
           (setf (pcc-past c) nil (pcc-state c) :start))                  ; nothing to go on with after all
          ((and (not claude) (if (eq (first program) :shell) (integerp (second how)) (equal how '(:exit 0))) (or (pcc-used c) (> ran (* 2 internal-time-units-per-second))))
           (%pcl-gone c))                                                 ; whoever ends a shell is done with its window too
          (t (%pcl-line "")
             (%pcl-line "~A ended~:[: ~S~;.~*~]  Enter: ~:[start it again.~;go on.  N: a new conversation.~]" (second program) (equal how '(:exit 0)) (second how) claude)
             (setf (pcc-state c) :ask)
             (%pcl-desk (lambda () (if (%pcl-window-of c) (%pcl-menu-now *pcl*) (%pcl-drop c))))))))
(defun %pcl-gone (c)
  "The console C is over, with its window."
  (setf (pcc-state c) :over)
  (%pcl-desk (lambda ()
               (let ((w (%pcl-window-of c)) (desk *kiln-desk*))
                 (%pcl-drop c)
                 (when w (let ((keys (eq w (glass.wm::wm-focus desk)))) (glass.wm::wm-close desk w) (when keys (%pcl-keys-back desk (pcs-name *pcl*)))))))))
(defun %pcl-over (lx how)
  "LX, whom the desk started, ended, or a whole session did."
  (let* ((*pcl* (or (find (modus-int::lx-top lx) *pcl-spaces* :key #'pcs-linux) (return-from %pcl-over nil))) (c (find lx (pcs-consoles *pcl*) :key #'pcc-lx)) (g (find lx (pcs-guests *pcl*) :key #'pcg-lx)))
    (cond (c (%pcl-with (c) (%pcl-ended how)))
          (g (%pcl-guest-ended g how))
          ((eq lx *pcl-linux*)
           (%pcl-all-over) (dolist (c (pcs-consoles *pcl*)) (setf (pcc-state c) :start))
           (t4-log "~A: all ended: ~S" (pcs-name *pcl*) how)
           (%pcl-line "") (%pcl-line "All programs ended: ~S  Enter: once more." (second how))
           (setf (pcs-state *pcl*) :sorry)))))
(defun %pcl-console-step (c)
  "On the programs' thread: what the console C wants.  Its state: :START; :RUN; :ASK, its program ended, and a key starts
   it again; :SORRY, something was wrong, and a key tries it again; :END, its window was closed and nothing was at work in it."
  (%pcl-with (c)
    (handler-case
        (case (pcc-state c)
          (:start (%pcl-start) (%pcl-desk (lambda () (%pcl-menu-now *pcl*))))
          (:ask (let ((typed (%pcl-typed))) (setf (pcc-past c) (not (and typed (char-equal #\n (char typed 0)))) (pcc-state c) :start)))
          (:sorry (%pcl-typed) (setf (pcc-state c) :start))
          (:end (when (pcc-lx c) (modus-int::linux-end (shiftf (pcc-lx c) nil))) (%pcl-gone c)))
      (error (e)
        (t4-log "~A: ~A" (pcs-name *pcl*) e)
        (when (pcc-lx c) (ignore-errors (modus-int::linux-end (pcc-lx c))) (setf (pcc-lx c) nil))
        (%pcl-line "~A" (or (ignore-errors (princ-to-string e)) "an error"))
        (%pcl-line "Enter: once more.")
        (setf (pcc-state c) :sorry)))))
(defun %pcl-step ()
  "On the programs' thread: what the environment wants, or a part of it that takes a moment.  Its state: :NEW, nothing is there
   yet; :READ, its archive is being read; :UP, programs come and go; :SORRY, something was wrong, and a key in one of its
   consoles, or another program chosen, tries it again."
  (let ((s *pcl*))
    (handler-case
        (ecase (pcs-state s)
          (:new (unless *pcl-at* (%pcl-prepare)) (setf (pcs-got s) 0 (pcs-state s) :read))
          (:read (when (%pcl-read-programs) (%pcl-session) (setf (pcs-state s) :up)))
          (:up (let ((next (shiftf (pcs-next s) nil)))
                 (when (eq next :remove) (%pcl-all-over) (%pcl-remove s) (return-from %pcl-step nil))
                 (when next
                   (%pcl-all-over) (%pcl-chore next) (%pcl-session)
                   (dolist (c (pcs-consoles s)) (unless (eq :over (pcc-state c)) (setf (pcc-past c) t (pcc-state c) :start)))))
               (let ((l (%pcl-locked (shiftf (pcs-starts s) nil)))) (dolist (p l) (unless (eq :screen (third p)) (%pcl-start-guest p))))
               (when (%pca-wants-p s) (%pca-step))
               (dolist (c (pcs-consoles s)) (when (%pcl-console-wants-p c) (%pcl-console-step c))))
          (:sorry (dolist (c (pcs-consoles s)) (setf (pcc-keys c) nil))
                  (when (and *pcl-tree* (null *pcl-linux*)) (%pcl-session))
                  (setf (pcs-state s) (if *pcl-tree* :up :new))))
      (error (e)
        (let ((why (or (ignore-errors (princ-to-string e)) "an error")))
          (t4-log "~A: ~A" (pcs-name s) why) (setf (pcs-why s) why)
          (ignore-errors (%pcl-all-over))
          (%pcl-locked (setf (pcs-starts s) nil))
          (dolist (c (pcs-consoles s)) (unless (member (pcc-state c) '(:over :end)) (setf (pcc-state c) :start)))
          (%pcl-line "~A" why)
          (%pcl-line "Enter: once more.")
          (unless (pcs-consoles s) (let ((text (format nil "~A: ~A" (pcs-name s) why))) (%pcl-desk (lambda () (%pcl-word text 12)))))
          (setf (pcs-state s) :sorry))))))
(defun %pcl-main ()
  (let ((looked 0))
    (loop
      (setq modus-int::*lx-stop* nil)                                       ; %PCL-TICK sets it for as long as one wants something
      (dolist (*pcl* *pcl-spaces*) (when (%pcl-wants-p *pcl*) (%pcl-step)))
      (let ((run (loop for s in *pcl-spaces* when (and (pcs-linux s) (modus-int::lx-all (pcs-linux s))) collect (pcs-linux s))))
        (if (null run) (unless (some #'%pcl-wants-p *pcl-spaces*) (modus-int::%sleep-ms 20))
            (multiple-value-bind (lx how) (modus-int::linux-go-on run :seconds 3)
              (when lx
                (handler-case (%pcl-over lx how)
                  (error (e) (t4-log "programs: ~A" e)))))))
      (when (> (- (get-internal-real-time) looked) (* 3 internal-time-units-per-second))
        (dolist (*pcl* *pcl-spaces*) (handler-case (%pcl-look-for-apps) (error (e) (t4-log "~A: its menu: ~A" (pcs-name *pcl*) e))))
        (setq looked (get-internal-real-time))))))

;;; ---- the settings, on the window's other side --------------------------------------------------------
;; as t420-settings.lisp has them
(define-symbol-macro +t4s-bg+ (glass:look :paper))
(define-symbol-macro +t4s-ink+ (glass:look :ink))
(define-symbol-macro +t4s-dim+ (glass:look :dim))
(define-symbol-macro +t4s-accent+ (glass:look :good))
(defun %pcl-refused ()
  "Up to three hosts the program asked for by name and may not reach, the latest first."
  (let ((l nil))
    (loop for x in (and (pcs-way *pcl*) (modus-int::lxw-log (modus-int::pcy-net (pcs-way *pcl*)))) for n from 0 below 500
          do (when (and (eq (car x) :name) (%pcl-host-p (second x)) (not (%pcl-under-p (second x))))
               (pushnew (second x) l :test #'string=)))
    (let ((l (nreverse l))) (subseq l 0 (min 3 (length l))))))
(defun %pcl-state ()
  "One line about what runs, and one about how much."
  (let* ((s *pcl*) (lx *pcl-linux*) (names (append (loop for c in (reverse (pcs-consoles s)) when (pcc-lx c) collect (second (pcc-program c))) (mapcar (lambda (g) (second (pcg-program g))) (reverse (pcs-guests s))))))
    (if (or (null lx) (null (modus-int::lx-all lx))) (values "nothing runs" "")
        (let ((all (modus-int::lx-all lx)))
          (values (if names (format nil "~{~A~^, ~}" names) "what was started by others")
                  (format nil "~D process~:*~[~;~:;es~], ~D MB" (length all) (ash (loop for p in all sum (or (ignore-errors (modus-int::space-used (modus-int::lx-space p))) 0)) -8)))))))
(defun %pcl-panel (done)
  "The settings: (values DRAW KEY PRESS), functions of the framebuffer, of a key and of a point.  DONE closes them."
  (let ((typed "") (proxy "") (into :host) (from 0) (sure nil) (sure-at 0) (said nil) (hits nil))
    (labels ((keep (key value) (setq said (if (%pcl-set key value) nil "Kept until this machine restarts: it has no data volume.")))
             (add (h)
               (let ((h (string-downcase (string-trim " " h))) (hosts (%pcl-get :hosts)))
                 (cond ((not (%pcl-host-p h)) (setq said "That is not a host's name, as in example.com."))
                       ((>= (length hosts) 200) (setq said "Two hundred hosts are the most."))
                       (t (setq typed "" from 1000) (keep :hosts (append (remove h hosts :test #'string=) (list h)))))))
             (use ()
               (if (%pcl-proxy-parts proxy) (progn (keep :proxy proxy) (setq proxy "" into :host))
                   (setq said "A proxy is host:port, or user:password@host:port.")))
             (sure-p (what) (and (eq sure what) (< (- (get-internal-real-time) sure-at) (* 5 internal-time-units-per-second))))
             (act (kind &optional x)
               (unless (member kind '(:sign-out :erase :restart :gone)) (setq sure nil))
               (setq said nil)
               (ecase kind
                 (:remove (keep :hosts (remove x (%pcl-get :hosts) :test #'string=)))
                 (:add (add (or x typed)))
                 (:into (setq into x))
                 (:proxy (if x (use) (keep :proxy nil)))
                 (:usual (keep :hosts (copy-list (pcs-hosts *pcl*))))
                 (:mb (keep :mb x))
                 ((:others :fine) (keep kind x))
                 (:from (setq from x))
                 ((:sign-out :erase :restart :gone)
                  (cond ((not (sure-p kind)) (setq sure kind sure-at (get-internal-real-time)))
                        ((< (- (get-internal-real-time) sure-at) (floor internal-time-units-per-second 2)))      ; a double click is not an answer
                        (t (setq *pcl-next* (if (eq kind :gone) :remove kind) sure nil) (when (eq kind :gone) (%pcl-wake *pcl*)) (funcall done))))
                 (:done (funcall done))))
             (draw (fb)
               (let ((y 16) (hosts (%pcl-get :hosts)) (linux (eq :linux (%pcl-like *pcl*))) (shared (%pcl-shared *pcl*)) (said-no (and (pcs-way *pcl*) (modus-int::pcy-said (pcs-way *pcl*)))))
                 (setq hits nil)
                 (flet ((text (x y s &key (color +t4s-ink+) bold (size 13)) (glass:fb-text fb x y s :size size :color color :font (glass:default-font bold)))
                        (button (x y label kind &key on default warn arg)
                          (let ((w (glass:button-width label)))
                            (glass:fb-button fb x y w 24 label :on on :default default :color (and warn (glass:look :bad)))
                            (push (list (list kind arg) x y w 24) hits)
                            (+ x w 8)))
                        (box (y what shown label)
                          (glass:fb-field fb 120 (- y 4) 330 24 shown :on (eq into what) :hint label)
                          (push (list (list :into what) 120 (- y 4) 330 24) hits)))
                   (glass:fb-fill fb +t4s-bg+)
                   (text 16 y "Running" :bold t)
                   (multiple-value-bind (what much) (%pcl-state)
                     (text 120 y (if (> (length what) 60) (concatenate 'string (subseq what 0 57) "...") what) :color (if (string= much "") +t4s-dim+ +t4s-ink+))
                     (text 120 (+ y 18) much :color +t4s-dim+ :size 12)
                     (unless (string= much "") (button 120 (+ y 38) (if (sure-p :restart) "Sure?  Restart all" "Restart all") :restart :warn (sure-p :restart)) (incf y 24)))
                   (incf y 46)
                   (text 16 y "Network" :bold t)
                   (when (> (length hosts) 8)                       ; eight at a time
                     (setq from (max 0 (min from (- (length hosts) 8))))
                     (text 120 y (format nil "~D to ~D of ~D" (1+ from) (+ from 8) (length hosts)) :color +t4s-dim+ :size 12)
                     (let ((x 460)) (when (plusp from) (setq x (button x (- y 4) "Earlier" :from :arg (max 0 (- from 8))))) (when (< (+ from 8) (length hosts)) (button x (- y 4) "Later" :from :arg (+ from 8))))
                     (incf y 28))
                   (dolist (h (if (> (length hosts) 8) (subseq hosts from (+ from 8)) hosts))
                     (text 120 y h :color (if (member h *pcl-lost* :test #'string=) (glass:look :busy) +t4s-ink+))
                     (when (member h *pcl-lost* :test #'string=)
                       (text (+ 130 (glass:text-width h :size 13 :font (glass:default-font nil))) (+ y 1) "no address found" :color (glass:look :busy) :size 11))
                     (button 460 (- y 4) "Remove" :remove :arg h)
                     (incf y 28))
                   (unless hosts (text 120 y "none: the programs are offline" :color +t4s-dim+) (incf y 28))
                   (box y :host typed "a host to add")
                   (let ((x (button 460 (- y 4) "Add" :add))) (unless (equal hosts (pcs-hosts *pcl*)) (button x (- y 4) "Usual ones" :usual)))
                   (incf y 28)
                   (text 120 y (format nil "These, by HTTPS, and nothing else, for every program in ~A, from now on." (pcs-name *pcl*)) :color +t4s-dim+ :size 11)
                   (incf y 18)
                   (let ((missing (and linux (find-if-not (lambda (h) (member h hosts :test #'string=)) *pcl-hosts*))))
                     (when missing (text 120 y (format nil "Claude Code needs ~A." missing) :color (glass:look :busy) :size 12) (incf y 18)))
                   (dolist (h (%pcl-refused))
                     (text 120 (+ y 5) (format nil "refused: ~A" (if (> (length h) 44) (concatenate 'string (subseq h 0 41) "...") h)) :color +t4s-dim+ :size 12)
                     (button 460 y "Allow" :add :arg h)
                     (incf y 28))
                   (incf y 16)
                   (text 16 y "Proxy" :bold t)
                   (let ((now (%pcl-get :proxy)))
                     (cond (now (let ((s (%pcl-hidden now))) (text 120 y (if (> (length s) 44) (concatenate 'string (subseq s 0 41) "...") s)))
                                (button 460 (- y 4) "Remove" :proxy))
                           (t (box y :proxy (%pcl-hidden proxy) "none.  host:port, or user:password@host:port") (button 460 (- y 4) "Use" :proxy :arg t)))
                     (incf y 28)
                     (cond ((and now said-no) (text 120 y (format nil "The proxy said: ~A" said-no) :color (glass:look :busy) :size 12) (incf y 18))
                           (now (text 120 y "For new connections.  The desk makes the tunnels: no program sees the proxy or its password." :color +t4s-dim+ :size 11) (incf y 18))))
                   (incf y 6)
                   (when (eq *pcl* (first *pcl-spaces*))
                     (text 16 (+ y 4) "Memory" :bold t)
                     (let ((x 120)) (dolist (mb '(1024 2048 3072)) (setq x (button x y (format nil "~D GB" (ash mb -10)) :mb :on (= mb (%pcl-get :mb)) :arg mb)))
                       (when *pcl-at* (text (+ x 6) (+ y 5) "from the desk's next start" :color +t4s-dim+ :size 11)))
                     (incf y 38))
                   (when (pcs-droid *pcl*)
                     (text 16 (+ y 4) "Install" :bold t)
                     (let ((x (button (button 120 y "No" :others :on (not (%pcl-get :others))) y "Yes" :others :on (%pcl-get :others) :arg t)))
                       (text (+ x 6) (+ y 5) "whether its applications may install others: Android asks each time" :color +t4s-dim+ :size 11))
                     (incf y 38)
                     (text 16 (+ y 4) "Drawing" :bold t)
                     (let ((x (button (button 120 y "Fast" :fine :on (not (%pcl-get :fine))) y "Fine" :fine :on (%pcl-get :fine) :arg t)))
                       (text (+ x 6) (+ y 5) "fine is twice as large and then reduced: smoother letters, half as fast.  For windows opened from now on" :color +t4s-dim+ :size 11))
                     (incf y 38))
                   (text 16 (+ y 4) "Kept" :bold t)
                   (let ((x (if (and linux (not (member "/home" shared :test #'equal))) (button 120 y (if (sure-p :sign-out) "Sure?  Sign out" "Sign out") :sign-out :warn (sure-p :sign-out)) 120)))
                     (setq x (button x y (if (sure-p :erase) "Sure?  Erase all" "Erase all") :erase :warn (sure-p :erase)))
                     (when (%pcl-added-p *pcl*) (setq x (button x y (if (sure-p :gone) "Sure?  Remove it" "Remove this space") :gone :warn (sure-p :gone))))
                     (when *pcl-tree*
                       (text (+ x 6) (+ y 5) (if *pcl-store* (format nil "all files, the disk: ~D of ~D MB" (ash (- modus-int::*lxs-size* modus-int::*lxs-free*) -8) (ash modus-int::*lxs-size* -8))
                                                         (format nil "~:[/home and C:~;/home and /work~], the disk: ~D of ~D MB" linux (ceiling modus-int::*lxd-at* 2048) (floor modus-int::*lxd-half* 2048))) :color +t4s-dim+ :size 11)))
                   (text 120 (+ y 30) (cond ((pcs-droid *pcl*) "On this disk, not encrypted.  Erasing takes what was installed too, and all it keeps.")
                                              ((not linux) "On this disk, not encrypted.  Erasing makes C: what it was at first.")
                                              (*pcl-store* "On this disk, the login too, not encrypted.  Erasing takes added programs too.")
                                              (t "On this disk, the login too, and not encrypted.  Signing out here erases it here only.")) :color +t4s-dim+ :size 11)
                   (when shared (text 120 (+ y 48) (format nil "~{~A~^ and ~} ~:[is~;are~] space/~(~A~)'s too, and not erased here." shared (rest shared) (%pcl-like *pcl*)) :color +t4s-dim+ :size 11) (incf y 18))
                   (incf y 60)
                   (let ((x (button 120 y "Done" :done :default t)))
                     (when said (text (+ x 6) (+ y 5) said :color (glass:look :busy) :size 12)))
                   (setq *pcl-hits* hits))))
             (key (down ks)
               (when down
                 (let ((now (if (eq into :host) typed proxy)))      ; no local (SETF NAME) function: Modus does not find it
                   (flet ((be (s) (if (eq into :host) (setq typed s) (setq proxy s))))
                     (cond ((= ks #xff1b) (funcall done))
                           ((= ks #xff09) (setq into (if (or (eq into :proxy) (%pcl-get :proxy)) :host :proxy)))
                           ((= ks #xff0d) (when (plusp (length now)) (if (eq into :host) (act :add) (act :proxy t))))
                           ((= ks #xff08) (when (plusp (length now)) (be (subseq now 0 (1- (length now))))))
                           ((and (< 32 ks 127) (< (length now) 253)) (be (concatenate 'string now (string (code-char ks))))))))))
             (press (x y)
               (let ((h (find-if (lambda (h) (destructuring-bind (k hx hy hw hh) h (declare (ignore k)) (and (<= hx x (+ hx hw -1)) (<= hy y (+ hy hh -1))))) hits)))
                 (when h (act (first (first h)) (second (first h)))))))
      (values #'draw #'key #'press))))

;;; ---- the window ---------------------------------------------------------------------------------------
(defun %pcl-title (settings-p)
  "The desk's word first: a program can say what it likes about itself, not whose window it is."
  (let* ((c *pcl-con*) (name (cond (settings-p :settings) (t (or (and (pcc-lx c) (glass-term::terminal-title (pcc-tm c))) :program)))))
    (unless (and (pcc-called c) (eq name (car (pcc-called c))))
      (let ((s (cond ((eq name :settings) "settings") ((stringp name) (string-trim " " (remove-if-not (lambda (c) (< 31 (char-code c) #x250)) name))) (t ""))))
        (when (string= s "") (setq s (second (pcc-program c))))
        (setf (pcc-called c) (cons name (concatenate 'string (pcs-name *pcl*) ": " (subseq s 0 (min 80 (length s))))))))
    (cdr (pcc-called c))))
(defun %pcl-wake (s)
  "On the desk's thread: S is wanted, so there is a thread for programs, and its files are read."
  (unless *pcl-lock* (setq *pcl-lock* (sb-thread:make-mutex :name "linux")))
  (unless (pcs-set s) (%pcl-settings))
  (pushnew '%pcl-tick *t4-wait-hooks*)
  (unless (pcs-state s) (setf (pcs-state s) :new))
  (unless (and *pcl-thread* (sb-thread:thread-alive-p *pcl-thread*))
    (setq *pcl-thread* (sb-thread:make-thread '%pcl-main :name "linux"))))
(defun %pcl-window-of (c) "C's window while it is open." (let ((w (pcc-surf c))) (and w (member w (glass.wm::wm-surfaces *kiln-desk*)) w)))
(defun %pcl-drop (c) (let ((s (pcc-space c))) (setf (pcc-state c) :over (pcs-consoles s) (remove c (pcs-consoles s))) (%pcl-menu-now s)))
(defun %pcl-closed (c)
  "The window of the console C was closed.  A shell in which nothing is at work is over with it, and so is what ended; the rest
   goes on, and is in the menu."
  (setf (pcc-surf c) nil)
  (cond ((member (pcc-state c) '(:ask :sorry)) (%pcl-drop c))
        ((and (eq (pcc-state c) :run) (eq :shell (first (pcc-program c))) (pcc-lx c)
              (= 1 (count (modus-int::lx-session (pcc-lx c)) (modus-int::lx-all (modus-int::lx-top (pcc-lx c))) :key #'modus-int::lx-session)))
         (setf (pcc-state c) :end))
        (t (%pcl-menu-now (pcc-space c)))))
(defun %pcl-open-window (label app width height &optional format)
  "A window of the desk's that no menu has.  It, or NIL."
  (let ((desk *kiln-desk*))
    (glass.wm:wm-register-app desk label app :width (min width (glass.wm::screen-w desk)) :height (min height (- (glass.wm::screen-h desk) 80)) :format format)
    (unwind-protect (glass.wm:wm-open desk label)
      (setf (glass.wm::wm-apps desk) (remove label (glass.wm::wm-apps desk) :key #'first :test #'equal)))))
(defun %pcl-front (w) (glass.wm::wm-raise *kiln-desk* w) (glass.wm::%focus *kiln-desk* w) w)
(defun %pcl-console (s program)
  "On the desk's thread: PROGRAM in a console.  One whose window was closed is shown again; there is one Claude Code, whose
   conversations are in one place; of the others, one more."
  (let* ((l (remove-if-not (lambda (c) (equal (first program) (first (pcc-program c)))) (pcs-consoles s))) (hidden (find-if-not #'%pcl-window-of l)) (c nil))
    (cond ((and (null hidden) l (eq (first program) :claude)) (setq c (first l)) (%pcl-front (%pcl-window-of c)))
          ((and (null hidden) (>= (length (pcs-consoles s)) 12)) (%pcl-word (format nil "~A has twelve consoles: close one first." (pcs-name s))))
          (t (setq c (or hidden (make-pclcon :space s :program program
                                             :tm (glass-term:make-terminal :cols 20 :rows 4 :ppem 15 :font (or *kiln-mono-font* (glass:default-font)) :nerd-font nil :pty 'claude-type))))
             (setf (pcc-surf c) (%pcl-open-window (concatenate 'string (pcs-name s) ": " (second program)) (%pcl-app-of c) 860 640))))
    (when c (setf (pcs-consoles s) (cons c (remove c (pcs-consoles s)))) (%pcl-menu-now s))
    c))
(defun %pcl-launch (s program)
  "On the desk's thread: start PROGRAM, an entry of the menu of S or its key."
  (let ((program (if (consp program) program (or (assoc program (append (pcs-programs s) (pcs-apps s)) :test #'equal) (error "no such program: ~A" program)))) (*pcl* s) (*pcl-con* nil))
    (%pcl-wake s)
    (case (third program)
      (:console (%pcl-console s program))
      (:screen (when (eq :sorry (pcs-state s)) (setf (pcs-starts s) (list program))) (%pca-window s))
      (:app (when (eq :sorry (pcs-state s)) (setf (pcs-starts s) (list '(nil nil :screen)))) (%pca-open-app s program))
      (t (progn (%pcl-locked (setf (pcs-starts s) (append (pcs-starts s) (list program))))
               (%pcl-word (format nil "~A: starting ~A..." (pcs-name s) (second program)) 90))))
    t))
(defun %pcl-settings-window (s) (%pcl-panel-window s (concatenate 'string (pcs-name s) ": settings") #'%pcl-panel 760 640))
(defun %pcl-panel-window (s label panel width height)
  "The window LABEL, with what PANEL draws, a function as %PCL-PANEL is, about S; raised when it is open."
  (let* ((old (find label (glass.wm::wm-surfaces *kiln-desk*) :key #'glass.wm::surf-label :test #'equal)))
    (unless (pcs-set s) (%pcl-settings))
    (if old (%pcl-front old)
        (let ((w nil))
          (setq w (%pcl-open-window label
            (lambda (fb)
              (let ((*pcl* s) (dirty t) (drawn-at 0) (held t))
                (multiple-value-bind (draw key press) (funcall panel (lambda () (when (member w (glass.wm::wm-surfaces *kiln-desk*)) (glass.wm::wm-close *kiln-desk* w))))
                  (values (lambda (down ks) (let ((*pcl* s)) (funcall key down ks) (setq dirty t)))
                          (lambda (mask x y) (cond ((not (logtest mask 1)) (setq held nil)) ((not held) (setq held t dirty t) (let ((*pcl* s)) (funcall press x y)))))
                          (lambda ()
                            (when (or dirty (> (- (get-internal-real-time) drawn-at) internal-time-units-per-second))
                              (setq dirty nil drawn-at (get-internal-real-time)) (let ((*pcl* s)) (funcall draw fb)) t))
                          nil nil (lambda (w h) (glass:fb-resize fb w h) (setq dirty t)) t nil nil nil nil (lambda () label) nil))))
            width height))))))
(defun %pcl-more-p ()
  "Whether there can be more environments than the first two: each one's files are in the store."
  (if *pcl-at* *pcl-store* (let ((f (ignore-errors (%pcl-file :linux-store)))) (and f (> (fourth f) 0)))))
(defun %pcl-keep-spaces ()
  "Whether the data volume keeps which there are."
  (t4-setting-keep :spaces (loop for s in *pcl-spaces* when (%pcl-added-p s) collect (list* (subseq (pcs-name s) 6) (%pcl-like s) (%pcl-shared s)))))
(defun %pcl-add-spaces ()
  "On the desk's thread: those that the settings have."
  (when (%pcl-more-p)
    (let ((l (t4-setting :spaces)))
      (when (listp l)
        (dolist (x l)
          (when (and (consp x) (ignore-errors (every #'stringp (cddr x))) (%pcl-space-name-p (first x)) (member (second x) '(:linux :windows))
                     (not (find (concatenate 'string "space/" (first x)) *pcl-spaces* :key #'pcs-name :test #'string=)))
            (setq *pcl-spaces* (append *pcl-spaces* (list (%pcl-more-space (first x) (second x) (cddr x)))))))))))
(defun %pcl-register (desk s)
  (unless (pcs-apps s) (setf (pcs-apps s) (%pcl-apps-kept (t4-setting (%pcl-apps-key s)))))
  (when (and (pcs-droid s) (pcs-apps s)) (setf (pcs-programs s) nil))
  (setf (pcs-menu s) (cons :submenu (%pcl-menu s)))
  (%kiln-desk-register-action desk (pcs-name s) (pcs-menu s)))
(defun %pcl-new-space (name like shared)
  "On the desk's thread: one more, which is in the menu from now on.  It, or a string: why not."
  (let ((name (string-downcase (string-trim " " name))))
    (cond ((find (concatenate 'string "space/" name) *pcl-spaces* :key #'pcs-name :test #'string=) "There is one with this name.")
          ((not (%pcl-space-name-p name)) "A name has letters, digits and -, 20 at most.")
          ((not (%pcl-more-p)) "This disk has no store for the files of more.")
          ((>= (count-if #'%pcl-added-p *pcl-spaces*) 20) "Twenty more are the most.")
          (t (let ((s (%pcl-more-space name like shared)))
               (setq *pcl-spaces* (append *pcl-spaces* (list s)))
               (let ((kept (%pcl-keep-spaces)))
                 (%pcl-settings) (%pcl-register *kiln-desk* s)
                 (%pcl-word (format nil "~A is in the menu~:[ until this machine restarts: it has no data volume~;~]." (pcs-name s) kept) 12))
               s)))))
(defun %pcl-new-panel (done)
  "One more environment like the one at hand: the values of %PCL-PANEL."
  (let ((name "") (shared nil) (said nil) (hits nil) (like (%pcl-like *pcl*)))
    (labels ((act (kind &optional x)
               (setq said nil)
               (ecase kind
                 (:name)
                 (:share (setq shared (if (member x shared :test #'equal) (remove x shared :test #'equal) (append shared (list x)))))
                 (:done (funcall done))
                 (:make (let ((s (%pcl-new-space name like shared))) (if (stringp s) (setq said s) (progn (funcall done) (%pcl-settings-window s)))))))
             (draw (fb)
               (setq hits nil)
               (flet ((text (x y s &key (color +t4s-ink+) bold (size 13)) (glass:fb-text fb x y s :size size :color color :font (glass:default-font bold)))
                      (button (x y label kind &key on default arg)
                        (let ((w (glass:button-width label))) (glass:fb-button fb x y w 24 label :on on :default default) (push (list (list kind arg) x y w 24) hits) (+ x w 8))))
                 (glass:fb-fill fb +t4s-bg+)
                 (text 16 20 "Name" :bold t) (text 120 20 "space/") (glass:fb-field fb 164 16 240 24 name :on t :hint "work")
                 (text 16 64 "Files" :bold t)
                 (text 120 64 (format nil "Its own, as space/~(~A~)'s were at first.  Added programs, settings and hosts are its own too." like) :color +t4s-dim+ :size 11)
                 (let ((y 86))
                   (when (eq like :linux)
                     (loop for (path what) in '(("/work" "The files you work on") ("/home" "Programs' settings, and Claude Code's login"))
                           do (let ((on (member path shared :test #'equal))) (button 120 y (if on "Shared" "Its own") :share :on (and on t) :arg path)
                                (text 206 (+ y 5) (format nil "~A   ~A" path what) :size 12) (incf y 30))))
                   (incf y 14)
                   (let ((x (button (button 120 y "Make it" :make :default t) y "Cancel" :done))) (when said (text (+ x 6) (+ y 5) said :color (glass:look :busy) :size 12))))))
             (key (down ks)
               (when down
                 (cond ((= ks #xff1b) (funcall done)) ((= ks #xff0d) (act :make))
                       ((= ks #xff08) (when (plusp (length name)) (setq name (subseq name 0 (1- (length name))))))
                       ((and (< 32 ks 127) (< (length name) 20)) (setq name (concatenate 'string name (string-downcase (string (code-char ks)))) said nil)))))
             (press (x y)
               (let ((h (find-if (lambda (h) (destructuring-bind (k hx hy hw hh) h (declare (ignore k)) (and (<= hx x (+ hx hw -1)) (<= hy y (+ hy hh -1))))) hits)))
                 (when h (act (first (first h)) (second (first h)))))))
      (values #'draw #'key #'press))))
(defun %pcl-menu (s)
  "The items of the desk's menu of S: what is always there, what is installed, the settings."
  (let ((l nil))
    (flet ((item (p label) (list* label (lambda () (%pcl-launch s p)))))
      (dolist (p (pcs-programs s))
        (push (item p (if (some (lambda (c) (and (equal (first p) (first (pcc-program c))) (not (%pcl-window-of c)))) (pcs-consoles s)) (concatenate 'string (second p) "  (it runs)") (second p))) l))
      (labels ((some-of (apps)                      ; so many as a menu can have, then more of them
                 (let ((n (if (> (length apps) 16) 14 (length apps))))
                   (append (mapcar (lambda (p) (item p (second p))) (subseq apps 0 n))
                           (when (< n (length apps)) (list (list* "More" :submenu (some-of (nthcdr n apps)))))))))
        (append (nreverse l) (some-of (pcs-apps s)) (when (pcs-droid s) (list (cons "Install an application..." (lambda () (%pcl-panel-window s (format nil "~A: install an application" (pcs-name s)) #'%pca-install-panel 640 116)))))
                (list (cons "Settings" (lambda () (%pcl-settings-window s))))
                (when (and (not (%pcl-added-p s)) (not (pcs-droid s)) (%pcl-more-p))
                  (list (cons "New space..." (lambda () (%pcl-panel-window s (format nil "New space like ~A" (pcs-name s)) #'%pcl-new-panel 700 230))))))))))
(defun %pcl-menu-now (s) (when (pcs-menu s) (setf (cdr (pcs-menu s)) (%pcl-menu s))))
(defun %pcl-app-of (c)
  "The app of the console C: whatever the desk calls of it finds C in *PCL-CON*."
  (lambda (fb)
    (values-list (mapcar (lambda (f) (if (functionp f) (lambda (&rest a) (%pcl-with (c) (apply f a))) f))
                         (%pcl-with (c) (multiple-value-list (%pcl-app fb)))))))
(defun %pcl-app (fb)
  "The desk's app contract: (values on-key on-pointer tick copy-p close resize text-p ... title-fn props-fn)."
  (let ((c *pcl-con*) (tm *pcl-tm*) (panel nil) (panel-key nil) (panel-press nil) (dirty nil) (drawn-at 0) (held nil))
    (when (symbolp (glass-term::terminal-pty tm)) (setf (glass-term::terminal-pty tm) #'claude-type))
    (labels ((fit (w h)
               (glass-term:resize-terminal-px tm w h)
               (setf (glass-term::terminal-drawn-chars tm) nil dirty t)
               (setq *pcl-size* (cons (glass-term::terminal-cols tm) (glass-term::terminal-rows tm))))
             (flip ()
               (if panel
                   (progn (setq panel nil dirty nil) (glass:fb-fill fb (glass:look :well)) (setf (glass-term::terminal-drawn-chars tm) nil))
                   (progn (multiple-value-setq (panel panel-key panel-press) (%pcl-panel #'flip)) (setq dirty t)))))
      (setf (glass-term:terminal-fb tm) fb)
      (glass:fb-fill fb (glass:look :well))
      (fit (glass:fb-width fb) (glass:fb-height fb))
      (values (lambda (down ks)
                (cond (panel (funcall panel-key down ks) (setq dirty t))
                      ((< 0 ks 32) (when down (claude-type (string (code-char ks)))))
                      (t (glass-term:on-key tm down ks))))
              (lambda (mask x y)
                (cond (held (unless (logtest mask 1) (setq held nil)))     ; a press of the settings' is not the terminal's too
                      ((not panel) (glass-term:on-mouse tm mask x y))
                      ((logtest mask 1) (setq held t dirty t) (funcall panel-press x y))))
              (lambda ()
                (if panel
                    (when (or dirty (> (- (get-internal-real-time) drawn-at) internal-time-units-per-second))
                      (setq dirty nil drawn-at (get-internal-real-time))
                      (funcall panel fb) t)
                    (progn
                      (glass-term::render tm)
                      (let ((dirty (glass-term:terminal-take-dirty tm)))
                        (when (and dirty *pcl-url*)
                          (unless (%pcl-draw-qr tm fb) (glass:fb-fill fb (glass:look :well)) (glass-term::render tm)))
                        dirty))))
              nil (lambda () (%pcl-closed c)) #'fit t nil nil nil nil
              (lambda () (%pcl-title panel)) #'flip))))

;;; ---- programs' own windows ----------------------------------------------------------------------------
;;; modus's x64-linux-wayland.lisp is the server they draw through.  Each of their windows is one of the desk's, with
;;; the desk's frame, and a title that says where it comes from.

(defun %pcl-whose (win) "The name of the environment WIN's program is in."
  (let ((s (find (modus-int::wlc-top (modus-int::wlwin-client win)) *pcl-spaces* :key #'pcs-linux))) (if s (pcs-name s) "a space")))
(defun %pcl-window-title (whose win) (let ((s (modus-int::wlwin-title win))) (concatenate 'string whose ": " (if (string= s "") "a window" s))))
(defparameter *pcl-command* '((#x61 . 1) (#x63 . 3) (#x76 . 22) (#x78 . 24) (#x7a . 26)) "With Command, or the Windows key, held these are Control's: all, copy, paste, cut, undo.")
(defun %pcl-full-p (win) (let ((s (modus-int::wlwin-host win))) (and s (glass.wm::surf-saved-geom s) t)))
(defun %pcl-window-app (win whose)
  (lambda (fb)
    (modus-int::wl-tell win :size (glass:fb-width fb) (glass:fb-height fb))
    (values (let ((command nil))
              (lambda (down ks)
                (cond ((member ks '(#xffeb #xffec)) (setq command down) (when down (%pcq-let-go win)))      ; the desk's own key: programs do not see it
                      ((%pcq-held-key win down ks))
                      (t (let ((ks (if command (cdr (assoc ks *pcl-command*)) ks))) (when ks (modus-int::wl-tell win :key down ks)))))))
            (lambda (mask x y) (%pcq-pointer win mask x y))
            (lambda () (let ((box (modus-int::wl-draw win (glass:fb-pixels fb) (glass:fb-width fb) (glass:fb-height fb)))) (when box (glass:fb-touch fb)) box))
            nil
            (lambda () (when (shiftf (modus-int::wlwin-host win) nil) (modus-int::wl-tell win :close)))
            (lambda (w h)
              (glass:fb-resize fb w h) (modus-int::wl-relayer-later win)
              (let ((full (%pcl-full-p win)))
                (unless (and (= w (modus-int::wlwin-shown-w win)) (= h (modus-int::wlwin-shown-h win)) (eq full (modus-int::wlwin-full win)))
                  (modus-int::wl-tell win :size w h full))))
            t nil nil nil nil
            (lambda () (%pcl-window-title whose win)) nil
            (lambda () (modus-int::wl-tell win :close)))))          ; the close box asks the program: it may have a question first
(defun %pcl-keys-back (desk whose)
  "The window that had the keys is gone: they go to the top one of the environment WHOSE."
  (let ((s (find-if (lambda (s) (let ((l (glass.wm::surf-label s))) (and (> (length l) (length whose)) (string= whose (subseq l 0 (length whose))) (char= #\: (char l (length whose)))))) (glass.wm::stack desk))))
    (when s (glass.wm::%focus desk s))))
(defun %pcl-pull (desk win edge)
  "WIN's program asks that the button held down in WIN now moves it, or with EDGE pulls it there: 1 the top, 2 the bottom, 4 the
left, 8 the right, or two of them.  Only while its window has the pressed button: a program does not move windows by itself."
  (let ((s (modus-int::wlwin-host win)))
    (when (and s (eq s (glass.wm::wm-grab desk)) (logtest 1 (glass.wm::wm-last-mask desk)) (not (glass.wm::rack-p desk)))
      (let* ((seat (glass.wm::cur-seat desk)) (x (glass.wm::seat-px seat)) (y (glass.wm::seat-py seat))
             (cx (glass.wm::sx s)) (cy (glass.wm::sy s)) (w (glass.wm::surf-cw s)) (h (glass.wm::surf-ch s)))
        (setf (glass.wm::wm-grab desk) nil)
        (modus-int::wl-tell win :pointer 0 (- x cx) (- y cy))          ; the rest of this press is the desk's
        (setf (glass.wm::wm-drag desk)
              (if edge
                  (list s :corner (and (logtest 12 edge) x) (and (logtest 3 edge) y) w h (and (logtest 4 edge) (+ cx w)) (and (logtest 1 edge) (+ cy h)))
                  (list s :move (- x cx) (- y cy))))))))
(defun %pcl-windows (what win)
  "WL-HOST: on the programs' thread, WIN opened, closed, has another size, or is to be moved or pulled."
  (let ((desk *kiln-desk*))
    (when (consp what) (return-from %pcl-windows (%pcl-desk (lambda () (%pcl-pull desk win (second what))))))
    (case what
      (:open (%pcl-desk (lambda ()
               (let* ((whose (%pcl-whose win)) (label (concatenate 'string whose ": window")))
                 (glass.wm:wm-register-app desk label (%pcl-window-app win whose) :width (modus-int::wlwin-w win) :height (modus-int::wlwin-h win) :format :xrgb)
                 (unwind-protect (setf (modus-int::wlwin-host win) (glass.wm:wm-open desk label))
                   (setf (glass.wm::wm-apps desk) (remove label (glass.wm::wm-apps desk) :key #'first :test #'equal)))
                 (%pcl-word nil)))))
      (:hold (%pcl-desk (lambda () (%pcq-hold win))))
      (:move (%pcl-desk (lambda () (%pcl-pull desk win nil))))
      ((:full :unfull)
       (%pcl-desk (lambda ()
                    (let ((s (modus-int::wlwin-host win)))
                      (when (and s (not (glass.wm::rack-p desk)) (not (eq (eq what :full) (%pcl-full-p win)))) (glass.wm::wm-fullsize desk s))))))
      (:close (let ((s (shiftf (modus-int::wlwin-host win) nil))) (when s (%pcl-desk (lambda ()
                                                                               (%pcq-dropped win)
                                                                               (when (member s (glass.wm::wm-surfaces desk))
                                                                                 (let ((keys (eq s (glass.wm::wm-focus desk))))
                                                                                   (glass.wm::wm-close desk s) (when keys (%pcl-keys-back desk (%pcl-whose win))))))))))
      (:size (let ((s (modus-int::wlwin-host win))) (when s (%pcl-desk (lambda () (glass.wm::wm-resize desk s (modus-int::wlwin-w win) (modus-int::wlwin-h win))))))))))
;;; Their sound: modus's x64-linux-sound.lisp has the streams, and each is a source of the desk's mixer.
(defvar *pcq-sounds* nil "(STREAM MIXER . SOURCE) of those that play.")
(defvar *pcq-cushion* nil "*KILN-CUSHION* as it was, while programs play; or NIL.")
(defun %pcq-sound (what s)
  "*SND-HOST*, on the programs' thread."
  ;; a game's sound goes with its picture: a tenth of a second waits for the speaker then, not 0.4
  (when (and (eq what :open) (null *pcq-cushion*)) (setq *pcq-cushion* *kiln-cushion* *kiln-cushion* (min *kiln-cushion* 4800)))
  (case what
    (:open (let* ((m glass.desk::*media-mixer*) (n (and m (glass:mixer-frame-samples m))) (v (and m (make-array n :element-type '(signed-byte 16) :initial-element 0)))
                  (c (modus-int::snds-client s)) (name (modus-int::sndc-name c)))
             (when m
               (push (list* s m (glass:mixer-add-source m (lambda ()          ; on the desk's thread, every 20 ms
                                                            (setq modus-int::*snd-delay* (floor (* 1000000 (or (glass:mixer-output-latency m) 0)) (glass:mixer-rate m)))
                                                            (and (plusp (modus-int::snd-take s v n)) v))
                                                        :name (concatenate 'string (%pcq-whose (modus-int::sndc-top c)) (if (string= name "") "" ": ") name)))
                     *pcq-sounds*))))
    (:close (let ((x (assoc s *pcq-sounds*)))
              (when x
                (setq *pcq-sounds* (remove x *pcq-sounds*)) (glass:mixer-remove-source (cadr x) (cddr x))
                (when (and *pcq-cushion* (null *pcq-sounds*)) (setq *kiln-cushion* (shiftf *pcq-cushion* nil))))))))
(defun %pcl-wayland (desk)
  "Let programs open windows on DESK."
  (when (typep desk 'glass.wm::wm)
    (setq modus-int::*wl-screen* (cons (glass:fb-width (glass.wm::wm-fb desk)) (glass:fb-height (glass.wm::wm-fb desk))) modus-int::*wl-host* '%pcl-windows modus-int::*db-host* '%pcq-host modus-int::*wl-clip-host* '%pcq-copied
          modus-int::*db-settings* '(("org.freedesktop.appearance" "color-scheme" "u" 1)))))               ; the desk is dark

(defun %pcl-on-desk (desk dw dh)
  "The environments whose files are on the disk are in the desk's menu, each with its programs."
  (declare (ignore dw dh))
  (when (typep desk 'glass.wm::wm)
    (%pcl-add-spaces)
    (dolist (s *pcl-spaces*)
      (when (and (ignore-errors (%pcl-file (pcs-archive s))) (%pcl-file :linux-files) (or (not (pcs-droid s)) (%pcl-more-p))) (%pcl-register desk s)))))
(defun %pcl-apps-kept (l)
  "Those of L, from the settings file, that are entries of a menu."
  (and (listp l) (remove-if-not (lambda (p) (and (consp p) (listp (cdr p)) (null (cdr (last p))) (or (and (> (length p) 3) (member (third p) '(:console :window))) (and (= 3 (length p)) (eq :app (third p)))) (every #'stringp (list* (first p) (second p) (cdddr p))))) l)))
(setq *kiln-desk-setup-hooks* (append (remove '%pcl-on-desk *kiln-desk-setup-hooks*) (list '%pcl-on-desk)))
