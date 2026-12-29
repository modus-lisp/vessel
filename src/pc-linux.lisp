;;;; pc-linux.lisp -- Linux programs in a window of the x64 desk, with no Linux under it: Claude Code, or a shell.
;;;;
;;;; The programs are those made for Linux/x86-64.  They run in ring 3, each in a space of its own
;;;; (modus net/x64-spaces.lisp) and each of their system calls is answered by a Lisp function (modus
;;;; net/x64-linux.lisp).  This file is what a desk adds: memory above 4 GB for it, a thread, the desk's
;;;; TCP and name servers, two files on the desk's partition, and a glass-term window.
;;;;
;;;; THE DISK.  LINUX.IMG is an archive of the programs (kiln/bin/desk-linux makes it), read once.
;;;; LINUX.DAT is where /home and /work stay: the settings, the conversations, and THE LOGIN, which whoever
;;;; can read this disk has.  Each must be one run of clusters, as the desk's versions are.  Without them
;;;; there is no "space/linux" on the menu.
;;;;
;;;; THE WINDOW is called "space/linux: " and what the program calls itself (the shell: its directory).  The
;;;; button in its title bar turns it over to its settings (%PCL-PANEL): which program, the hosts it can
;;;; reach, a proxy to reach them through, its memory, and what is kept.  They are the desk's, on its data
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
(defvar *pcl-proxy* nil "(ADDRESS PORT AUTHORIZATION): where connections go, or NIL: to the hosts themselves.")
(defvar *pcl-proxy-said* nil "Why the proxy made no tunnel, the last time it did not.")
(defun %pcl-ascii (s) (map '(simple-array (unsigned-byte 8) (*)) #'char-code s))
(defun %pcl-tunnel (ip port)
  "The request for a tunnel to the host IP stands for."
  (let ((host (car (find-if (lambda (h) (member ip (cdr h))) *lx-hosts*))) (crlf (coerce '(#\Return #\Newline) 'string)))
    (%pcl-ascii (format nil "CONNECT ~A:~D HTTP/1.1~AHost: ~A:~D~A~@[Proxy-Authorization: Basic ~A~]~A" host port crlf host port crlf
                        (third *pcl-proxy*) (if (third *pcl-proxy*) (concatenate 'string crlf crlf) crlf)))))
(defun %pcl-answer (head)
  "What the octets HEAD, a proxy's answer so far, come to: NIL, not whole yet; or T, a tunnel, and where its octets
   begin; or :NO and the reason."
  (let ((end (search #(13 10 13 10) head)))
    (if (null end) (if (> (length head) 16384) (values :no "an answer that is not HTTP") nil)
        (let* ((line (map 'string #'code-char (subseq head 0 (position 13 head)))) (sp (position #\Space line)))
          (cond ((not (and sp (> (length line) (+ sp 3)) (string= "HTTP/1." (subseq line 0 (min 7 (length line)))))) (values :no "an answer that is not HTTP"))
                ((char= #\2 (char line (+ sp 1))) (values t (+ end 4)))
                (t (values :no (remove-if-not (lambda (c) (< 31 (char-code c) 127)) (subseq line (+ sp 1) (min (length line) (+ sp 70)))))))))))
(defun %pcl-connect (f ip port)
  "A connection of the desk's for the socket F of a program: see LXN-CONNECT.  It never waits."
  (let ((ask (and *pcl-proxy* (%pcl-tunnel ip port))) (head nil)      ; HEAD: the proxy's answer so far, once asked
        (c (make-instance 'tcp-conn :lport (+ 49152 (setq *tcp-port-next* (logand (+ *tcp-port-next* 1) #x3FFF)))
                                    :rip (if *pcl-proxy* (first *pcl-proxy*) ip) :rport (if *pcl-proxy* (second *pcl-proxy*) port) :state :syn-sent :snd-nxt (%pcl-u32)))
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
                 (:no (setq *pcl-proxy-said* more) (say-goodbye) (gone) (return-from %pcl-poll nil))
                 (t (setf (lxf-busy f) nil (lxf-gen f) (+ 1 (lxf-gen f)))
                    (when ask (setq ask nil *pcl-proxy-said* nil) (when (> (length head) more) (lx-give f (subseq head more))) (setq head nil))))))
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
(defparameter *pcl-programs* '((:claude "Claude Code" "/bin/claude") (:shell "Shell" "/bin/bash")) "(KEY NAME PATH) each.")
(defvar *pcl-set* nil "The settings: a plist, :PROGRAM, :HOSTS (who can be reached, by HTTPS) :MB (memory for programs) and :PROXY (NIL, or [user:password@]host:port).")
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
  "On the desk's thread: *PCL-SET* from the data volume, what is missing or makes no sense there being the usual."
  (let* ((s (t4-setting :linux)) (s (and (listp s) (evenp (length s)) s)) (hosts (getf s :hosts :none)))
    (setq *pcl-set* (list :program (if (assoc (getf s :program) *pcl-programs*) (getf s :program) :claude)
                          :hosts (if (listp hosts) (remove-if-not '%pcl-host-p hosts) (copy-list *pcl-hosts*))
                          :mb (if (member (getf s :mb) '(1024 2048 3072)) (getf s :mb) 2048)
                          :proxy (and (%pcl-proxy-parts (getf s :proxy)) (getf s :proxy))))))
(defun %pcl-wanted () "What a program started now would have." (list (%pcl-get :program) (%pcl-get :hosts) (%pcl-get :proxy)))
(defun %pcl-set (key value)
  "Whether the data volume keeps it."
  (setq *pcl-set* (let ((s (copy-list *pcl-set*))) (setf (getf s key) value) s))
  (t4-setting-keep :linux *pcl-set*))
(defvar *pcu-names*) (defvar *pcu*)
(dolist (n '(("LINUX   IMG" . :linux-programs) ("LINUX   DAT" . :linux-files))) (pushnew n *pcu-names* :key #'cdr))

(defvar *pcl-tm* nil "The terminal: it stays when its window is closed, and so does what runs in it.")
(defvar *pcl-lock* nil)
(defvar *pcl-keys* nil "Strings typed, newest first.")
(defvar *pcl-size* nil "(COLUMNS . ROWS) when the program must hear of a new size.")
(defvar *pcl-out* nil "Vectors for the screen, newest first.")
(defvar *pcl-job* nil "(THUNK DONE VALUE ERROR): what the thread waits for the desk to do.")
(defvar *pcl-thread* nil)
(defvar *pcl-linux* nil "The first process while one runs.")
(defvar *pcl-tree* nil "The program's files, once read.")
(defvar *pcl-rest-ms* 1)

(defmacro %pcl-locked (&body body) `(sb-thread:with-mutex (*pcl-lock*) ,@body))
(defvar *pcl-desk-thread* nil "The desk's thread, once it has ticked.")
(defun %pcl-desk (thunk)
  "THUNK's value, run on the desk's thread, which has the disk; its error signalled here.  That thread itself
   (a command over SSH) does it at once: it would wait for itself."
  (when (eq sb-thread:*current-thread* *pcl-desk-thread*) (return-from %pcl-desk (funcall thunk)))
  (let ((job (list thunk nil nil nil)))
    (setq *pcl-job* job)
    (loop until (second job) do (modus-int::%sleep-ms 1))
    (if (fourth job) (error "~A" (fourth job)) (third job))))
(defvar *pcl-url* nil "The address to sign in at, while the screen shows one.")
(defvar *pcl-qr* nil "(ADDRESS . its QR code), the last one drawn.")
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
(defvar *pcl-next* nil "What the settings want done once the program has ended: :RESTART, :SIGN-OUT or :ERASE.")
(defun %pcl-tick ()
  "On the desk's thread, every millisecond or so: the job, and what the program wrote into the terminal."
  (setq *pcl-desk-thread* sb-thread:*current-thread*)
  (when (and *pcl-next* *pcl-linux*) (setq modus-int::*lx-stop* t))
  (let ((job *pcl-job*))
    (when job
      (setq *pcl-job* nil)
      (handler-case (setf (third job) (funcall (first job)))
        (error (e) (setf (fourth job) (or (ignore-errors (princ-to-string e)) "an error"))))
      (setf (second job) t)))
  (when *pcl-out*
    (let ((l (nreverse (%pcl-locked (shiftf *pcl-out* nil)))) (tm *pcl-tm*))
      (dolist (v l) (%pcl-look v) (dotimes (i (length v)) (glass-term::feed-byte tm (aref v i)))))))

(defun %pcl-write (v) (%pcl-locked (push v *pcl-out*)) (length v))
(defun %pcl-say (fmt &rest args)
  (%pcl-write (map '(simple-array (unsigned-byte 8) (*)) #'char-code (apply #'format nil fmt args))))
(defun %pcl-line (fmt &rest args) (%pcl-say "~C[2K~C~A~C~C" (code-char 27) #\Return (apply #'format nil fmt args) #\Return #\Newline))
(defun %pcl-typed ()
  "What was typed, as bytes, or NIL."
  (when *pcl-keys*
    (glass-term::%utf8-octet-string (apply #'concatenate 'string (nreverse (%pcl-locked (shiftf *pcl-keys* nil)))))))
(defun %pcl-pixels ()
  "The terminal's size in pixels, for programs that draw pictures (sixel)."
  (list (* (glass-term::terminal-cols *pcl-tm*) (glass-term::terminal-cell-w *pcl-tm*)) (* (glass-term::terminal-rows *pcl-tm*) (glass-term::terminal-cell-h *pcl-tm*))))
(defun %pcl-read ()
  "For the program's terminal: keys, after word of a new size."
  (let ((size (shiftf *pcl-size* nil)))
    (when (and size *pcl-linux*) (let ((p (%pcl-pixels))) (modus-int::linux-resize *pcl-linux* (car size) (cdr size) (first p) (second p)))))
  (let ((s (%pcl-typed))) (and s (map 'vector #'char-code s))))
(defun claude-type (string)
  "Type STRING into Claude Code: a code that was sent to this desk some other way, say."
  (%pcl-locked (push string *pcl-keys*)) (length string))

;;; ---- the disk ---------------------------------------------------------------------------------------
(defun %pcl-file (kind) (unless (assoc kind *pcu*) (pc-slots-find)) (assoc kind *pcu*))
(defun %pcl-transfer (what lba sectors address)
  "On the desk's thread: SECTORS at LBA of the disk from or to ADDRESS."
  (loop while (> sectors 0)
        do (let ((n (min sectors 64)))
             (ecase what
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
;;;     ssh desk make-state    LINUX.DAT, 256 MB of zeroes; one that is there stays as it is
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
(defun %pcl-put-linux (chan bytes)
  (when *pcl-thread* (error "the window was opened since the start: restart first"))
  (unless (< 4096 bytes 2000000000) (error "~D bytes cannot be LINUX.IMG" bytes))
  (let* ((file (%pcl-place :linux-programs (+ bytes 67108864))) (piece 131072) (t0 (get-internal-real-time))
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
    (%t4h-say chan "LINUX.IMG: ~D bytes, adler32 ~D, ~D s~%" bytes (+ (* 65536 b) a) (round (- (get-internal-real-time) t0) internal-time-units-per-second))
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
(defun %pcl-ssh-put (chan &optional (n "0")) (%pcl-put-linux chan (parse-integer n)))
(dolist (c '(("put-linux" . %pcl-ssh-put) ("make-state" . %pcl-make-state)))
  (setq *t4h-commands* (cons c (remove (car c) *t4h-commands* :key #'car :test #'string=))))

;;; ---- memory and files --------------------------------------------------------------------------------
(defun %pcl-memory (bytes)
  "Room for an archive of BYTES at the top of the largest free RAM above 4 GB, and the programs' memory below
   it: the archive's address.  pc-nv.lisp takes its 256 MB from the bottom."
  (let ((lo 0) (hi 0) (mb #x100000))
    (dolist (r (%pc-memmap))
      (destructuring-bind (type a b) r
        (when (= type 7) (let ((a (max a (ash 1 32)))) (when (> (- b a) (- hi lo)) (setq lo a hi b))))))
    (let* ((big (* 2 mb)) (top (* big (floor hi big))) (at (- top (* big (ceiling bytes big))))
           (from (max (* big (ceiling (+ lo (* 256 mb)) big)) (- at (* mb (%pcl-get :mb))))))
      (when (< (- at from) (* 700 mb)) (error "Linux programs need 1.5 GB of memory above the first 4: this machine has ~D MB" (floor (- hi lo) mb)))
      (setq modus-int::*sp-pool-lo* (modus-int::sp-map-ram from top) modus-int::*sp-pool-hi* at)
      at)))
(defvar *pcl-at* nil "The archive's address, once it has one.")
(defun %pcl-prepare ()
  "Once: the memory, the programs, the files of the last time."
  (when (< (t4-entropy-ready) 100) (error "this machine has not gathered enough randomness yet: move the mouse a while, then Enter"))
  (setq modus-int::*sp-entropy* (lambda (n) (modus-int::%modus-hardware-entropy n))
        modus-int::*lx-rest* '%pcl-rest)
  ;; not the ports of before a restart by force: the other side may still have those connections
  (setq *tcp-port-next* (logand (%pcl-u32) #x3FFF))
  (let* ((programs (%pcl-desk (lambda () (%pcl-file :linux-programs)))) (files (%pcl-desk (lambda () (%pcl-file :linux-files))))
         (bytes (if programs (fourth programs) 0)) (sectors (ceiling bytes 512)))
    (unless (and files (> bytes 4096)) (error "LINUX.IMG and LINUX.DAT are not both on this disk"))
    (let ((at (or *pcl-at* (setq *pcl-at* (%pcl-memory bytes)))) (shown -1))
      (modus-int::sp-init)
      (loop for s from 0 below sectors by 1024
            do (let ((s s)) (%pcl-desk (lambda () (%pcl-transfer :read (+ (second programs) s) (min 1024 (- sectors s)) (+ at (* 512 s))))))
               (let ((p (floor (* 100 (+ s 1024)) sectors)))
                 (when (> p shown) (setq shown p) (%pcl-say "~CReading the programs: ~D%" #\Return (min p 100)))))
      (modus-int::sp-zero (+ at bytes) (- (* 4096 (ceiling bytes 4096)) bytes))
      (let ((tree (modus-int::linux-tree (modus-int::linux-archive at))))
        (setq modus-int::*lxd-other* (%pcl-disk files))
        (let ((kept (modus-int::linux-keep tree '("/home" "/work"))))
          (%pcl-line "~D files from the last time." (first kept)))
        (modus-int::linux-directory tree "/run/modus" #o700)              ; where the windows' server is
        (setq *pcl-tree* tree)))))

;;; ---- the thread --------------------------------------------------------------------------------------
(defun %pcl-rest (ns)
  "Nothing in the program can go on, for NS so far: sleep, longer the longer it lasts, but look at once at a key."
  (let ((end (cond ((< ns 50000000) 1) ((< ns 1000000000) 4) (t 10))))
    (loop repeat end until (or *pcl-keys* *pcl-size* (modus-int::wl-news-p)) do (modus-int::%sleep-ms 1))))
(defun %pcl-past-p ()
  "Whether there is a conversation to go on with."
  (let ((n (modus-int::lx-walk *pcl-tree* (modus-int::lx-parts "/home/.claude/projects/-work") nil)))
    (and n (modus-int::lxn-kids n)
         (loop for k being the hash-keys of (modus-int::lxn-kids n)
               thereis (and (> (length k) 6) (string= ".jsonl" (subseq k (- (length k) 6))))))))
(defvar *pcl-env* nil "More of the program's environment, NAME=VALUE each, for a test.")
(defvar *pcl-net* nil "In place of the desk's network, for a test.")
(defvar *pcl-ran* nil "%PCL-WANTED of the program that runs, or ran last.")
(defvar *pcl-since* 0)
(defvar *pcl-lost* nil "Hosts that no address was found for.")
(defun %pcl-net ()
  (let* ((hosts (second *pcl-ran*)) (proxy (%pcl-proxy-parts (third *pcl-ran*))) (made 0))
    (setq *pcl-lost* nil modus-int::*pcl-proxy-said* nil
          modus-int::*pcl-proxy* (and proxy (list (or (%pcl-quad (first proxy))
                                                      (handler-case (first (modus-int::%pcl-resolve (first proxy))) (error () (error "no address for the proxy, ~A" (first proxy)))))
                                                  (second proxy) (and (third proxy) (%pcl-base64 (third proxy))))))
    (let* ((find (if proxy (lambda (h) (declare (ignore h)) (list (+ #xC6120000 (incf made))))
                     (lambda (h) (handler-case (modus-int::%pcl-resolve h) (error () (push h *pcl-lost*) nil)))))
           (net (modus-int::linux-outside hosts :connect 'modus-int::%pcl-connect :resolve find)))
      ;; a shell is of use without a network
      (when (and hosts (eq (first *pcl-ran*) :claude) (= (length *pcl-lost*) (length hosts))) (error "no address for ~A: is the network up?" (first hosts)))
      (setq modus-int::*lx-more* (lambda (name) (and (%pcl-host-p name) (%pcl-under-p name) (< (length modus-int::*lx-hosts*) 200) (funcall find name))))
      (lambda (f ip port) (%pcl-hosts-now find) (funcall net f ip port)))))
(defun %pcl-under-p (name)
  "Whether NAME is one of the settings' hosts, or a subdomain of one."
  (some (lambda (h) (let ((at (- (length name) (length h)))) (and (>= at 0) (string= h (subseq name at)) (or (= at 0) (char= #\. (char name (- at 1)))))))
        (%pcl-get :hosts)))
(defun %pcl-hosts-now (find)
  "Before each new socket of the program: the hosts are the settings', changed since it started or not."
  (let ((hosts (%pcl-get :hosts)))
    (unless (equal hosts (second *pcl-ran*))
      (setq *pcl-lost* (remove-if-not (lambda (h) (member h hosts :test #'string=)) *pcl-lost*)
            modus-int::*lx-hosts* (append (mapcar (lambda (h) (or (assoc h modus-int::*lx-hosts* :test #'string=) (cons h (funcall find h)))) hosts)
                                          (remove-if-not (lambda (x) (and (%pcl-under-p (car x)) (not (member (car x) hosts :test #'string=)))) modus-int::*lx-hosts*))
            *pcl-ran* (list (first *pcl-ran*) hosts (third *pcl-ran*))))))
(defun %pcl-run (past)
  "Run the program the settings name until it ends: how."
  (%pcl-wayland *kiln-desk*)
  (setq *pcl-ran* (%pcl-wanted) *pcl-since* (get-internal-real-time))
  (setf (glass-term::terminal-title *pcl-tm*) nil)
  (let* ((claude (eq (first *pcl-ran*) :claude))
         (pixels (%pcl-pixels))
         (lx (modus-int::linux-start (third (assoc (first *pcl-ran*) *pcl-programs*)) (if (and claude past) (list "--continue") nil)
                                     :files *pcl-tree* :cwd "/work" :limit 1000 :net (or *pcl-net* (%pcl-net))
                                     :tty (list (glass-term::terminal-cols *pcl-tm*) (glass-term::terminal-rows *pcl-tm*) '%pcl-read '%pcl-write (first pixels) (second pixels))
                                     :env (append *pcl-env* '("XDG_RUNTIME_DIR=/run/modus" "WAYLAND_DISPLAY=wayland-0" "XDG_SESSION_TYPE=wayland" "PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin" "HOME=/home" "SHELL=/bin/bash" "TERM=xterm-256color" "COLORTERM=truecolor" "FORCE_COLOR=3" "LANG=C.UTF-8"
                                                              "PS1=\\[\\e]0;\\w\\a\\]\\w\\$ "          ; the shell's window is called what its directory is
                                                              "DISABLE_AUTOUPDATER=1" "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1")))))
    (setq *pcl-linux* lx)
    (unwind-protect (modus-int::linux-go lx) (setq *pcl-linux* nil) (modus-int::linux-stop lx))))
(defun %pcl-paths (&rest dirs)
  "The paths of all that is in DIRS."
  (loop for d in dirs for n = (modus-int::lx-walk *pcl-tree* (modus-int::lx-parts d) nil)
        nconc (when (and n (modus-int::lxn-kids n))
                (loop for k being the hash-keys of (modus-int::lxn-kids n) collect (concatenate 'string d "/" k)))))
(defun %pcl-chore (what)
  "On the program's thread, none running: what the settings asked for."
  (when (member what '(:sign-out :erase))
    (%pcl-say "~C[2J~C[H" (code-char 27) (code-char 27))
    (%pcl-line (if (eq what :erase) "Erasing /home and /work..." "Erasing the login..."))
    (modus-int::linux-forget *pcl-tree*
      (if (eq what :erase) (%pcl-paths "/home" "/work")
          ;; where Claude Code keeps it, or a key made with it
          (cons "/home/.claude/.credentials.json"
                (remove-if-not (lambda (p) (search "/.claude.json" p)) (%pcl-paths "/home" "/home/.claude" "/home/.claude/backups")))))
    (%pcl-line "Done.")))
(defun %pcl-wait-key ()
  "The next key's character, in lower case; or NIL, the settings want something."
  (loop (let ((s (%pcl-typed))) (cond (*pcl-next* (return nil)) (s (return (char-downcase (char s 0)))) (t (modus-int::%sleep-ms 20))))))
(defun %pcl-main ()
  (let ((past t))
    (loop
      (handler-case
          (progn
            (unless *pcl-tree* (%pcl-prepare))
            (%pcl-chore (shiftf *pcl-next* nil))
            (let* ((t0 (get-internal-real-time)) (claude (eq (%pcl-get :program) :claude)) (go-on (and claude past (%pcl-past-p))) (r (%pcl-run go-on)))
              (%pcl-say "~C[?1049l~C[?25h~C[?1000l~C[?1002l~C[?1003l~C[?1006l~C[?2004l~C[0m" #1=(code-char 27) #1# #1# #1# #1# #1# #1# #1#)
              (t4-log "linux: ~A ended: ~S" (first *pcl-ran*) r)
              (cond (*pcl-next* (setq past t))
                    ((and go-on (not (equal r '(:exit 0))) (< (- (get-internal-real-time) t0) (* 5 internal-time-units-per-second)))
                     (setq past nil))                                     ; nothing to go on with after all
                    (t (%pcl-line "")
                       (%pcl-line "~A ended~:[: ~S~;.~*~]  Enter: ~:[start it again.~;go on.  N: a new conversation.~]"
                                  (second (assoc (first *pcl-ran*) *pcl-programs*)) (equal r '(:exit 0)) (second r) claude)
                       (setq past (not (eql #\n (%pcl-wait-key))))))))
        (error (e)
          (t4-log "linux: ~A" e)
          (%pcl-line "~A" (or (ignore-errors (princ-to-string e)) "an error"))
          (%pcl-line "Enter: once more.")
          (%pcl-wait-key))))))

;;; ---- the settings, on the window's other side --------------------------------------------------------
(defvar +t4s-bg+) (defvar +t4s-ink+) (defvar +t4s-dim+) (defvar +t4s-button+) (defvar +t4s-accent+)     ; t420-settings.lisp
(defun %pcl-refused ()
  "Up to three hosts the program asked for by name and may not reach, the latest first."
  (let ((l nil))
    (loop for x in modus-int::*lx-log* for n from 0 below 500
          do (when (and (eq (car x) :name) (%pcl-host-p (second x)) (not (%pcl-under-p (second x))))
               (pushnew (second x) l :test #'string=)))
    (let ((l (nreverse l))) (subseq l 0 (min 3 (length l))))))
(defun %pcl-state ()
  "One line about what runs."
  (let ((lx *pcl-linux*) (name (second (assoc (or (first *pcl-ran*) (%pcl-get :program)) *pcl-programs*))))
    (if (null lx) "nothing runs"
        (let ((all (modus-int::lx-all lx)) (min (floor (- (get-internal-real-time) *pcl-since*) (* 60 internal-time-units-per-second))))
          (format nil "~A runs: ~D process~:*~[~;~:;es~], ~D MB, ~:[~D h ~D min~;~*~D min~]" name (length all)
                  (ash (loop for p in all sum (or (ignore-errors (modus-int::space-used (modus-int::lx-space p))) 0)) -8)
                  (< min 60) (floor min 60) (mod min 60))))))
(defvar *pcl-hits* nil "What can be pressed in the settings: ((KIND ARGUMENT) X Y WIDTH HEIGHT) each.")
(defun %pcl-panel (done)
  "The settings: (values DRAW KEY PRESS), functions of the framebuffer, of a key and of a point.  DONE closes them."
  (let ((typed "") (proxy "") (into :host) (sure nil) (sure-at 0) (said nil))
    (labels ((changed-p () (and *pcl-linux* (not (and (eq (first *pcl-ran*) (%pcl-get :program)) (equal (third *pcl-ran*) (%pcl-get :proxy))))))   ; the hosts are used at once
             (keep (key value) (setq said (if (%pcl-set key value) nil "Kept until this machine restarts: it has no data volume.")))
             (add (h)
               (let ((h (string-downcase (string-trim " " h))) (hosts (%pcl-get :hosts)))
                 (cond ((not (%pcl-host-p h)) (setq said "That is not a host's name, as in example.com."))
                       ((>= (length hosts) 10) (setq said "Ten hosts are the most."))
                       (t (setq typed "") (keep :hosts (append (remove h hosts :test #'string=) (list h)))))))
             (use ()
               (if (%pcl-proxy-parts proxy) (progn (keep :proxy proxy) (setq proxy "" into :host))
                   (setq said "A proxy is host:port, or user:password@host:port.")))
             (sure-p (what) (and (eq sure what) (< (- (get-internal-real-time) sure-at) (* 5 internal-time-units-per-second))))
             (act (kind &optional x)
               (unless (member kind '(:sign-out :erase)) (setq sure nil))
               (setq said nil)
               (ecase kind
                 (:program (keep :program x))
                 (:remove (keep :hosts (remove x (%pcl-get :hosts) :test #'string=)))
                 (:add (add (or x typed)))
                 (:into (setq into x))
                 (:proxy (if x (use) (keep :proxy nil)))
                 (:usual (keep :hosts (copy-list *pcl-hosts*)))
                 (:mb (keep :mb x))
                 ((:sign-out :erase)
                  (cond ((not (sure-p kind)) (setq sure kind sure-at (get-internal-real-time)))
                        ((< (- (get-internal-real-time) sure-at) (floor internal-time-units-per-second 2)))      ; a double click is not an answer
                        (t (setq *pcl-next* kind sure nil) (funcall done))))
                 (:restart (setq *pcl-next* :restart) (funcall done))
                 (:done (funcall done))))
             (draw (fb)
               (let ((y 16) (hosts (%pcl-get :hosts)))
                 (setq *pcl-hits* nil)
                 (flet ((text (x y s &key (color +t4s-ink+) bold (size 13)) (glass:fb-text fb x y s :size size :color color :font (glass:default-font bold)))
                        (button (x y label kind &key on warn arg)
                          (let ((w (+ 20 (glass:text-width label :size 12 :font (glass:default-font nil)))))
                            (glass:fb-rect fb x y w 24 (cond (warn #xff7b72) (on +t4s-accent+) (t +t4s-button+)))
                            (glass:fb-text fb (+ x 10) (+ y 5) label :size 12 :color (if (or on warn) +t4s-bg+ +t4s-ink+) :font (glass:default-font nil))
                            (push (list (list kind arg) x y w 24) *pcl-hits*)
                            (+ x w 8)))
                        (box (y what shown label)
                          (glass:fb-rect fb 120 (- y 4) 330 24 #x0b0f14)
                          (when (eq into what) (glass:fb-rect fb 120 (+ y 19) 330 1 +t4s-accent+))
                          (glass:fb-text fb 126 (+ y 1) (if (or (eq into what) (plusp (length shown)))
                                                            (concatenate 'string (subseq shown (max 0 (- (length shown) 44))) (if (eq into what) "_" ""))
                                                            label)
                                         :size 12 :color (if (or (eq into what) (plusp (length shown))) +t4s-ink+ +t4s-dim+) :font (glass:default-font nil))
                          (push (list (list :into what) 120 (- y 4) 330 24) *pcl-hits*)))
                   (glass:fb-fill fb +t4s-bg+)
                   (text 16 (+ y 4) "Program" :bold t)
                   (let ((x 120)) (dolist (p *pcl-programs*) (setq x (button x y (second p) :program :on (eq (first p) (%pcl-get :program)) :arg (first p)))))
                   (text 120 (+ y 32) (%pcl-state) :color +t4s-dim+ :size 12)
                   (incf y 62)
                   (text 16 y "Network" :bold t)
                   (dolist (h hosts)
                     (text 120 y h :color (if (member h *pcl-lost* :test #'string=) #xf2c14e +t4s-ink+))
                     (when (member h *pcl-lost* :test #'string=)
                       (text (+ 130 (glass:text-width h :size 13 :font (glass:default-font nil))) (+ y 1) "no address found" :color #xf2c14e :size 11))
                     (button 460 (- y 4) "Remove" :remove :arg h)
                     (incf y 28))
                   (unless hosts (text 120 y "none: the program is offline" :color +t4s-dim+) (incf y 28))
                   (box y :host typed "a host to add")
                   (let ((x (button 460 (- y 4) "Add" :add))) (unless (equal hosts *pcl-hosts*) (button x (- y 4) "Usual ones" :usual)))
                   (incf y 28)
                   (text 120 y "These, by HTTPS, and nothing else.  Every program in the window has the same." :color +t4s-dim+ :size 11)
                   (incf y 18)
                   (let ((missing (and (eq (%pcl-get :program) :claude) (find-if-not (lambda (h) (member h hosts :test #'string=)) *pcl-hosts*))))
                     (when missing (text 120 y (format nil "Claude Code needs ~A." missing) :color #xf2c14e :size 12) (incf y 18)))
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
                     (cond ((and now modus-int::*pcl-proxy-said*) (text 120 y (format nil "The proxy said: ~A" modus-int::*pcl-proxy-said*) :color #xf2c14e :size 12) (incf y 18))
                           (now (text 120 y "The desk makes the tunnels: no program sees the proxy or its password." :color +t4s-dim+ :size 11) (incf y 18))))
                   (incf y 6)
                   (text 16 (+ y 4) "Memory" :bold t)
                   (let ((x 120)) (dolist (mb '(1024 2048 3072)) (setq x (button x y (format nil "~D GB" (ash mb -10)) :mb :on (= mb (%pcl-get :mb)) :arg mb)))
                     (when *pcl-at* (text (+ x 6) (+ y 5) "from the desk's next start" :color +t4s-dim+ :size 11)))
                   (incf y 38)
                   (text 16 (+ y 4) "Kept" :bold t)
                   (let ((x (button 120 y (if (sure-p :sign-out) "Sure?  Sign out" "Sign out") :sign-out :warn (sure-p :sign-out))))
                     (setq x (button x y (if (sure-p :erase) "Sure?  Erase all" "Erase all") :erase :warn (sure-p :erase)))
                     (when *pcl-tree*
                       (text (+ x 6) (+ y 5) (format nil "/home and /work: ~D of ~D MB" (ceiling modus-int::*lxd-at* 2048) (floor modus-int::*lxd-half* 2048)) :color +t4s-dim+ :size 11)))
                   (text 120 (+ y 30) "On this disk, the login too, and not encrypted.  Signing out here erases it here only." :color +t4s-dim+ :size 11)
                   (incf y 60)
                   (let ((x (button 120 y "Done" :done :on (not (changed-p)))))
                     (setq x (button x y (if *pcl-linux* "Restart the program" "Start the program") :restart :on (changed-p)))
                     (text (+ x 6) (+ y 5) (cond (said) ((changed-p) "to use what was changed") (t "")) :color (if said #xf2c14e +t4s-dim+) :size 12)))))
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
               (let ((h (find-if (lambda (h) (destructuring-bind (k hx hy hw hh) h (declare (ignore k)) (and (<= hx x (+ hx hw -1)) (<= hy y (+ hy hh -1))))) *pcl-hits*)))
                 (when h (act (first (first h)) (second (first h)))))))
      (values #'draw #'key #'press))))

;;; ---- the window ---------------------------------------------------------------------------------------
(defvar *pcl-called* nil "(what the program calls itself . the window's title for it).")
(defun %pcl-title (settings-p)
  "The desk's word first: a program can say what it likes about itself, not whose window it is."
  (let ((name (cond (settings-p :settings) (t (or (and *pcl-linux* *pcl-tm* (glass-term::terminal-title *pcl-tm*)) (first *pcl-ran*) (%pcl-get :program))))))
    (unless (and *pcl-called* (eq name (car *pcl-called*)))
      (let ((s (cond ((eq name :settings) "settings")
                     ((stringp name) (string-trim " " (remove-if-not (lambda (c) (< 31 (char-code c) #x250)) name)))
                     (t (second (assoc name *pcl-programs*))))))
        (when (or (null s) (string= s "")) (setq s (second (assoc (first *pcl-ran*) *pcl-programs*))))
        (setq *pcl-called* (cons name (concatenate 'string "space/linux: " (subseq s 0 (min 80 (length s))))))))
    (cdr *pcl-called*)))
(defun %pcl-app (fb)
  "The desk's app contract: (values on-key on-pointer tick copy-p close resize text-p ... title-fn props-fn)."
  (unless *pcl-lock* (setq *pcl-lock* (sb-thread:make-mutex :name "linux")))
  (unless *pcl-set* (%pcl-settings))
  (let ((tm (or *pcl-tm*
                (setq *pcl-tm* (glass-term:make-terminal :cols 20 :rows 4 :ppem 15 :font (or *kiln-mono-font* (glass:default-font)) :nerd-font nil
                                                         :pty 'claude-type))))
        (panel nil) (panel-key nil) (panel-press nil) (dirty nil) (drawn-at 0) (held nil))
    (when (symbolp (glass-term::terminal-pty tm)) (setf (glass-term::terminal-pty tm) #'claude-type))
    (labels ((fit (w h)
               (glass-term:resize-terminal-px tm w h)
               (setf (glass-term::terminal-drawn-chars tm) nil dirty t)
               (setq *pcl-size* (cons (glass-term::terminal-cols tm) (glass-term::terminal-rows tm))))
             (flip ()
               (if panel
                   (progn (setq panel nil dirty nil) (glass:fb-fill fb (glass-term::pal 0)) (setf (glass-term::terminal-drawn-chars tm) nil))
                   (progn (multiple-value-setq (panel panel-key panel-press) (%pcl-panel #'flip)) (setq dirty t)))))
      (setf (glass-term:terminal-fb tm) fb)
      (glass:fb-fill fb (glass-term::pal 0))
      (fit (glass:fb-width fb) (glass:fb-height fb))
      (pushnew '%pcl-tick *t4-wait-hooks*)
      (unless (and *pcl-thread* (sb-thread:thread-alive-p *pcl-thread*))
        (setq *pcl-thread* (sb-thread:make-thread '%pcl-main :name "linux")))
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
                          (unless (%pcl-draw-qr tm fb) (glass:fb-fill fb (glass-term::pal 0)) (glass-term::render tm)))
                        dirty))))
              nil nil #'fit t nil nil nil nil
              (lambda () (%pcl-title panel)) #'flip))))

;;; ---- programs' own windows ----------------------------------------------------------------------------
;;; modus's x64-linux-wayland.lisp is the server they draw through.  Each of their windows is one of the desk's, with
;;; the desk's frame, and a title that says where it comes from.

(defun %pcl-window-title (win) (let ((s (modus-int::wlwin-title win))) (concatenate 'string "space/linux: " (if (string= s "") "a window" s))))
(defun %pcl-window-app (win)
  (lambda (fb)
    (modus-int::wl-tell win :size (glass:fb-width fb) (glass:fb-height fb))
    (values (lambda (down ks) (modus-int::wl-tell win :key down ks))
            (lambda (mask x y) (modus-int::wl-tell win :pointer mask x y))
            (lambda () (let ((box (modus-int::wl-draw win (glass:fb-pixels fb) (glass:fb-width fb) (glass:fb-height fb)))) (when box (glass:fb-touch fb)) box))
            nil
            (lambda () (setf (modus-int::wlwin-host win) nil) (modus-int::wl-tell win :close))
            (lambda (w h)
              (glass:fb-resize fb w h) (modus-int::wl-relayer-later win)
              (unless (and (= w (modus-int::wlwin-shown-w win)) (= h (modus-int::wlwin-shown-h win))) (modus-int::wl-tell win :size w h)))
            t nil nil nil nil
            (lambda () (%pcl-window-title win)))))
(defun %pcl-windows (what win)
  "WL-HOST: on the programs' thread, WIN opened, closed, or has another size."
  (let ((desk *kiln-desk*))
    (case what
      (:open (%pcl-desk (lambda ()
               (let ((label "space/linux: window"))
                 (glass.wm:wm-register-app desk label (%pcl-window-app win) :width (modus-int::wlwin-w win) :height (modus-int::wlwin-h win) :format :xrgb)
                 (unwind-protect (setf (modus-int::wlwin-host win) (glass.wm:wm-open desk label))
                   (setf (glass.wm::wm-apps desk) (remove label (glass.wm::wm-apps desk) :key #'first :test #'equal)))))))
      (:close (let ((s (shiftf (modus-int::wlwin-host win) nil))) (when s (%pcl-desk (lambda () (when (member s (glass.wm::wm-surfaces desk)) (glass.wm::wm-close desk s)))))))
      (:size (let ((s (modus-int::wlwin-host win))) (when s (%pcl-desk (lambda () (glass.wm::wm-resize desk s (modus-int::wlwin-w win) (modus-int::wlwin-h win))))))))))
(defun %pcl-wayland (desk)
  "Let programs open windows on DESK."
  (when (typep desk 'glass.wm::wm)
    (setq modus-int::*wl-screen* (cons (glass:fb-width (glass.wm::wm-fb desk)) (glass:fb-height (glass.wm::wm-fb desk))) modus-int::*wl-host* '%pcl-windows)))

(defun %pcl-on-desk (desk dw dh)
  (when (and (ignore-errors (%pcl-file :linux-programs)) (%pcl-file :linux-files))
    (%kiln-desk-register-app desk "space/linux" '%pcl-app :width (min dw 860) :height (min (- dh 80) 640))))
(setq *kiln-desk-setup-hooks* (append (remove '%pcl-on-desk *kiln-desk-setup-hooks*) (list '%pcl-on-desk)))
