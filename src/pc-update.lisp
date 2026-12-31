;;;; pc-update.lisp -- the desk updated over the network, and the SSH server that brings it.
;;;;
;;;; TWO VERSIONS ON THE DISK.  Beside \MODUS.EFI, \MODUS.SUM and \CORE.BIN (version 1) the partition
;;;; can hold \MODUS2.EFI, \MODUS2.SUM and \CORE2.BIN (version 2) and \SLOT.BIN, one sector that says
;;;; which one starts: "SLOT", the good one (a byte, 1 or 2), the one to try (1, 2 or 0).  An update is
;;;; written into the one that is not running, read back, and set to be tried.  The first stage
;;;; (modus boot/efi-first/first.c) clears the try BEFORE it starts it, so a version that hangs is
;;;; gone after the next power cycle; one that runs for a minute makes itself the good one here.
;;;;
;;;; The files are made once, by the install, each in one run of clusters and longer than it needs
;;;; to be: an update writes sectors of them and their length in the directory, never the FAT.  No
;;;; such files (a stick, a card): no updates, and nothing else changes.
;;;;
;;;; SSH is conch's server on port 22, OFF unless the settings say :ssh :yes and give a key in
;;;; :ssh-keys ("ssh-ed25519 AAAA..." strings) -- or CONFIG.TXT's ssh = yes and ssh-key.  conch
;;;; takes ANY key when its list of keys is empty, so without a key nothing listens.  The host key
;;;; is made from the disk's own seed (t420-entropy.lisp), the same every start.  Forwarding is off.
;;;;     ssh desk                      a Lisp prompt
;;;;     ssh desk '(+ 1 2)'            one form, run on the desk's own thread
;;;;     ssh desk log                  the log so far
;;;;     ssh desk put efi|sum|core N   N bytes from standard input into the version not running
;;;;     ssh desk try                  check it, and start it at the next restart
;;;;     ssh desk restart

(in-package :cl-user)

;;; ---- the versions' files -----------------------------------------------------------------------------
(defvar *pcu* nil "((KIND LBA CAPACITY-IN-SECTORS BYTES ENTRY-LBA ENTRY-OFFSET) ...), from PC-SLOTS-FIND.")
(defparameter *pcu-names* '(("MODUS   EFI" . :efi1) ("MODUS   SUM" . :sum1) ("CORE    BIN" . :core1)
                            ("MODUS2  EFI" . :efi2) ("MODUS2  SUM" . :sum2) ("CORE2   BIN" . :core2)
                            ("SLOT    BIN" . :slot)))

(defun pc-slots-find ()
  "*PCU* from the partition's root directory: each file that is one run of clusters, with all it has."
  (setq *pcu* nil)
  (when *pcd*
    (multiple-value-bind (p0 p1) (%pcf-partition)
      (let* ((b (%pcf-sector p0)) (spc (aref b 13)) (fat (+ p0 (%pcf-u16 b 14)))
             (data (+ fat (* (aref b 16) (%pcf-u32 b 36)))) (cached nil) (cv nil))
        (labels ((lba (c) (+ data (* spc (- c 2))))
                 (next (c) (let ((s (+ fat (floor c 128))))
                             (unless (eql s cached) (setq cv (%pcf-sector s) cached s))
                             (logand (%pcf-u32 cv (* 4 (mod c 128))) #x0FFFFFFF)))
                 (run (c) (let ((n 1))          ; the clusters in a row from C, NIL when the chain goes elsewhere: 2 GB are 524288
                            (loop (let ((s (floor (+ c n -1) 128)))
                                    (unless (%pcd-read (+ fat s) 64) (return nil))
                                    (loop for i fixnum from (- (+ c n -1) (* 128 s)) below 8192
                                          do (let ((x (logand (mem-ref (+ #x30000 (* 4 i)) :u32) #x0FFFFFFF)))
                                               (cond ((= x (+ c n)) (setq n (+ n 1)))
                                                     ((>= x #x0FFFFFF8) (return-from run n))
                                                     (t (return-from run nil))))))))))
          (let ((c (%pcf-u32 b 44)) (steps 0) (found nil))
            (loop
              (when (or (< c 2) (>= c #x0FFFFFF8) (> (incf steps) 64)) (return))
              (dotimes (s spc)
                (let ((v (%pcf-sector (+ (lba c) s))))
                  (dotimes (k 16)
                    (let ((e (* 32 k)))
                      (unless (or (member (aref v e) '(0 #xE5)) (logtest (aref v (+ e 11)) #x18))
                        (let ((kind (cdr (assoc (map 'string #'code-char (subseq v e (+ e 11))) *pcu-names* :test #'string=)))
                              (c0 (+ (* 65536 (%pcf-u16 v (+ e 20))) (%pcf-u16 v (+ e 26)))))
                          (when (and kind (>= c0 2))
                            (push (list kind c0 (%pcf-u32 v (+ e 28)) (+ (lba c) s) e) found))))))))
              (setq c (next c)))
            (dolist (f found)
              (destructuring-bind (kind c0 size at e) f
                (let ((n (run c0)))
                  (if (and n (<= (+ (lba c0) (* n spc)) p1))
                      (push (list kind (lba c0) (* n spc) size at e) *pcu*)
                      (t4-log "update: ~A is in pieces: not used" kind)))))))))
    *pcu*))

(defun pc-slot-running ()
  "The version the first stage started, 1 or 2 (second value: it was a try); NIL when it did not say."
  (when (and (= (mem-ref #x1D280 :u32) #x454C4946) (zerop (mem-ref #x1D28C :u32)))
    (let* ((at (mem-ref #x1D288 :u32)) (n (mem-ref (+ at 80) :u8)))
      (and (> at #x100000) (= (mem-ref at :u32) #x55444F4D) (<= 1 n 2)
           (values n (= 1 (mem-ref (+ at 81) :u8)))))))

(defun %pcu-file (what &optional (slot (let ((r (pc-slot-running))) (and r (- 3 r)))))
  "WHAT (:EFI :SUM :CORE) of version SLOT, the one not running."
  (unless slot (error "the first stage has no second version on this disk"))
  (unless *pcu* (pc-slots-find))
  (or (assoc (cdr (assoc what (if (= slot 1) '((:efi . :efi1) (:sum . :sum1) (:core . :core1))
                                  '((:efi . :efi2) (:sum . :sum2) (:core . :core2)))))
             *pcu*)
      (error "no file for ~A of version ~D on this disk" what slot)))

(defmacro %pcu-writing (ranges &body body)
  "BODY with the RANGES, (LBA SECTORS) each, writable."
  `(progn (setq *pcd-also* ,ranges) (unwind-protect (progn ,@body) (setq *pcd-also* nil))))

(defun %pcu-write (file offset v end)
  "Octets 0..END of V at byte OFFSET (a sector's start) of FILE, a last part of a sector filled with 0."
  (let ((lba (+ (second file) (floor offset 512))) (at 0))
    (when (> (+ (floor offset 512) (ceiling end 512)) (third file)) (error "longer than its place on the disk"))
    (%pcu-writing (list (list (second file) (third file)))
      (loop while (< at end)
            do (let* ((n (min 32768 (- end at))) (sectors (ceiling n 512)))
                 (dotimes (i n) (setf (mem-ref (+ #x30000 i) :u8) (aref v (+ at i))))
                 (loop for i from n below (* 512 sectors) do (setf (mem-ref (+ #x30000 i) :u8) 0))
                 (unless (%pcd-write lba sectors) (error "sector ~D was not written" lba))
                 (incf lba sectors) (incf at n))))
    t))

(defun %pcu-read (file offset v start end)
  "FILE's octets from byte OFFSET (a sector's start) into V, START to END."
  (let ((lba (+ (second file) (floor offset 512))) (at start))
    (loop while (< at end)
          do (let* ((n (min 32768 (- end at))) (sectors (ceiling n 512)))
               (unless (%pcd-read lba sectors) (error "sector ~D unreadable" lba))
               (dotimes (i n) (setf (aref v (+ at i)) (mem-ref (+ #x30000 i) :u8)))
               (incf lba sectors) (incf at n)))
    v))

(defun %pcu-size (file bytes)
  "The length BYTES in FILE's directory entry."
  (destructuring-bind (kind lba sectors size at e) file
    (declare (ignore lba size))
    (when (> bytes (* 512 sectors)) (error "longer than its place on the disk"))
    (unless (%pcd-read at 1) (error "sector ~D unreadable" at))
    (dotimes (i 4) (setf (mem-ref (+ #x30000 e 28 i) :u8) (ldb (byte 8 (* 8 i)) bytes)))
    (%pcu-writing (list (list at 1)) (unless (%pcd-write at 1) (error "the directory was not written")))
    (unless (pc-disk-sync) (error "the disk did not flush"))
    (setf (fourth (assoc kind *pcu*)) bytes)
    t))

(defun %pcu-block (lba n)
  "The first stage's check word of the N bytes at LBA (first.c BLOCK), read from the disk."
  (let ((s #x4D4F4455) (left n))
    (loop while (plusp left)
          do (let* ((take (min left 32768)) (words (floor take 4)))
               (unless (%pcd-read lba (ceiling take 512)) (error "sector ~D unreadable" lba))
               (dotimes (i words)
                 (setq s (logxor (logand #xFFFFFFFF (logior (ash s 5) (ash s -27))) (mem-ref (+ #x30000 (* 4 i)) :u32))))
               (loop for i from (* 4 words) below take
                     do (setq s (logxor (logand #xFFFFFFFF (logior (ash s 5) (ash s -27))) (mem-ref (+ #x30000 i) :u8))))
               (incf lba 64) (decf left take)))
    s))

(defun %pcu-u32s (file)
  (let ((v (make-array (floor (fourth file) 4))))
    (loop for i from 0 below (length v) by 128
          for lba from (second file)
          do (unless (%pcd-read lba 1) (error "sector ~D unreadable" lba))
             (dotimes (k (min 128 (- (length v) i))) (setf (aref v (+ i k)) (mem-ref (+ #x30000 (* 4 k)) :u32))))
    v))

(defvar *pcu-checking* nil "A check under way: (((LBA BYTES WORD) ...) . BLOCKS).")
(defun %pcu-check-start ()
  "What must be read back of the version not running, against its own list of check words."
  (let* ((sum (%pcu-file :sum)) (efi (%pcu-file :efi)) (core (%pcu-file :core)) (w (%pcu-u32s sum)) (out nil))
    (unless (and (>= (length w) 5) (= (aref w 0) #x314D5553) (<= (+ 5 (aref w 3) (aref w 4)) (length w)))
      (error "its list of checks is not one"))
    (loop for (file bytes blocks at) in (list (list efi (aref w 1) (aref w 3) 5) (list core (aref w 2) (aref w 4) (+ 5 (aref w 3))))
          do (unless (and (= bytes (fourth file)) (= blocks (ceiling bytes 1048576)))
               (error "~A is ~D bytes and should be ~D" (first file) (fourth file) bytes))
             (dotimes (k blocks)
               (push (list (+ (second file) (* 2048 k)) (min 1048576 (- bytes (* 1048576 k))) (aref w (+ at k))) out)))
    (setq *pcu-checking* (cons (nreverse out) (length out)))))
(defun %pcu-check-step ()
  "One megabyte of the check: how many are left."
  (let ((b (pop (car *pcu-checking*))))
    (when b (unless (= (%pcu-block (first b) (second b)) (third b)) (error "what the disk holds at sector ~D is not what was sent" (first b))))
    (length (car *pcu-checking*))))

(defun %pcu-slot-write (good try)
  (let ((file (or (assoc :slot *pcu*) (error "no SLOT.BIN on this disk"))) (v (make-array 512 :initial-element 0)))
    (replace v (list 83 76 79 84 good try))
    (%pcu-write file 0 v 512)
    (unless (pc-disk-sync) (error "the disk did not flush"))
    t))

(defun pc-slot-try ()
  "Have the version not running tried at the next start."
  (let ((r (pc-slot-running))) (%pcu-slot-write r (- 3 r))))

(defvar *pcu-kept* nil)
(defvar *pcu-writer* nil "Who writes the version not running, if anybody: :SSH, or :RELEASE (pc-live-system.lisp).")
(defun %pcu-keep ()
  "A minute after the start: a version that was a try is the good one from now on."
  (setq *pcu-kept* t)
  (multiple-value-bind (slot try) (pc-slot-running)
    (when (and slot try)
      (pc-slots-find)
      (%pcu-slot-write slot 0)
      (t4-log "update: version ~D runs: it is the one that starts from now on" slot))))

;;; ---- forms for the desk's thread ----------------------------------------------------------------------
;;; The disk's sector buffer, the screen and the desk's own state belong to the desk's thread.
(defvar *t4h-jobs* nil "(THUNK DONE VALUE ERROR) each, oldest last.")
(defvar *t4h-lock* nil)
(defun %t4h-desk (thunk)
  "THUNK's value, run on the desk's thread; its error signalled here."
  (let ((job (list thunk nil nil nil)))
    (sb-thread:with-mutex (*t4h-lock*) (push job *t4h-jobs*))
    (loop until (second job) do (modus-int::%sleep-ms 1))
    (if (fourth job) (error "~A" (fourth job)) (third job))))
(defun %t4h-serve ()
  "What was asked of the desk's thread, for at most 40 ms."
  (when *t4h-jobs*
    (let ((end (+ (get-internal-real-time) (floor internal-time-units-per-second 25))))
      (loop
        (let ((job (sb-thread:with-mutex (*t4h-lock*)
                     (let ((j (car (last *t4h-jobs*)))) (when j (setq *t4h-jobs* (butlast *t4h-jobs*))) j))))
          (unless job (return))
          (handler-case (setf (third job) (funcall (first job)))
            (error (e) (setf (fourth job) (or (ignore-errors (princ-to-string e)) "an error"))))
          (setf (second job) t)
          (when (> (get-internal-real-time) end) (return)))))))

;;; ---- the SSH server --------------------------------------------------------------------------------------
(defvar *t4h* nil "The server's thread, :OFF, :FAILED or NIL (not looked at yet).")
(defvar *t4h-at* 0 "When the desk was first idle.")
(defvar *t4h-tried* 0 "The second (from *T4H-AT*) of the last try to start it.")
(defvar *t4h-port* 22)

(defun %t4h-setting (key name)
  (or (t4-setting key) (and (fboundp 'pc-config) (funcall 'pc-config name))))
(defun %t4h-wanted-p ()
  (let ((v (%t4h-setting :ssh "ssh"))) (or (eq v :yes) (and (stringp v) (string-equal v "yes")))))
(defun %t4h-keys ()
  "The keys that may log in, 32 bytes each: those that can be read."
  (let ((v (%t4h-setting :ssh-keys "ssh-key")))
    (loop for line in (if (listp v) v (list v))
          for words = (and (stringp line) (%t4r-words line))
          for key = (and (cdr words) (string= (first words) "ssh-ed25519")
                         (ignore-errors (conch::parse-ed25519-blob (conch::base64-decode (second words)) "a key")))
          if (and key (= (length key) 32)) collect key
          else do (t4-log "ssh: a key that is not an ssh-ed25519 one is left out"))))
(defun %t4h-host-key ()
  "(SECRET PUBLIC), from the disk's lasting seed; not the client's identity, which is that seed itself."
  (let ((secret (subseq (%t4e-sha512 (%t4e-cat (%t4e-tag "t420 ssh host key") *t4e-identity*)) 0 32)))
    (list secret (natrium:ed25519-public-key secret))))

(defun %t4h-say (chan fmt &rest args) (conch:chan-write chan (conch::string->utf8 (apply #'format nil fmt args))))
(defun %t4h-eval (text)
  "TEXT's form's value printed, or its error; second value the exit code."
  (handler-case (values (%t4h-desk (lambda () (let ((*package* (find-package :cl-user))) (prin1-to-string (eval (read-from-string text)))))) 0)
    (error (e) (values (format nil "error: ~A" e) 1))))

(defun %t4h-put (chan what bytes)
  "BYTES bytes from CHAN into file WHAT of the version not running."
  (let* ((file (%t4h-desk (lambda () (pc-slots-find) (%pcu-file what)))) (piece 131072)
         (buf (make-array piece :element-type '(unsigned-byte 8))) (at 0) (t0 (get-internal-real-time)))
    (when (or (< bytes 20) (> bytes (* 512 (third file)))) (error "~D bytes do not fit its place on the disk" bytes))
    (%t4h-desk (lambda () (when *pcu-writer* (error "that version is being written already")) (setq *pcu-writer* :ssh)))
    (unwind-protect
         (progn
           (%t4h-desk (lambda () (%pcu-size file 0)))          ; half a file is never a version
           (loop while (< at bytes)
                 do (let ((n (min piece (- bytes at))))
                      (conch::chan-read-into chan buf 0 n)
                      (let ((from at)) (%t4h-desk (lambda () (%pcu-write file from buf n))))
                      (incf at n)))
           (%t4h-desk (lambda () (%pcu-size file bytes))))
      (setq *pcu-writer* nil))
    (%t4h-say chan "~A: ~D bytes in ~D s~%" what bytes
              (round (- (get-internal-real-time) t0) internal-time-units-per-second))
    0))

(defun %t4h-try (chan)
  (%t4h-desk (lambda () (pc-slots-find) (%pcu-check-start)))
  (loop until (zerop (%t4h-desk #'%pcu-check-step)))
  (%t4h-desk #'pc-slot-try)
  (%t4h-say chan "read back and right: version ~D is tried at the next start~%" (- 3 (pc-slot-running)))
  0)

(defun %t4h-log-text (&aux (s (make-string *t4-log-n*)))
  (dotimes (i *t4-log-n* s) (setf (char s i) (code-char (aref *t4-log* i)))))

(defun %t4h-prompt (chan)
  "A Lisp prompt on CHAN's terminal: a line is a form."
  (%t4h-say chan "Modus desk.  A form a line; Ctrl-D ends.~C~C> " #\Return #\Newline)
  (let ((line nil))
    (loop
      (let ((b (handler-case (conch::chan-read-byte chan) (error () (return 0)))))
        (cond ((and (= b 4) (null line)) (return 0))
              ((= b 3) (setq line nil) (%t4h-say chan "~C~C> " #\Return #\Newline))
              ((member b '(8 127)) (when line (pop line) (%t4h-say chan "~C ~C" #\Backspace #\Backspace)))
              ((member b '(10 13))
               (let ((text (conch::utf8->string (coerce (reverse line) '(simple-array (unsigned-byte 8) (*))))))
                 (setq line nil)
                 (%t4h-say chan "~C~C" #\Return #\Newline)
                 (when (string-equal (string-trim " " text) "exit") (return 0))
                 (when (plusp (length (string-trim " " text)))
                   (%t4h-say chan "~A~C~C" (%t4h-eval text) #\Return #\Newline))
                 (%t4h-say chan "> ")))
              ((>= b 32) (push b line)
               (conch:chan-write chan (make-array 1 :element-type '(unsigned-byte 8) :initial-element b))))))))

(defvar *t4h-commands* nil "((NAME . FUNCTION of the channel and the words after it) ...): other files' commands.")
(defun %t4h-session (command chan)
  (handler-case
      (let* ((text (string-trim '(#\Space #\Newline #\Return) (or command ""))) (w (%t4r-words text '(#\Space))))
        (cond ((null w) (%t4h-prompt chan))
              ((string= (first w) "log") (%t4h-say chan "~A" (%t4h-desk #'%t4h-log-text)) 0)
              ((and (string= (first w) "put") (= (length w) 3))
               (%t4h-put chan (or (cdr (assoc (second w) '(("efi" . :efi) ("sum" . :sum) ("core" . :core)) :test #'string=))
                                  (error "put efi, sum or core"))
                         (parse-integer (third w))))
              ((assoc (first w) *t4h-commands* :test #'string=)
               (apply (cdr (assoc (first w) *t4h-commands* :test #'string=)) chan (cdr w)))
              ((string= text "try") (%t4h-try chan))
              ((string= text "restart") (%t4h-say chan "restarting~%")
               (sb-thread:with-mutex (*t4h-lock*) (push (list (lambda () (modus-int::%sleep-ms 300) (pc-restart)) nil nil nil) *t4h-jobs*)) 0)
              (t (multiple-value-bind (out code) (%t4h-eval text) (%t4h-say chan "~A~%" out) code))))
    (error (e) (ignore-errors (%t4h-say chan "error: ~A~%" e)) 1)))

(defun %t4h-serve-connections (host keys)
  "Connections taken for as long as the desk runs.  One that cannot be taken (gone before it was looked at, no
   thread free for it) is not the end of the server; after five of those in a row it listens anew."
  (loop
    (let ((listen (conch::tcp-listen *t4h-port*)) (bad 0))
      (loop while (< bad 5)
            do (let ((conn nil))
                 (handler-case
                     (progn
                       (setq conn (conch::accept-conn listen))
                       (let ((conn conn))
                         (sb-thread:make-thread
                          (lambda () (handler-case (conch::serve-connection conn (first host) (second host) :authorized-keys keys
                                                                            :handler '%t4h-session :allow-forwarding nil)
                                       (error (e) (t4-log "ssh: a connection ended: ~A" e))))
                          :name "ssh connection"))
                       (setq bad 0))
                   (error (e)
                     (incf bad)
                     (t4-log "ssh: a connection was not taken: ~A" e)
                     (when conn (ignore-errors (sb-bsd-sockets:socket-close (conch::ssh-conn-socket conn))))
                     (sleep 1)))))
      (ignore-errors (sb-bsd-sockets:socket-close listen))
      (sleep 5))))

(defun t4-ssh-tick ()
  "An idle hook: the server started once the desk has a network and its randomness; the desk's thread
   lent to it; a tried version kept."
  (%t4h-serve)
  (when (zerop *t4h-at*) (setq *t4h-at* (get-internal-real-time)))
  (let ((up (floor (- (get-internal-real-time) *t4h-at*) internal-time-units-per-second)))
    (when (and (not *pcu-kept*) (> up 60))
      (handler-case (%pcu-keep) (error (e) (t4-log "update: ~A" e))))
    ;; a server that ended (its port could not be had, say) is tried again a minute later
    (when (and (or (eq *t4h* :failed) (and (typep *t4h* 'sb-thread:thread) (not (sb-thread:thread-alive-p *t4h*))))
               (> (- up *t4h-tried*) 60))
      (setq *t4h* nil))
    (when (and (null *t4h*) (> up 5) (integerp (first *t4-ip*)))
      (setq *t4h-tried* up)
      (cond ((not (%t4h-wanted-p)) (setq *t4h* :off))
            ((< (t4-entropy-ready) 100))                ; asked again
            (t (handler-case
                   (let ((keys (%t4h-keys)))
                     (cond ((null keys) (setq *t4h* :off) (t4-log "ssh: on in the settings, but no key may log in: off"))
                           ((null *t4e-identity*) (setq *t4h* :off) (t4-log "ssh: this disk has no seed for a host key: off"))
                           (t (setq *t4h-lock* (sb-thread:make-mutex :name "ssh jobs"))
                              (let ((host (%t4h-host-key)))
                                (setq *t4h* (sb-thread:make-thread (lambda () (handler-case (%t4h-serve-connections host keys)
                                                                                (error (e) (setq *t4h* :failed) (t4-log "ssh: ~A" e))))
                                                                   :name "ssh server")))
                              (t4-log "ssh: port ~D, ~D key~:P may log in" *t4h-port* (length keys)))))
                 (error (e) (setq *t4h* :failed) (t4-log "ssh: not started: ~A" e))))))))
