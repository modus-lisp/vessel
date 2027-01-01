;;;; pc-bootstrap.lisp -- a PC made into a desk from almost nothing: the network, and a signed release.
;;;;
;;;; `kiln bootstrap' makes a small disk image with one system on it: modus, the drivers of disks and wired
;;;; network cards, and what finds, checks and writes a release.  No desk, no fonts, no windows.  Started, it
;;;;   makes its own partition as large as the disk, when it is the only one there, and gives the files a
;;;;   desk needs their room (the second version, the data volume, the first version's own);
;;;;   gets an address by DHCP, and asks the relays CONFIG.TXT names for the newest release of the owners
;;;;   CONFIG.TXT names (pc-live.lisp: it trusts nobody else, and this file names neither);
;;;;   writes that release's whole system into version 2 of this disk (pc-live-system.lisp: every piece checked
;;;;   against the hash the release signs) and restarts into it.
;;;; From there it is a desk like any other, on the same two versions and the same updates.  What is here stays
;;;; as version 1 until an update takes its place: a desk that does not get through its first minute is tried
;;;; once more and then given up, and this one runs again and waits for a newer build.
;;;;
;;;; ANY STEP CAN BE CUT SHORT by the power.  A file gets its new place only when the place is written; what was
;;;; fetched is hashed at the next start and not fetched again.
;;;;
;;;; WHAT IT WRITES: the partition it was started from and, to make that longer, the disk's partition table.
;;;; Beside another partition it leaves the table alone and takes the room its own has.

(in-package :cl-user)

;;; ---- a screen of text --------------------------------------------------------------------------------------
;;; The firmware's framebuffer and the console's 8x8 letters, made larger.
(defvar *bs-lines* nil "(TEXT . COLOUR) each, the last one first.")
(defvar *bs-shown* 0 "How many of them were on the screen when it was last drawn whole.")
;; Modus' console puts them at #x1B100 when a machine starts from MODUS.EFI alone (pc-console.lisp).  A saved
;; core does not bring low memory back, so they are taken when this is loaded, on the machine that saves it.
(defun %bs-take-letters ()
  (let ((v (make-array 760 :element-type '(unsigned-byte 8))))
    (dotimes (i 760 v) (setf (aref v i) (mem-ref (+ #x1B100 i) :u8)))))
(defvar *bs-letters* (%bs-take-letters)
  "95 letters from the space on, a byte to a row, 8 rows.")
(defparameter *bs-paper* #x282828)
(defparameter *bs-ink* #xE6E6E6)
(defparameter *bs-dim* #x9A9A9A)

(defun %bs-size () "Screen pixels to a letter's pixel." (max 1 (floor *t4-h* 400)))
(defun %bs-top () (* 48 (%bs-size)))
(defun %bs-rows () (max 1 (floor (- *t4-h* (%bs-top) (* 16 (%bs-size))) (* 13 (%bs-size)))))
(defun %bs-columns () (max 1 (- (floor *t4-w* (* 8 (%bs-size))) 4)))

(defun %bs-rect (x y w h colour)
  (declare (fixnum x y w h colour))
  (loop for j fixnum from y below (min (+ y h) *t4-h*)
        do (let ((a (+ *t4-base* (* j *t4-pitch*) (* 4 x))))
             (dotimes (i (min w (- *t4-w* x))) (setf (mem-ref (+ a (* 4 i)) :u32) colour)))))
(defun %bs-text (string x y k colour)
  "STRING with its first letter at X, Y, each of a letter's pixels K x K."
  (dotimes (n (length string))
    (let* ((c (char-code (char string n))) (letter (* 8 (if (<= 32 c 126) (- c 32) 0))) (x0 (+ x (* 8 k n))))
      (when (<= (+ x0 (* 8 k)) *t4-w*)
        (dotimes (r 8)
          (let ((bits (aref *bs-letters* (+ letter r))))
            (dotimes (b 8) (when (logtest bits (ash 128 (- b))) (%bs-rect (+ x0 (* b k)) (+ y (* r k)) k k colour)))))))))
(defun %bs-row (n line)
  (let ((k (%bs-size)))
    (%bs-rect 0 (+ (%bs-top) (* 13 k n)) *t4-w* (* 13 k) *bs-paper*)
    (%bs-text (car line) (* 16 k) (+ (%bs-top) (* 13 k n) (* 2 k)) k (cdr line))))
(defun %bs-draw (again)
  "The last line; every line when AGAIN, or when the screen is full."
  (when (plusp *t4-w*)
    (let* ((rows (%bs-rows)) (n (length *bs-lines*)))
      (cond ((and (not again) (<= n rows)) (%bs-row (- n 1) (first *bs-lines*)))
            ((and (not again) (= n *bs-shown*)) (%bs-row (- rows 1) (first *bs-lines*)))
            (t (loop for i from (- (min n rows) 1) downto 0 for l in *bs-lines* do (%bs-row i l))
               (setq *bs-shown* n))))))
(defun %bs-screen ()
  (when (%t4-screen-up)
    (let ((k (%bs-size)))
      (%bs-rect 0 0 *t4-w* *t4-h* *bs-paper*)
      (%bs-text "MODUS" (* 16 k) (* 16 k) (* 2 k) *bs-ink*))
    (%bs-draw t)))

(defun %bs-lines-of (text)
  "TEXT in lines the screen can take, parted at spaces."
  (let ((w (if (plusp *t4-w*) (%bs-columns) 100)) (out nil))
    (loop
      (when (<= (length text) w) (return (nreverse (cons text out))))
      (let ((cut (or (position #\Space text :end (+ w 1) :from-end t) w)))
        (when (zerop cut) (setq cut w))
        (push (subseq text 0 cut) out)
        (setq text (string-left-trim " " (subseq text cut)))))))
(defun %bs-put (text colour)
  (dolist (l (%bs-lines-of text)) (push (cons l colour) *bs-lines*) (%bs-draw nil))
  (format t "~A~%" text)                        ; the serial port, and with it the log
  (ignore-errors (t4-log-flush)))
(defun bs-say (fmt &rest args) (%bs-put (apply #'format nil fmt args) *bs-ink*))
(defun bs-hint (fmt &rest args) (%bs-put (apply #'format nil fmt args) *bs-dim*))
(defun bs-now (fmt &rest args)
  "In the place of the last line."
  (setf (car (first *bs-lines*)) (apply #'format nil fmt args))
  (%bs-draw nil))

;;; ---- room on the disk ------------------------------------------------------------------------------------------
;;; The partition's own FAT32, by its sectors: a file here is one run of clusters, which the desk finds once and
;;; then writes without the file system (pc-update.lisp, pc-files.lisp).  The names are in the root directory
;;; already, empty: kiln put them there.
(defun %bs-volume ()
  "(:first P0 :spc S :fat F :copies K :size Z :data D :clusters N) of the partition this was started from."
  (multiple-value-bind (p0 p1) (%pcf-partition)
    (declare (ignore p1))
    (let* ((b (%pcf-sector p0)) (reserved (%pcf-u16 b 14)) (copies (aref b 16)) (size (%pcf-u32 b 36)) (spc (aref b 13)))
      (unless (and (= (%pcf-u16 b 510) #xAA55) (= (%pcf-u16 b 11) 512) (= (%pcf-u16 b 22) 0) (<= 1 copies 2) (plusp size) (plusp spc))
        (error "the partition this was started from is not FAT32"))
      (list :first p0 :spc spc :fat (+ p0 reserved) :copies copies :size size :data (+ p0 reserved (* copies size))
            :clusters (min (- (* 128 size) 2) (floor (- (%pcf-u32 b 32) reserved (* copies size)) spc)) :info (+ p0 (%pcf-u16 b 48))
            :root (%pcf-u32 b 44)))))
(defun %bs-lba (v c) (+ (getf v :data) (* (getf v :spc) (- c 2))))
(defun %bs-megabytes (v) (floor (* (getf v :clusters) (getf v :spc)) 2048))

(defun %bs-fat-read (v s n) (unless (%pcd-read (+ (getf v :fat) s) n) (error "the file table was not read")))
(defun %bs-fat-write (v s n) (dotimes (k (getf v :copies)) (%pcg-write (+ (getf v :fat) (* k (getf v :size)) s) n)))
(defun %bs-link (i) (logand (mem-ref (+ #x30000 (* 4 i)) :u32) #x0FFFFFFF))

(defun %bs-free-run (v n)
  "The first cluster of N free ones in a row, or NIL."
  (let ((run 0) (end (+ 2 (getf v :clusters))))
    (declare (fixnum run end))
    (loop for s from 0 below (getf v :size) by 64
          do (let ((base (* 128 s)))
               (declare (fixnum base))
               (%bs-fat-read v s (min 64 (- (getf v :size) s)))
               (dotimes (i (* 128 (min 64 (- (getf v :size) s))))
                 (let ((c (+ base i)))
                   (declare (fixnum c))
                   (when (>= c end) (return-from %bs-free-run nil))
                   (setq run (if (and (>= c 2) (zerop (%bs-link i))) (+ run 1) 0))
                   (when (= run n) (return-from %bs-free-run (- c n -1)))))))
    nil))

(defun %bs-chain (v first n)
  "The clusters FIRST and the N-1 after it, one file's."
  (let ((last (+ first n -1)))
    (loop for s from (* 64 (floor first 8192)) to (floor last 128) by 64
          do (let ((base (* 128 s)) (k (min 64 (- (getf v :size) s))))
               (%bs-fat-read v s k)
               (loop for c from (max first base) to (min last (+ base (* 128 k) -1))
                     do (setf (mem-ref (+ #x30000 (* 4 (- c base))) :u32) (if (= c last) #x0FFFFFFF (+ c 1))))
               (%bs-fat-write v s k)))
    (%pcg-sync)))

(defun %bs-unchain (v c)
  "The clusters of the chain that starts at C, free again."
  (loop while (<= 2 c (+ 1 (getf v :clusters)))
        do (let ((s (floor c 128)))
             (%bs-fat-read v s 1)
             (loop while (and (= s (floor c 128)) (<= 2 c (+ 1 (getf v :clusters))))
                   do (let ((next (%bs-link (mod c 128))))
                        (setf (mem-ref (+ #x30000 (* 4 (mod c 128))) :u32) 0)
                        (setq c next)))
             (%bs-fat-write v s 1)))
  (%pcg-sync))

(defun %bs-run-length (v c)
  "How many clusters from C on follow one another in its chain."
  (let ((n 0))
    (loop
      (let ((s (floor (+ c n) 128)))
        (%bs-fat-read v s 1)
        (loop for i from (mod (+ c n) 128) below 128
              do (let ((x (%bs-link i))) (incf n) (unless (= x (+ c n)) (return-from %bs-run-length n))))))))

(defun %bs-entry (v name)
  "(SECTOR OFFSET CLUSTER BYTES) of the root directory's NAME, eleven letters."
  (let ((c (getf v :root)))
    (loop repeat 64 while (<= 2 c (+ 1 (getf v :clusters)))
          do (dotimes (s (getf v :spc))
               (let ((d (%pcf-sector (+ (%bs-lba v c) s))))
                 (dotimes (k 16)
                   (let ((e (* 32 k)))
                     (when (and (not (logtest (aref d (+ e 11)) #x18)) (loop for ch across name for i from e always (= (char-code ch) (aref d i))))
                       (return-from %bs-entry
                         (list (+ (%bs-lba v c) s) e (+ (* 65536 (%pcf-u16 d (+ e 20))) (%pcf-u16 d (+ e 26))) (%pcf-u32 d (+ e 28)))))))))
             (%bs-fat-read v (floor c 128) 1)
             (setq c (%bs-link (mod c 128))))
    (error "~A is not on this disk: it is not one of kiln bootstrap's" name)))
(defun %bs-entry-set (entry cluster bytes)
  "One sector: the file is what it was, or this."
  (let ((d (%pcf-sector (first entry))) (e (second entry)))
    (%pcg-put d (+ e 20) 2 (ash cluster -16)) (%pcg-put d (+ e 26) 2 (logand cluster #xFFFF)) (%pcg-put d (+ e 28) 4 bytes)
    (%pcg-store d (first entry))
    (%pcg-sync)))

(defun %bs-copy (from to sectors)
  (let ((a 1) (b 1))
    (loop for o from 0 below sectors by 64
          do (let ((n (min 64 (- sectors o))))
               (unless (%pcd-read (+ from o) n) (error "sector ~D was not read" (+ from o)))
               (setq a (%pcg-sum n a))
               (%pcg-write (+ to o) n)))
    (%pcg-sync)
    (loop for o from 0 below sectors by 64
          do (let ((n (min 64 (- sectors o))))
               (unless (%pcd-read (+ to o) n) (error "sector ~D was not read" (+ to o)))
               (setq b (%pcg-sum n b))))
    (unless (= a b) (error "a copy on the disk differs from what was copied"))))

(defun %bs-place (v name megabytes)
  "NAME in one run of clusters with room for MEGABYTES at least, with what it has in it.  Its first sector if it moved, or NIL."
  (destructuring-bind (sector offset cluster bytes) (%bs-entry v name)
    (let ((n (ceiling (* megabytes 2048) (getf v :spc))))
      (unless (and (>= cluster 2) (>= (%bs-run-length v cluster) n))
        (let* ((to (or (%bs-free-run v n) (error "no ~D MB in one piece are free on this disk" megabytes))) (lba (%bs-lba v to)))
          (%bs-chain v to n)
          (if (plusp bytes)
              (%bs-copy (%bs-lba v cluster) lba (ceiling bytes 512))
              (%pcg-store (make-array 512 :initial-element 0) lba))
          (%bs-entry-set (list sector offset) to bytes)
          (when (>= cluster 2) (%bs-unchain v cluster))
          lba)))))

(defun %bs-info-unknown (v)
  "How many clusters are free, and from where: to be counted by whoever asks."
  (let ((i (%pcg-load (getf v :info) 1)))
    (when (and (= (%pcf-u32 i 0) #x41615252) (= (%pcf-u32 i 484) #x61417272))
      (%pcg-put i 488 8 #xFFFFFFFFFFFFFFFF) (%pcg-store i (getf v :info)) (%pcg-sync))))

(defun %bs-grow ()
  "The partition as long as the disk, if nobody else is on it."
  (let ((table (ignore-errors (%pcg-table))))
    (when (and table (= 1 (length (%pcg-parts table))))
      (%pcg-to-the-end)
      (destructuring-bind (old new) (pc-partition-grow)
        (when (> new old) (t4-log "bootstrap: the volume was ~D MB, and is ~D" (floor old 2048) (floor new 2048)))))))

(defparameter *bs-version* '(("SUM" . 1) ("EFI" . 64) ("CORE" . 512)) "Megabytes a version's files can have: those of a desk now, and more.")
(defun bs-room ()
  "What a desk needs on this disk.  Each step looks first whether it was done."
  (%bs-grow)
  (let* ((v (%bs-volume)) (mb (%bs-megabytes v)) (one (reduce #'+ *bs-version* :key #'cdr)))
    (flet ((place (names) (loop for name in names for (nil . m) in *bs-version* do (%bs-place v name m))))
      (when (< mb (+ one 200)) (error "this disk has ~D MB for a system, and ~D are needed: 2 GB or more is best" mb (+ one 200)))
      (place '("MODUS2  SUM" "MODUS2  EFI" "CORE2   BIN"))
      (let ((both (>= mb (+ (* 2 one) 264))))
        (when (zerop (fourth (%bs-entry v "DATA    IMG")))
          (let ((data (min 1024 (max 64 (- mb (if both (* 2 one) one) 200)))))
            (%bs-place v "DATA    IMG" data)
            (let ((e (%bs-entry v "DATA    IMG"))) (%bs-entry-set e (third e) (* data 1048576)))))
        ;; this system's own files, for the updates that will take their place
        (if both
            (place '("MODUS   SUM" "MODUS   EFI" "CORE    BIN"))
            (bs-hint "This disk is small: the desk will run from it, but it has no room for later systems.")))
      (%bs-info-unknown v)))
  (unless (pc-card-find) (error "the desk's files are not where they were put"))
  (pc-slots-find))

(defun %bs-format-device (bytes)
  "The data volume for fs-fat to format.  It writes a sector at a time, some thousand of them in a row, and a
   USB 2 stick takes 3 ms for each write whatever its size: sectors that follow each other go together."
  (let ((run (make-array 32768 :element-type '(unsigned-byte 8))) (at 0) (n 0))
    (declare (fixnum at n))
    (labels ((out ()
               (when (plusp n)
                 (dotimes (i (* 512 n)) (setf (mem-ref (+ #x30000 i) :u8) (aref run i)))
                 (unless (t4d-lun-write 1 at n) (error "data volume: write of ~D sectors at ~D failed" n at))
                 (setq n 0)))
             (in (off b)
               (cond ((and (zerop (mod off 512)) (= (length b) 512))
                      (let ((lba (floor off 512)))
                        (when (or (= n 64) (/= lba (+ at n))) (out))
                        (when (zerop n) (setq at lba))
                        (replace run b :start1 (* 512 n))
                        (incf n)))
                     (t (out) (%t4fs-write-bytes 1 off b)))
               (length b)))
      (%t4fs-fs "MAKE-FAT32-BLOCK-DEVICE" bytes (lambda (off n) (out) (%t4fs-read-bytes 1 off n)) #'in
                (lambda () (out) (or (t4d-sync) (error "the disk did not flush")))))))

(defun bs-data ()
  "The data volume, made at the first start."
  (or (t4-data-open)
      (let ((d (%bs-format-device (third (%pcd-data)))))
        (bs-hint "Making its volume for files.")
        (%t4fs-fs "FAT32-FORMAT" d :label "MODUS DATA")
        (%t4fs-fs "DEVICE-FLUSH" d)
        (or (t4-data-open) (error "the data volume: ~A" *t4-data-why*))))
  (t4-data-mount))

(defun bs-seed ()
  "Randomness for this disk's desk, and its key: only from a machine that has a source of it.  A desk without one makes do (t420-entropy.lisp)."
  (when (and *t4e-rdrand* (null *t4-seed-lba*))
    (let* ((v (%bs-volume)) (e (%bs-entry v "SEED    BIN")) (s (make-array 512 :initial-element 0)))
      (when (zerop (fourth e))
        (let ((lba (or (%bs-place v "SEED    BIN" 1) (%bs-lba v (third (%bs-entry v "SEED    BIN"))))))
          (replace s '(84 52 83 69 69 68 0 0))
          (replace s (%modus-hardware-entropy 96) :start1 8)
          (%pcg-store s lba)
          (%pcg-sync)
          (%bs-entry-set e (third (%bs-entry v "SEED    BIN")) 512)
          (pc-card-find))))))

;;; ---- the network -------------------------------------------------------------------------------------------------
(defun %bs-address () (cond ((integerp (first *t4-ip*)) *t4-ip*)
                            (*pun-net-on* (let ((s (modus-int::e1000-state-base))) (loop for k from #x18 to #x1B collect (mem-ref (+ s k) :u8))))))
(defun %bs-idle (seconds &optional until)
  "SECONDS of what a desk does between frames, or until UNTIL answers true."
  (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop
      (dolist (h *t4-idle-hooks*) (ignore-errors (funcall h)))
      (when (and until (funcall until)) (return t))
      (when (> (get-internal-real-time) end) (return nil))
      (modus-int::%sleep-ms 5))))
(defun bs-network ()
  "An address: the wired card's, or a USB adapter's, whenever there is one."
  (setq *t4-ip* (handler-case (or (%t4-net-up) (list :none)) (error (e) (list :error (princ-to-string e)))))
  (unless (%bs-address)
    ;; the USB controllers, for an adapter on one of them
    (ignore-errors (px-start)) (ignore-errors (t4-usb-start))
    (setq *pun-keep-ip* t)
    (pushnew 'pc-usb-net-keep *t4-idle-hooks*)
    (when *t4-wired* (pushnew 'pc-wired-keep *t4-idle-hooks*))
    (unless (%bs-idle 15 #'%bs-address)
      (bs-say (cond ((null *t4-wired*) "This computer has no network card this system can drive~{ (~A)~}.") (t "No address from the network yet: is the cable in?~*"))
              (and (null *t4-wired*) (ignore-errors (%t4-nics))))
      (bs-hint "A wired card, or a USB network adapter, with DHCP. Waiting for one.")
      (loop until (%bs-idle 60 #'%bs-address))))
  (bs-say "Network: ~{~D~^.~}" (%bs-address)))

;;; ---- the release ---------------------------------------------------------------------------------------------------
(defvar *bs-ca-bundle* nil "Certificates of the roots, PEM: kiln's, parsed when the image is made, then dropped.")
(defun bs-trust ()
  "The roots an https or wss server is checked against, and the resolver: DHCP's, no other."
  (when *bs-ca-bundle*
    (setf (symbol-value (find-symbol "*SYSTEM-TRUST-STORE*" "SEAL")) (funcall (find-symbol "MAKE-TRUST-STORE-FROM-PEM" "SEAL") *bs-ca-bundle*)
          *bs-ca-bundle* nil))
  (setq modus-int::*bare-dns-servers* nil
        modus-int::*bare-dns-own* (lambda () (let ((dns (mem-ref (+ (modus-int::e1000-state-base) #x58) :u32))) (and (plusp dns) dns)))))

(defun %bs-progress ()
  (let ((done (getf *lvs* :done)) (of (getf *lvs* :of)))
    (when (and (eq (getf *lvs* :stage) :fetching) of (plusp of))
      (bs-now "~A~A  ~3D%" (make-string (floor (* 40 done) of) :initial-element #\#) (make-string (- 40 (floor (* 40 done) of)) :initial-element #\.)
              (floor (* 100 done) of)))))

(defvar *bs-told* nil "What was last said of why there is nothing to do: said once.")
(defun %bs-wait (fmt &rest args)
  "Says it once, not every minute.  T when it was said now."
  (let ((s (apply #'format nil fmt args)))
    (unless (equal s *bs-told*) (setq *bs-told* s) (bs-say "~A" s) t)))
(defun bs-get ()
  "One look.  :READY when a release's system is on the disk for the next start."
  (let ((wants (%lv-wants)))
    (cond
      (wants
       (when (%bs-wait "~:(~A~)~A." (subseq wants 0 1) (subseq wants 1))
         (bs-hint "CONFIG.TXT on this disk says whose releases, and where: any computer can change it.")
         (bs-hint "  update-owners = npub1...      update-relays = wss://...")))
      (t
       (multiple-value-bind (r why) (%lv-find)
         (let ((build (getf r :build)))
           (cond
             ((null r) (%bs-wait "Nothing to install was found at ~{~A~^, ~}~@[: ~A~]. Looking again every minute." (%lv-relays) why))
             ((member build (getf *lv-state* :bad-systems))
              (%bs-wait "Build ~D did not work here. Waiting for a newer one." build))
             (t
              (setq *bs-told* nil)
              (bs-say "Build ~D of ~A~@[: ~A~]" build *lv-channel* (and (plusp (length (getf r :text))) (getf r :text)))
              (let* ((set (%lv-set r)) (s (or (%lvs-read set build) (error "this build brings no whole system"))))
                (bs-hint "Signed by ~{~A~^ and ~}. ~D MB, from ~{~A~^, ~}" (mapcar #'%lv-key-name (getf r :by))
                         (ceiling (loop for f in (getf s :files) sum (reduce #'+ (getf (cdr f) :pieces) :key #'second)) 1000000) (getf r :servers))
                (bs-say "")
                (setq *lvs* nil *lvs-wanted* build *lvs-told* '%bs-progress)
                (unwind-protect (%lvs-look r set :image) (setq *lvs-told* nil))
                (and (eq (getf *lvs* :stage) :ready) :ready))))))))))

;;; ---- the whole of it ---------------------------------------------------------------------------------------------------
(defun pc-restart ()
  (ignore-errors (t4-log-flush) (pc-disk-sync))
  (modus-int::io-out-byte #xCF9 2) (modus-int::%sleep-ms 50) (modus-int::io-out-byte #xCF9 6)
  (modus-int::%sleep-ms 500) (modus-int::io-out-byte #x64 #xFE))
(defun %bs-stop (fmt &rest args)
  "Nothing more can be done here."
  (apply #'bs-say fmt args)
  (loop (modus-int::%sleep-ms 1000)))

(defun bs-main ()
  "What the core starts (kiln bootstrap)."
  (%t4-console-to-log t)
  (ignore-errors (pc-memmap-log))
  (%bs-screen)
  (bs-say "This disk becomes a desk: it finds a signed release on the network and installs it here.")
  (ignore-errors (pc-files-config))
  (t4-set-clock nil)
  (unless (handler-case (t4d-take) (error (e) (t4-log "disk: ~A" e) nil))
    (%bs-stop "The disk this was started from cannot be written by this system."))
  (handler-case
      (progn
        (bs-say "Disk: ~A" (getf *pcd* :model))
        (t4-entropy-boot)
        (bs-room)
        (bs-data)
        (bs-seed)
        (bs-hint "~D MB on it are this system's." (%bs-megabytes (%bs-volume))))
    (error (e) (%bs-stop "The disk: ~A" e)))
  ;; gone back to by hand, from a desk: this version is the good one again after its minute
  (when (nth-value 1 (pc-slot-running)) (%pcu-keep))
  (setq *lv-state* (%lv-state-read))
  (bs-network)
  (%lvs-settle)
  (when (eq (getf *lvs* :stage) :ready)
    (bs-say "Build ~D did not get through its first minute. Once more." (getf *lvs* :build))
    (%bs-idle 5) (pc-restart))
  (loop
    (when (eq :ready (handler-case (bs-get) (error (e) (setq *bs-told* nil) (bs-say "~A. Again in a minute." e) nil)))
      (bs-say "It is on the disk, and every part of it checked. Starting it.")
      (%bs-idle 3)
      (pc-restart))
    (%bs-idle 60)))
