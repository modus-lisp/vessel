;;;; t420-data.lisp -- the data volume: a FAT filesystem on the boot disk's second logical unit.
;;;;
;;;; The rig's Zero serves the T420 one USB disk with two logical units: LUN 0 is the desk's boot
;;;; disk (rebuilt by every kiln t420), LUN 1 a small FAT volume that outlives the builds -- test
;;;; files, and settings that must not be in any repository or built image (a WiFi passphrase).
;;;; The Zero formats it (mkfs.vfat) and can loop-mount it to put files there while the desk is
;;;; off; the desk reads and writes it with fs-fat, the org's FAT library, through
;;;; t420-usb-disk.lisp's LUN commands -- no copy of the volume in memory.
;;;;
;;;; fs-fat comes with kiln t420's --with libraries, which are installed AFTER the desk is
;;;; compiled, so its functions are called by name here (%T4V-FS).
;;;;
;;;; The volume is a whole-disk FAT (a "superfloppy", what mkfs.vfat makes of an image file) or the
;;;; first partition of an MBR.  Writes reach the Zero's file at once: the gadget has no cache to
;;;; flush.  Do not write it from the desk while the Zero has it mounted.

(defparameter *t4-data-lun* 1 "The logical unit the data volume is on.")
(defparameter *t4-data-settings* "/settings.lisp"
  "The settings file on the data volume: one plist, read with *READ-EVAL* off.")
(defvar *t4-data* nil
  "The data volume once opened: a plist (:volume :device :offset :sectors :type :label), or NIL.")
(defvar *t4-data-why* nil "Why the last T4-DATA-OPEN found no volume.")

(defun %t4fs-fs (name &rest args)
  "Call fs-fat's function NAME (a string) on ARGS."
  (let ((pkg (or (find-package "FS-FAT") (error "fs-fat is not loaded (kiln t420 --with=fs-fat)"))))
    (apply (symbol-function (or (find-symbol name pkg) (error "fs-fat has no ~A" name))) args)))

(defun %t4fs-read-bytes (lun off n)
  "N bytes at byte offset OFF of LUN, as a fresh vector (64 sectors at a time through #x30000)."
  (let ((out (make-array n :element-type '(unsigned-byte 8))) (done 0))
    (loop while (< done n)
          do (let* ((at (+ off done)) (lba (floor at 512)) (skip (- at (* lba 512)))
                    (nsec (min 64 (ceiling (+ skip (- n done)) 512)))
                    (take (min (- n done) (- (* nsec 512) skip))))
               (unless (t4d-lun-read lun lba nsec)
                 (error "data volume: read of ~D sector~:P at ~D failed" nsec lba))
               (dotimes (i take) (setf (aref out (+ done i)) (mem-ref (+ #x30000 skip i) :u8)))
               (incf done take)))
    out))

(defun %t4fs-write-bytes (lun off bytes)
  "BYTES at byte offset OFF of LUN, within one sector (fs-fat's promise): the sector is read,
   changed and written back."
  (let* ((lba (floor off 512)) (skip (- off (* lba 512))) (n (length bytes)))
    (when (> (+ skip n) 512) (error "data volume: a write across sectors at byte ~D" off))
    (unless (or (and (zerop skip) (= n 512)) (t4d-lun-read lun lba 1))
      (error "data volume: read of sector ~D failed" lba))
    (dotimes (i n) (setf (mem-ref (+ #x30000 skip i) :u8) (aref bytes i)))
    (unless (t4d-lun-write lun lba 1) (error "data volume: write of sector ~D failed" lba))
    n))

(defun %t4fs-fat-boot-p (sector)
  "Whether the 512 bytes SECTOR are a FAT boot sector: the jump, 512-byte sectors, the signature."
  (and (member (aref sector 0) '(#xEB #xE9))
       (= (logior (aref sector 11) (ash (aref sector 12) 8)) 512)
       (= (aref sector 510) #x55) (= (aref sector 511) #xAA)))

(defun t4-data-open (&key (lun *t4-data-lun*))
  "Open the data volume on LUN of the boot disk.  The plist (also *T4-DATA*), or NIL with the
   reason in *T4-DATA-WHY*."
  (setq *t4-data* nil *t4-data-why* nil)
  (flet ((no (why) (setq *t4-data-why* why) (return-from t4-data-open nil)))
    (unless (and *t4d* *t4-disk-own*) (no "the boot disk is not the desk's"))
    (unless (t4d-lun-ready lun) (no (format nil "no logical unit ~D on the boot disk~:[~; (DATA.IMG on its partition)~]" lun (getf *t4d* :own))))
    (multiple-value-bind (sectors size) (t4d-lun-capacity lun)
      (unless (eql size 512) (no (format nil "unit ~D: ~:[no capacity~;~:*~D-byte sectors~]" lun size)))
      (let* ((s0 (%t4fs-read-bytes lun 0 512))
             (offset (cond ((%t4fs-fat-boot-p s0) 0)
                           ((and (= (aref s0 510) #x55) (= (aref s0 511) #xAA)
                                 (member (aref s0 450) '(#x01 #x04 #x06 #x0B #x0C #x0E)))
                            (* 512 (logior (aref s0 454) (ash (aref s0 455) 8)
                                           (ash (aref s0 456) 16) (ash (aref s0 457) 24))))
                           (t (no (format nil "unit ~D holds no FAT volume" lun)))))
             (bytes (- (* sectors 512) offset))
             (dev (%t4fs-fs "MAKE-FAT32-BLOCK-DEVICE" bytes
                           (lambda (off n) (%t4fs-read-bytes lun (+ offset off) n))
                           (lambda (off b) (%t4fs-write-bytes lun (+ offset off) b))
                           (lambda () (or (t4d-sync) (error "data volume: the disk did not flush")))))
             (vol (handler-case (%t4fs-fs "FAT-OPEN" (%t4fs-fs "DEVICE-READ" dev 0 512) dev)
                    (error (c) (no (format nil "unit ~D: ~A" lun c)))))
             (boot (%t4fs-fs "DEVICE-READ" dev 0 512))
             (type (%t4fs-fs "FAT-TYPE" vol))
             (label (string-right-trim " " (map 'string #'code-char
                                                (subseq boot (if (= type 32) 71 43) (if (= type 32) 82 54))))))
        (setq *t4-data* (list :volume vol :device dev :offset offset :sectors sectors
                              :type type :label label))))))

;;; NO DATA VOLUME: A VOLUME IN MEMORY, empty at every start.  Without one the machine had no files
;;; at all, and what expects some -- the gateway's certificates and its list of browsers, Web's
;;; downloads, (with-open-file ...) in the Terminal -- failed.  The smallest FAT32 there can be, kept
;;; as 4 KB pages that exist once something is written in them.
(defparameter *t4-ram-sectors* 70000)
(defun t4-data-open-ram ()
  "An empty volume in memory as the data volume.  The plist (also *T4-DATA*), its :RAM T."
  (let* ((bytes (* 512 *t4-ram-sectors*)) (pages (make-array (ceiling bytes 4096) :initial-element nil))
         (dev (%t4fs-fs "MAKE-FAT32-BLOCK-DEVICE" bytes
                        (lambda (off n)
                          (let ((out (make-array n :element-type '(unsigned-byte 8) :initial-element 0)) (done 0))
                            (loop while (< done n)
                                  do (multiple-value-bind (k skip) (floor (+ off done) 4096)
                                       (let ((p (svref pages k)) (take (min (- n done) (- 4096 skip))))
                                         (when p (replace out p :start1 done :start2 skip :end2 (+ skip take)))
                                         (incf done take))))
                            out))
                        (lambda (off b)          ; within one sector, so within one page
                          (multiple-value-bind (k skip) (floor off 4096)
                            (when (or (svref pages k) (find-if #'plusp b))
                              (unless (svref pages k)
                                (setf (svref pages k)
                                      (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)))
                              (replace (svref pages k) b :start1 skip)))
                          (length b))
                        (lambda () t)))
         (vol (%t4fs-fs "FAT32-FORMAT" dev :label "MEMORY")))
    (setq *t4-data* (list :volume vol :device dev :offset 0 :sectors *t4-ram-sectors*
                          :type 32 :label "MEMORY" :ram t))))

(defun t4-data-kept-p ()
  "Whether there is a data volume, and what is written on it outlasts this start."
  (and *t4-data* (not (getf *t4-data* :ram))))

(declaim (ftype function %t4fs-flush-all))
(defvar *t4fs-any-thread* nil
  "NIL: only the main thread may drive the disk (A THREAD'S FILE OPERATIONS, below).  Where any
   thread may -- threads over one heap (the PowerPC Mac) -- a function that calls its argument, a
   function of nothing, with the volume to itself: it takes a lock its holder may take again.")
(defun %t4fs-alone (f)
  (if *t4fs-any-thread* (funcall *t4fs-any-thread* f) (funcall f)))

(defun %t4fs-volume ()
  "The volume, with anything CL's file functions buffered for it written first."
  (prog1 (getf (or *t4-data* (t4-data-open) (error "no data volume: ~A" *t4-data-why*)) :volume)
    (%t4fs-flush-all)))

(defun t4-data-list (&optional (path "/"))
  "The entries of the directory PATH: (NAME DIRP SIZE FIRST-CLUSTER) each, or NIL."
  (%t4fs-alone (lambda () (%t4fs-fs "FAT32-DIRECTORY" (%t4fs-volume) path))))

(defun t4-data-read (path)
  "The file at PATH as bytes, or NIL."
  (%t4fs-alone (lambda () (%t4fs-fs "FAT32-READ-FILE" (%t4fs-volume) path))))

(defun t4-data-read-string (path)
  "The file at PATH as a string (bytes as Latin-1; UTF-8 text reads as its bytes), or NIL."
  (let ((b (t4-data-read path))) (and b (map 'string #'code-char b))))

(defun t4-data-write (path data)
  "Write DATA (bytes, or a string of 8-bit characters) to PATH, creating or replacing it."
  (let ((b (if (stringp data) (map '(vector (unsigned-byte 8)) #'char-code data) data)))
    (%t4fs-alone (lambda ()
                   (%t4fs-fs "FAT32-WRITE-FILE" (%t4fs-volume) path b)
                   (%t4fs-fs "FAT32-SYNC" (%t4fs-volume))))
    (length b)))

(defun t4-data-delete (path)
  (%t4fs-alone (lambda () (%t4fs-fs "FAT32-DELETE" (%t4fs-volume) path))))
(defun t4-data-mkdir (path)
  (%t4fs-alone (lambda () (%t4fs-fs "FAT32-MKDIR" (%t4fs-volume) path))))

(defun t4-settings ()
  "The settings file's plist (*T4-DATA-SETTINGS*), or NIL: no volume, no file, or not a plist."
  (let ((text (ignore-errors (t4-data-read-string *t4-data-settings*))))
    (when text
      (let ((v (ignore-errors (let ((*read-eval* nil) (*package* (find-package :keyword)))
                                (read-from-string text)))))
        (and (listp v) (evenp (length v)) v)))))

(defun t4-setting (key &optional default)
  "Setting KEY (a keyword) from the data volume's settings file, or DEFAULT."
  (getf (t4-settings) key default))

(defun t4-setting-keep (key value)
  "Write setting KEY as VALUE.  T when the data volume has it; NIL when nothing keeps it, and when there is
   a settings file that cannot be read: writing then would lose everything else in it."
  (and (t4-data-kept-p)
       (ignore-errors
        (let ((settings (copy-list (t4-settings))))
          (when (or settings (zerop (length (t4-data-read *t4-data-settings*))))
            (setf (getf settings key) value)
            (t4-data-write *t4-data-settings*
                           (let ((*package* (find-package :keyword))) (prin1-to-string settings)))
            t)))))

(defun t4-data-status ()
  "One line about the data volume, for the log and Settings."
  (cond
    ((null *t4-data*) (format nil "none (~A)" (or *t4-data-why* "not opened")))
    ((getf *t4-data* :ram) (format nil "in memory, until a restart (~A)" (or *t4-data-why* "no disk")))
    (t (format nil "~A, FAT~D, ~D MB~:[~;, partitioned~]" (let ((l (getf *t4-data* :label)))
                                                          (if (plusp (length l)) l "(no label)"))
              (getf *t4-data* :type) (floor (getf *t4-data* :sectors) 2048) (plusp (getf *t4-data* :offset))))))

;;; ---- the data volume as the desk's file system ----------------------------------------------
;;;
;;; modus's file layer (cl-fileio.lisp) has one seam for a machine with no operating system under
;;; it: MODUS-INT::*CAB-CALL*, a function of (OP &rest ARGS) that every file primitive calls when it
;;; is set -- OPEN, LOAD, PROBE-FILE, DIRECTORY, so UIOP and everything above them.  The cabinet
;;; filesystem is what usually answers it (modus lib/cabinet-fs.lisp); here the data volume does,
;;; so on the desk "/" is the volume: (load "/tools.lisp"), (with-open-file (s "/tests/a.txt") ...),
;;; and warren, the Files window, browsing it with UIOP.  T4-DATA-MOUNT puts it there (the desk does
;;; at startup when the volume opens), T4-DATA-UNMOUNT takes it away.
;;;
;;; The stream layer moves bytes a buffer at a time and has no close op, so this keeps
;;; lib/cabinet-fs.lisp's two caches: writes go to a per-file buffer, and reads of one file are
;;; served from one cached copy.  A file's buffer reaches the volume when that file is next asked
;;; about, when any directory is listed or changed, when T4-DATA-* is called, and from the desk's
;;; idle hook when nothing was written for a second -- so nothing written stays only in memory for
;;; long.  A flush writes the whole file: one that is written all the time is flushed after a time
;;; that grows with its size, a second for each 256 KB, or a large one would take minutes.

(defvar *t4fs-wcache* nil "Files being written: alist (PATH . (BYTES . LENGTH)).")
(defvar *t4fs-rpath* nil "The path whose bytes *T4V-RBYTES* holds.")
(defvar *t4fs-rbytes* nil)
(defvar *t4fs-dirty-at* nil "When the oldest unflushed write was made (internal real time), or NIL.")
(defvar *t4fs-put-at* 0 "When the latest write was made.")

(defun %t4fs-norm (path)
  "PATH as the volume names it: absolute, no trailing slash (the root is \"/\")."
  (let* ((p (if (and (plusp (length path)) (char= (char path 0) #\/)) path (concatenate 'string "/" path)))
         (n (length p)))
    (if (and (> n 1) (char= (char p (1- n)) #\/)) (subseq p 0 (1- n)) p)))

(defun %t4fs-entry (path) (%t4fs-fs "FAT32-LOOKUP" (getf *t4-data* :volume) path))

(defun %t4fs-rdrop (&optional path)
  (when (or (null path) (equal path *t4fs-rpath*)) (setq *t4fs-rpath* nil *t4fs-rbytes* nil)))

(defun %t4fs-mkdirs (path)
  "Make directory PATH and any missing above it."
  (loop for i = (position #\/ path :start 1) then (position #\/ path :start (1+ i))
        for at = (subseq path 0 (or i (length path)))
        do (unless (or (string= at "") (%t4fs-entry at))
             (%t4fs-fs "FAT32-MKDIR" (getf *t4-data* :volume) at))
        while i))

(defun %t4fs-flush (path)
  "Write PATH's buffered bytes to the volume, if any."
  (let ((e (assoc path *t4fs-wcache* :test #'equal)))
    (when e
      (setq *t4fs-wcache* (remove e *t4fs-wcache*))
      (%t4fs-rdrop path)
      (let ((vol (getf *t4-data* :volume)))
        (%t4fs-fs "FAT32-WRITE-FILE" vol path (subseq (cadr e) 0 (cddr e)))
        (%t4fs-fs "FAT32-SYNC" vol))))
  (unless *t4fs-wcache* (setq *t4fs-dirty-at* nil)))

(defun %t4fs-flush-all ()
  (dolist (p (mapcar #'car *t4fs-wcache*)) (%t4fs-flush p)))

(defun %t4fs-cell (path)
  "PATH's write buffer, made from its present contents on first use."
  (or (cdr (assoc path *t4fs-wcache* :test #'equal))
      (let* ((old (let ((e (%t4fs-entry path)))
                    (and e (not (second e)) (%t4fs-fs "FAT32-READ-FILE" (getf *t4-data* :volume) path))))
             (n (length old))
             (v (make-array (max 256 (* 2 n)) :element-type '(unsigned-byte 8) :initial-element 0))
             (cell (cons v n)))
        (when old (replace v old))
        (push (cons path cell) *t4fs-wcache*)
        (unless *t4fs-dirty-at* (setq *t4fs-dirty-at* (get-internal-real-time)))
        cell)))

(defun %t4fs-put (path pos seq start end)
  "SEQ[START,END) into PATH's buffer at POS."
  (%t4fs-rdrop path)
  (setq *t4fs-put-at* (get-internal-real-time))
  (let* ((cell (%t4fs-cell path)) (v (car cell)) (top (+ pos (- end start))))
    (when (> top (length v))
      (let ((nv (make-array (max 256 (* 2 top)) :element-type '(unsigned-byte 8) :initial-element 0)))
        (replace nv v) (setf (car cell) nv v nv)))
    (replace v seq :start1 pos :start2 start :end2 end)
    (when (> top (cdr cell)) (setf (cdr cell) top))
    (- end start)))

;;; ---- a thread's file operations run on the main thread ---------------------------------------
;;; The volume is on the boot disk, which only the main thread may drive (t420-usb-disk.lisp
;;; %T4D-MAIN-ONLY), and its write cache is the main thread's objects, which a thread may not
;;; store into.  So a thread's operation goes to the main thread as a message: the desk's idle
;;; hook (%T4FS-SERVE) runs it and sends back the answer, copied into the thread's heap
;;; (modus:make-channel).  Lem's editor thread was the first to need it: M-x saves its history
;;; under ~/.lem, and the error "the USB disk is the main thread's" ended every M-x on the T420
;;; (2026-12-18).

(defvar *t4fs-ask* nil "Channel: (seq op . args) from a thread to the main thread.")
(defvar *t4fs-answer* nil "Channel: (seq :ok value) or (seq :error text) back.")
(defvar *t4fs-turn* nil "Channel holding one token: the thread that takes it is the one asking.")
(defvar *t4fs-asked* 0 "The last sequence number a thread used.")
(defparameter *t4fs-answer-secs* 60 "How long a thread waits for the main thread's answer.")

(defun %t4fs-thread-p ()
  "Whether this is a thread, not the main one (whose disk and objects these are)."
  (and (not *t4fs-any-thread*) (fboundp 'modus-int::%bt-slot-p) (funcall 'modus-int::%bt-slot-p) t))

(defun %t4fs-chan (name &rest args)
  "Call MODUS's channel function NAME (a string): the desk is compiled before it is known."
  (apply (symbol-function (find-symbol name "MODUS")) args))

(defun %t4fs-channels ()
  "Make the channels once, on the main thread (T4-DATA-MOUNT): whether there are any."
  (when (and (null *t4fs-ask*) (find-package "MODUS") (find-symbol "MAKE-CHANNEL" "MODUS")
             (fboundp (find-symbol "MAKE-CHANNEL" "MODUS")))
    (setq *t4fs-answer* (%t4fs-chan "MAKE-CHANNEL" :name "t4fs answer" :capacity 4194304)
          *t4fs-turn* (%t4fs-chan "MAKE-CHANNEL" :name "t4fs turn" :capacity 64)
          *t4fs-ask* (%t4fs-chan "MAKE-CHANNEL" :name "t4fs ask" :capacity 4194304))
    (%t4fs-chan "CHANNEL-SEND" *t4fs-turn* t))
  (and *t4fs-ask* t))

(defvar *t4fs-serving* nil "True while the main thread does a thread's operation.")

(defun %t4fs-serve ()
  "The desk's idle hook: run what threads asked for, here on the main thread."
  (when *t4fs-ask*
    (loop
      (multiple-value-bind (req ok) (%t4fs-chan "CHANNEL-TRY-RECEIVE" *t4fs-ask*)
        (unless ok (return))
        (let ((seq (first req)))
          (%t4fs-chan "CHANNEL-SEND" *t4fs-answer*
                      (handler-case (list seq :ok (let ((*t4fs-serving* t)) (apply #'%t4fs-cab-here (rest req))))
                        (error (e) (list seq :error (princ-to-string e))))
                      :timeout 5))))))

(defun %t4fs-ask-main (op args)
  "OP on ARGS done by the main thread for this one: its answer, or its error signalled here."
  (unless *t4fs-ask* (error "data volume: no channel to the main thread (this modus has none)"))
  (let ((token (%t4fs-chan "CHANNEL-RECEIVE" *t4fs-turn*)))
    (unwind-protect
         (let ((seq (incf *t4fs-asked*)))
           (%t4fs-chan "CHANNEL-SEND" *t4fs-ask* (list* seq op args))
           (loop
             (multiple-value-bind (a ok)
                 (%t4fs-chan "CHANNEL-RECEIVE" *t4fs-answer* :timeout *t4fs-answer-secs*)
               (unless ok (error "data volume: the main thread did not answer ~S in ~D s"
                                 op *t4fs-answer-secs*))
               (when (eql (first a) seq)          ; an older one, given up on: not this answer
                 (if (eq (second a) :ok)
                     (return (third a))
                     (error "data volume: ~A" (third a)))))))
      (%t4fs-chan "CHANNEL-SEND" *t4fs-turn* token))))

(defparameter *t4fs-part* 1048576
  "The most bytes a thread and the main thread hand each other at once: well under what a channel
   holds.  More than that was an error, and a write that is an error is done again byte by byte,
   one a frame: a film over 4 MB was a day in the writing (2026-12-30).")

(defun %t4fs-ask-write (path pos seq start end)
  "SEQ[START,END) into PATH at POS, for a thread, in parts."
  (loop for from = start then to
        for to = (min end (+ from *t4fs-part*))
        do (let ((v (make-array (- to from) :element-type '(unsigned-byte 8))))
             (replace v seq :start2 from :end2 to)
             (%t4fs-ask-main :write-bytes (list path (+ pos (- from start)) v 0 (- to from))))
        until (>= to end))
  (- end start))

(defun %t4fs-cab (op &rest args)
  "MODUS-INT::*CAB-CALL* over the data volume: the protocol cl-fileio's %CAB speaks.  On a thread
   the main thread does it (%T4FS-ASK-MAIN)."
  (if (%t4fs-thread-p)
      (case op
        (:write-bytes (apply #'%t4fs-ask-write args))
        (:parts t)
        (:read-part (destructuring-bind (path pos n) args (%t4fs-ask-main op (list path pos (min n *t4fs-part*)))))
        (t (%t4fs-ask-main op args)))
      (%t4fs-alone (lambda () (apply #'%t4fs-cab-here op args)))))

(defun %t4fs-card-media (path)
  "With no data volume of the desk's own (the one in memory), /Media/ is the boot card's MEDIA
   folder as the first stage read it (pc-files.lisp): :DIR, a file's entry, or NIL elsewhere."
  (and (getf *t4-data* :ram) (fboundp 'pc-files-media) (funcall 'pc-files-media path)))

(defun %t4fs-card-op (op m path)
  "%T4FS-CAB-HERE's work on M, what %T4FS-CARD-MEDIA found for PATH: read only."
  (case op
    (:exists (or (eq m :dir) (not (and (plusp (length path)) (char= (char path (1- (length path))) #\/)))))
    (:dir-p (eq m :dir))
    (:size (if (eq m :dir) -1 (third m)))
    (:read (cond ((eq m :dir) (make-array 0 :element-type '(unsigned-byte 8)))
                 ((equal (first m) *t4fs-rpath*) *t4fs-rbytes*)
                 (t (let ((b (funcall 'pc-files-media-octets m)))
                      (setq *t4fs-rpath* (first m) *t4fs-rbytes* b)))))
    (:readdir (if (eq m :dir)
                  (funcall 'pc-files-media-names)
                  (error "the card's Media: ~A is not a directory" path)))
    (:mtime 0)
    (t (error "the card's Media folder is read-only (~S ~A)" op path))))

(defun %t4fs-not-connected (path)
  "PATH is in a share's folder (t420-shares.lisp) and came here, so that share is not connected: its name, or NIL.
   Written here, a file would be on this disk, and out of sight once the share is."
  (let* ((at "/Volumes/") (n (length at)))
    (and (> (length path) n) (string= at path :end2 n) (subseq path n (position #\/ path :start n)))))

(defun %t4fs-cab-here (op &rest args)
  "%T4FS-CAB's work, on the main thread."
  ;; the file layer's reading by parts (cl-fileio %CAB-FD-PART): (BYTES START END).  The whole file is
  ;; in memory here anyway, so on the main thread it is handed over as it is; a thread gets a copy of
  ;; the N bytes it asked for, which must fit the channel.
  (case op
    (:parts (return-from %t4fs-cab-here t))
    (:read-part
     (return-from %t4fs-cab-here
       (destructuring-bind (path pos n) args
         (let* ((all (%t4fs-cab-here :read path)) (len (length all)) (from (min pos len)))
           (if *t4fs-serving*
               (let ((part (subseq all from (min len (+ from n))))) (list part 0 (length part)))
               (list all from len)))))))
  (when (eq op :volume)                         ; pc-volumes.lisp: a thread's operation on one of its volumes
    (return-from %t4fs-cab-here (apply '%pcv-here args)))
  (let ((m (and args (stringp (first args)) (%t4fs-card-media (%t4fs-norm (first args))))))
    (when m (return-from %t4fs-cab-here (%t4fs-card-op op m (first args)))))
  (let* ((a (and args (stringp (first args)) (%t4fs-norm (first args))))
         (vol (getf *t4-data* :volume))
         (off (and a (member op '(:create :write-byte :write-bytes :mkdir :rename))
                   (%t4fs-not-connected (if (eq op :rename) (%t4fs-norm (second args)) a)))))
    (when off (error "~A is not connected: nothing was written" off))
    (case op
      ;; a trailing slash asks for a directory (DIRECTORY's */ glob, on a modus without :DIR-P)
      (:exists (%t4fs-flush a)
       (let ((e (%t4fs-entry a)) (p (first args)))
         (and e (or (second e) (not (and (plusp (length p)) (char= (char p (1- (length p))) #\/)))) t)))
      (:dir-p (let ((e (%t4fs-entry a))) (and e (second e) t)))
      (:size (%t4fs-flush a) (let ((e (%t4fs-entry a))) (if (and e (not (second e))) (third e) -1)))
      (:read (%t4fs-flush a)
       (if (equal a *t4fs-rpath*)
           *t4fs-rbytes*
           (let ((b (or (ignore-errors (%t4fs-fs "FAT32-READ-FILE" vol a))
                        (make-array 0 :element-type '(unsigned-byte 8)))))
             (setq *t4fs-rpath* a *t4fs-rbytes* b))))
      (:create
       (setq *t4fs-wcache* (remove a *t4fs-wcache* :key #'car :test #'equal))
       (%t4fs-rdrop a)
       (ignore-errors
        (let ((i (position #\/ a :from-end t))) (when (plusp i) (%t4fs-mkdirs (subseq a 0 i))))
        (%t4fs-fs "FAT32-WRITE-FILE" vol a (make-array 0 :element-type '(unsigned-byte 8)))
        (%t4fs-fs "FAT32-SYNC" vol))
       0)
      (:write-byte (%t4fs-put a (second args) (vector (third args)) 0 1))
      (:write-bytes (destructuring-bind (pos seq start end) (rest args) (%t4fs-put a pos seq start end)))
      (:mkdir (%t4fs-flush-all) (ignore-errors (%t4fs-mkdirs a) (%t4fs-fs "FAT32-SYNC" vol)) 0)
      (:unlink (%t4fs-flush-all) (%t4fs-rdrop)
       (if (ignore-errors (%t4fs-fs "FAT32-DELETE" vol a) (%t4fs-fs "FAT32-SYNC" vol) t) 0 -1))
      (:rename (%t4fs-flush-all) (%t4fs-rdrop)
       (if (ignore-errors (%t4fs-fs "FAT32-RENAME" vol a (%t4fs-norm (second args)))
                          (%t4fs-fs "FAT32-SYNC" vol) t)
           0 -1))
      ;; SIGNALS for anything but a directory: cl-fileio's %DIRECTORY-PATH-P takes a :READDIR that
      ;; returns, even NIL, for a directory (so a file answering NIL listed as "name/")
      (:readdir (%t4fs-flush-all)
       (let ((e (%t4fs-entry a)))
         (unless (and e (second e)) (error "data volume: ~A is not a directory" a))
         (let ((names (mapcar #'first (%t4fs-fs "FAT32-DIRECTORY" vol a))))
           ;; the card's Media folder, where it shows (%T4FS-CARD-MEDIA)
           (if (and (equal a "/") (%t4fs-card-media "/Media")
                    (not (member "Media" names :test #'string-equal)))
               (append names (list "Media"))
               names))))
      ;; fs-fat keeps no times: FILE-WRITE-DATE answers NIL, as for a file with no date
      (:mtime 0)
      (t (error "data volume: no file operation ~S" op)))))

(defun %t4fs-kernel-var (name)
  "Kernel global NAME's symbol.  INTERN, not FIND-SYMBOL: a kernel name nothing has typed has no
   symbol yet (zero-card.lisp's %KERNEL), and FIND-SYMBOL then answers NIL for a variable that is
   there."
  (and (find-package "MODUS-INT") (intern name "MODUS-INT")))
(defun %t4fs-cab-var () (%t4fs-kernel-var "*CAB-CALL*"))

(defun t4-data-mounted-p ()
  (let ((s (%t4fs-cab-var))) (and s (eq (symbol-value s) #'%t4fs-cab))))

(defun t4-data-mount ()
  "Make the data volume the desk's file system (OPEN, LOAD, DIRECTORY ... on \"/\").  T, or NIL
   when there is no volume or this modus has no file seam."
  (let ((s (%t4fs-cab-var)))
    (when (and s (or *t4-data* (t4-data-open)))
      (setq *t4fs-wcache* nil *t4fs-dirty-at* nil) (%t4fs-rdrop)
      (setf (symbol-value (%t4fs-kernel-var "*CAB-FDS*")) nil
            (symbol-value s) #'%t4fs-cab)
      (when (boundp '*t4-idle-hooks*)
        (pushnew '%t4fs-idle *t4-idle-hooks*)
        (when (and (not *t4fs-any-thread*) (ignore-errors (%t4fs-channels))) (pushnew '%t4fs-serve *t4-idle-hooks*)))
      t)))

(defun t4-data-unmount ()
  "Write what is buffered and take the volume away from CL's file functions."
  (when (t4-data-mounted-p)
    (%t4fs-alone #'%t4fs-flush-all)
    (setf (symbol-value (%t4fs-cab-var)) nil (symbol-value (%t4fs-kernel-var "*CAB-FDS*")) nil)
    t))

(defun %t4fs-idle ()
  "The desk's idle hook: buffered writes reach the volume a second after the last was made, or after
   a second for each 256 KB there are."
  (when (and *t4fs-dirty-at*
             (let ((now (get-internal-real-time)))
               (or (> (- now *t4fs-put-at*) internal-time-units-per-second)
                   (> (- now *t4fs-dirty-at*)
                      (* internal-time-units-per-second (+ 1 (ash (loop for (nil . cell) in *t4fs-wcache* sum (cdr cell)) -18)))))))
    (%t4fs-alone #'%t4fs-flush-all)))
