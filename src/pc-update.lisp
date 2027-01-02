;;;; pc-update.lisp -- the two versions of itself a PC's desk has on its disk.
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
;;;; They come over SSH (desk-sshd.lisp) or as signed releases (pc-live-system.lisp).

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
(defun %pcu-well-p () "Whether the version that runs can be kept: its desk turns, for it is what asks." t)

(defun %t4h-log-text (&aux (s (make-string *t4-log-n*)))
  (dotimes (i *t4-log-n* s) (setf (char s i) (code-char (aref *t4-log* i)))))
