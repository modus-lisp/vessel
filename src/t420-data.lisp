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

(defun %t4v-fs (name &rest args)
  "Call fs-fat's function NAME (a string) on ARGS."
  (let ((pkg (or (find-package "FS-FAT") (error "fs-fat is not loaded (kiln t420 --with=fs-fat)"))))
    (apply (symbol-function (or (find-symbol name pkg) (error "fs-fat has no ~A" name))) args)))

(defun %t4v-read-bytes (lun off n)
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

(defun %t4v-write-bytes (lun off bytes)
  "BYTES at byte offset OFF of LUN, within one sector (fs-fat's promise): the sector is read,
   changed and written back."
  (let* ((lba (floor off 512)) (skip (- off (* lba 512))) (n (length bytes)))
    (when (> (+ skip n) 512) (error "data volume: a write across sectors at byte ~D" off))
    (unless (or (and (zerop skip) (= n 512)) (t4d-lun-read lun lba 1))
      (error "data volume: read of sector ~D failed" lba))
    (dotimes (i n) (setf (mem-ref (+ #x30000 skip i) :u8) (aref bytes i)))
    (unless (t4d-lun-write lun lba 1) (error "data volume: write of sector ~D failed" lba))
    n))

(defun %t4v-fat-boot-p (sector)
  "Whether the 512 bytes SECTOR are a FAT boot sector: the jump, 512-byte sectors, the signature."
  (and (member (aref sector 0) '(#xEB #xE9))
       (= (logior (aref sector 11) (ash (aref sector 12) 8)) 512)
       (= (aref sector 510) #x55) (= (aref sector 511) #xAA)))

(defun t4-data-open (&key (lun *t4-data-lun*))
  "Open the data volume on LUN of the boot disk.  The plist (also *T4-DATA*), or NIL with the
   reason in *T4-DATA-WHY*."
  (setq *t4-data* nil *t4-data-why* nil)
  (flet ((no (why) (setq *t4-data-why* why) (return-from t4-data-open nil)))
    (unless *t4d* (no "the boot disk is not the desk's"))
    (unless (t4d-lun-ready lun) (no (format nil "no logical unit ~D on the boot disk" lun)))
    (multiple-value-bind (sectors size) (t4d-lun-capacity lun)
      (unless (eql size 512) (no (format nil "unit ~D: ~:[no capacity~;~:*~D-byte sectors~]" lun size)))
      (let* ((s0 (%t4v-read-bytes lun 0 512))
             (offset (cond ((%t4v-fat-boot-p s0) 0)
                           ((and (= (aref s0 510) #x55) (= (aref s0 511) #xAA)
                                 (member (aref s0 450) '(#x01 #x04 #x06 #x0B #x0C #x0E)))
                            (* 512 (logior (aref s0 454) (ash (aref s0 455) 8)
                                           (ash (aref s0 456) 16) (ash (aref s0 457) 24))))
                           (t (no (format nil "unit ~D holds no FAT volume" lun)))))
             (bytes (- (* sectors 512) offset))
             (dev (%t4v-fs "MAKE-FAT32-BLOCK-DEVICE" bytes
                           (lambda (off n) (%t4v-read-bytes lun (+ offset off) n))
                           (lambda (off b) (%t4v-write-bytes lun (+ offset off) b))
                           (lambda () t)))
             (vol (handler-case (%t4v-fs "FAT-OPEN" (%t4v-fs "DEVICE-READ" dev 0 512) dev)
                    (error (c) (no (format nil "unit ~D: ~A" lun c)))))
             (boot (%t4v-fs "DEVICE-READ" dev 0 512))
             (type (%t4v-fs "FAT-TYPE" vol))
             (label (string-right-trim " " (map 'string #'code-char
                                                (subseq boot (if (= type 32) 71 43) (if (= type 32) 82 54))))))
        (setq *t4-data* (list :volume vol :device dev :offset offset :sectors sectors
                              :type type :label label))))))

(defun %t4v-volume ()
  (getf (or *t4-data* (t4-data-open) (error "no data volume: ~A" *t4-data-why*)) :volume))

(defun t4-data-list (&optional (path "/"))
  "The entries of the directory PATH: (NAME DIRP SIZE FIRST-CLUSTER) each, or NIL."
  (%t4v-fs "FAT32-DIRECTORY" (%t4v-volume) path))

(defun t4-data-read (path)
  "The file at PATH as bytes, or NIL."
  (%t4v-fs "FAT32-READ-FILE" (%t4v-volume) path))

(defun t4-data-read-string (path)
  "The file at PATH as a string (bytes as Latin-1; UTF-8 text reads as its bytes), or NIL."
  (let ((b (t4-data-read path))) (and b (map 'string #'code-char b))))

(defun t4-data-write (path data)
  "Write DATA (bytes, or a string of 8-bit characters) to PATH, creating or replacing it."
  (let ((b (if (stringp data) (map '(vector (unsigned-byte 8)) #'char-code data) data)))
    (%t4v-fs "FAT32-WRITE-FILE" (%t4v-volume) path b)
    (%t4v-fs "FAT32-SYNC" (%t4v-volume))
    (length b)))

(defun t4-data-delete (path) (%t4v-fs "FAT32-DELETE" (%t4v-volume) path))
(defun t4-data-mkdir (path) (%t4v-fs "FAT32-MKDIR" (%t4v-volume) path))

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

(defun t4-data-status ()
  "One line about the data volume, for the log and Settings."
  (if *t4-data*
      (format nil "~A, FAT~D, ~D MB~:[~;, partitioned~]" (let ((l (getf *t4-data* :label)))
                                                          (if (plusp (length l)) l "(no label)"))
              (getf *t4-data* :type) (floor (getf *t4-data* :sectors) 2048) (plusp (getf *t4-data* :offset)))
      (format nil "none (~A)" (or *t4-data-why* "not opened"))))
