;;;; pc-volumes.lisp -- more of the disk the desk was booted from: its ext4 partitions, as /Volumes/NAME (x64 desk).
;;;;
;;;; pc-disk.lisp drives that disk and writes only inside the desk's own three files.  A partition beside them
;;;; is mounted when CONFIG.TXT names it, by its name in the GPT, and no other is looked at:
;;;;     volumes = data            the partition "data" at /Volumes/data, to read
;;;;     volumes = data:write      and to write (fs-ext4's journalled writes)
;;;;     volumes = data:write, old
;;;; The filesystem is fs-ext4 (kiln t420 --with=fs-ext4).  Files there are read by parts, so one may be
;;;; larger than memory: a language model, a film.  The disk is the main thread's, as all of it is: a thread's
;;;; file operation is asked of it by t420-data.lisp's channel.

(in-package :cl-user)

(defvar *pc-volumes* nil "((NAME FUNCTION WRITE-P FIRST-SECTOR SECTORS) ...): what is mounted.")

(defun pc-gpt-parts ()
  "The boot disk's partitions, from its GPT: (NUMBER NAME FIRST-SECTOR SECTORS) each; NIL without one."
  (when (and *pcd* (%pcd-read 1 1) (= (%pcd-u32 0) #x20494645) (= (%pcd-u32 4) #x54524150))      ; "EFI PART"
    (let ((lba (%pcd-u64 72)) (count (min 128 (%pcd-u32 80))) (size (%pcd-u32 84)) (out nil))
      (when (and (<= 128 size 512) (zerop (mod 512 size)))
        (dotimes (i count (nreverse out))
          (let ((e (mod (* i size) 512)))
            (when (zerop e) (unless (%pcd-read (+ lba (floor (* i size) 512)) 1) (return (nreverse out))))
            (let ((first (%pcd-u64 (+ e 32))) (last (%pcd-u64 (+ e 40))))
              (when (and (plusp first) (<= first last) (< last (getf *pcd* :sectors)))
                (push (list (+ i 1)
                            (with-output-to-string (s)
                              (dotimes (k 36) (let ((c (mem-ref (+ #x30000 e 56 (* 2 k)) :u16)))
                                                (if (zerop c) (return) (write-char (code-char c) s)))))
                            first (+ 1 (- last first)))
                      out)))))))))

(defun %pcv-copy-in (v at skip n)
  "N bytes of the disk buffer from SKIP on, to V from AT on."
  (declare (type (simple-array (unsigned-byte 8) (*)) v) (type fixnum at skip n))
  (let ((from (+ #x30000 skip)))
    (declare (type fixnum from))
    (dotimes (i n) (setf (aref v (+ at i)) (mem-ref (+ from i) :u8)))))

(defun %pcv-read (first sectors off n)
  "N bytes at byte OFF of the partition of SECTORS sectors at FIRST."
  (unless (and (<= 0 off) (<= (+ off n) (* 512 sectors))) (error "volume: a read past the partition's end"))
  (let ((out (make-array n :element-type '(unsigned-byte 8))) (done 0))
    (loop while (< done n)
          do (let* ((at (+ off done)) (lba (floor at 512)) (skip (- at (* lba 512)))
                    (nsec (min 64 (ceiling (+ skip (- n done)) 512))) (take (min (- n done) (- (* nsec 512) skip))))
               (unless (%pcd-read (+ first lba) nsec) (error "volume: reading ~D sector~:P at ~D failed" nsec (+ first lba)))
               (%pcv-copy-in out done skip take)
               (incf done take)))
    out))

(defun %pcv-write (first sectors off v)
  "The octets V at byte OFF of that partition: whole sectors, or a part of one read first."
  (let ((n (length v)) (done 0))
    (unless (and (<= 0 off) (<= (+ off n) (* 512 sectors))) (error "volume: a write past the partition's end"))
    (loop while (< done n)
          do (let* ((at (+ off done)) (lba (floor at 512)) (skip (- at (* lba 512))) (left (- n done))
                    (whole (and (zerop skip) (>= left 512)))
                    (nsec (if whole (min 64 (floor left 512)) 1)) (take (if whole (* nsec 512) (min left (- 512 skip)))))
               (unless (or whole (%pcd-read (+ first lba) 1)) (error "volume: reading sector ~D failed" (+ first lba)))
               (dotimes (i take) (setf (mem-ref (+ #x30000 skip i) :u8) (aref v (+ done i))))
               (unless (%pcd-write (+ first lba) nsec) (error "volume: writing ~D sector~:P at ~D failed" nsec (+ first lba)))
               (incf done take)))
    n))

(defun %pcv-ext4 (name &rest args)
  (let ((pkg (or (find-package "FS-EXT4") (error "fs-ext4 is not in this image (kiln t420 --with=fs-ext4)"))))
    (apply (symbol-function (or (find-symbol name pkg) (error "fs-ext4 has no ~A" name))) args)))

;;; Each write of fs-ext4 is a transaction: its journal and seven flushes of the disk's cache, a tenth of a second on
;;; a disk that turns.  Streams write a small buffer at a time.  So writes that follow one another in one file are
;;; gathered here and go as one: at eight megabytes (0.38 s on a disk of 2010, one megabyte 0.2), before any other
;;; operation on the volume, or a second after the first, by the desk's idle hook.
(defvar *pcv-pending* nil "What is gathered: a list (NAME PATH FROM BYTES COUNT SINCE), or NIL.")
(defconstant +pcv-gather+ 8388608)
(defvar *pcv-buffer* nil "Where, kept.")

(defun %pcv-do (name op args)
  (apply (or (second (assoc name *pc-volumes* :test #'string=)) (error "volume ~A is not mounted" name)) op args))

(defun %pcv-flush ()
  "What is gathered, written."
  (when *pcv-pending*
    (destructuring-bind (name path from bytes count since) *pcv-pending*
      (declare (ignore since))
      (setq *pcv-pending* nil)
      (when (plusp count) (%pcv-do name :write-bytes (list path from bytes 0 count))))))

(defun %pcv-idle ()
  (when (and *pcv-pending* (> (- (get-internal-real-time) (sixth *pcv-pending*)) internal-time-units-per-second))
    (handler-case (%pcv-flush)
      (error (e) (%pcd-say "volume: what was written last is lost: ~A" e)))))

(defun %pcv-gather (name path pos seq start end)
  "SEQ's [START,END) for byte POS of PATH: their count."
  (let ((n (- end start)) (p *pcv-pending*))
    (unless (and p (string= (first p) name) (string= (second p) path) (= pos (+ (third p) (fifth p)))
                 (<= (+ (fifth p) n) +pcv-gather+))
      (%pcv-flush) (setq p nil))
    (cond ((>= n +pcv-gather+) (%pcv-do name :write-bytes (list path pos seq start end)))
          (t (unless p
               (setq p (list name path pos (or *pcv-buffer* (setq *pcv-buffer* (make-array +pcv-gather+ :element-type '(unsigned-byte 8)))) 0 (get-internal-real-time))
                     *pcv-pending* p))
             (replace (fourth p) seq :start1 (fifth p) :start2 start :end2 end)
             (incf (fifth p) n)
             n))))

(defun %pcv-here (name op args)
  "OP on volume NAME, on the main thread (%T4FS-CAB-HERE's :VOLUME comes here for a thread)."
  (case op
    (:write-bytes (destructuring-bind (path pos seq start end) args (%pcv-gather name path pos seq start end)))
    (:write-byte (destructuring-bind (path pos byte) args (%pcv-gather name path pos (vector byte) 0 1)))
    (:parts t)
    (t (%pcv-flush) (%pcv-do name op args))))

(defun %pcv-call (name op args)
  (cond ((not (%t4fs-thread-p)) (%t4fs-alone (lambda () (%pcv-here name op args))))
        ((eq op :parts) t)
        ((eq op :read-part)                     ; no more than the answer's channel holds
         (%t4fs-ask-main :volume (list name op (list (first args) (second args) (min (third args) 1048576)))))
        ((eq op :write-bytes)
         (destructuring-bind (path pos seq start end) args
           (loop for from = start then to        ; in parts, as %T4FS-ASK-WRITE
                 for to = (min end (+ from *t4fs-part*))
                 do (let ((v (make-array (- to from) :element-type '(unsigned-byte 8))))
                      (replace v seq :start2 from :end2 to)
                      (%t4fs-ask-main :volume (list name op (list path (+ pos (- from start)) v 0 (- to from)))))
                 until (>= to end))
           (- end start)))
        (t (%t4fs-ask-main :volume (list name op args)))))

(defun pc-volume-mount (name &optional write)
  "Mount the boot disk's partition NAME (its GPT name), an ext4 filesystem, at /Volumes/NAME: that path."
  (let ((p (or (find name (pc-gpt-parts) :key #'second :test #'string=) (error "no partition named ~A on the boot disk" name))))
    (destructuring-bind (first sectors) (cddr p)
      (when (assoc name *pc-volumes* :test #'string=) (pc-volume-unmount name))
      (let* ((fs (%pcv-ext4 "EXT4-OPEN"
                            (%pcv-ext4 "MAKE-EXT4-DEVICE" :size (* 512 sectors)
                                       :read (lambda (off n) (%pcv-read first sectors off n))
                                       :write (and write (lambda (off v) (%pcv-write first sectors off v)))
                                       :flush (and write (lambda () (or (pc-disk-sync) (error "volume: the disk's cache was not written")))))))
             (path (format nil "/Volumes/~A" name)))
        (push (list name nil write first sectors) *pc-volumes*)          ; its sectors may be written from here on (%PCD-OURS-P)
        (handler-bind ((error (lambda (e) (declare (ignore e)) (setq *pc-volumes* (remove name *pc-volumes* :key #'first :test #'string=)))))
          (setf (second (assoc name *pc-volumes* :test #'string=)) (%pcv-ext4 "EXT4-FILESYSTEM" fs :read-only (not write)))
          (when (boundp '*t4-idle-hooks*) (pushnew '%pcv-idle *t4-idle-hooks*))
          (funcall (%t4fs-kernel-var "CAB-MOUNT") path (lambda (op &rest args) (%pcv-call name op args))))
        (%pcd-say "partition ~D, ~A, ext4, ~D MB: at ~A, to read~:[~; and write~]" (first p) name (floor sectors 2048) path write)
        path))))

(defun pc-volume-unmount (name)
  (%pcv-flush)
  (funcall (%t4fs-kernel-var "CAB-UNMOUNT") (format nil "/Volumes/~A" name))
  (setq *pc-volumes* (remove name *pc-volumes* :key #'first :test #'string=))
  t)

(defun pc-volumes-mount ()
  "What CONFIG.TXT's volumes = NAME, ... asks for: at the desk's start, after the data volume."
  (dolist (w (and *pcd* (pc-config "volumes") (%pcf-split (pc-config "volumes"))))
    (let* ((c (position #\: w)) (name (subseq w 0 c)))
      (handler-case (pc-volume-mount name (and c (string-equal (subseq w (+ c 1)) "write")))
        (error (e) (%pcd-say "volume ~A: ~A" name e))))))
