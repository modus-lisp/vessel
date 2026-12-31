;;;; pc-partition.lisp -- the partition the desk runs from, made larger while it runs (x64 desk, GPT, FAT32).
;;;;
;;;;     ssh desk partitions         the disk's partitions, and what is free between them
;;;;     ssh desk move-partition N   partition N, one nobody uses now, to the end of the largest free area
;;;;     ssh desk grow-partition     the desk's own partition, up to the next one
;;;;
;;;; NO FILE MOVES.  A FAT32 volume has two copies of its table, one behind the other, and twice the
;;;; clusters need a table twice as long: with ONE copy, the second's sectors are the rest of the first,
;;;; and the clusters begin where they did.  So a volume can double once, by a change of its first
;;;; sector.  What that costs is the second copy, which no reader looks at unless told to.
;;;;
;;;; A POWER CUT, at any step, leaves a disk that starts.  A partition is copied, read back and compared
;;;; before the partition table names the new place, and its old sectors stay as they were until then.
;;;; Of the two partition tables the backup is written first, and each has a check sum: a reader finds
;;;; one that is whole.  The desk's partition is made longer first (a volume may be shorter than its
;;;; partition), then the second copy is zeroed (the first is the one that is read), then one sector
;;;; says so.  GROW-PARTITION again goes on from wherever that was.

(in-package :cl-user)

;;; ---- sectors as octets; all of this on the desk's thread -------------------------------------------
(defun %pcg-load (lba n)
  (unless (%pcd-read lba n) (error "sector ~D was not read" lba))
  (let ((v (make-array (* 512 n) :element-type '(unsigned-byte 8))))
    (dotimes (i (* 512 n) v) (setf (aref v i) (mem-ref (+ #x30000 i) :u8)))))
(defun %pcg-write (lba n)
  "The desk's buffer, N sectors of it, to LBA."
  (%pcu-writing (list (list lba n)) (unless (%pcd-write lba n) (error "sector ~D was not written" lba))))
(defun %pcg-store (v lba)
  (dotimes (i (length v)) (setf (mem-ref (+ #x30000 i) :u8) (aref v i)))
  (%pcg-write lba (floor (length v) 512)))
(defun %pcg-sync () (unless (pc-disk-sync) (error "the disk did not flush")))
(defun %pcg-u64 (v i) (+ (%pcf-u32 v i) (ash (%pcf-u32 v (+ i 4)) 32)))
(defun %pcg-put (v i bytes x) (dotimes (k bytes) (setf (aref v (+ i k)) (ldb (byte 8 (* 8 k)) x))))
(defun %pcg-sum (n s)
  "The check word S gone on with over N sectors of the desk's buffer."
  (let ((s s))
    (declare (fixnum s))
    (loop for a fixnum from #x30000 below (+ #x30000 (* 512 n)) by 4
          do (setq s (logxor (logand #xFFFFFFFF (logior (ash s 5) (ash s -27))) (mem-ref a :u32))))
    s))
(defun %pcg-crc (v n)
  (let ((c #xFFFFFFFF))
    (declare (fixnum c))
    (dotimes (i n (logxor c #xFFFFFFFF))
      (setq c (logxor c (aref v i)))
      (dotimes (k 8) (setq c (if (logtest c 1) (logxor (ash c -1) #xEDB88320) (ash c -1)))))))

;;; ---- the partition table ------------------------------------------------------------------------------
(defun %pcg-head (lba)
  "The header at LBA and its entries, if their check sums hold: (HEADER ENTRIES)."
  (let* ((h (%pcg-load lba 1)) (n (%pcf-u32 h 12)) (crc (%pcf-u32 h 16)))
    (unless (and (loop for c across "EFI PART" for i from 0 always (= (aref h i) (char-code c)))
                 (<= 92 n 512) (= (%pcg-u64 h 24) lba) (= (%pcf-u32 h 80) 128) (= (%pcf-u32 h 84) 128))
      (error "sector ~D is no partition table's header as this knows them" lba))
    (%pcg-put h 16 4 0)
    (unless (= crc (%pcg-crc h n)) (error "the partition table at ~D: its check sum is wrong" lba))
    (let ((e (%pcg-load (%pcg-u64 h 72) 32)))
      (unless (= (%pcf-u32 h 88) (%pcg-crc e 16384)) (error "the partitions' check sum at ~D is wrong" lba))
      (list h e))))
(defun %pcg-table ()
  "(HEADER BACKUP-HEADER ENTRIES MEND-P).  A write that was cut short leaves one table broken, or two that differ: the
   first counts, as it does for the firmware, if it is whole, and the next write makes them the same."
  (unless *pcd* (error "the desk did not take its disk"))
  (let* ((why nil) (last (- (getf *pcd* :sectors) 1))
         (a (handler-case (%pcg-head 1) (error (e) (setq why e) nil)))
         (b (handler-case (%pcg-head (if a (%pcg-u64 (first a) 32) last)) (error (e) (setq why e) nil))))
    (flet ((other (head at entries)                        ; the header the other place has
             (let ((h (copy-seq (first head)))) (%pcg-put h 24 8 at) (%pcg-put h 32 8 (%pcg-u64 (first head) 24)) (%pcg-put h 72 8 entries) h)))
      (cond ((and a b) (list (first a) (first b) (second a) (not (equalp (second a) (second b)))))
            (a (list (first a) (let ((at (%pcg-u64 (first a) 32))) (other a at (- at 32))) (second a) t))
            (b (list (other b 1 2) (first b) (second b) t))
            (t (error "~A" why))))))
(defun %pcg-table-write (table)
  (destructuring-bind (h1 h2 e &rest mend) table
    (declare (ignore mend))
    (dolist (h (list h2 h1))                              ; the backup first
      (%pcg-put h 88 4 (%pcg-crc e 16384))
      (%pcg-put h 16 4 0)
      (%pcg-put h 16 4 (%pcg-crc h (%pcf-u32 h 12)))
      (%pcg-store e (%pcg-u64 h 72))
      (%pcg-store h (%pcg-u64 h 24))
      (%pcg-sync))
    (unless (and (equalp e (second (%pcg-head (%pcg-u64 h1 24)))) (equalp e (second (%pcg-head (%pcg-u64 h2 24)))))
      (error "the partition table reads back differently"))
    table))
(defun %pcg-parts (table)
  "((NUMBER FIRST END NAME) ...) in the disk's order."
  (let ((e (third table)))
    (sort (loop for k below 128 for o = (* 128 k)
                unless (loop for i below 16 always (zerop (aref e (+ o i))))
                  collect (list (1+ k) (%pcg-u64 e (+ o 32)) (1+ (%pcg-u64 e (+ o 40)))
                                (coerce (loop for i from (+ o 56) below (+ o 128) by 2 for c = (%pcf-u16 e i)
                                              until (zerop c) collect (if (< 31 c 127) (code-char c) #\?))
                                        'string)))
          #'< :key #'second)))
(defun %pcg-free (table)
  "((FIRST END) ...): what no partition has, whole megabytes."
  (let ((at (%pcg-u64 (first table) 40)) (out nil))
    (flet ((gap (to) (let ((a (* 2048 (ceiling at 2048))) (b (* 2048 (floor to 2048)))) (when (< a b) (push (list a b) out)))))
      (dolist (p (%pcg-parts table)) (gap (second p)) (setq at (max at (third p))))
      (gap (1+ (%pcg-u64 (first table) 48))))
    (nreverse out)))
(defun %pcg-set (table n first end)
  (let ((o (* 128 (- n 1)))) (%pcg-put (third table) (+ o 32) 8 first) (%pcg-put (third table) (+ o 40) 8 (- end 1))))
(defun %pcg-own (table)
  "The desk's own partition's entry in TABLE."
  (let* ((b (pc-boot-partition)) (p (and b (eq (fourth b) :gpt) (find (first b) (%pcg-parts table) :key #'first))))
    (unless (and p (= (second p) (second b))) (error "the partition the desk was started from is not in the table"))
    p))

;;; An image written to a disk larger than it: the second table is where the image ended, and the first says the
;;; disk ends there too.
(defun %pcg-to-the-end ()
  "The partition table for all of the disk."
  (destructuring-bind (h1 h2 e &rest mend) (%pcg-table)
    (declare (ignore mend))
    (let ((last (- (getf *pcd* :sectors) 1)))
      (when (> last (%pcg-u64 h1 32))
        (%pcg-put h1 32 8 last) (%pcg-put h2 24 8 last) (%pcg-put h2 72 8 (- last 32))
        (dolist (h (list h1 h2)) (%pcg-put h 48 8 (- last 33)))
        (%pcg-table-write (list h1 h2 e nil))))))

;;; ---- a partition to another place ------------------------------------------------------------------------
(defun %pcg-pieces (sectors function)
  "FUNCTION of (OFFSET SECTORS) for each 32 KB, on the desk's thread, which draws between two megabytes."
  (loop for at from 0 below sectors by 2048
        do (let ((at at))
             (%t4h-desk (lambda () (loop for o from at below (min sectors (+ at 2048)) by 64
                                         do (funcall function o (min 64 (- sectors o)))))))))
(defun pc-partition-move (n say)
  "Partition N to the end of the largest free area.  In a thread of its own; SAY takes what FORMAT does."
  (let* ((table (%t4h-desk '%pcg-table)) (p (or (find n (%pcg-parts table) :key #'first) (error "there is no partition ~D" n)))
         (from (second p)) (size (- (third p) from))
         (gap (first (sort (%pcg-free table) #'> :key (lambda (g) (- (second g) (first g))))))
         (to (and gap (* 2048 (floor (- (second gap) size) 2048)))) (a 1) (b 1))
    (when (= n (first (%t4h-desk (lambda () (%pcg-own table))))) (error "partition ~D is the one the desk runs from" n))
    (when (and (boundp '*pc-volumes*) (some (lambda (v) (and (< (fourth v) (third p)) (< from (+ (fourth v) (fifth v))))) *pc-volumes*))
      (error "partition ~D is in use: a volume of this desk" n))
    (unless (and to (>= to (first gap))) (error "no free area has room for ~D MB" (floor size 2048)))
    (let ((s (%t4h-desk (lambda () (%pcg-load from 1)))))
      (when (member (map 'string #'code-char (subseq s 3 8)) '("NTFS " "EXFAT") :test #'string=)
        (error "partition ~D is NTFS or exFAT: those are not moved" n))
      (funcall say "partition ~D ~S, ~D MB: from sector ~D to ~D~%" n (fourth p) (floor size 2048) from to)
      (%pcg-pieces size (lambda (o k)
                          (unless (%pcd-read (+ from o) k) (error "sector ~D was not read" (+ from o)))
                          (setq a (%pcg-sum k a))
                          (%pcg-write (+ to o) k)))
      (%t4h-desk '%pcg-sync)
      (funcall say "copied; reading it back~%")
      (%pcg-pieces size (lambda (o k)
                          (unless (%pcd-read (+ to o) k) (error "sector ~D was not read" (+ to o)))
                          (setq b (%pcg-sum k b))))
      (unless (= a b) (error "the copy differs: nothing was changed"))
      (%t4h-desk (lambda ()
                   ;; a FAT volume's first sector, and its spare, say where on the disk it is
                   (when (and (= (%pcf-u16 s 510) #xAA55) (= (%pcf-u32 s 28) from))
                     (let ((spare (if (zerop (%pcf-u16 s 22)) (%pcf-u16 s 50) 0)))
                       (dolist (o (if (< 0 spare 32) (list 0 spare) '(0)))
                         (let ((v (%pcg-load (+ to o) 1)))
                           (when (= (%pcf-u32 v 28) from) (%pcg-put v 28 4 to) (%pcg-store v (+ to o)))))))
                   (%pcg-sync)
                   (let ((now (%pcg-table)))
                     (unless (equalp (third now) (third table)) (error "the partition table changed meanwhile: nothing was done"))
                     (%pcg-set now n to (+ to size))
                     (%pcg-table-write now))))
      (funcall say "moved~%"))
    t))

;;; ---- the desk's own, longer --------------------------------------------------------------------------------
(defun %pcg-grow-table ()
  "On the desk's thread: the desk's partition up to the next.  (FIRST END) as it is then."
  (let* ((table (%pcg-table)) (p (%pcg-own table)) (g (find (third p) (%pcg-free table) :key #'first)))
    (cond (g (%pcg-set table (first p) (second p) (second g)) (%pcg-table-write table) (list (second p) (second g)))
          (t (when (fourth table) (%pcg-table-write table)) (list (second p) (third p))))))
(defun %pcg-grow-volume (p0 p1)
  "On the desk's thread, in one go: the FAT32 volume at P0 with all the clusters its table can have before P1.
   (OLD NEW) in sectors."
  (let* ((b (%pcg-load p0 1)) (reserved (%pcf-u16 b 14)) (spc (aref b 13)) (copies (aref b 16)) (size (%pcf-u32 b 36)) (old (%pcf-u32 b 32))
         (fat (+ p0 reserved)) (all (* copies size)) (spare (%pcf-u16 b 50))
         (new (min (- p1 p0) (+ reserved all (* spc (- (* 128 all) 2))))))
    (unless (and (= (%pcf-u16 b 510) #xAA55) (= (%pcf-u16 b 11) 512) (= (%pcf-u16 b 22) 0) (<= 1 copies 2) (> size 0) (> spc 0)
                 (= (%pcf-u16 b 40) 0) (< old #xFFFFFFFF))
      (error "the desk's partition is not FAT32 as this knows it"))
    (setq new (+ reserved all (* spc (floor (- new reserved all) spc))))
    (flet ((rest-of-it ()                                    ; how much is free: not known; the spare first sector, last
             (let* ((at (+ p0 (%pcf-u16 b 48))) (i (%pcg-load at 1)))
               (when (and (= (%pcf-u32 i 0) #x41615252) (= (%pcf-u32 i 484) #x61417272))
                 (%pcg-put i 488 8 #xFFFFFFFFFFFFFFFF) (%pcg-store i at) (%pcg-sync)))
             (when (< 0 spare reserved) (%pcg-store b (+ p0 spare)) (%pcg-sync))))
    (cond
      ((<= new old)                                          ; cut short after the change: what was still to do
       (when (and (= copies 1) (< 0 spare reserved)
                  (let ((x (%pcg-load (+ p0 spare) 1))) (and (equalp (subseq x 67 71) (subseq b 67 71)) (not (equalp x b)))))
         (rest-of-it))
       (list old old))
      (t
       (when (= copies 2)
         (loop for o from 0 below size by 64               ; the copy says what the first does (or is zeroed already)
               do (let ((n (min 64 (- size o))) (x 0))
                    (unless (%pcd-read (+ fat o) n) (error "the table was not read"))
                    (setq x (%pcg-sum n 1))
                    (unless (%pcd-read (+ fat size o) n) (error "the table's copy was not read"))
                    (unless (= x (%pcg-sum n 1))
                      (dotimes (k n)
                        (let ((second (%pcg-load (+ fat size o k) 1)))
                          (unless (or (every #'zerop second) (equalp second (%pcg-load (+ fat o k) 1)))
                            (error "the two copies of the file table differ: check the volume first"))))))))
       ;; entries behind the last cluster there was: free ones now
       (let* ((from (+ 2 (floor (- old reserved all) spc))) (s (floor from 128)))
         (when (< s size)
           (unless (%pcd-read (+ fat s) 1) (error "the table was not read"))
           (loop for k from (mod from 128) below 128 do (setf (mem-ref (+ #x30000 (* 4 k)) :u32) 0))
           (%pcg-write (+ fat s) 1))
         (dotimes (i 8192) (setf (mem-ref (+ #x30000 (* 4 i)) :u32) 0))
         (loop for o from (+ s 1) below all by 64 do (%pcg-write (+ fat o) (min 64 (- all o)))))
       (%pcg-sync)
       (setf (aref b 16) 1) (%pcg-put b 36 4 all) (%pcg-put b 32 4 new)
       (%pcg-store b p0)                                                            ; this one sector is the change
       (%pcg-sync)
       (rest-of-it)
       (list old new))))))
(defun pc-partition-grow ()
  "On the desk's thread: the partition the desk runs from, and its volume, up to the next one.  (OLD NEW) sectors."
  (destructuring-bind (p0 p1) (%pcg-grow-table)
    (prog1 (%pcg-grow-volume p0 p1)
      (let ((at (mem-ref #x1D288 :u32)))                 ; what the first stage said of its size: PC-BOOT-PARTITION
        (setf (mem-ref (+ at 32) :u32) (logand #xFFFFFFFF (- p1 p0)) (mem-ref (+ at 36) :u32) (ash (- p1 p0) -32)))
      (when *pcu* (pc-slots-find)))))

;;; ---- over the network -----------------------------------------------------------------------------------------
(defun %pcg-ssh-list (chan)
  (let ((table (%t4h-desk '%pcg-table)))
    (dolist (p (%pcg-parts table)) (%t4h-say chan "~2D  ~10D ~10D  ~8D MB  ~A~%" (first p) (second p) (- (third p) 1) (floor (- (third p) (second p)) 2048) (fourth p)))
    (dolist (g (%pcg-free table)) (%t4h-say chan " -  ~10D ~10D  ~8D MB  free~%" (first g) (- (second g) 1) (floor (- (second g) (first g)) 2048))))
  0)
(defun %pcg-ssh-move (chan n) (pc-partition-move (parse-integer n) (lambda (&rest what) (apply '%t4h-say chan what))) 0)
(defun %pcg-ssh-grow (chan)
  (destructuring-bind (old new) (%t4h-desk 'pc-partition-grow)
    (if (= old new) (%t4h-say chan "the volume has all it can have: ~D MB~%" (floor old 2048))
        (%t4h-say chan "the volume: ~D MB, now ~D~%" (floor old 2048) (floor new 2048))))
  0)
(dolist (c '(("partitions" . %pcg-ssh-list) ("move-partition" . %pcg-ssh-move) ("grow-partition" . %pcg-ssh-grow)))
  (setq *t4h-commands* (cons c (remove (car c) *t4h-commands* :key #'car :test #'string=))))
