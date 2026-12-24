;;;; palm-sd.lisp -- the Palm Tungsten|E2's SD card from the Lisp (board palmte2): the card through
;;;; the PXA255's MMC controller (PA #x41100000, mapped at +PM-MMC+), its FAT volume read, and one
;;;; file -- MODUS.DAT in the root, made beforehand (vessel tools/palm/palm-card.sh; on the device
;;;; installed by HotSync as MODUS.BIN is) -- read and overwritten in place.
;;;;
;;;; IN PLACE: nothing here allocates a cluster, changes the FAT or writes a directory.  The file's
;;;; size and clusters are what made it; a write goes only to sectors of its own cluster chain, inside
;;;; the volume's data area, and only once its first sector has read back as zeros or as ours.  So a
;;;; mistake costs that file, never Palm OS's.
;;;;
;;;; THE CONTROLLER as the second stage drives it (modus boot/boot-arm32-palm-loader.lisp, where the
;;;; device's ways are told): a command with the clock stopped, its registers set, the clock started,
;;;; STAT's END_CMD_RES (or TIME_OUT_RES) after the stale one has gone, nine response halfwords
;;;; drained whatever the response.  Data 32 bytes a FIFO-full: reading, STAT RECV_FIFO_FULL (the
;;;; device) or I_REG RXFIFO_RD_REQ (QEMU); writing, STAT XMIT_FIFO_EMPTY or I_REG TXFIFO_WR_REQ, then
;;;; DATA_TRAN_DONE and PRG_DONE.  The card is set up again from CMD0 here (the stage's RCA and
;;;; addressing are not kept past the boot), at 312 kHz, then read and written at 5 MHz (CLKRT 2:
;;;; 20 MHz failed on the device, 10 worked).

(defconstant +pm-mmc+ #x0E600000 "VA of the MMC controller, PA #x41100000.")

(defvar *sd-ok* nil)    (defvar *sd-ccs* nil)   (defvar *sd-rca* 0)
(defvar *sd-buf* nil)   (defvar *sd-why* "not tried")
(defvar *sd-vol* nil "(first-sector sectors-a-cluster fat-sector data-sector root fat32 total-sectors)")
(defvar *sd-file* nil "MODUS.DAT's sectors, in order.")

(defun %sd-r (off) (%ip-in32 (+ +pm-mmc+ off)))
(defun %sd-w (off v) (%ip-out32 (+ +pm-mmc+ off) v))

(defun %sd-wait (off bits &optional (n 200000))
  "True once the register at OFF has one of BITS, NIL after N looks."
  (dotimes (i n nil) (when (logtest (%sd-r off) bits) (return t))))

(defun %sd-clock-off ()
  (%sd-w 0 1)
  (dotimes (i 20000) (unless (logtest (%sd-r 4) #x100) (return))))

(defun sd-cmd (index arg cmdat)
  "Command INDEX with ARG and CMDAT: STAT and the response's first three halfwords (four values).
   STAT bit 1 (TIME_OUT_RES) is set when nothing came."
  (%sd-clock-off)
  (%sd-w #x30 index) (%sd-w #x34 (ash arg -16)) (%sd-w #x38 (logand arg #xFFFF))
  (%sd-w #x14 #x7F) (%sd-w #x18 #xFFFF) (%sd-w #x10 cmdat)
  (%sd-w 0 2)
  (dotimes (i 100) (%sd-r 4))                    ; past the last command's stale END_CMD_RES
  (let ((stat (if (%sd-wait 4 #x2002) (%sd-r 4) (logior (%sd-r 4) 2))))
    (let ((r1 (logand (%sd-r #x3C) #xFFFF)) (r2 (logand (%sd-r #x3C) #xFFFF))
          (r3 (logand (%sd-r #x3C) #xFFFF)))
      (dotimes (i 6) (%sd-r #x3C))
      (values stat r1 r2 r3))))

(defun %sd-ok-p (stat) (not (logtest stat 2)))

(defun sd-init ()
  "The card from CMD0 to selected with 512-byte blocks; true if it answered all the way."
  (setq *sd-ok* nil *sd-buf* (make-array 512 :element-type '(unsigned-byte 8)))
  (%ip-out32 (+ +pm-clk+ 4) (logior (%ip-in32 (+ +pm-clk+ 4)) #x1000))   ; CKEN: the MMC
  (%sd-clock-off)
  (%sd-w #x08 6) (%sd-w #x0C 0)                  ; 312.5 kHz, not SPI
  (%sd-w #x28 #x1F9F)                            ; masked but the FIFO requests (I_REG shows them)
  (sd-cmd 0 0 #x40)                              ; CMD0 after the initial clocks
  (let ((hcs (if (%sd-ok-p (sd-cmd 8 #x1AA 1)) #x40000000 0)) (ready nil))
    (dotimes (i 2000)
      (sd-cmd 55 0 1)
      (multiple-value-bind (stat r1) (sd-cmd 41 (logior #x00FF8000 hcs) 3)
        (when (and (%sd-ok-p stat) (logtest r1 #x80))
          (setq ready t *sd-ccs* (logtest r1 #x40))
          (return))))
    (unless ready (setq *sd-why* "the card never became ready") (return-from sd-init nil)))
  (unless (%sd-ok-p (sd-cmd 2 0 2)) (setq *sd-why* "no CID") (return-from sd-init nil))
  (multiple-value-bind (stat r1 r2) (sd-cmd 3 0 1)
    (unless (%sd-ok-p stat) (setq *sd-why* "no RCA") (return-from sd-init nil))
    (setq *sd-rca* (logior (ash (logand r1 #xFF) 24) (ash (ash r2 -8) 16))))
  (unless (%sd-ok-p (sd-cmd 7 *sd-rca* #x21)) (setq *sd-why* "not selected") (return-from sd-init nil))
  (unless (%sd-ok-p (sd-cmd 16 512 1)) (setq *sd-why* "no 512-byte blocks") (return-from sd-init nil))
  (%sd-clock-off)
  (%sd-w #x08 2)                                 ; 5 MHz
  (setq *sd-ok* t))

(defun %sd-addr (sector) (if *sd-ccs* sector (* sector 512)))

(defun sd-read (sector &optional (buf *sd-buf*))
  "SECTOR into BUF (512 bytes); BUF, or NIL if the card did not give it."
  (%sd-w #x1C 512) (%sd-w #x20 1)
  (unless (%sd-ok-p (sd-cmd 17 (%sd-addr sector) 5)) (return-from sd-read nil))
  (let ((at 0) (fifo (+ +pm-mmc+ #x40)))
    (dotimes (chunk 16)
      (unless (dotimes (i 200000 nil)
                (when (or (logtest (%sd-r 4) #x80) (logtest (%sd-r #x2C) #x20)) (return t)))
        (return-from sd-read nil))
      (dotimes (k 32) (setf (aref buf at) (mem-ref fifo :u8)) (incf at))))
  (%sd-wait 4 #x800)
  buf)

(defun sd-write (sector buf)
  "BUF's 512 bytes to SECTOR; true once the card has programmed them."
  (%sd-w #x1C 512) (%sd-w #x20 1)
  (unless (%sd-ok-p (sd-cmd 24 (%sd-addr sector) #x0D)) (return-from sd-write nil))   ; R1, data, write
  (let ((at 0) (fifo (+ +pm-mmc+ #x44)))
    (dotimes (chunk 16)
      (unless (dotimes (i 200000 nil)
                (when (or (logtest (%sd-r 4) #x40) (logtest (%sd-r #x2C) #x40)) (return t)))
        (return-from sd-write nil))
      (dotimes (k 32) (setf (mem-ref fifo :u8) (aref buf at)) (incf at))))
  (and (%sd-wait 4 #x800) (%sd-wait 4 #x1000 2000000)))

;;; ---- the FAT volume ------------------------------------------------------------------------

(defun %le (buf at n) (let ((v 0)) (dotimes (i n v) (setq v (+ v (ash (aref buf (+ at i)) (* 8 i)))))))

(defun sd-volume ()
  "Sector 0 (a partition table's first entry, or a boot sector itself), its BPB: *SD-VOL*."
  (let ((b (sd-read 0)) (first 0))
    (unless (and b (= (aref b 510) #x55) (= (aref b 511) #xAA))
      (setq *sd-why* "no partition table or FAT") (return-from sd-volume nil))
    (unless (member (aref b 0) '(#xEB #xE9))
      (setq first (%le b #x1C6 4))
      (setq b (sd-read first)))
    (unless (and b (= (%le b 11 2) 512)) (setq *sd-why* "not a FAT volume") (return-from sd-volume nil))
    (let* ((spc (aref b 13)) (reserved (%le b 14 2)) (nfats (aref b 16))
           (root-entries (%le b 17 2)) (fat16-size (%le b 22 2))
           (fat-size (if (plusp fat16-size) fat16-size (%le b 36 4)))
           (total (let ((t16 (%le b 19 2))) (if (plusp t16) t16 (%le b 32 4))))
           (fat (+ first reserved))
           (root-secs (floor (+ (* 32 root-entries) 511) 512))
           (data (+ fat (* nfats fat-size) root-secs))
           (fat32 (zerop fat16-size)))
      (setq *sd-vol* (list first spc fat data (if fat32 (%le b 44 4) (+ fat (* nfats fat-size)))
                           fat32 (+ first total) root-secs)))))

(defun %sd-next (cluster)
  "The cluster after CLUSTER in the FAT, or NIL at the chain's end."
  (destructuring-bind (first spc fat data root fat32 &rest r) *sd-vol*
    (declare (ignore first spc data root r))
    (let* ((off (* cluster (if fat32 4 2))) (b (sd-read (+ fat (floor off 512)))))
      (when b
        (let ((v (if fat32 (logand (%le b (mod off 512) 4) #x0FFFFFFF) (%le b (mod off 512) 2))))
          (if (>= v (if fat32 #x0FFFFFF8 #xFFF8)) nil v))))))

(defun %sd-cluster-sectors (cluster)
  (destructuring-bind (first spc fat data &rest r) *sd-vol*
    (declare (ignore first fat r))
    (let ((s (+ data (* (- cluster 2) spc))) (l '()))
      (dotimes (i spc (nreverse l)) (push (+ s i) l)))))

(defun %sd-root-sectors ()
  (destructuring-bind (first spc fat data root fat32 total root-secs) *sd-vol*
    (declare (ignore first spc fat data total))
    (if fat32
        (let ((l '()) (c root))
          (loop while (and c (< (length l) 4096))
                do (setq l (append l (%sd-cluster-sectors c)) c (%sd-next c)))
          l)
        (let ((l '())) (dotimes (i root-secs (nreverse l)) (push (+ root i) l))))))

(defun sd-find (name11)
  "The root's entry NAME11 (\"MODUS   DAT\"): its first cluster and size (two values), or NIL."
  (dolist (s (%sd-root-sectors) nil)
    (let ((b (sd-read s)))
      (unless b (return nil))
      (dotimes (e 16)
        (let ((at (* 32 e)))
          (when (zerop (aref b at)) (return-from sd-find nil))
          (when (and (/= (aref b at) #xE5) (/= (aref b (+ at 11)) #x0F)
                     (dotimes (i 11 t) (unless (= (aref b (+ at i)) (char-code (char name11 i))) (return nil))))
            (return-from sd-find
              (values (logior (%le b (+ at 26) 2) (ash (%le b (+ at 20) 2) 16)) (%le b (+ at 28) 4)))))))))

(defun sd-open-file (&optional (name11 "MODUS   DAT"))
  "The card, its volume and NAME11's sectors (*SD-FILE*), each inside the data area; true if all is there."
  (setq *sd-file* nil)
  (unless (and (or *sd-ok* (sd-init)) (sd-volume)) (return-from sd-open-file nil))
  (multiple-value-bind (cluster size) (sd-find name11)
    (unless cluster (setq *sd-why* "no MODUS.DAT on the card") (return-from sd-open-file nil))
    (let ((want (floor size 512)) (l '()) (c cluster) (data (nth 3 *sd-vol*)) (end (nth 6 *sd-vol*)))
      (loop while (and c (>= c 2) (< (length l) want))
            do (setq l (append l (%sd-cluster-sectors c)) c (%sd-next c)))
      (setq l (subseq l 0 (min want (length l))))
      (unless (and (plusp (length l)) (every (lambda (s) (and (>= s data) (< s end))) l))
        (setq *sd-why* "MODUS.DAT's clusters do not add up") (return-from sd-open-file nil))
      (setq *sd-file* l *sd-why* "ready"))))

;;; An empty file has no clusters, so making one is one directory sector's write, the FAT untouched.
(defun sd-make-empty (name11)
  "An empty file NAME11 in the root, unless there is one; true if it is there after."
  (unless (and (or *sd-ok* (sd-init)) (sd-volume)) (return-from sd-make-empty nil))
  (when (sd-find name11) (return-from sd-make-empty t))
  (dolist (s (%sd-root-sectors) nil)
    (let ((b (sd-read s)))
      (unless b (return nil))
      (dotimes (e 16)
        (let* ((at (* 32 e)) (free (aref b at)))
          ;; a deleted file's entry, or the first never used, if the one after it ends the
          ;; directory still (in another sector: not looked at, so not used)
          (when (or (= free #xE5)
                    (and (zerop free) (< e 15) (zerop (aref b (+ at 32)))))
            (dotimes (i 32) (setf (aref b (+ at i)) 0))
            (dotimes (i 11) (setf (aref b (+ at i)) (char-code (char name11 i))))
            (setf (aref b (+ at 11)) #x20                                    ; archive
                  (aref b (+ at 16)) #x21 (aref b (+ at 18)) #x21 (aref b (+ at 24)) #x21)   ; 1980-01-01
            (sd-write s b)
            (return-from sd-make-empty (and (sd-find name11) t)))
          (when (zerop free) (return-from sd-make-empty nil)))))))

;;; ---- timing ---------------------------------------------------------------------------------

(defun sd-bench (&optional (n 64))
  "Microseconds each (a plist, N of each, compiled -- the REPL's own loops are too slow to time
   these): 100 register reads, a stop of the clock, a command with no data (CMD13, the card's
   status), a sector read (CMD17 and 512 bytes).  The card must be selected (SD-INIT)."
  (macrolet ((each (k form)
               `(let ((t0 (get-internal-real-time)))
                  (dotimes (i ,k) ,form)
                  (floor (* (- (get-internal-real-time) t0) 1000000)
                         (* ,k internal-time-units-per-second)))))
    (list :reg100 (each n (dotimes (j 100) (%sd-r 4)))
          :clock-off (each n (%sd-clock-off))
          :cmd (each n (sd-cmd 13 *sd-rca* 1))
          :read (each n (sd-read i)))))
(defvar *sd-bench* 'sd-bench "Named at top level: kept through MODUS_SHAKE for the REPL.")
