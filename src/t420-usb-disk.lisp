;;;; t420-usb-disk.lisp -- the boot disk, read and written by the desk itself, not by the BIOS.
;;;;
;;;; The desk booted from a USB disk the BIOS drives (the T420's 00:1a.0 EHCI, Intel's rate-matching
;;;; hub on root port 1, the disk on its port 1), and went on reading and writing it through INT 13h:
;;;; the command channel, the log, test data.  That kept the BIOS's USB code alive in SMM, and it
;;;; keeps turning on the SMIs of the OTHER controller too (00:1d.0, USBLEGCTLSTS read #x1C, then
;;;; #xE03C straight after being cleared): with them on, a few hundred milliseconds of isochronous
;;;; OUT froze the machine.  Linux on the same machine owns both controllers, the BIOS's USB code
;;;; goes quiet, and USBLEGCTLSTS stays #xC0000000 through two seconds of playback.
;;;;
;;;; So the desk takes the boot disk's controller too: the same EHCI code as t420-usb.lisp (bound
;;;; to this controller's own schedules), the bus walked the same way, the first USB mass storage
;;;; device (class 8, SCSI, Bulk-Only) on it opened, and %T4-DISK-READ / %T4-DISK-WRITE
;;;; (t420.lisp) answered here: a CBW, the data straight to or from #x30000 (low memory, physical =
;;;; virtual, where the INT 13h path put it), a CSW.
;;;;
;;;; MEMORY: the net block's #x0F380000 .. #x0F38FFFF: the schedules as t420-usb.lisp lays them
;;;; out (frame list, async head, control QH and qTDs, the control data page), then from +#x4000
;;;; the two bulk QHs, their qTDs, the CBW and the CSW.

(defparameter *t4d-controller* '(0 #x1A 0) "PCI (bus dev fn) of the boot disk's EHCI.")
(defconstant +t4d-area+ #x0F380000)
(defvar *t4d-area* +t4d-area+
  "Where the boot disk's controller has its schedules: another when it is not *T4D-CONTROLLER* as set here
   (T4D-TAKE).")
(defvar *t4d-walk* nil "The last walk of the boot disk's bus: (controller devices).")
(defvar *t4d* nil
  "The disk once taken: a plist (:ctl :devices :dev :in :out :mps :tag :blocks :ok :errors).")

(defun %t4d-main-only ()
  "Signal when a thread (not the main one) reaches the boot disk's controller.  Every transfer
   goes through ONE schedule and the one buffer at #x30000, and core-0 threads switch at
   safepoints, so a thread's transfer can interleave with main's and leave the schedule or the
   buffer half-written.  Seen with the gateway: relay threads' TLS handshakes stat'ed the CA
   bundle on the data volume (LUN 1) on every connect, and the log and command channel died
   after the relays came up (no longer seen once seal's trust store was pinned and this guard
   added; the interleaving itself was not caught in the act).  Loud is better: the thread's
   caller sees an error, the disk stays the main thread's."
  (when (and (fboundp 'modus-int::%bt-slot-p) (funcall 'modus-int::%bt-slot-p))
    (error "the USB disk is the main thread's: a thread may not read or write it")))

(defmacro with-t4d-bus (&body body)
  `(progn
     (%t4d-main-only)
     (let ((*t4-usb* (getf *t4d* :ctl)) (*t4u-area* *t4d-area*) (*t4-usb-devices* (getf *t4d* :devices)))
       ,@body)))

(defun %t4d-mark (k)
  "Startup progress, for a camera: band K (8 pixels) across the top of the screen, green.
   (i386's framebuffer address: nothing on a 64-bit image, whose screen is elsewhere.)"
  (unless (%t4-64-p) (ignore-errors
    (loop for i from (* k 8 1366) below (* (+ k 1) 8 1366)
          do (modus-int::%mmio-write32 (+ #x0E000000 (* 4 i)) #x00C000)))))

(defun %t4d-qh (dir) (%t4u-va (if (eq dir :in) #x4000 #x4080)))
(defun %t4d-td (k) (%t4u-va (+ #x4100 (* k 64))))
(defun %t4d-cbw () (%t4u-va #x4300))
(defun %t4d-csw () (%t4u-va #x4340))

;;; ---- the device ----------------------------------------------------------------------------------

(defun %t4d-msc-scan (dev)
  "DEV's Bulk-Only SCSI interface: (iface in-ep out-ep mps config), or NIL."
  (let ((n (%t4u-ctl dev #x80 6 #x200 0 255)) (b (%t4u-data-buf)) (i 0) (cfg 1) (iface nil) (in nil) (out nil) (mps 512))
    (when (plusp n)
      (setq cfg (%t4u-byte b 5))
      (loop while (< (+ i 1) n)
            do (let ((len (%t4u-byte b i)) (type (%t4u-byte b (+ i 1))))
                 (when (zerop len) (return))
                 (case type
                   (4 (if (and (null in) (= (%t4u-byte b (+ i 5)) 8) (= (%t4u-byte b (+ i 6)) 6)
                               (= (%t4u-byte b (+ i 7)) #x50))
                          (setq iface (%t4u-byte b (+ i 2)))
                          (when (and iface in out) (return))))
                   (5 (when (and iface (= 2 (logand (%t4u-byte b (+ i 3)) 3)))      ; bulk
                        (let ((a (%t4u-byte b (+ i 2))))
                          (setq mps (logand (%t4u-u16 b (+ i 4)) #x7FF))
                          (if (logbitp 7 a) (unless in (setq in (logand a 15))) (unless out (setq out (logand a 15))))))))
                 (incf i len))))
    (and iface in out (list iface in out mps cfg))))

(defun %t4d-qh-init (dir dev ep mps)
  (let ((qh (%t4d-qh dir)))
    (%t4u-clear (+ qh 4) 124)                    ; not the link: a second disk's turn, and the QH is in the ring
    (%t4u-w (+ qh 4) (%t4u-qh-chars (getf dev :addr) ep mps (getf dev :speed) :rl 4))
    (%t4u-w (+ qh 8) (%t4u-qh-caps (getf dev :tthub) (getf dev :ttport) 0 0))
    (%t4u-w (+ qh 16) 1) (%t4u-w (+ qh 20) 1)))

(defun %t4d-ring ()
  "The async ring: head -> bulk IN -> bulk OUT -> (other resident QHs, a USB NIC's) -> head.  The
   pipes stay resident (t420-usb.lisp *T4U-RING*): a control transfer passes in front of them."
  (%t4u-ring-add (list (%t4d-qh :in) (%t4d-qh :out)) :front t))

;;; ---- bulk transfers ------------------------------------------------------------------------------

(defun %t4d-fill-td (td next bytes pid pa)
  (%t4u-w td (if next (%t4u-pa next) 1))
  (%t4u-w (+ td 4) 1)
  (%t4u-w (+ td 12) pa)
  (loop for k from 1 to 4 do (%t4u-w (+ td 12 (* 4 k)) (+ (logand pa #xFFFFF000) (* 4096 k))))
  (loop for o from 32 below 52 by 4 do (%t4u-w (+ td o) 0))
  (%t4u-w (+ td 8) (logior (ash bytes 16) (ash 3 10) (ash pid 8) #x80)))

;;; A DISK THAT WAS PULLED OUT.  Each transfer then waits its whole time, several to a command, and the desk
;;; asks for a command a second: it stood still (the rig's PC with its Zero moved away, 2026-12-27).  So a
;;; transfer that failed, or is slow, asks the port, and with nothing there the disk is gone: said once, every
;;; later read and write answers NIL at once, and its port is the hot-plug code's again (%T4U-OWNED-P).
(defun %t4d-there-p (&optional (dev (getf *t4d* :dev)))
  "Whether DEV is still plugged in, by its port; when its hub does not say, by the hub's own port, and so on."
  (multiple-value-bind (on changed said) (%t4u-port-state (getf dev :parent) (getf dev :port))
    (declare (ignore changed))
    (if said
        on
        (let ((hub (%t4u-dev (getf dev :parent)))) (or (null hub) (%t4d-there-p hub))))))
(defun %t4d-look ()
  "Whether the disk is there; when it is not, it is given up."
  (or (and (not (getf *t4d* :gone)) (%t4d-there-p))
      (progn (unless (getf *t4d* :gone)
               (setf (getf *t4d* :gone) t)
               (t4-log "disk: ~A was unplugged: nothing more is read or written until a restart" (getf (getf *t4d* :dev) :name)))
             nil)))

(defun %t4d-bulk (dir pa bytes)
  "Move BYTES (<= 32 KB, PA page-aligned past the first 16 KB) on the bulk pipe DIR.  The bytes
   moved, or NIL (halted or timed out)."
  (when (getf *t4d* :gone) (return-from %t4d-bulk nil))
  (let* ((qh (%t4d-qh dir)) (pid (if (eq dir :in) 1 0))
         (two (> bytes 16384))
         (t0 (%t4d-td (if (eq dir :in) 0 2))) (t1 (%t4d-td (if (eq dir :in) 1 3))))
    (if two
        (progn (%t4d-fill-td t1 nil (- bytes 16384) pid (+ pa 16384))
               (%t4d-fill-td t0 t1 16384 pid pa))
        (%t4d-fill-td t0 nil bytes pid pa))
    (when (logbitp 6 (%t4u-r (+ qh 24))) (%t4u-w (+ qh 24) 0))         ; a halted overlay: clear
    (%t4u-w (+ qh 16) (%t4u-pa t0))
    (let* ((last (if two t1 t0))
           (done (loop repeat 8                               ; 2 s, the port asked each quarter
                       thereis (%t4u-wait (lambda () (let ((a (%t4u-r (+ t0 8))) (b (%t4u-r (+ last 8))))
                                                       (or (not (logbitp 7 b)) (logbitp 6 a) (logbitp 6 b))))
                                          250)
                       while (%t4d-look)))
           (tds (if two (list t0 t1) (list t0))))
      (unless (and done (notany (lambda (td) (logbitp 6 (%t4u-r (+ td 8)))) tds))
        (setf (getf *t4d* :why) (list dir bytes (if done :halted :no-answer)          ; for %T4D-MOVE's line
                                      (%t4u-r (+ t0 8)) (%t4u-r (+ qh 24)) (%t4u-opr 4))))
      (cond ((not done) (%t4u-w (+ qh 16) 1) nil)
            ((some (lambda (td) (logbitp 6 (%t4u-r (+ td 8)))) tds) (%t4d-look) nil)
            (t (- bytes (reduce #'+ (mapcar (lambda (td) (logand (ash (%t4u-r (+ td 8)) -16) #x7FFF)) tds))))))))

(defun %t4d-clear-halt (dir)
  (let ((d *t4d*))
    (when (getf d :gone) (return-from %t4d-clear-halt nil))
    (%t4u-ctl (getf d :dev) #x02 1 0 (if (eq dir :in) (logior #x80 (getf d :in)) (getf d :out)) 0)
    (%t4u-w (+ (%t4d-qh dir) 24) 0)                                      ; toggle back to 0
    (%t4d-ring)))

(defun %t4d-scsi (cdb dir len &optional (lun 0))
  "One Bulk-Only command to logical unit LUN: CDB (a list of bytes), then LEN bytes of data at
   #x30000 in direction DIR (:in or :out), then the status.  T when the device says it went well."
  (let ((c (%t4d-cbw)) (tag (setf (getf *t4d* :tag) (logand (1+ (getf *t4d* :tag)) #xFFFFFFF))))
    (%t4u-w c #x43425355) (%t4u-w (+ c 4) tag) (%t4u-w (+ c 8) len)
    (%t4u-w (+ c 12) (logior (if (eq dir :in) #x80 0) (ash lun 8) (ash (length cdb) 16)))   ; flags, LUN, CB length
    (loop for o from 16 below 32 by 4 do (%t4u-w (+ c o) 0))
    (loop for b in cdb for i from 15 do (setf (mem-ref (+ c i) :u8) b))
    (and (eql (%t4d-bulk :out (%t4u-pa c) 31) 31)
         (or (zerop len)
             (%t4d-bulk dir #x30000 len)
             (progn (%t4d-clear-halt dir) t))                            ; a stalled data phase: the CSW says why
         (let ((s (%t4d-csw)))
           (%t4u-w s 0)
           (and (or (eql (%t4d-bulk :in (%t4u-pa s) 13) 13)
                    (progn (%t4d-clear-halt :in) (eql (%t4d-bulk :in (%t4u-pa s) 13) 13)))
                (= (%t4u-r s) #x53425355) (= (%t4u-r (+ s 4)) tag)
                (zerop (mem-ref (+ s 12) :u8)))))))

(defun %t4d-rw10 (op lba n)
  (list op 0 (ldb (byte 8 24) lba) (ldb (byte 8 16) lba) (ldb (byte 8 8) lba) (ldb (byte 8 0) lba)
        0 (ash n -8) (logand n #xFF) 0))

(defun %t4d-own-p ()
  "Whether pc-disk.lisp has the disk (a stick on xHCI, or one of the machine's own), the main thread's too."
  (and *t4d* (getf *t4d* :own) (progn (%t4d-main-only) t)))
(defun %t4d-count (ok) (if ok (incf (getf *t4d* :ok)) (incf (getf *t4d* :errors))) ok)

;;; A stick has one unit and its data volume is DATA.IMG on its partition (pc-files.lisp): unit 1 is then
;;; those sectors of unit 0.  :DATA in *T4D* says so (T4D-TAKE), the file's (LBA SECTORS BYTES).
(defun %t4d-place (lun lba nsec)
  "(values UNIT LBA) on the disk for LBA of LUN, or NIL: past the end of the file that LUN is."
  (let ((x (and (= lun 1) (getf *t4d* :data))))
    (cond ((null x) (values lun lba))
          ((and (<= 0 lba) (<= (+ lba nsec) (second x))) (values 0 (+ (first x) lba))))))

;;; One transfer in thousands fails on a sound stick, and a desk that then takes the stick for a
;;; stranger's keeps nothing until the next start (the matrix's stick-ehci, 1 start in 40, 2026-12-26).
;;; So: the Bulk-Only reset recovery, and the command again.  Reads and writes are both safe to repeat.
(defun %t4d-recover ()
  "Bulk-Only Mass Storage Reset, then both pipes cleared: the device waits for a new command."
  (when (getf *t4d* :gone) (return-from %t4d-recover nil))
  (dolist (dir '(:in :out))                       ; nothing left for the controller on either pipe
    (%t4u-w (+ (%t4d-qh dir) 16) 1) (%t4u-w (+ (%t4d-qh dir) 24) 0))
  (%t4u-ctl (getf *t4d* :dev) #x21 #xFF 0 (getf *t4d* :iface) 0)
  (%t4d-clear-halt :in) (%t4d-clear-halt :out))

(defun %t4d-move (op dir lun lba nsec)
  (multiple-value-bind (unit at) (%t4d-place lun lba nsec)
    (%t4d-count
     (and unit (not (getf *t4d* :gone))
          (with-t4d-bus
            ;; a disk that is gone costs its timeouts once, not three times, for each later call
            (dotimes (k (if (getf *t4d* :lost) 1 3) (progn (setf (getf *t4d* :lost) t) nil))
              (setf (getf *t4d* :why) nil)
              (when (%t4d-scsi (%t4d-rw10 op at nsec) dir (* 512 nsec) unit)
                (setf (getf *t4d* :lost) nil)
                (return t))
              (when (getf *t4d* :gone) (return nil))
              (when (<= (incf (getf *t4d* :retries 0)) 10)
                (t4-log "disk: ~:[write~;read~] of ~D at ~D failed, try ~D: ~{~A ~D ~A, TD ~8,'0X QH ~8,'0X STS ~8,'0X~}~:[ status ~{~8,'0X~^ ~}~;~]"
                        (eq dir :in) nsec at (1+ k) (getf *t4d* :why) (getf *t4d* :why)
                        (loop for o from 0 below 16 by 4 collect (%t4u-r (+ (%t4d-csw) o)))))
              (%t4d-recover)))))))

(defun t4d-lun-read (lun lba nsec)
  "Read NSEC (<= 64) sectors at LBA of logical unit LUN to #x30000.  T when it worked."
  (if (%t4d-own-p)
      (%t4d-count (funcall 'pc-disk-lun-read lun lba nsec))
      (%t4d-move #x28 :in lun lba nsec)))

(defun t4d-lun-write (lun lba nsec)
  "Write NSEC (<= 64) sectors from #x30000 to LBA of logical unit LUN.  T when it worked."
  (if (%t4d-own-p)
      (%t4d-count (funcall 'pc-disk-lun-write lun lba nsec))
      (%t4d-move #x2A :out lun lba nsec)))

(defun t4d-read (lba nsec)
  "Read NSEC (<= 64) sectors at LBA of the boot disk (logical unit 0) to #x30000."
  (t4d-lun-read 0 lba nsec))

(defun t4d-write (lba nsec)
  "Write NSEC (<= 64) sectors from #x30000 to LBA of the boot disk (logical unit 0)."
  (t4d-lun-write 0 lba nsec))

(defun t4d-sync ()
  "Everything written is on the disk.  (The rig's Zero writes through; the machine's own disk has a cache.)"
  (if (%t4d-own-p) (funcall 'pc-disk-sync) t))

(defun t4d-lun-ready (lun &key (tries 20))
  "TEST UNIT READY on LUN until it answers (a freshly attached unit reports a unit attention
   first).  T, or NIL: no such unit, or no medium."
  (when (%t4d-own-p) (return-from t4d-lun-ready (and (funcall 'pc-disk-lun-sectors lun) t)))
  (when (and (= lun 1) *t4d* (getf *t4d* :data)) (return-from t4d-lun-ready t))
  (and *t4d*
       (dotimes (k tries nil)
         (when (with-t4d-bus (%t4d-scsi '(0 0 0 0 0 0) :in 0 lun)) (return t))
         (%t4u-sleep 50))))

(defun t4d-lun-capacity (lun)
  "READ CAPACITY (10) of LUN: its sector count and sector size (two values), or NIL."
  (when (and (= lun 1) *t4d* (getf *t4d* :data)) (return-from t4d-lun-capacity (values (second (getf *t4d* :data)) 512)))
  (when (%t4d-own-p)
    (let ((n (funcall 'pc-disk-lun-sectors lun))) (return-from t4d-lun-capacity (and n (values n 512)))))
  (when (and *t4d* (with-t4d-bus (%t4d-scsi '(#x25 0 0 0 0 0 0 0 0 0) :in 8 lun)))
    (flet ((be32 (o) (logior (ash (mem-ref (+ #x30000 o) :u8) 24) (ash (mem-ref (+ #x30001 o) :u8) 16)
                             (ash (mem-ref (+ #x30002 o) :u8) 8) (mem-ref (+ #x30003 o) :u8))))
      (values (1+ (be32 0)) (be32 4)))))

;;; ---- the keyboard and mouse beside the disk ----------------------------------------------------

(defun t4d-hid-poll ()
  "What the keyboards and mice on the boot disk's bus reported (T4D-TAKE bound them: the rig's
   Zero is a disk, a keyboard and a mouse), as desk events -- the same path as t420-usb.lisp's
   own controllers, with this bus's schedules and counters.  Its other ports are looked at too; the
   disk's own device is left alone (%T4U-OWNED-P)."
  (when (getf *t4d* :hid)                                       ; a disk that is not on EHCI has none
    (with-t4d-bus
      (let ((*t4u-hid* (getf *t4d* :hid)) (*t4u-reports* (getf *t4d* :hid-reports))
            (*t4u-errors* (getf *t4d* :hid-errors)) (*t4u-halt-runs* (getf *t4d* :hid-halts))
            (*t4u-lost* (getf *t4d* :hid-lost)))
        (%t4u-poll-hid)
        (when *t4u-watch-due*
          (setf (getf *t4d* :devices) *t4-usb-devices* (getf *t4d* :hid-lost) *t4u-lost*))))))

;;; ---- taking it ---------------------------------------------------------------------------------

(defun %t4d-boot-partition ()
  "What the desk was booted from (pc-disk.lisp PC-BOOT-PARTITION), or NIL: not known, or not that image."
  (and (fboundp 'pc-boot-partition) (funcall 'pc-boot-partition)))

(defun %t4d-one-unit-p ()
  "Whether the disk is one unit, a stick, and not the rig's Zero, whose data volume is its second."
  (not (with-t4d-bus
         (and (= (%t4u-ctl (getf *t4d* :dev) #xA1 #xFE 0 (getf *t4d* :iface) 1) 1)          ; Get Max LUN
              (plusp (%t4u-byte (%t4u-data-buf) 0))))))

(defun %t4d-flush ()
  "SYNCHRONIZE CACHE.  A stick without one refuses the command, and says so when it is asked why."
  (with-t4d-bus (or (%t4d-scsi '(#x35 0 0 0 0 0 0 0 0 0) :in 0)
                    (%t4d-scsi '(3 0 0 0 18 0) :in 18)
                    (progn (%t4d-recover) nil))))

(defun %t4d-hand-over ()
  "The disk just opened as pc-disk.lisp's: what grows the partition and writes an update knows only that
   file's.  Before it is known to have the desk's files (PC-CARD-FIND)."
  (let ((sectors (t4d-lun-capacity 0)))
    (when sectors
      (setf (symbol-value '*pcd*)
            (list :model (or (getf (getf *t4d* :dev) :name) "USB disk") :where (format nil "~{~X:~X.~X~} USB 2" *t4d-controller*)
                  :sectors sectors
                  :read (lambda (lba n) (%t4d-move #x28 :in 0 lba n)) :write (lambda (lba n) (%t4d-move #x2A :out 0 lba n))
                  :flush '%t4d-flush)
            (getf *t4d* :own) t))))

(defun %t4d-ours-p ()
  "Whether the disk T4D-READ reads is the desk's own: the one it was booted from, where that is known, and
   its partition has the files a desk writes (pc-files.lisp PC-CARD-FIND, which also says where they are)."
  (let ((part (%t4d-boot-partition)))
    (and (or (null part) (funcall 'pc-boot-disk-p part (lambda (lba n) (t4d-lun-read 0 lba n))))
         (fboundp 'pc-card-find)
         (let ((handed (and part (boundp '*pcd*) (%t4d-one-unit-p) (%t4d-hand-over))))
           (or (funcall 'pc-card-find)
               (progn (when handed (setf (symbol-value '*pcd*) nil (getf *t4d* :own) nil)) nil))))))

(defun %t4d-open (dev msc)
  "*T4D*: the mass storage device DEV, MSC its interface (%T4D-MSC-SCAN's)."
  (destructuring-bind (iface in out mps cfg) msc
    (%t4u-ctl dev #x00 9 cfg 0 0)                            ; SET_CONFIGURATION
    ;; a keyboard and a mouse on this bus too -- the rig's Zero has both beside the
    ;; disk, in the same configuration.  Before the bulk QHs: binding makes control
    ;; transfers, and each one leaves the async ring with only its head
    (let ((hid (let ((*t4u-hid* nil)) (ignore-errors (%t4u-hid-bind)) *t4u-hid*)))
      (%t4d-qh-init :in dev in mps)
      (%t4d-qh-init :out dev out mps)
      (%t4d-ring)
      (setq *t4d* (list :ctl *t4-usb* :devices *t4-usb-devices* :dev dev :iface iface
                        :in in :out out :mps mps :tag 0 :ok 0 :errors 0
                        :hid (or hid (%t4u-no-hid)) :hid-reports (%t4u-counts) :hid-errors (%t4u-counts)
                        :hid-halts (%t4u-counts) :hid-lost nil))
      (%t4u-say "disk: ~A (address ~D, bulk ~D/~D, ~D bytes); on its bus a keyboard ~:[no~;yes~], a mouse ~:[no~;yes~]"
                (or (getf dev :name) "?") (getf dev :addr) in out mps
                (%t4u-hid-any hid 0) (%t4u-hid-any hid 1)))))

(defun %t4d-check (mbr)
  "Whether the disk just opened is the desk's; if so its reads and writes go there from now on."
  (%t4d-mark 3)
  ;; TEST UNIT READY until the device has settled (a reset gadget can report a unit attention)
  (t4-log "disk: ready after ~A tries"
          (dotimes (k 50 :never)
            (when (with-t4d-bus (%t4d-scsi '(0 0 0 0 0 0) :in 0)) (return k))
            (%t4u-sleep 100)))
  ;; the desk's disk is this from here, if its first sector is the BIOS's
  (%t4d-mark 4)
  (if (and (dotimes (k 10 nil) (when (t4d-read 0 1) (return t)) (%t4u-sleep 100))
           (if (eq mbr :no-bios)
               (%t4d-ours-p)
               (dotimes (i 512 t) (unless (= (mem-ref (+ #x30000 i) :u8) (aref mbr i)) (return nil)))))
      (progn (setq *t4-disk-own* (cons #'t4d-read
                                       ;; no BIOS: only into the desk's own files
                                       (if (eq mbr :no-bios) (symbol-function 'pc-card-write) #'t4d-write)))
             ;; one unit only (a stick, not the rig's Zero): its data volume is a file on the partition
             (when (and (eq mbr :no-bios) (boundp '*pcf-extents*))
               (let ((data (cdr (assoc :data (symbol-value '*pcf-extents*)))))
                 (when (and data (%t4d-one-unit-p))
                   (setf (getf *t4d* :data) data))))
             (%t4d-mark 5)
             t)
      (progn (%t4u-say "disk: ~A is not the boot disk, or unreadable (~D ok, ~D failed)"
                       (getf (getf *t4d* :dev) :name) (getf *t4d* :ok) (getf *t4d* :errors))
             nil)))

(defun %t4d-take-on (mbr tries)
  "Take *T4D-CONTROLLER* from the BIOS, walk its bus (up to TRIES times, for a disk) and open its mass
   storage devices until one is the desk's.  With *T4D* already pc-disk.lisp's, only a keyboard and a mouse
   are looked for."
  (let ((*t4u-area* *t4d-area*) (*t4-usb-devices* nil) (*t4u-next-addr* 1) (*t4-usb* nil))
    (setq *t4-usb* (apply #'%t4u-take *t4d-controller*))
    (when *t4-usb*
      (%t4d-mark 1)
      (%t4d-mark 2)
      (dotimes (try tries)
        (setq *t4-usb-devices* nil *t4u-next-addr* 1)
        ;; a retry starts the controller over: at the desk's start the BIOS's handler runs AFTER
        ;; the handoff (the SMI on OS-ownership change) and undoes the setup -- measured, walk 0:
        ;; USBCMD 10030 (stopped), CONFIGFLAG 0, every PORTSC with bit 13 (handed to companion
        ;; controllers the T420 has none of); the reset that follows it sticks (walk 1: 4 devices)
        (when (plusp try)
          (let ((again (apply #'%t4u-take *t4d-controller*))) (when again (setq *t4-usb* again)))
          (%t4u-sleep 200))
        (dotimes (p (getf *t4-usb* :ports)) (ignore-errors (%t4u-root-port (+ p 1))))
        (setq *t4d-walk* (list *t4-usb* *t4-usb-devices*))
        (t4-log "disk: walk ~D found ~D device~:P; PORTSC ~{~8,'0X~^ ~}; USBCMD ~8,'0X USBSTS ~8,'0X CONFIGFLAG ~X"
                try (length *t4-usb-devices*)
                (loop for p from 1 to (getf *t4-usb* :ports) collect (%t4u-r (%t4u-portsc p)))
                (%t4u-opr 0) (%t4u-opr 4) (%t4u-opr #x40))
        (when *t4d* (ignore-errors (%t4d-adopt-hid)) (return-from %t4d-take-on nil))
        (when (some (lambda (d) (and (/= (getf d :class) 9) (ignore-errors (%t4d-msc-scan d)))) *t4-usb-devices*)
          (return))
        (%t4u-sleep 500))
      (dolist (dev *t4-usb-devices*)
        (unless (= (getf dev :class) 9)
          (let ((m (ignore-errors (%t4d-msc-scan dev))))
            (when m
              (%t4d-open dev m)
              (when (%t4d-check mbr) (return t)))))))))

(defun %t4d-take-other (mbr)
  "The desk was booted from a USB disk that is not on *T4D-CONTROLLER*: look on the PC's other EHCI
   controllers, with other schedules.  Found, that controller is the boot disk's; else all is as it was."
  (let ((d *t4d*) (walk *t4d-walk*) (ctl *t4d-controller*) (area *t4d-area*))
    (setq *t4d-area* (first (last *t4u-areas*)))
    (dolist (bdf (remove ctl (%t4u-find-ehci) :test #'equal))
      (setq *t4d* nil *t4d-controller* bdf)
      (when (%t4d-take-on mbr 2)
        (setq *t4u-areas* (remove *t4d-area* *t4u-areas*))
        (return-from %t4d-take-other t)))
    (setq *t4d* d *t4d-walk* walk *t4d-controller* ctl *t4d-area* area)
    nil))

(defun t4d-take ()
  "Take the boot disk's controller from the BIOS, walk its bus, open the mass storage device that is the
   boot disk.  From here INT 13h on that disk is gone: the desk's disk is this.  The plist, or NIL."
  ;; the boot disk's first sector, as the BIOS reads it: the disk found below must be the same
  ;; one (on another PC the boot disk can be elsewhere, and this one somebody's stick).  With no
  ;; BIOS (the x64 image boots through UEFI and exits its boot services) there is nobody to ask:
  ;; :NO-BIOS, and a disk is taken if it is the one the loader said (%T4D-OURS-P).  The log is
  ;; written to raw sectors: a partition table alone, which any stick has, let a desk write its log
  ;; into whatever disk was plugged in there.
  (let ((mbr (if (%t4-bios-p)
                 (and (%t4-disk-read 0 1)
                      (let ((v (make-array 512 :element-type '(unsigned-byte 8))))
                        (dotimes (i 512 v) (setf (aref v i) (mem-ref (+ #x30000 i) :u8)))))
                 :no-bios))
        (usb t))                                   ; whether the boot disk can be on USB at all
    (unless mbr (return-from t4d-take nil))
    ;; a stick on xHCI, or one of the machine's own disks (pc-disk.lisp): that is the desk's, and this
    ;; controller is asked only for a keyboard and a mouse
    (when (and (eq mbr :no-bios) (fboundp 'pc-disk-take))
      (setq usb (member (or (sixth (%t4d-boot-partition)) 0) '(0 5)))
      (setq *t4d* (list :own t :dev '(:name "pc-disk.lisp's") :ok 0 :errors 0))
      (if (handler-case (funcall 'pc-disk-take) (error (e) (t4-log "disk: ~A" e) nil))
          (setq *t4-disk-own* (cons #'t4d-read (symbol-function 'pc-card-write)))
          (setq *t4d* nil)))
    (%t4d-mark 0)
    (%t4d-take-on mbr (if (and usb (null *t4d*)) 4 1))
    (when (and (eq mbr :no-bios) usb (not *t4-disk-own*) (%t4d-boot-partition))
      (%t4d-take-other mbr))
    ;; no disk here: a keyboard and mouse on this bus are still the desk's (a PC that booted from
    ;; elsewhere -- a Mac's internal keyboard can be on this controller)
    (unless *t4d* (ignore-errors (%t4d-adopt-hid)))
    ;; the controller is ours either way now: if the BIOS can still reach its disk it is elsewhere,
    ;; but if nothing was found here the BIOS's own path may be gone too -- say so loudly
    (and *t4-disk-own* *t4d*)))

(defun %t4d-adopt-hid ()
  "The boot disk's controller with no disk on it (*T4D-WALK*, its last walk): bind its
   keyboards and mice and poll them with the other controllers' (t420-usb.lisp *T4U-MORE*)."
  (destructuring-bind (&optional ctl devices) *t4d-walk*
    (when ctl
      (let ((*t4-usb* ctl) (*t4u-area* *t4d-area*) (*t4-usb-devices* devices) (*t4u-hid* (%t4u-no-hid)))
        (%t4u-hid-bind)
        (when (%t4u-hid-any *t4u-hid*)
          (setq *t4u-more* (append *t4u-more* (list (%t4u-ctx-now))))
          (%t4u-say "~X:~X.~X has no disk: its keyboard and mouse are the desk's"
                    (first (getf ctl :bdf)) (second (getf ctl :bdf)) (third (getf ctl :bdf))))))))
