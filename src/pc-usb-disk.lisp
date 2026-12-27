;;;; pc-usb-disk.lisp -- the USB stick the desk was booted from, on an xHCI controller, for pc-disk.lisp.
;;;;
;;;; Any stick, card reader or USB disk that speaks Bulk-Only transport (class 8, SCSI, protocol 50h;
;;;; a UASP disk's first setting is that too), at any USB speed, behind any hub, on any of the PC's xHCI
;;;; controllers (pc-xhci.lisp enumerates them).  A command is three transfers: 31 bytes out saying what
;;;; is wanted, the data straight to or from #x30000, 13 bytes in saying how it went.  On EHCI the same
;;;; is t420-usb-disk.lisp's.
;;;;
;;;; A reader with several slots is a disk each (logical units), so each is opened by itself.
;;;;
;;;; MEMORY, in the controller's megabyte: the pipes' rings from +#x31000 (#x800 a stick, 16 at most),
;;;; the command and status blocks at +#x41800 (64 bytes a stick each).

(in-package :cl-user)

(defvar *pxd-count* 0 "Sticks given pipes, on all controllers.")

;;; A stick: a vector.  0 its pc-xhci device, 1 interface, 2 and 3 the IN and OUT endpoints' numbers, 4 its
;;; place K among the sticks, 5 the tag of the last command, 6 and 7 the IN and OUT pipes' last transfer: -1
;;; under way, else its event's code * 2^24 + the octets it fell short of; 8 the last failure, 9 highest unit.
(defun %pxd-ring (d in) (%px-va (+ #x31000 (* #x800 (svref d 4)) (if in 0 #x400))))
(defun %pxd-dci (d in) (if in (+ 1 (* 2 (svref d 2))) (* 2 (svref d 3))))
(defun %pxd-block (d k) (%px-va (+ #x41800 (* 128 (svref d 4)) (* 64 k))))

(defun %pxd-find (dev)
  "DEV's Bulk-Only SCSI interface: (iface in-ep out-ep in-mps out-mps config), or NIL."
  (let ((slot (getf dev :slot)))
    (when (>= (%px-get-descriptor slot 2 0 9) 9)
      (let ((total (min 1024 (%px-u16 (%px-data) 2))))
        (when (>= (%px-get-descriptor slot 2 0 total) 9)
          (let ((b (%px-data)) (cfg (%px-byte (%px-data) 5)) (pos 0) (iface nil) (in nil) (out nil))
            (loop while (< (+ pos 1) total)
                  do (let ((len (%px-byte b pos)) (typ (%px-byte b (+ pos 1))))
                       (when (< len 2) (return))
                       (case typ
                         (4 (when (and iface in out) (return))
                            (setq iface (and (zerop (%px-byte b (+ pos 3))) (= (%px-byte b (+ pos 5)) 8)
                                             (= (%px-byte b (+ pos 6)) 6) (= (%px-byte b (+ pos 7)) #x50)
                                             (%px-byte b (+ pos 2))))
                            (setq in nil) (setq out nil))
                         (5 (when (and iface (= 2 (logand (%px-byte b (+ pos 3)) 3)))
                              (let ((a (%px-byte b (+ pos 2))) (mps (logand (%px-u16 b (+ pos 4)) #x7FF)))
                                (if (logbitp 7 a)
                                    (unless in (setq in (cons (logand a 15) mps)))
                                    (unless out (setq out (cons (logand a 15) mps))))))))
                       (incf pos len)))
            (and iface in out (list iface (car in) (car out) (cdr in) (cdr out) cfg))))))))

;;; Pulled out, a stick answers nothing, and each command waited three times five seconds: the desk asks its
;;; port, as t420-usb-disk.lisp's does (%T4D-LOOK), and gives the stick up.
(defun %pxd-there-p (dev)
  "Whether DEV is still plugged in, by its port; when its hub does not say, by the hub's own port, and so on."
  (let ((hub (%px-hub-of dev)))
    (multiple-value-bind (on changed said)
        (%px-port-state hub (if hub (logand (ash (getf dev :route 0) (* -4 (- (getf dev :depth) 1))) 15) (getf dev :root)))
      (declare (ignore changed))
      (if said on (or (null hub) (%pxd-there-p hub))))))
(defun %pxd-look (d)
  "Whether the stick is there; when it is not, it is given up: its port is the hot-plug code's again."
  (cond ((eq (svref d 8) :gone) nil)
        ((%pxd-there-p (svref d 0)) t)
        (t (setf (svref d 8) :gone)
           (setf (%px-ep-handlers) (remove (getf (svref d 0) :slot) (%px-ep-handlers) :key #'caar))
           (%pcd-say "the USB disk was unplugged: nothing more is read or written until a restart")
           nil)))

(defun %pxd-bulk (d in pa bytes ms)
  "Move BYTES (at most 32 KB, not across a 64 KB line) at PA on the stick's IN or OUT pipe.  The octets
   moved, or NIL: the pipe halted, or MS passed."
  (when (eq (svref d 8) :gone) (return-from %pxd-bulk nil))
  (let ((k (if in 6 7)))
    (setf (svref d k) -1)
    (px-transfer (svref d 0) (%pxd-dci d in) (%pxd-ring d in) pa bytes in)
    (loop repeat (ceiling ms 250)                             ; the port asked each quarter of a second
          until (%px-wait (lambda () (%px-events) (>= (svref d k) 0)) 250)
          while (%pxd-look d))
    (let ((s (svref d k)))
      (cond ((eq (svref d 8) :gone) nil)
            ((< s 0) (setf (svref d 8) :timeout) nil)
            ((member (ash s -24) '(1 13)) (- bytes (logand s #xFFFFFF)))
            (t (setf (svref d 8) (ash s -24)) (%pxd-look d) nil)))))

(defun %pxd-unhalt (d in)
  "The pipe going again, at both ends: whatever was on it is given up."
  (let ((dev (svref d 0)))
    (when (= -1 (svref d (if in 6 7)))                               ; under way still: Stop Endpoint
      (%px-command 0 0 0 (logior (ash 15 10) (ash (%pxd-dci d in) 16) (ash (getf dev :slot) 24))))
    (px-endpoint-reset dev (%pxd-dci d in) (%pxd-ring d in))
    (%px-control (getf dev :slot) #x02 1 0 (if in (logior #x80 (svref d 2)) (svref d 3)) 0)))   ; CLEAR_FEATURE: halt

(defun %pxd-recover (d)
  "After a command that went wrong: Bulk-Only Mass Storage Reset, then both pipes."
  (unless (eq (svref d 8) :gone)
    (%px-control (getf (svref d 0) :slot) #x21 #xFF 0 (svref d 1) 0)
    (%pxd-unhalt d t) (%pxd-unhalt d nil)))

(defun %pxd-scsi (d lun cdb in bytes &optional (ms 10000))
  "One command to unit LUN, BYTES of data at #x30000.  T when the stick says it went well; NIL when it says
   not; :BROKEN when it did not say (the pipes need %PXD-RECOVER)."
  (let ((c (%pxd-block d 0)) (s (%pxd-block d 1)) (tag (setf (svref d 5) (logand (+ 1 (svref d 5)) #xFFFFFFF))))
    (%px-w c #x43425355) (%px-w (+ c 4) tag) (%px-w (+ c 8) bytes)
    (loop for o from 12 below 32 by 4 do (%px-w (+ c o) 0))
    (setf (mem-ref (+ c 12) :u8) (if in #x80 0) (mem-ref (+ c 13) :u8) lun (mem-ref (+ c 14) :u8) (length cdb))
    (loop for b in cdb for i from 15 do (setf (mem-ref (+ c i) :u8) b))
    (%px-w s 0)
    (if (not (eql (%pxd-bulk d nil c 31 5000) 31))
        :broken
        (let ((moved 0))
          (when (plusp bytes)                                 ; a halted data phase: the status says why
            (setq moved (%pxd-bulk d in #x30000 bytes ms))
            (unless moved
              (when (member (svref d 8) '(:timeout :gone)) (return-from %pxd-scsi :broken))
              (%pxd-unhalt d in)))
          (if (not (or (eql (%pxd-bulk d t s 13 ms) 13)
                       (and (not (member (svref d 8) '(:timeout :gone))) (progn (%pxd-unhalt d t) (eql (%pxd-bulk d t s 13 ms) 13)))))
              :broken
              (cond ((or (/= (%px-r s) #x53425355) (/= (%px-r (+ s 4)) tag) (= (mem-ref (+ s 12) :u8) 2)) (setf (svref d 8) :phase) :broken)
                    ;; what moved, not the status block's residue: some sticks get that wrong
                    ((zerop (mem-ref (+ s 12) :u8)) (eql moved bytes))
                    (t (setf (svref d 8) :refused) nil)))))))

(defun %pxd-do (d lun cdb in bytes &optional (ms 10000))
  "%PXD-SCSI up to three times, the stick put right in between."
  (let ((*px* (%px-of (svref d 0))))
    (%pcd-tries (lambda () (let ((r (%pxd-scsi d lun cdb in bytes ms)))
                             (when (eq r :broken) (%pxd-recover d) (setq r nil))
                             r))
                (lambda () (%pxd-scsi d lun '(3 0 0 0 18 0) t 18)))))          ; REQUEST SENSE: what it was, and over

(defun %pxd-pipes (dev)
  "DEV's stick, configured, its pipes ready: its vector, or NIL."
  (destructuring-bind (&optional iface in out in-mps out-mps cfg) (%pxd-find dev)
    (when (and iface (< *pxd-count* 16))
      (let ((d (vector dev iface in out *pxd-count* 0 0 0 nil 0)) (slot (getf dev :slot)))
        (incf *pxd-count*)
        (%px-control slot #x00 9 cfg 0 0)                                    ; SET_CONFIGURATION
        (when (px-configure-endpoints dev (list (list (%pxd-dci d t) 6 in-mps (%pxd-ring d t))
                                                (list (%pxd-dci d nil) 2 out-mps (%pxd-ring d nil))))
          (setf (%px-ep-handlers)
                (list* (cons (cons slot (%pxd-dci d t)) (lambda (code res) (setf (svref d 6) (+ (ash code 24) res))))
                       (cons (cons slot (%pxd-dci d nil)) (lambda (code res) (setf (svref d 7) (+ (ash code 24) res))))
                       (remove slot (%px-ep-handlers) :key #'caar)))
          (when (= (%px-control slot #xA1 #xFE 0 iface 1) 1)                  ; Get Max LUN (a stick with one may refuse)
            (setf (svref d 9) (min 7 (%px-byte (%px-data) 0))))
          d)))))

(defun %pxd-open (d lun)
  "Unit LUN of the stick D, as pc-disk.lisp has it, or NIL: no medium, or not 512-byte sectors."
  (let ((dev (svref d 0)))
    (when (and (loop repeat 20 thereis (%pxd-do d lun '(0 0 0 0 0 0) nil 0) do (%px-sleep 100))  ; TEST UNIT READY
               (%pxd-do d lun '(#x25 0 0 0 0 0 0 0 0 0) t 8))                                    ; READ CAPACITY
      (flet ((be32 (o) (loop with v = 0 for i below 4 do (setq v (+ (* 256 v) (mem-ref (+ #x30000 o i) :u8))) finally (return v)))
             (rw (op lba n) (list op 0 (ldb (byte 8 24) lba) (ldb (byte 8 16) lba) (ldb (byte 8 8) lba) (ldb (byte 8 0) lba) 0 0 n 0)))
        (let ((sectors (+ 1 (be32 0))) (size (be32 4)) (model "USB disk"))
          (when (%pxd-do d lun '(#x12 0 0 0 36 0) t 36)                                          ; INQUIRY
            (setq model (string-trim " " (format nil "~A ~A" (%pcd-text #x30008 8) (%pcd-text #x30010 16)))))
          (when (= size 512)
            (list :model model :sectors sectors
                  :where (format nil "~{~X:~X.~X~} USB port ~A~:[~;, unit ~:*~D~]" (getf (%px-of dev) :bdf) (%px-where dev)
                                 (and (plusp (svref d 9)) lun))
                  :read (lambda (lba n) (%pxd-do d lun (rw #x28 lba n) t (* 512 n)))
                  :write (lambda (lba n) (%pxd-do d lun (rw #x2A lba n) nil (* 512 n)))
                  ;; many sticks refuse SYNCHRONIZE CACHE, having none
                  :flush (lambda () (let ((*px* (%px-of dev)))
                                      (let ((r (%pxd-scsi d lun '(#x35 0 0 0 0 0 0 0 0 0) nil 0 30000)))
                                        (if (eq r :broken) (progn (%pxd-recover d) nil)
                                            (or r (progn (%pxd-scsi d lun '(3 0 0 0 18 0) t 18) t))))))
                  :why (lambda () (format nil "~(~A~)" (svref d 8))))))))))

(defun %pxd-disks ()
  "Every unit of every USB disk on the xHCI controllers.  A stick can take a while to show after its
   controller is reset: none at all is looked for again for three seconds."
  (px-start)
  (let ((out nil))
    (loop repeat 6
          do (dolist (c *px-all*)
               (let ((*px* c))
                 (dolist (dev (reverse (%px-devices)))
                   (unless (= (getf dev :class) 9)
                     (let ((d (ignore-errors (%pxd-pipes dev))))
                       (when d
                         (loop for lun to (svref d 9)
                               do (let ((d d) (lun lun)) (push (lambda () (%pxd-open d lun)) out)))))))))
             (when (or out (null *px-all*)) (return))
             (%px-sleep 500)
             (dolist (c *px-all*) (let ((*px* c)) (ignore-errors (px-scan-new)))))
    (nreverse out)))
(pcd-driver '(5) '%pxd-disks)
