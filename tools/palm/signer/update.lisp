;;;; tools/palm/signer/update.lisp -- a new MODUS.BIN from a Blossom server onto the card (blob.lisp
;;;; brings it, kernel/palm/palm-sd.lisp is the card).  A boot payload's --extra file, after blob.lisp.
;;;;
;;;; TWO FILES, NEVER A CLUSTER MOVED.  As with MODUS.DAT, nothing here allocates or writes the FAT:
;;;; the card has two files big enough for an image, made beforehand (tools/palm/palm-card.sh), and an
;;;; update writes the one that is not MODUS.BIN in place and then changes names.  A file keeps its
;;;; clusters when the image in it is shorter, so a disk repair would call that a mistake and cut it;
;;;; the next image might not fit then, and is refused.
;;;;
;;;;   before             MODUS.BIN = running    MODUS.OLD = the one before (at first: MODUS.NEW, empty)
;;;;   1 the spare named  MODUS.BIN = running    MODUS.NEW
;;;;   2 written, then read back and hashed      MODUS.NEW = the new image
;;;;   3 the names        MODUS.BIN = new        MODUS.OLD = running
;;;;
;;;; THE CARD STARTS AFTER A POWER CUT ANYWHERE.  The loader (modus boot/boot-arm32-palm-loader.lisp)
;;;; takes MODUS.BIN, or MODUS.OLD if there is none, or MODUS.OLD at the down button; so while the spare
;;;; is half written it has a name the loader does not know, and MODUS.OLD is always whole.  3 is one
;;;; sector's write if both entries are in it; else MODUS.BIN becomes MODUS.OLD first, and until the
;;;; next write the loader takes that.  (A sector is taken to be written whole or not at all.)
;;;;
;;;; The image running is in RAM, all of it: the card's copy is read only at a start.

(in-package :modus.mvm)

(defconstant +up-most+ #xE80000 "The largest image: the loader's limit is its frame, 15 MB - 64 KB up on this Palm.")
(defconstant +up-runs+ 512 "The most pieces a file may be in.")

(defstruct up
  bl
  (state :receiving)                    ; :receiving :checking, then :ready (it starts next) or :failed
  (why nil)
  size sha
  runs                                  ; the spare's sectors, ((first . how-many) ...)
  cluster                               ; its first cluster
  at-run (at-sector 0)                  ; where the next sector goes, or comes from
  (buf (%octets 512)) (fill 0)
  (done 0)                              ; bytes taken, then bytes checked
  ctx)

;;; ---- the directory --------------------------------------------------------------------------

(defun %up-name-p (b at name11)
  (dotimes (i 11 t) (unless (= (aref b (+ at i)) (char-code (char name11 i))) (return nil))))

(defun %up-entry (name11)
  "The root's file NAME11: (sector offset cluster size), or NIL."
  (let ((b (%octets 512)))
    (dolist (s (%sd-root-sectors) nil)
      (unless (sd-read s b) (error "the card did not read"))
      (dotimes (e 16)
        (let ((at (* 32 e)))
          (when (zerop (aref b at)) (return-from %up-entry nil))
          (when (and (zerop (logand (aref b (+ at 11)) #x18)) (%up-name-p b at name11)) ; no directory, label or long name
            (return-from %up-entry
              (list s at (logior (%le b (+ at 26) 2) (ash (%le b (+ at 20) 2) 16)) (%le b (+ at 28) 4)))))))))

(defun %up-write (sector b)
  "B to SECTOR, twice if need be, and read back the same; or an error."
  (let ((r (%octets 512)))
    (dotimes (i 2 (error "the card did not take it"))
      (when (and (sd-write sector b) (sd-read sector r) (equalp r b)) (return t)))))

(defun %up-rename (changes)
  "CHANGES, each (entry name11 &optional size), all in one sector: its one write."
  (let* ((s (first (first (first changes)))) (b (%octets 512)))
    (unless (sd-read s b) (error "the card did not read"))
    (dolist (c changes)
      (destructuring-bind ((sector at &rest r) name &optional size) c
        (declare (ignore r))
        (unless (= sector s) (error "two sectors"))
        (dotimes (i 11) (setf (aref b (+ at i)) (char-code (char name i))))
        (when size (dotimes (i 4) (setf (aref b (+ at 28 i)) (ldb (byte 8 (* 8 i)) size))))))
    (%up-write s b)))

;;; ---- a file's sectors -----------------------------------------------------------------------

(defun %up-runs (cluster)
  "The chain from CLUSTER as ((sector . how-many) ...), or an error if it is not a sound one."
  (destructuring-bind (first spc fat data root fat32 end &rest r) *sd-vol*
    (declare (ignore first root r))
    (let ((b (%octets 512)) (in nil) (runs '()) (n 0) (last (+ 2 (floor (- end data) spc))) (c cluster))
      (loop
        (unless (and (< 1 c last) (< n last)) (error "a file on the card is damaged"))
        (let ((s (+ data (* (- c 2) spc))))
          (if (and runs (= s (+ (car (first runs)) (cdr (first runs)))))
              (incf (cdr (first runs)) spc)
              (push (cons s spc) runs)))
        (incf n)
        (when (> (length runs) +up-runs+) (error "a file on the card is in too many pieces"))
        (let* ((off (* c (if fat32 4 2))) (s (+ fat (floor off 512))))
          (unless (eql s in) (unless (sd-read s b) (error "the card did not read")) (setq in s))
          (setq c (if fat32 (logand (%le b (mod off 512) 4) #x0FFFFFFF) (%le b (mod off 512) 2))))
        (when (>= c (if fat32 #x0FFFFFF8 #xFFF8)) (return (nreverse runs)))))))

(defun %up-meet-p (a b)
  "True if runs A and B have a sector in common."
  (dolist (x a nil)
    (dolist (y b) (when (and (< (car x) (+ (car y) (cdr y))) (< (car y) (+ (car x) (cdr x)))) (return-from %up-meet-p t)))))

(defun %up-rewind (u) (setf (up-at-run u) (up-runs u) (up-at-sector u) 0 (up-fill u) 0 (up-done u) 0))

(defun %up-sector (u)
  "The spare's next sector."
  (let ((run (or (first (up-at-run u)) (error "past the file's end"))))
    (prog1 (+ (car run) (up-at-sector u))
      (when (= (incf (up-at-sector u)) (cdr run)) (pop (up-at-run u)) (setf (up-at-sector u) 0)))))

;;; ---- the update -----------------------------------------------------------------------------

(defun %up-prepare (size)
  "The card looked at and its spare named MODUS.NEW: the spare's runs and first cluster (two values)."
  (unless (and (or *sd-ok* (sd-init)) (sd-volume)) (error "~A" *sd-why*))
  (let ((bin (%up-entry "MODUS   BIN")) (old (%up-entry "MODUS   OLD")) (new (%up-entry "MODUS   NEW")))
    (when (and old (null bin))          ; cut between the last two writes, or no MODUS.BIN ever: OLD is what runs
      (%up-rename (list (list old "MODUS   BIN")))
      (setq bin old old nil))
    (unless bin (error "no MODUS.BIN on the card"))
    (when (and old new) (error "both MODUS.OLD and MODUS.NEW are on the card"))
    (let ((spare (or new old (error "no second file on the card to write it to"))))
      (when (zerop (third spare)) (error "the card's second file is empty"))
      (let ((runs (%up-runs (third spare))))
        (when (> size (* 512 (loop for r in runs sum (cdr r)))) (error "it is too big for the card's second file"))
        (when (%up-meet-p runs (%up-runs (third bin))) (error "the card's two files share a part"))
        (when old (%up-rename (list (list old "MODUS   NEW"))))
        (values runs (third spare))))))

(defun %up-take (u v start end at)
  "The blob's bytes V[START,END) from AT, in order: whole sectors to the card."
  (unless (= at (up-done u)) (error "out of order"))
  (let ((b (up-buf u)))
    (loop while (< start end)
          do (let ((n (min (- end start) (- 512 (up-fill u)))))
               (replace b v :start1 (up-fill u) :start2 start :end2 (+ start n))
               (incf start n) (incf (up-fill u) n) (incf (up-done u) n)
               (when (= (up-fill u) 512) (%up-flush u))))
    t))

(defun %up-flush (u)
  (let ((s (%up-sector u)))
    (unless (or (sd-write s (up-buf u)) (sd-write s (up-buf u))) (error "the card did not take it"))
    (setf (up-fill u) 0)))

(defun %up-check (u n)
  "The next N sectors read back into the hash; true once that was the last and it is right."
  (dotimes (i n nil)
    (let ((k (min 512 (- (up-size u) (up-done u)))) (s (%up-sector u)))
      (unless (or (sd-read s (up-buf u)) (sd-read s (up-buf u))) (error "the card did not read"))
      (natrium:sha256-update (up-ctx u) (up-buf u) :start 0 :end k)
      (when (= (incf (up-done u) k) (up-size u))
        (unless (%bl-hash-p (up-ctx u) (up-sha u)) (error "the card gave back something else"))
        (return t)))))

(defun %up-swap (u)
  "The names: from here on the new image is what starts."
  (let ((bin (%up-entry "MODUS   BIN")) (new (%up-entry "MODUS   NEW")))
    (unless (and bin new (= (third new) (up-cluster u))) (error "the card changed meanwhile"))
    (let ((a (list bin "MODUS   OLD")) (b (list new "MODUS   BIN" (up-size u))))
      (if (= (first bin) (first new))
          (%up-rename (list a b))
          (progn (%up-rename (list a)) (%up-rename (list b)))))))

(defmacro %up-try (u &body body)
  "BODY; an error in it ends U with what it said."
  `(handler-case (progn ,@body)
     (error (e) (when (up-bl ,u) (%bl-close (up-bl ,u)))
       (setf (up-state ,u) :failed (up-why ,u) (princ-to-string e)))))

(defun up-for (server sha size)
  "An update to the image SHA (hex) of SIZE bytes from SERVER, begun by UP-TICK.  Nothing on the card is
changed but the spare's name; :FAILED already if the card cannot take it."
  (let ((u (make-up :sha sha :size size)))
    (%up-try u
      (setf (up-bl u) (or (bl-for server sha size (lambda (v s e at) (%up-take u v s e at)))
                          (error "not a server, a hash and a size")))
      (when (> size +up-most+) (error "it is too big for this Palm"))
      (multiple-value-bind (runs cluster) (%up-prepare size)
        (setf (up-runs u) runs (up-cluster u) cluster))
      (%up-rewind u))
    u))

(defun up-tick (u resolve)
  "One look at U: its state."
  (%up-try u
    (case (up-state u)
      (:receiving
       (case (bl-tick (up-bl u) resolve)
         (:failed (error "~A" (bl-why (up-bl u))))
         (:done (when (plusp (up-fill u))
                  (fill (up-buf u) 0 :start (up-fill u))
                  (%up-flush u))
                (%up-rewind u)
                (setf (up-ctx u) (natrium:make-sha256-state) (up-state u) :checking))))
      (:checking (when (%up-check u 32)
                   (%up-swap u)
                   (setf (up-state u) :ready)))))
  (up-state u))

(defun up-run (server sha size &key (every 1048576))
  "From the console, the Signer closed and the network up: (state milliseconds connections why)."
  (let* ((u (up-for server sha size)) (t0 (ws-now)) (next every) (was :receiving))
    (loop until (or (eq (up-state u) :ready) (eq (up-state u) :failed))
          do (sg-net-poll)
             (if (or (sg-online-p) (eq (up-state u) :checking)) (up-tick u #'sg-resolve) (sg-ask-gateway))
             (unless (eq (up-state u) was)
               (setq was (up-state u) next every)
               (format t "~&update: ~(~A~), ~D ms~%" was (- (ws-now) t0)))
             (when (>= (up-done u) next)
               (format t "~&update: ~D KB, ~D ms~%" (ash (up-done u) -10) (- (ws-now) t0))
               (incf next every)))
    (list (up-state u) (- (ws-now) t0) (if (up-bl u) (bl-conns (up-bl u)) 0) (up-why u))))

(dolist (f '(make-up %up-name-p %up-entry %up-write %up-rename %up-runs %up-meet-p %up-rewind %up-sector %up-prepare
             %up-take %up-flush %up-check %up-swap up-for up-tick up-run))
  (compile f))
