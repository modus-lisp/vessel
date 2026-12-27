;;;; pc-kepler-disp.lisp -- the screen of a Kepler card (GK104..: display class 917D) at the monitor's
;;;; own size.  The card's UEFI driver leaves its picture on the VGA path, scaled up by the head; the
;;;; raster, the pixel clock and the output are the monitor's already.  Here the display engine is taken
;;;; over (nouveau's gf119_disp_init), its core channel started, and told the same raster and output
;;;; with a surface of ours to show.

(in-package :cl-user)

(defvar *nvd* nil "The display: (:inst :push :put :head :w :h :log ...), or NIL.")
(defconstant +nvd-vram+ #xF0000001 "The handle of the context DMA that is all of VRAM.")

(defun %nvd-hash (chid handle)
  "Where the 512-entry hash table has HANDLE of channel CHID (nvkm_ramht_hash)."
  (let ((h 0)) (loop while (plusp handle) do (setq h (logxor h (logand handle 511)) handle (ash handle -9)))
    (logxor h (ash chid 5))))

(defun %nvd-object (chid handle at start limit)
  "A context DMA over VRAM START..LIMIT at AT in the display's memory, known to CHID as HANDLE.  9: VRAM,
   readable, laid out as big pages lay it (small ones, bit 6, it does not take for a picture)."
  (let ((inst (getf *nvd* :inst)) (e (* 8 (%nvd-hash chid handle))))
    (loop while (plusp (nv-vram-r32 (+ inst e 4))) do (setq e (mod (+ e 8) #x1000)))
    (loop for v in (list 9 (ash start -8) (ash limit -8) 0 0 0) for o from 0 by 4 do (nv-vram-w32 (+ inst at o) v))
    (nv-vram-w32 (+ inst e) handle)
    (nv-vram-w32 (+ inst e 4) (logior (ash at 9) (ash chid 27) 1))))

(defun nvd-raster (&optional (head 0))
  "What HEAD sends now: (:w :h :hz :words), its raster's methods as the armed state
(0x640000 up; the one being put together is at 0x660000) has them."
  (flet ((r (m) (nv-r (+ #x640000 m (* head #x300)))))
    (let ((ends (r #x41C)) (starts (r #x420)))
      (list :w (- (logand starts #xFFFF) (logand ends #xFFFF)) :h (- (ash starts -16) (ash ends -16)) :hz (r #x450)
            :or (loop for i below 8 for v = (nv-r (+ #x640200 (* 32 i)))
                      when (and (logbitp i (ash (nv-r #x612004) -8)) (logbitp head v)) collect (cons i v))
            :resource (r #x404) :size (r #x414) :sync (r #x418) :blank-end ends :blank-start starts :blank2 (r #x424)))))

(defun nvd-take ()
  "The display engine from the firmware: VGA off, our memory for its objects, supervisors to us."
  (let ((units (nv-r #x612004)))
    (dotimes (i 4) (when (logbitp i units)
                     (loop for (from to) in '((#x616104 #x6101B4) (#x616108 #x6101B8) (#x61610C #x6101BC))
                           do (nv-w (+ to (* i #x800)) (nv-r (+ from (* i #x800)))))))
    (dotimes (i 4) (when (logbitp (+ 4 i) units) (nv-w (+ #x6101C0 (* i #x800)) (nv-r (+ #x61A000 (* i #x800))))))
    (dotimes (i 8) (when (logbitp (+ 8 i) units) (nv-w (+ #x6301C4 (* i #x800)) (nv-r (+ #x61C000 (* i #x800)))))))
  (when (logbitp 8 (nv-r #x6100AC))
    (nv-w #x6100AC #x100)
    (nv-mask #x6194E8 1 0)
    (unless (%nv-wait (lambda () (not (logbitp 1 (nv-r #x6194E8)))) 2000) (error "nv: the VGA core kept the display")))
  (nv-w #x610010 (logior 9 (ash (getf *nvd* :inst) -8)))
  (nv-w #x610090 0) (nv-w #x6100A0 0) (nv-w #x6100B0 #x307)
  (dotimes (i 4) (nv-mask (+ #x616308 (* i #x800)) #x111 #x10)))

(defun nvd-super ()
  "Answer a supervisor the display waits for: clocks and output stay as the firmware set them.  Its number, or NIL."
  (let ((s (logand (nv-r #x6100AC) 7)))
    (when (plusp s)
      (nv-w #x6100AC s)
      (push (list :super s (nv-r #x6101D4)) (getf *nvd* :log))
      (dotimes (i 4) (nv-w (+ #x6101D4 (* i #x800)) 0))
      (nv-w #x6101D0 #x80000000)
      s)))

(defun nvd-error ()
  (let ((e (nv-r #x61009C)))
    (when (logbitp 0 e)
      (push (list :error (nv-r #x6101F0) (nv-r #x6101F4) (nv-r #x6101F8)) (getf *nvd* :log))
      (nv-w #x61009C 1) (nv-w #x6101F0 #x90000000) t)))

(defun %nvd-kick (words)
  "WORDS to the core channel, taken before this returns.  At most 8 values: of a longer push this card
   (GK106) loses the first ones, though it has read them."
  (let ((at (getf *nvd* :put)) (push (getf *nvd* :push)))
    (when (> (+ at 80) #xF00) (nv-vram-w32 (+ push at) #x20000000) (setq at 0))    ; a jump back to the start
    (dolist (w words)
      (nv-vram-w32 (+ push at) (logior (ash (length (rest w)) 18) (first w))) (incf at 4)
      (dolist (v (rest w)) (nv-vram-w32 (+ push at) v) (incf at 4)))
    ;; the display reads VRAM past the card's cache: what was written must be out of it first
    (nv-w #x70000 1) (%nv-wait (lambda () (not (logbitp 1 (nv-r #x70000)))) 2000)
    (setf (getf *nvd* :put) at)
    (nv-w #x640000 at)
    (%nv-wait (lambda () (nvd-super) (nvd-error) (= at (nv-r #x640004))) 2000)))

(defun nvd-core (words)
  "Send the core channel WORDS ((method value ...) each), answering supervisors.  T when it took them."
  (let ((ok t))
    (dolist (w words ok)
      (loop for m from (first w) by 32 for v = (rest w) then (nthcdr 8 v) while v
            do (unless (%nvd-kick (list (cons m (subseq v 0 (min 8 (length v)))))) (setq ok nil))))))

(defun nvd-state (words)
  "NVD-CORE, and the state it makes read back; what is not there yet sent again (a channel just started
   drops its first methods).  The words that never took."
  (dotimes (k 20 words)
    (nvd-core words)
    (setq words (remove-if (lambda (w) (loop for v in (rest w) for m from (first w) by 4
                                             always (or (= m #x454) (= v (nv-r (+ #x660000 m))))))
                           words))
    (unless words (return nil))
    (modus-int::%sleep-ms 2)))

(defun nvd-settle (head &optional (ms 1000))
  "After an UPDATE: answer the supervisors until HEAD shows what it was told.  NIL when it does not in MS."
  (flet ((same (m) (= (nv-r (+ #x640000 m (* head #x300))) (nv-r (+ #x660000 m (* head #x300))))))
    (%nv-wait (lambda () (nvd-super) (nvd-error)
                (and (same #x414) (same #x450) (same #x460) (same #x468) (same #x4B8) (zerop (nv-r #x6101D0)))) ms)))

(defun nvd-core-stop ()
  "The core channel off (gf119_disp_core_fini), when one of ours is on."
  (when (logbitp 1 (nv-r #x610490))
    (nv-mask #x610490 #x10 0) (nv-mask #x610490 3 0)
    (%nv-wait (lambda () (nvd-super) (zerop (logand #x1E0000 (nv-r #x610490)))) 2000)))

(defun nvd-core-start ()
  (nv-w #x610494 (logior 1 (ash (getf *nvd* :push) -8))) (nv-w #x610498 #x10000) (nv-w #x61049C 1)
  (nv-mask #x610490 #x10 #x10)
  (nv-w #x640000 0) (nv-w #x610490 #x01000013)
  (unless (%nv-wait (lambda () (not (logbitp 31 (nv-r #x610490)))) 2000)
    (error "nv: the core channel did not start: ~X" (nv-r #x610490))))

(defun nvd-show-words (r head offset pitch)
  "The whole state of HEAD: raster R, and the surface at VRAM OFFSET.  The output's depth is named (24 bits,
   4:4:4): with the default the firmware leaves, the card calls the state invalid (code 4)."
  (let ((size (logior (getf r :w) (ash (getf r :h) 16))) (o (* head #x300)))
    (flet ((m (a &rest v) (cons (+ a o) v)))
      (append
       (loop for (i . v) in (getf r :or) collect (list (+ #x200 (* 32 i)) v))
       (list (m #x404 (logior (logand (getf r :resource) (lognot #x3C0)) (ash 5 6)) (logior #x31EC6000 (ash head 25)))
             (m #x410 0 (getf r :size) (getf r :sync) (getf r :blank-end) (getf r :blank-start) (getf r :blank2))
             (m #x42C 0)
             (m #x448 0) (m #x45C 0)
             (m #x450 (getf r :hz) #x200000 (getf r :hz))
             (m #x460 (ash offset -8))
             (m #x468 size (logior (ash 1 24) (ash (ash pitch -8) 8)) #xCF00 +nvd-vram+)
             (m #x480 #x05000000) (m #x48C 0) (m #x4A0 0)
             (m #x494 0) (m #x498 #x40000)
             (m #x4B0 0) (m #x4B8 size) (m #x4C0 size size size)
             (m #x4D0 0 #x100))))))

(defun nvk-disp-up (offset pitch &optional (head 0))
  "HEAD shows the surface at VRAM OFFSET, PITCH bytes a line, at the monitor's own size.  After NVK-CE-UP."
  (let ((r (nvd-raster head)))
    (setq *nvd* (list :inst (nv-vram-alloc #x10000 #x10000) :push (nv-vram-alloc #x1000) :put 0 :raster r :log nil))
    (%nvd-object 0 +nvd-vram+ #x1000 0 (- (ash 1 31) 1))
    (nvd-core-stop)
    (nvd-take)
    (nvd-core-start)
    (let ((left (nvd-state (nvd-show-words r head offset pitch))))
      (when left (push (list :not-taken left) (getf *nvd* :log))))
    (nvd-core '((#x80 0)))
    (setf (getf *nvd* :ok) (nvd-settle head))
    (list :ok (getf *nvd* :ok) :ctl (nv-r #x610490) :get (nv-r #x640004) :log (getf *nvd* :log))))
