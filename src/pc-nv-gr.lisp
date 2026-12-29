;;;; pc-nv-gr.lisp -- programs on the shader processors of a card GSP-RM runs (Ampere, Ada): the channel of the graphics
;;;; engine with its context, and kernels run by every thread of a grid of groups.  After NV-CE-UP.
;;;;
;;;; GSP-RM looks after the engine, but the memory its context needs is the driver's to give: RM says how much of each
;;;; kind, the driver maps it and hands the addresses back (PROMOTE_CTX).  The first channel ever is there only to have
;;;; RM make the context all others start from; it is freed again (nouveau's rm/r535/gr.c).

(in-package :cl-user)

(defparameter *nvq-buffers*
  ;; RM's number of the kind, PROMOTE_CTX's, one for all channels?, handed over empty?, only read by the engine?
  '((#x00 0 nil t nil) (#x10 2 nil t nil) (#x11 3 t nil nil) (#x0D 4 t nil nil) (#x13 5 t nil nil) (#x14 6 t nil nil) (#x17 9 t t nil) (#x18 10 t t t)))

(defun %nvq-power (n) (ash 1 (integer-length (- n 1))))

(defun %nvq-buffer-list ()
  "The context's memory as RM wants it: (id bytes alignment global empty read-only) each."
  (destructuring-bind (client device subdevice) (getf (getf *nvc* :static) :internal)
    (declare (ignore device))
    (let ((sizes (nv-rm-control client subdevice #x20800A32 (%nvc-octets #x680))))
      (loop for (kind id global empty read-only) in *nvq-buffers*
            for size = (%nvf-u32 sizes (* 8 kind))
            for bytes = (if (= id 0) (+ (* 4096 (ceiling size 4096)) #x40000) size)         ; the main one: and a page for each of 64 parts
            for page = (cond ((>= bytes #x200000) #x200000) ((>= bytes #x10000) #x10000) (t #x1000))
            unless (zerop size)
              collect (list id bytes (if (= id 5) (max #x1000 (%nvq-power bytes)) page) global empty read-only)
              and when (= id 10) collect (list 11 bytes page global empty read-only)))))

(defun %nvq-place (bytes align)
  "A range of the VA space, ALIGN-aligned: its offset.  Not across a multiple of 4 GB: a program adds to the lower half
   of an address only."
  (let* ((at (* align (ceiling (getf *nvc* :va-next) align))) (line (ash (+ +nv-va+ at) -32)))
    (when (> bytes (ash 1 32)) (error "nv: ~D bytes are too many for one buffer" bytes))
    (unless (= line (ash (+ +nv-va+ at bytes -1) -32)) (setq at (- (ash (+ line 1) 32) +nv-va+)))
    (setf (getf *nvc* :va-next) (+ at (* #x1000 (ceiling bytes #x1000))))
    at))

(defun %nvq-clear (va bytes)
  "BYTES at VA zero, by the copy engine."
  (nvr-ce-submit (append (nv-mthd 4 #x700 0) (nv-mthd 4 #x708 #x00030004)                    ; a word at a time, each the constant
                         (nv-mthd 4 #x408 (%nvc-hi va) (%nvc-lo va)) (nv-mthd 4 #x410 0 0 (floor bytes 4) 1)
                         (nv-mthd 4 #x300 #x586)))
  (nvr-ce-sync))

(defun %nvq-promote (channel list shared)
  "Give CHANNEL its context's memory.  SHARED is NIL for the first channel, which gets everything new; for the others
   what it returned: the memory there is one of for all, (id address its-place) each."
  (let ((entries nil) (kept nil) (first (null shared)))
    (loop for (id bytes align global empty read-only) in list
          for old = (cdr (assoc id shared)) for new = (null old)
          unless (and (= id 11) (not first))                                                  ; RM asks for that one only once
            do (let* ((pages (* #x1000 (ceiling bytes #x1000))) (pa (or (first old) (nv-vram-alloc pages (min align #x200000) nil)))
                      (at (or (second old) (%nvq-place pages align))) (unmapped (and first (= id 10))))
                 (when (and new empty) (%nvq-clear (nvr-vas-map at pa pages nil) pages))
                 (nvr-vas-map at pa pages nil (if read-only #x60 #x20))                       ; the engine's own: privileged
                 (when global (push (list id pa at) kept))
                 (push (list id (if unmapped 0 (+ +nv-va+ at)) (and new empty) pa bytes unmapped) entries)))
    (setq entries (nreverse entries))
    (let ((p (%nvc-params #x230 (list 0 1) (list #xC (getf *nvc* :client)) (list #x10 channel) (list #x28 (length entries)))) (at #x30))
      (loop for (id va new pa bytes unmapped) in entries
            do (flet ((put (o v n) (dotimes (i n) (setf (aref p (+ at o i)) (ldb (byte 8 (* 8 i)) v)))))
                 (put 8 va 8) (put 28 id 2) (when new (put 0 pa 8) (put 16 bytes 8) (put 24 4 4) (put 30 1 1)) (when unmapped (put 31 1 1)))
               (incf at 32))
      (nv-rm-control (getf *nvc* :client) (fourth (getf *nvc* :handles)) #x2080012B p))
    kept))

(defconstant +nvq-first-vas+ #x90F10001)

(defun %nvq-first-vas ()
  "A VA space over the same page tables for the context all others start from.  GSP-RM makes that one itself, and maps
   things of its own while it does: this space is not externally owned as the channels' is, and 512 MB at 4 GB are RM's,
   which puts its page tables there in ours (nouveau's r535_mmu_vaspace_new).  Without it: INVALID_ARGUMENT for the main
   buffer."
  (let* ((client (getf *nvc* :client)) (pd3 (getf *nvc* :pd3)) (pd1 (getf *nvc* :pd1))
         (pd2 (ash (logand (nv-vram-r64 pd3) (- (ash 1 48) #x100)) 4)))
    (nv-rm-alloc client (fifth (getf *nvc* :handles)) +nvq-first-vas+ #x90F1 (%nvc-params #x30))
    (nv-rm-control client +nvq-first-vas+ #x90F10106           ; COPY_SERVER_RESERVED_PDES: address, bytes, VRAM, shift a level
                   (%nvc-params #xB8 (list #x08 #x20000000 8) (list #x10 #x100000000 8) (list #x18 #x11FFFFFFF 8) (list #x20 3)
                                (list #x28 pd3 8) (list #x30 32 8) (list #x38 1) (list #x3C 47)
                                (list #x40 pd2 8) (list #x48 #x1000 8) (list #x50 1) (list #x54 38)
                                (list #x58 pd1 8) (list #x60 #x1000 8) (list #x68 1) (list #x6C 29)))
    (nv-mmu-invalidate)
    +nvq-first-vas+))

(defun %nvq-channel (chid engine gpfifo-va entries admin &optional (vas (third (getf *nvc* :handles))))
  "A channel on ENGINE in the VA space VAS: its handle, its USERD's place."
  (destructuring-bind (copy channel own subdevice device client) (getf *nvc* :handles)
    (declare (ignore copy channel own))
    (let* ((h (logior #xF1F00000 chid)) (size (%nvf-u32 (nv-rm-control client subdevice #x20802A08 (%nvc-params 4)) 0))
           (inst (nv-vram-alloc #x1000)) (userd (nv-vram-alloc #x1000)) (mthd (nv-dma-alloc (max #x1000 (* #x1000 (ceiling size #x1000)))))
           (pdb (logior (getf *nvc* :pd3) (ash 1 10) (ash 1 11))))
      (nv-vram-w64 (+ inst #x200) pdb) (nv-vram-w64 (+ inst #x208) (- (ash 1 49) 1))
      (nv-vram-w32 (+ inst #x298) 1) (nv-vram-w64 (+ inst #x2A0) pdb)
      (loop for i from 1 below 64 do (nv-vram-w64 (+ inst #x2A0 (* i #x10)) #x100000001))
      (nv-rm-alloc client device h #xC56F
                   (%nvc-params #x170 (list #x008 gpfifo-va 8) (list #x010 entries)
                                (list #x014 (logior (if admin (ash 1 5) 0) (ash (logand chid 7) 8) (ash (ash chid -3) 12) (ash 1 21)))
                                (list #x01C vas) (list #x080 engine)
                                (list #x090 inst 8) (list #x098 #x1000 8) (list #x0A0 2) (list #x0A4 1)
                                (list #x0A8 userd 8) (list #x0B0 #x200 8) (list #x0B8 2) (list #x0BC 1)
                                (list #x0C0 inst 8) (list #x0C8 #x200 8) (list #x0D0 2) (list #x0D4 1)
                                (list #x0D8 mthd 8) (list #x0E0 size 8) (list #x0E8 1) (list #x0EC 0)
                                (list #x0F4 (if admin #x15 #x14))))
      (values h userd))))

(defun nvr-classes ()
  "The card's 3D class, its compute class, and its processors' version."
  (if (nv-ada-p) '(#xC997 #xC9C0 #x89) '(#xC797 #xC7C0 #x86)))

(defun nvr-gr-up (&key (gpfifo-entries 1024))
  "The graphics engine's channel, its context, and the compute class on it.  *NVQ*."
  (let* ((client (getf *nvc* :client)) (list (%nvq-buffer-list)) (classes (nvr-classes)) (shared nil)
         (runlist (or (getf (find 1 (nv-device-info client (fourth (getf *nvc* :handles))) :key (lambda (e) (getf e :type))) :runlist) 0))
         (gpfifo (nvr-vas-alloc (* 8 gpfifo-entries) :sysmem t)) (pb (nvr-vas-alloc #x10000 :sysmem t)) (sem (nvr-vas-alloc #x1000 :sysmem t)))
    (%nv-say "graphics context: ~{~{~D:~D KB~}~^, ~}" (mapcar (lambda (b) (list (first b) (ash (second b) -10))) list))
    ;; the context all others start from
    (let ((first (%nvq-channel 2 1 (second gpfifo) gpfifo-entries t (%nvq-first-vas))))
      (setq shared (%nvq-promote first list nil))
      (nv-rm-alloc client first #x97000002 (first classes) (%nvc-octets 0))
      (nv-rm-free client #x97000002)
      (nv-rm-free client first)
      (nv-rm-free client +nvq-first-vas+))
    ;; the channel
    (multiple-value-bind (channel userd) (%nvq-channel 3 1 (second gpfifo) gpfifo-entries nil)
      (%nvq-promote channel list shared)
      (nv-rm-control client channel #xA06F0104 (%nvc-params 4 (list 0 1)))
      (nv-rm-control client channel #xA06F0103 (%nvc-params 2 (list 0 1 1)))
      (nv-rm-alloc client channel #xC0000003 (second classes) (%nvc-octets 0))
      (setq *nvq* (list :pb pb :gpfifo (append gpfifo (list gpfifo-entries)) :sem sem :userd userd :put 0 :pb-off 0 :seq 0 :window nil
                        :token (logior (ash runlist 16) 3) :channel channel :classes classes :next 0 :job 0)))
    (setq *nvs-reach* (ash 1 23) *nvs-registers* 128)       ; what the shader compiler may use here
    ;; the class's own state (Mesa's nvk_cmd_dispatch.c)
    (let ((code (nvr-vas-alloc #x40000)) (jobs (nvr-vas-alloc #x10000 :sysmem t)))
      (setf (getf *nvq* :code) code (getf *nvq* :jobs) jobs)
      (%nvg-w32 (+ #x10 (first sem)) 0)
      (nvr-gr-submit (append (nv-mthd 1 0 (second classes)) (nv-mthd 1 #x02A0 0 #xFE000000) (nv-mthd 1 #x07B0 0 #xFF000000)
                             (nv-mthd 1 #x0298 0) (nv-mthd 1 #x021C #x1011)))
      (nvr-gr-sync))
    (%nv-say "graphics channel up: class ~X, doorbell token ~X" (second classes) (getf *nvq* :token))
    *nvq*))

(defun nvr-gr-down ()
  "Free the graphics engine's channel: before NV-CE-DOWN."
  (when *nvq*
    (let ((channel (getf *nvq* :channel)) (client (getf *nvc* :client)))
      (when (getf *nvq* :drawing) (nv-rm-free client #x2D000003) (nv-rm-free client #x97000003))
      (setq *nvq* nil *nv3* nil *nvw* nil *nvx* nil *nvs-reach* (ash 1 31) *nvs-registers* 63)
      (nv-rm-free client #xC0000003)
      (nv-rm-free client channel))))

(defun nvr-gr-submit (words)
  "WORDS for the graphics engine's channel, and a fence once all before it is done: the fence's value."
  (let* ((seq (logand (+ (getf *nvq* :seq) 1) #xFFFFFFFF)) (va (+ #x10 (second (getf *nvq* :sem)))))
    (setf (getf *nvq* :window) nil)                         ; both channels' code keeps in mind where it left the one window
    (let ((*nvc* *nvq*))
      (nvr-ce-kick (append words (nv-mthd 0 #x5C (%nvc-lo va) (logand (ash va -32) #xFF) seq 0) (nv-mthd 0 #x6C #x100001)))
      (setf (getf *nvc* :seq) seq)
      (setq *nvq* *nvc*))
    (setf (getf *nvc* :window) nil)
    seq))

(defun nvr-gr-submit-at (va n)
  "Queue the N words at VA, with a fence after them: its value.  They must lie as they are until it is passed."
  (destructuring-bind (gp gp-va entries) (getf *nvq* :gpfifo)
    (declare (ignore gp-va))
    (let ((put (getf *nvq* :put)))
      ;; every submission is two entries at most: with half of them under way there is always room
      (when (>= (logand (- (getf *nvq* :seq) (%nvg-r32 (+ #x10 (first (getf *nvq* :sem))))) #xFFFFFFFF) (- (floor entries 2) 2)) (nvr-gr-sync))
      (%nvg-w32 (+ gp (* 8 put)) (%nvc-lo va))
      (%nvg-w32 (+ gp (* 8 put) 4) (logior (logand (ash va -32) #xFF) (ash n 10)))
      (setf (getf *nvq* :put) (mod (+ put 1) entries))
      (nvr-gr-submit nil))))

(defun nvr-memory (bytes &key sysmem (kind 0))
  "Fresh memory for programs: (address-in-memory address-for-the-engine).  The card's own in pages of 2 MB
   from that size on, and those of the KIND asked for."
  (if (or sysmem (< bytes #x200000)) (nvr-vas-alloc bytes :sysmem sysmem)
      (let* ((n (* #x200000 (ceiling bytes #x200000))) (pa (nv-vram-alloc n #x200000 nil)) (off (%nvq-place n #x200000)))
        (loop for o from 0 below n by #x200000                                               ; an entry of PD0 that is a page itself
              do (let ((at (%nv-vas-pd0 (ash (+ off o) -21)))) (nv-vram-w64 (+ at 8) 0) (nv-vram-w64 at (logior (ash kind 56) (%nv-pte-vid (+ pa o))))))
        (nv-mmu-invalidate)
        (list pa (+ +nv-va+ off)))))

(defun nvr-gr-done-p (seq) (let ((*nvc* *nvq*)) (nv-ce-done-p seq)))

(defun nvr-gr-sync (&optional (seq (getf *nvq* :seq)) (ms 5000))
  "Wait until submission SEQ is done."
  (unless (%nv-wait (lambda () (nvr-gr-done-p seq)) ms)
    (ignore-errors (nv-gsp-drain))
    (error "nv: the graphics engine is stuck at ~D, waiting for ~D" (%nvg-r32 (+ #x10 (first (getf *nvq* :sem)))) seq))
  seq)

;;; ------------------------------------------------------------------
;;; Kernels

(defun nvr-kernel (program &key (registers 32))
  "The program (pc-nv-asm.lisp's) in the card: (its address, registers)."
  (let* ((v (nvt-asm program)) (at (getf *nvq* :next)) (code (getf *nvq* :code)))
    (when (> (+ at (* 4 (length v)) 256) #x40000)                                           ; full: another block
      (setq code (nvr-memory (max #x40000 (+ 256 (* 4 (length v))))) at 0)
      (setf (getf *nvq* :code) code))
    (dotimes (i (length v)) (nv-vram-w32 (+ (first code) at (* 4 i)) (svref v i)))
    (nv-vram-r32 (first code))
    (setf (getf *nvq* :next) (* 256 (ceiling (+ at (* 4 (length v)) 128) 256)))             ; nothing within the 128 bytes it fetches ahead
    (list (+ (second code) at) registers nil)))                ; NVR-JOB keeps the words of a job of it here

;;; The words of a job (QMD version 3.0, Mesa's nak/qmd.rs) are mostly the same for each of a kernel: they are worked out
;;; once and kept with it.  What differs: the groups are words 12 to 14, constant buffer I's address and size words 32 + 2I
;;; and 33 + 2I, and bit I of word 20 says it is there.
(defun %nvr-job-words (kernel threads shared)
  (let ((q (make-array 64 :initial-element 0)) (shared (* 256 (ceiling shared 256))))
    (flet ((put (lo size v)
             (dotimes (k size) (when (logbitp k v) (let ((b (+ lo k))) (setf (svref q (ash b -5)) (logior (svref q (ash b -5)) (ash 1 (logand b 31))))))))
           (carved (bytes) (+ 1 (floor (or (find-if (lambda (kb) (>= (* 1024 kb) bytes)) '(0 8 16 32 64 100 132 164 196 228)) 228) 4)))
           ;; how many groups a processor can hold: of 32 threads 64 at most, and 65536 registers, which are given out by eight
           (at-once () (max 1 (floor (min 64 (floor 65536 (* 32 8 (ceiling (+ 2 (second kernel)) 8)))) (ceiling (reduce #'* threads) 32)))))
      (put 576 4 0) (put 580 4 3) (put 1656 8 (third (getf *nvq* :classes)))                 ; its version, the processors'
      (put 378 1 1) (put 134 1 1)                                                            ; no limit to calls; memory cached near the processors
      (dolist (b '(186 187 188 189 190 191)) (put b 1 1))                                    ; caches emptied before
      (put 368 2 1)                                                                          ; all it wrote seen by everybody after
      (put 592 16 (first threads)) (put 608 16 (second threads)) (put 624 16 (third threads))
      (put 648 9 (max 4 (+ 2 (second kernel)))) (put 763 5 1)                                ; two registers more for where it is; one barrier
      (put 544 18 shared) (put 562 6 (carved shared)) (put 657 6 (carved (* shared (at-once)))) (put 569 6 58)    ; what one group needs of a processor's fast memory; what is best
      (put 1536 32 (%nvc-lo (first kernel))) (put 1568 17 (%nvc-hi (first kernel))))
    q))

(defun nvr-job (at kernel groups threads buffers &optional (shared 0))
  "KERNEL by GROUPS (x y z) of THREADS (x y z) each, with the constant BUFFERS, (index address bytes) each, and SHARED
   bytes of memory a group: its 64 words at AT."
  (let* ((known (third kernel)) (q (if (and known (equal (car known) threads) (eql (cadr known) shared)) (cddr known)
                                       (let ((q (%nvr-job-words kernel threads shared))) (setf (third kernel) (list* threads shared q)) q)))
         (there (svref q 20)))
    (dotimes (i 64) (%nvg-w32 (+ at (* 4 i)) (svref q i)))
    (loop for n in groups for i from 12 do (%nvg-w32 (+ at (* 4 i)) n))
    (loop for (i va bytes) in buffers
          do (setq there (logior there (ash 1 i)))
             (%nvg-w32 (+ at 128 (* 8 i)) (%nvc-lo va)) (%nvg-w32 (+ at 132 (* 8 i)) (logior (%nvc-hi va) (ash (ceiling bytes 16) 19))))
    (%nvg-w32 (+ at 80) there)))

(defun nvr-start (va &optional (wait t))
  "What to submit to run the job whose words are at VA; WAIT: and that nothing after it starts before it is done."
  (append (nv-mthd 1 #x02B4 (ash va -8)) (nv-mthd 1 #x02C0 3) (when wait (nv-mthd 1 #x0110 0))))

(defun nvr-run (kernel groups threads buffers &optional (shared 0))
  "A job in one of 256 slots: what to submit."
  (let* ((n (getf *nvq* :job)) (jobs (getf *nvq* :jobs)))
    (when (zerop n) (nvr-gr-sync))
    (setf (getf *nvq* :job) (mod (+ n 1) 256))
    (nvr-job (+ (first jobs) (* 256 n)) kernel groups threads buffers shared)
    (nvr-start (+ (second jobs) (* 256 n)))))

(defun nvr-gr-test (&optional (n 65536))
  "Word I of N := I*I+7, by the card: how many are wrong, the first of them, and the time."
  (let* ((b (nvr-vas-alloc (* 4 n) :sysmem t)) (k (nvr-kernel *nvx-squares*)) (c (nvr-vas-alloc 4096 :sysmem t)) (t0 0))
    (%nvg-w32 (first c) (%nvc-lo (second b))) (%nvg-w32 (+ 4 (first c)) (%nvc-hi (second b)))
    (dotimes (i n) (%nvg-w32 (+ (first b) (* 4 i)) #xDEADBEEF))
    (setq t0 (get-internal-real-time))
    (nvr-gr-submit (nvr-run k (list (floor n 64) 1 1) '(64 1 1) (list (list 0 (second c) 256)))) (nvr-gr-sync)
    (let ((us (floor (* 1000000 (- (get-internal-real-time) t0)) internal-time-units-per-second)))
      (loop with first = nil for i below n for w = (%nvg-r32 (+ (first b) (* 4 i)))
            count (unless (= w (logand (+ 7 (* i i)) #xFFFFFFFF)) (unless first (setq first (list i (format nil "~X" w)))) t) into bad
            finally (return (list :wrong bad :first first :us us))))))
