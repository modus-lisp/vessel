;;; pc-nv-run.lisp -- one command for a card's first day: every stage in order, a report, dumps
;;;
;;; NV-BRINGUP runs find -> rom -> firmware -> boot -> ce, stopping at the first failure or at
;;; the stage asked for.  Every line goes to the log (LOG.TXT where the desk drives its disk) and
;;; to the serial console, which a VM always has.  Files come out over serial as hex blocks:
;;;
;;;   NVHEX name bytes BEGIN
;;;   NVHEX name offset hex...        (64 bytes a line)
;;;   NVHEX name END crc32
;;;
;;; which tools/nv-serial.py turns back into files.  The ROM is sent as soon as it is read, so
;;; even a run that fails later gives the real VBIOS.  On a failure: a register snapshot and
;;; GSP's three log buffers.
;;;
;;; CONFIG.TXT "nvidia = rom" (find the card, read and send the ROM, parse FWSEC: touches
;;; nothing), "nvidia = boot" (through GSP_INIT_DONE), "nvidia = bringup" (and the copy engine
;;; test), "nvidia = disp" (and the display: modes set, surfaces flipped), "nvidia = desk" (the
;;; desk on the card's screen) runs it as the desk starts.

(defvar *nv-crc-table*
  (let ((v (make-array 256)))
    (dotimes (n 256 v)
      (let ((c n))
        (dotimes (k 8) (setq c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1))))
        (setf (aref v n) c)))))

(defun nv-crc32 (bytes)
  "CRC-32 (zlib's) of the octet vector BYTES."
  (let ((c #xFFFFFFFF))
    (dotimes (i (length bytes) (logxor c #xFFFFFFFF))
      (setq c (logxor (aref *nv-crc-table* (logand (logxor c (aref bytes i)) #xFF)) (ash c -8))))))

(defun %nv-line (fmt &rest args)
  "A report line: the log, and the serial console."
  (let ((s (apply #'format nil fmt args)))
    (when (fboundp 't4-log) (funcall 't4-log "nv: ~A" s))
    (format t "~&nv: ~A~%" s)
    (finish-output)
    s))

(defmacro %nv-serial-byte (b)
  ;; the transmitter empty (LSR bit 5) first: a bare OUT overruns the UART when the far end reads
  ;; slower, and bytes are lost (two hex lines ran together under QEMU)
  `(progn (loop until (logbitp 5 (modus-int::io-in-byte #x3FD)))
          (write-char-serial ,b)))

(defun %nv-serial-string (s)
  (dotimes (i (length s)) (%nv-serial-byte (char-code (char s i)))))

(defun nv-send-hex (name bytes &optional (n (length bytes)) trim)
  "The first N of BYTES over the serial console as NVHEX lines, straight to the port (FORMAT's
stream is ~100x slower).  TRIM, a byte value: leave off the run of it at the end."
  (when trim
    (loop while (and (> n 0) (= (aref bytes (- n 1)) trim)) do (decf n)))
  (let ((digits "0123456789abcdef") (head (format nil "NVHEX ~A " name)))
    (%nv-serial-string (format nil "~&NVHEX ~A ~D BEGIN~%" name n))
    (loop for o from 0 below n by 64
          do (%nv-serial-string head)
             (loop for sh from 28 downto 0 by 4 do (%nv-serial-byte (char-code (char digits (ldb (byte 4 sh) o)))))
             (%nv-serial-byte 32)
             (loop for i from o below (min n (+ o 64))
                   do (let ((b (aref bytes i)))
                        (%nv-serial-byte (char-code (char digits (ash b -4))))
                        (%nv-serial-byte (char-code (char digits (logand b 15))))))
             (%nv-serial-byte 10))
    (%nv-serial-string (format nil "NVHEX ~A END ~8,'0X~%" name (nv-crc32 (if (= n (length bytes)) bytes (subseq bytes 0 n)))))
    n))

(defparameter *nv-snapshot-regs*
  '((#x000000 "PMC_BOOT_0") (#x118128 "GFW boot progress") (#x118234 "GFW boot status")
    (#x100C10 "flush page lo") (#x100C40 "flush page hi")
    (#x1FA824 "WPR2_LO") (#x1FA828 "WPR2_HI") (#x001438 "FWSEC-FRTS error (31:16)")
    (#x110040 "GSP MAILBOX0") (#x110044 "GSP MAILBOX1") (#x110080 "GSP FALCON_OS")
    (#x110100 "GSP CPUCTL") (#x110104 "GSP BOOTVEC") (#x1100F4 "GSP HWCFG2")
    (#x111668 "GSP RISCV_BCR_CTRL") (#x111388 "GSP RISCV_CPUCTL")
    (#x840040 "SEC2 MAILBOX0") (#x840044 "SEC2 MAILBOX1") (#x840100 "SEC2 CPUCTL")
    (#x8400F4 "SEC2 HWCFG2") (#x841668 "SEC2 BCR_CTRL") (#x001700 "PRAMIN window")))

(defun nv-snapshot ()
  "The registers and queue words worth having when something failed, as report lines."
  (dolist (r *nv-snapshot-regs*)
    (%nv-line "  ~6,'0X ~8,'0X  ~A" (first r) (or (ignore-errors (nv-r (first r))) 0) (second r)))
  (when *nvgsp*
    (let ((cmdq (getf *nvgsp* :cmdq)) (msgq (getf *nvgsp* :msgq)))
      (ignore-errors
       (%nv-line "  msgq header ~{~X~^ ~}" (loop for i below 9 collect (%nvg-r32 (+ msgq (* 4 i)))))
       (%nv-line "  cmdq write ~D, GSP read ~D; msgq write ~D, CPU read ~D"
                 (%nvg-r32 (+ cmdq #x10)) (%nvg-r32 (+ msgq #x20))
                 (%nvg-r32 (+ msgq #x10)) (%nvg-r32 (+ cmdq #x20))))
      (dolist (l (getf *nvgsp* :logs))
        (ignore-errors (%nv-line "  ~A put ~D" (car l) (%nvg-r64 (cdr l))))))))

(defun nv-send-gsp-logs ()
  "GSP's three log buffers (64 KB each) over serial."
  (dolist (l (getf *nvgsp* :logs))
    (let ((v (make-array #x10000 :element-type '(unsigned-byte 8))))
      (dotimes (i #x4000)
        (let ((w (%nvg-r32 (+ (cdr l) (* 4 i)))))
          (dotimes (b 4) (setf (aref v (+ (* 4 i) b)) (ldb (byte 8 (* 8 b)) w)))))
      (nv-send-hex (car l) v (length v) 0))))

(defun %nv-media (name)
  "The octets of \\MEDIA\\NAME as the first stage read it, or NIL."
  (let ((f (find (concatenate 'string "MEDIA/" name) *pcf-files* :key #'first :test #'string-equal)))
    (and f (%pcf-octets f))))

(defun %nv-media-place (name)
  "Where \\MEDIA\\NAME is in memory, (ADDRESS . SIZE), or NIL: for a file too big to copy into the heap."
  (let ((f (find (concatenate 'string "MEDIA/" name) *pcf-files* :key #'first :test #'string-equal)))
    (and f (cons (second f) (third f)))))

(defparameter *nv-stages* '(:find :rom :firmware :boot :ce :2d :disp))

(defun nv-load-patch (&optional (name "NVPATCH.LSP"))
  "Evaluate the forms of \\MEDIA\\NAME, if the card has it: a fix tried on the hardware without
rebuilding the image.  How many forms, or NIL."
  (let ((src (%nv-media name)))
    (when src
      (let ((*package* *package*) (n 0))
        (with-input-from-string (s (map 'string #'code-char src))
          (loop for f = (read s nil s) until (eq f s) do (eval f) (incf n)))
        (%nv-line "~A: ~D forms evaluated" name n)
        n))))

(defun %nv-disp-ask ()
  "NV-DISP-UP, what it found a line each, and each panel's EDID over serial."
  (nv-disp-up)
  (dolist (l (nv-disp-report)) (%nv-line "~A" l))
  (dolist (o (getf *nvrd* :outputs))
    (when (getf o :edid)
      (nv-send-hex (format nil "EDID~X" (getf o :id)) (getf o :edid) (length (getf o :edid)) 256))))

(defun nv-bringup (&key (through :2d) (send-rom t) (ms 4000))
  "Run the stages of *NV-STAGES* up to THROUGH, each reported; stop at the first failure with
a snapshot and GSP's logs.  The last stage that worked, and the failure's text or NIL."
  (let ((*nv-echo* t) (done nil) rom files)
    (%nv-line "bringup: stages ~{~(~A~)~^ ~} through ~(~A~)" *nv-stages* through)
    (handler-case (nv-load-patch)
      (serious-condition (e) (%nv-line "NVPATCH.LSP: ~A" e)))
    (flet ((stage (name thunk)
             (let ((t0 (get-internal-real-time)))
                 (handler-case
                     (let ((r (funcall thunk)))
                       (%nv-line "~(~A~): ok in ~D ms~@[ -- ~A~]" name
                                 (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second) r)
                       (setq done name))
                   (serious-condition (e)
                     (%nv-line "~(~A~): FAILED: ~A" name e)
                     (%nv-line "snapshot:")
                     (ignore-errors (nv-snapshot))
                     (when (and *nvgsp* (member name '(:boot :ce :disp))) (ignore-errors (nv-gsp-drain)) (ignore-errors (nv-send-gsp-logs)))
                     (return-from nv-bringup (values done (princ-to-string e))))))
             (when (eq name through) (%nv-line "bringup: done through ~(~A~)" name)
               (return-from nv-bringup (values done nil)))))
      (stage :find (lambda ()
                     (let ((found (nv-find)))
                       (unless found (error "no NVIDIA display controller on the bus"))
                       (unless (nv-take (first found)) (error "could not take ~S" (first found)))
                       (format nil "~A at ~{~X~^:~}, ~D on the bus" (getf *nv* :name) (getf *nv* :bdf) (length found)))))
      (stage :rom (lambda ()
                    (setq rom (nv-vbios-read))
                    (let ((sane (and (= (aref rom 0) #x55) (= (aref rom 1) #xAA))))
                      (when send-rom
                        (%nv-line "VBIOS: ~D bytes read, CRC ~8,'0X; sending all but the 0xFF tail" (length rom) (nv-crc32 rom))
                        (nv-send-hex "VBIOS" rom (length rom) #xFF))
                      (unless sane
                        (let ((file (%nv-media "VBIOS.ROM")))
                          (unless file (error "the PROM reads ~2,'0X ~2,'0X, not 55 AA, and there is no MEDIA/VBIOS.ROM"
                                              (aref rom 0) (aref rom 1)))
                          (%nv-line "the PROM reads ~2,'0X ~2,'0X: using MEDIA/VBIOS.ROM" (aref rom 0) (aref rom 1))
                          (setq rom file)))
                      (let* ((fw (nv-vbios-fwsec rom)) (d (getf fw :desc)))
                        (format nil "~D bytes, CRC ~8,'0X; FWSEC v3: IMEM ~X (virt base ~X), DMEM ~X, ucode ~D, ~D signatures (versions ~B)"
                                (length rom) (nv-crc32 rom) (getf d :imem-load-size) (getf d :imem-virt-base)
                                (getf d :dmem-load-size) (getf d :ucode-id) (getf d :signature-count)
                                (getf d :signature-versions))))))
      (stage :firmware (lambda ()
                         (setq files (list (%nv-media-place "GSP570.BIN") (%nv-media "BOOTLDR.BIN") (%nv-media "BOOTERL.BIN")))
                         (unless (every #'identity files)
                           (error "MEDIA/ lacks ~{~A~^, ~}"
                                  (loop for f in files for n in '("GSP570.BIN" "BOOTLDR.BIN" "BOOTERL.BIN") unless f collect n)))
                         (let ((gsp (nv-fw-gsp (first files) (getf *nv* :chipset))))
                           (unless (equal (getf gsp :version) "570.144")
                             (error "GSP-RM is ~S, this driver speaks 570.144" (getf gsp :version)))
                           (format nil "GSP-RM ~A, ~D MB" (getf gsp :version) (ash (cdr (getf gsp :image)) -20)))))
      (stage :boot (lambda ()
                     (nv-gsp-boot :gsp-file (first files) :bootloader-file (second files)
                                  :booter-file (third files)
                                  :scrubber-file (%nv-media "SCRUBBER.BIN") :rom rom :ms ms)
                     (let ((v (make-array #x1000 :element-type '(unsigned-byte 8)))
                           (pa (cdr (assoc "LOGINIT" (getf *nvgsp* :logs) :test #'string=))))
                       (dotimes (i #x1000) (setf (aref v i) (mem-ref (+ pa i) :u8)))
                       (nv-send-hex "LOGINIT" v #x1000 0))
                     ;; the card has them now
                     (setq files nil rom nil)
                     (format nil "GSP-RM up, LOGINIT at ~D" (nv-gsp-log-put))))
      (stage :ce (lambda ()
                   (nv-ce-up)
                   (let ((r (nv-ce-test)))
                     (unless (and (getf r :fence) (getf r :readback))
                       (ignore-errors (nv-gsp-drain))
                       (error "copy engine test: ~S" r))
                     (format nil "~A: fill + copy + fence, readback right" (third (getf *nvc* :ce))))))
      (stage :2d (lambda ()
                   (nv-2d-init)
                   (let ((r (nv-2d-test)))
                     (unless (zerop (getf r :bad))
                       (error "2D test: ~D of ~D pixels wrong, the first ~S" (getf r :bad) (getf r :pixels)
                              (getf r :first-bad)))
                     (format nil "fill, rectangle, scroll, copy-out right on ~D pixels; MB/s: fill ~A, VRAM copy ~A, upload ~A"
                             (getf r :pixels) (getf r :fill-mb/s) (getf r :vram-copy-mb/s) (getf r :upload-mb/s)))))
      (stage :disp (lambda ()
                     (%nv-disp-ask)
                     (let ((rates (nv-disp-test :say #'%nv-line)))
                       (format nil "~D surfaces shown, the console back" (length rates))))))))

(defun %nv-gr-up ()
  "The graphics engine, for programs: what it did with a small one."
  (handler-case
      (let ((t0 (get-internal-real-time)))
        (nvr-gr-up)
        (%nv-line "gr: up in ~D ms; ~S" (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second) (nvr-gr-test)))
    (serious-condition (e) (%nv-line "gr: FAILED: ~A" e))))

(defun %nv-desk-up (&key fresh)
  "The desk on the card: on a framebuffer of its own through the display engine (CONFIG.TXT
nvidia-mode = WxH sets that mode; else the firmware's stays), or, when that fails, copied to the
firmware's console.  FRESH: as NV-DESK-START's."
  (handler-case
      (progn (%nv-disp-ask)
             (let* ((want (pc-config "nvidia-mode"))
                    (x (and want (position #\x want :test #'char-equal)))
                    (mode (and x (nv-disp-find-mode (or (parse-integer want :end x :junk-allowed t) 0)
                                                    (or (parse-integer want :start (+ x 1) :junk-allowed t) 0)))))
               (when (and want (null mode)) (%nv-line "nvidia-mode = ~A: not a mode of the panel's" want))
               (%nv-line "display: ~A" (nv-desk-start :mode mode :fresh fresh))))
    (serious-condition (e)
      (%nv-line "display: FAILED: ~A; mirroring to the console instead" e)
      (nv-desk-stop)
      (handler-case (%nv-line "mirror: ~A" (nv-mirror-start))
        (serious-condition (e) (%nv-line "mirror: FAILED: ~A" e))))))

(defun nv-down ()
  "Everything off: the mirror, the channel and its objects, GSP-RM, WPR2.  Reported a line a step."
  (let ((*nv-echo* t))
    (nv-mirror-stop)
    (nv-desk-stop)
    (when *nvrd*
      (handler-case (progn (nv-disp-down) (%nv-line "down: display freed"))
        (serious-condition (e) (%nv-line "down: the display: ~A" e) (setq *nvrd* nil))))
    (handler-case (nvr-gr-down)
      (serious-condition (e) (%nv-line "down: the graphics channel: ~A" e)))
    (when *nvc*
      (handler-case (progn (nv-ce-down) (%nv-line "down: RM objects freed"))
        (serious-condition (e) (%nv-line "down: freeing the RM objects: ~A" e) (setq *nvc* nil))))
    (if *nvgsp*
        (handler-case (%nv-line "down: ~S" (nv-gsp-down :booter-unload-file (%nv-media "BOOTERU.BIN")))
          (serious-condition (e) (%nv-line "down: FAILED: ~A" e)))
        (%nv-line "down: GSP-RM was not up"))))

(defvar *nv-down-at* nil "The internal real time at which NV-DOWN runs (CONFIG.TXT nvidia-down = SECONDS).")

(defun %nv-down-hook ()
  (when (and *nv-down-at* (>= (get-internal-real-time) *nv-down-at*))
    (setq *nv-down-at* nil *kiln-frame-hooks* (remove '%nv-down-hook *kiln-frame-hooks*))
    (nv-down)))

(defun nv-gsp-card-p ()
  "Is the first NVIDIA card on the bus one of those this driver is for: Ampere's or Ada's, by its device number?"
  (let ((found (first (nv-find)))) (and found (<= #x2200 (ash (fourth found) -16) #x28FF))))

(defun nvr-screen ()
  "CONFIG.TXT nvidia = desk: the card up before there is a desk, which is then laid out in the size the
monitor is sent.  Once GSP-RM is up nobody reads the firmware's screen (BAR1 is RM's): a desk drawn there
before cannot be taken over.  (address w h pitch), or NIL where the screen is another's."
  (when (and (equalp (pc-config "nvidia") "desk") (nv-gsp-card-p)
             (eq (nv-bringup :through :2d :send-rom nil) :2d))
    (%nv-gr-up)
    (%nv-desk-up :fresh t)
    (when *nv-desk* (list *t4-base* *t4-w* *t4-h* *t4-pitch*))))

(defun %nv-on-desk (desk dw dh)
  "CONFIG.TXT nvidia = rom | boot | ce | bringup | disp: run NV-BRINGUP that far as the desk starts; desk is done
before it (NVR-SCREEN), and again here only where that failed."
  (let* ((v (and (fboundp 'pc-config) (pc-config "nvidia")))
         (through (cond ((or (null v) (not (nv-gsp-card-p))) nil)     ; an older card is pc-kepler.lisp's, or nobody's
                        ((string-equal v "rom") :rom) ((string-equal v "boot") :boot)
                        ((string-equal v "ce") :ce) ((string-equal v "bringup") :2d)
                        ((string-equal v "disp") :disp) ((string-equal v "desk") :2d))))
    (when through
      (when (and (not *nv-desk*) (not (and *nvgsp* (string-equal v "desk")))
                 (member (nv-bringup :through through :send-rom (eq through :rom)) '(:2d :disp)))
        (%nv-gr-up)
        (when (string-equal v "desk")
          (%nv-desk-up)                                     ; and what is only there with such a card, in the menu
          (dolist (f '(%nv3-on-desk %t4-stage-on-desk %t4-chat-on-desk)) (when (fboundp f) (funcall f desk dw dh)))))
      (let ((secs (ignore-errors (parse-integer (or (pc-config "nvidia-down") "") :junk-allowed t))))
        (when secs
          (%nv-line "down in ~D s" secs)
          (setq *nv-down-at* (+ (get-internal-real-time) (* secs internal-time-units-per-second)))
          (pushnew '%nv-down-hook *kiln-frame-hooks*))))))

;; after the desk's own setup, as pc-files.lisp's hook
(setq *kiln-desk-setup-hooks* (append (remove '%nv-on-desk *kiln-desk-setup-hooks*) (list '%nv-on-desk)))
