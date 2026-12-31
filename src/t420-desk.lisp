;;;; t420-desk.lisp — loaded AFTER app.lisp: the i386 blit, and the desk's entry point.
;;;;
;;;; app.lisp's %KILN-BLIT-REGION passes the platform the address of the pixel vector's first
;;;; element as a 64-bit heap lays it out (%GC-WORD-OF + 7, 8 bytes a pixel).  On 32-bit x86 a
;;;; word is 4 bytes and the payload is elsewhere, so this replaces it with t420.lisp's
;;;; %T4-COPY: the native row copier (or, with no code area, AREF and MEM-REF).  The framebuffer is
;;;; uncached write-combining memory: written, never read (the pointer's background comes from
;;;; the desk's own framebuffer, t420.lisp).

(in-package :cl-user)

(defvar *t4-ip* nil "The address the network pipeline got at boot (four octets), or why not.")

(defvar *t4-beam-waits* 0 "Blits that waited for the scanout to leave their rows.")

(defvar *t4-beam-line* nil
  "A function of no arguments: the row the display is sending now (negative or past the last row
   between two pictures), or NIL where nothing can say.  Intel's native panel and Kepler cards can.")

(defun %t4-pipe-line () (logand (t4-gpu-reg #x70000) #x1FFF))   ; pipe A's PIPEADSL

(defun %t4-beam-clear (y rows)
  "TEAR-FREE: wait while the display is scanning rows Y .. Y+ROWS-1 (*T4-BEAM-LINE*).  The copy that follows writes a row in a few microseconds and the scanout takes
   20.8 us a line, so a copy begun above or below the beam finishes before the beam reaches what
   it changed: the screen never shows half of a change.  At most a frame (a full-screen copy
   waits for vertical blank)."
  ;; HOW IT WAITS (measured on the T420, 2026-12-14): a scanline read is 88 ns and the clock 149, so
  ;; a bare loop read the scanline ~85 times a line -- 16% of an idle desk's samples.  The line says
  ;; how far the beam has to go: past 52 lines (over a millisecond of scan) the CPU halts until the
  ;; next tick (%T4-IDLE-PAUSE: the PIT's, a millisecond at most, so never past the region), and
  ;; nearer it pauses on a port read (1.1 us, ISA timing) between looks.
  (when *t4-beam-line*
    (let ((end (+ (get-internal-real-time) (floor internal-time-units-per-second 50))) (waited nil))
      (loop
        (let ((line (funcall *t4-beam-line*)))
          (when (or (< line y) (>= line (+ y rows))
                    (>= (get-internal-real-time) end))
            (return))
          (setq waited t)
          (if (> (- (+ y rows) line) 52)
              (%t4-idle-pause)
              (modus-int::io-in-byte #x80))))
      (when waited (incf *t4-beam-waits*)))))

(defun %t4-drawing (y rows)
  "Before drawing on rows Y..+ROWS: wait for the beam to leave them, where drawing is showing."
  (unless *t4-present* (%t4-beam-clear y rows)))

(defun %kiln-blit-region (big k x0 y0 x y w h)
  "Show desk rectangle (X,Y,W,H), already magnified by K into BIG, at screen offset (X0,Y0)."
  (let* ((bw (glass:fb-width big)) (px (glass:fb-pixels big))
         (sx0 (+ x0 (* x k))) (sy0 (+ y0 (* y k)))
         (cols (min (* w k) (- *t4-w* sx0))) (rows (min (* h k) (- *t4-h* sy0))))
    (when (and (> cols 0) (> rows 0))
      (%t4-drawing sy0 rows)
      (%t4-copy px bw (* x k) (* y k) cols rows sx0 sy0)
      (%t4-drawn sx0 sy0 cols rows)
      (%kz-touch sy0 (+ sy0 rows) sx0 (+ sx0 cols)) ; for a remote viewer (t420.lisp)
      ;; the pointer, if the copy went over it
      (when (and *t4-under*
                 (< (- sx0 (* 11 *t4-scale*)) *t4-under-x* (+ sx0 cols))
                 (< (- sy0 (* 16 *t4-scale*)) *t4-under-y* (+ sy0 rows)))
        (%t4-pointer-show)))))

;;; A Y'CBCR DESK (glass :I420), where the image has Media.  Decoded video, a camera and the
;;; remote viewer's video encoder all speak Y'CbCr, so a desk that does too never converts a
;;; picture on its way in: Media copies planes.  The screen (GOP) is X8R8G8B8 only, so what changed
;;; is converted once, here, a row at a time on its way out (glass FB-I420-ROW-XRGB).  What 4:2:0
;;; costs is colour resolution: a coloured 1-pixel line has soft colour edges, its brightness
;;; exact (the Zero's desk has lived with it).  CONFIG.TXT "yuv = yes" turns it on.
(defvar *t4-yuv* nil
  "Make the WHOLE desk :I420 (Y'CbCr), CONFIG.TXT yuv = yes.  Off: a PC's screen is X8R8G8B8, so a
   Y'CbCr desk converts every changed pixel of text and chrome as it is shown, to spare video one
   conversion.  Instead each surface keeps its own format -- Media's window is :I420
   (*KILN-MEDIA-FORMAT*), the rest X8R8G8B8 -- and the compositor converts Media's once, natively
   (%T4-I420-ROW-HOOK).  Every app still draws in either format, for a desk whose screen or encoder
   wants Y'CbCr.")
(defvar *t4-yuv-row* nil "The scratch row an :I420 desk's rows are converted into.")

(defun %t4-yuv-row (n)
  (let ((r *t4-yuv-row*))
    (if (and r (>= (length r) n))
        r
        (setf *t4-yuv-row* (make-array (max n 2048) :element-type '(unsigned-byte 32))))))

(defun %t4-copy-i420 (fb k sx0 sy0 x y w h)
  "Desk rectangle (X,Y,W,H) of :I420 framebuffer FB to the screen at (SX0,SY0), each desk pixel
   K x K screen pixels, clipped to the screen: converted a row at a time, each row copied K times."
  (let* ((fw (glass:fb-width fb)) (fh (glass:fb-height fb))
         (w (min w (- fw x))) (h (min h (- fh y)))
         (cols (min (* w k) (- *t4-w* sx0))))
    (when (and (> cols 0) (> h 0))
      (let ((row (%t4-yuv-row (* w k))))
        (dotimes (r h)
          (glass:fb-i420-row-xrgb fb (+ y r) x w row k)
          (dotimes (j k)
            (let ((sy (+ sy0 (* r k) j)))
              (when (< -1 sy *t4-h*) (%t4-copy row cols 0 0 cols 1 sx0 sy)))))))))

(defun %kiln-show-i420 (fb k x0 y0 x y w h)
  "app.lisp's, for this screen: desk rectangle (X,Y,W,H) of :I420 FB shown at screen offset
   (X0,Y0), magnified K -- as %KILN-BLIT-REGION shows an X8R8G8B8 one."
  (let* ((sx0 (+ x0 (* x k))) (sy0 (+ y0 (* y k)))
         (cols (min (* w k) (- *t4-w* sx0))) (rows (min (* h k) (- *t4-h* sy0))))
    (when (and (> cols 0) (> rows 0))
      (%t4-drawing sy0 rows)
      (%t4-copy-i420 fb k sx0 sy0 x y w h)
      (%t4-drawn sx0 sy0 cols rows)
      (%kz-touch sy0 (+ sy0 rows) sx0 (+ sx0 cols))
      (when (and *t4-under*
                 (< (- sx0 (* 11 *t4-scale*)) *t4-under-x* (+ sx0 cols))
                 (< (- sy0 (* 16 *t4-scale*)) *t4-under-y* (+ sy0 rows)))
        (%t4-pointer-show)))))

(defvar *t4-phase-at* nil "GET-INTERNAL-REAL-TIME of the last %T4-PHASE.")

(defun %t4-dhcp-wait (ms)
  "Poll the NIC for a DHCP reply (BOOTREPLY with the magic cookie) for up to MS by the clock:
   DHCP-PARSE-OFFER's answer (the offered address), or NIL."
  (let* ((state (modus-int::e1000-state-base))
         (end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop
      (when (> (get-internal-real-time) end) (return nil))
      (let ((n (modus.net:nic-receive)))
        (unless (zerop n)
          (let ((buf (modus.net:nic-rx-buf)))
            (when (and (= (mem-ref (+ buf 12) :u8) 8) (= (mem-ref (+ buf 13) :u8) 0)
                       (= (mem-ref (+ buf 23) :u8) 17)
                       (= (logior (ash (mem-ref (+ buf 34) :u8) 8) (mem-ref (+ buf 35) :u8)) 67))
              (modus-int::udp-handle buf 14)
              (let ((d (mem-ref (+ state #x7C) :u32)))
                (when (and (= (mem-ref d :u8) 2) (= (mem-ref (+ d 236) :u8) 99))
                  (let ((ip (modus-int::dhcp-parse-offer)))
                    (unless (zerop ip) (return ip))))))))))))

(defvar *t4-nic-probes* nil
  "Drivers of the desk's own for a wired NIC: functions of nothing that find theirs, bind MODUS.NET's NIC
   functions to it and answer true, or NIL.")
(defvar *t4-wired* nil
  "Whether MODUS.NET's NIC functions are a wired NIC's: PC-WIRED-KEEP (pc-usb-net.lisp) asks for an address
   there once a cable is in, when the start got none.")
(defvar *t4-carrier* nil "A function of nothing for the NIC bound by one of *T4-NIC-PROBES*: whether it has a link.")

(defun %t4-net-up (&optional (total-ms 16000) (window-ms 2000))
  "The network, as the image's RUN-NET-PIPELINE brings it up (state zeroed, BARs, the NIC
   probed, DHCP, the gateway's MAC by ARP), with DHCP's waits by the clock: a DISCOVER sent
   before the link carries is lost, and the image's pipeline then waited ~26 s for nothing
   (its window is a poll count sized for QEMU, and a poll of this NIC takes ~1.85 ms).  The
   address (four octets), or NIL."
  (let ((s (modus-int::e1000-state-base))
        (end (+ (get-internal-real-time) (* total-ms (floor internal-time-units-per-second 1000)))))
    ;; the 8 KB state block zeroed (real RAM is not): 32-bit stores -- a :U64 store is ONE 32-bit
    ;; store on this tower, so the image's 8-byte-stride loop is rewritten for i386 (measured: a copy
    ;; of it left half the block garbage, and the desk hung before its first log flush)
    (dotimes (i 2048) (setf (mem-ref (+ s (* i 4)) :u32) 0))
    (ignore-errors (modus-int::pci-assign-bars))
    (let* ((kernel (not (eql (modus.net:nic-probe) 0)))                ; the kernel's drivers, then the desk's
           ;; a link takes a few seconds; with no cable there is nothing to ask
           (link (and kernel (%t4-carrier-wait 4000)))
           (desk (and (not link) (some (lambda (f) (and (fboundp f) (ignore-errors (funcall f)))) *t4-nic-probes*))))
      (when desk (setq link (%t4-carrier-wait 4000)))
      (setq *t4-wired* (or kernel desk))
      (cond (link (%t4-dhcp-arp end window-ms))
            (*t4-wired* (t4-log "network: no cable") nil)
            (t (t4-log "network: no card this desk has a driver for~{; there is ~A~}" (ignore-errors (%t4-nics)))
               nil)))))

(defun %t4-carrier-p ()
  "Whether the NIC has a link, as far as it can say."
  (cond (*t4-carrier* (funcall *t4-carrier*))
        ;; the kernel's e1000 keeps its registers' address there; its STATUS says link up in bit 1
        ((plusp (mem-ref (modus-int::e1000-state-base) :u32)) (logbitp 1 (modus.net:nic-read-reg 8)))
        (t t)))

(defun %t4-carrier-wait (ms)
  (let ((end (+ (get-internal-real-time) (* ms (floor internal-time-units-per-second 1000)))))
    (loop (when (%t4-carrier-p) (return t))
          (when (> (get-internal-real-time) end) (return nil)))))

(defun %t4-nics ()
  "The network controllers on the PCI bus, for the log: \"vendor:device\" each."
  (loop for (nil nil nil id) in (and (fboundp 'pc-pci-find) (funcall 'pc-pci-find '(#x020000 #x028000)))
        collect (format nil "~(~4,'0X:~4,'0X~)" (logand id #xFFFF) (ash id -16))))

(defun %t4-dhcp-arp (end window-ms)
  "DHCP (DISCOVER / REQUEST, each answer awaited WINDOW-MS by the clock) until the clock passes
   END, then the gateway's MAC by ARP, over whatever MODUS.NET's NIC functions are bound to.
   The address (four octets), or NIL."
  (let ((s (modus-int::e1000-state-base)))
    (loop
      (when (> (get-internal-real-time) end) (return nil))
      (modus-int::dhcp-discover)
      (when (%t4-dhcp-wait window-ms)
        (modus-int::dhcp-request (mem-ref (+ s #x68) :u32) (mem-ref (+ s #x6C) :u32))
        (when (%t4-dhcp-wait window-ms)
          (let ((ip (mem-ref (+ s #x68) :u32)))
            (setf (mem-ref (+ s #x18) :u8) (logand (ash ip -24) #xFF)
                  (mem-ref (+ s #x19) :u8) (logand (ash ip -16) #xFF)
                  (mem-ref (+ s #x1A) :u8) (logand (ash ip -8) #xFF)
                  (mem-ref (+ s #x1B) :u8) (logand ip #xFF)
                  (mem-ref (+ s #x60) :u32) 3))
          ;; the gateway's MAC (every packet goes to it): NET-RECEIVE keeps an ARP reply's
          (modus-int::arp-request (mem-ref (+ s #x1C) :u32))
          (let ((arp-end (+ (get-internal-real-time) (floor internal-time-units-per-second 2))))
            (loop (modus-int::net-receive)
                  (when (or (plusp (mem-ref (+ s #x28) :u8)) (plusp (mem-ref (+ s #x29) :u8))
                            (> (get-internal-real-time) arp-end))
                    (return))))
          (return (list (mem-ref (+ s #x18) :u8) (mem-ref (+ s #x19) :u8)
                        (mem-ref (+ s #x1A) :u8) (mem-ref (+ s #x1B) :u8))))))))

(defun %t4-phase (name)
  "Log NAME with the clock (ms) and the time since the previous phase: the desk's start, profiled."
  ;; a boot square (t420-x64.lisp) -- not for the phase logged after the desk's first frame,
  ;; whose square would stay on the desk
  (when (and (fboundp '%t4-boot-square) (not (search "desk up" name))) (funcall '%t4-boot-square))
  (let* ((now (get-internal-real-time)) (ms (floor internal-time-units-per-second 1000)))
    (t4-log "phase ~A at ~D ms (+~D)" name (floor now ms) (if *t4-phase-at* (floor (- now *t4-phase-at*) ms) 0))
    (setq *t4-phase-at* now)))

(defun %t4-gen-gc-start ()
  "Tenure the restored core (GC-TENURE) and say how it went, as a string."
  (cond ((not (fboundp 'gc-tenure)) "plain (this modus has no GC-TENURE)")
        ((modus-int::%gc-old-space-p) "generational (already)")
        (t (handler-case
               (let ((r (gc-tenure)))
                 (format nil "generational: old ~D MB, young 2 x ~D MB"
                         (floor (- (second r) (first r)) 1048576) (floor (third r) 1048576)))
             (error (e) (format nil "plain (tenure refused: ~A)" e))))))

;;; A major collection begins with moving all that is young into the old space.  Without room for that there
;;; is never one again: the old space stays full of what nobody uses, and the heap is.  The collector asks for
;;; one when 4 MB are left, or twice what the last collection kept, and a few large files read at once are more.
(defvar *t4-gc-majors* nil "How many major collections there had been when the reserve was set last.")
(defun %t4-gen-gc-keep ()
  "An idle hook: a major collection is due when half of what the last one left free is used up."
  (let ((majors (modus-int::%gc-gen-meta-ref 5)))
    (unless (eql majors *t4-gc-majors*)
      (setq *t4-gc-majors* majors)
      (when (modus-int::%gc-gen-meta)
        (gc-gen-reserve 0)
        (gc-gen-reserve (max (modus-int::%gc-gen-meta-ref 8) (min (floor (modus-int::%gc-old-room) 2) (floor (modus-int::%gc-gen-meta-ref 1) 2))))))))
(defvar *t4-mouse-retry-at* nil
  "When (internal real times) the idle loop tries the PS/2 keyboard and mouse again, while one has not answered.")

(defun %t4-mouse-retry ()
  "An idle hook: the 8042's init at the next time in *T4-MOUSE-RETRY-AT*, until both answer.
   A try that gets no answer holds the desk a few seconds (the 8042's waits), so there are few."
  (when *t4-mouse-retry-at*
    (cond ((and *t4-mouse-ok* *t4-kbd-ok*) (setq *t4-mouse-retry-at* nil))
          ((>= (get-internal-real-time) (first *t4-mouse-retry-at*))
           (pop *t4-mouse-retry-at*)
           (ignore-errors (%t4-mouse-init))
           (t4-log "kiln t420: ps/2 from the idle loop: ~A" (%t4-ps2-said))
           (t4-log-flush)))))

(defvar *t4-nvidia* t "Take an NVIDIA card (pc-kepler-desk.lisp) to its monitor's own size?  CONFIG.TXT: nvidia = no.")
(defvar *t4-clock-retry-at* '(10 60 300 1800) "Seconds after the start to ask for the time again.")
(defun %t4-clock-retry ()
  "An idle hook: a desk whose clock no server has set asks again, a few times."
  (when (and *t4-clock-retry-at*
             (>= (get-internal-real-time) (* (first *t4-clock-retry-at*) internal-time-units-per-second)))
    (cond ((or (eq *t4-clock-source* :sntp) (null *t4-ntp-server*)) (setq *t4-clock-retry-at* nil))
          ((not (integerp (first *t4-ip*))) (pop *t4-clock-retry-at*))
          (t (pop *t4-clock-retry-at*) (t4-set-clock t)))))

(defun %t4-net-idle ()
  "An idle hook: what the wired NIC received, through the stack -- ARP and ping answered, and no ring left
   to fill up while nothing here has asked for a frame."
  (if (fboundp 'modus-int::net-pump)
      (funcall 'modus-int::net-pump 16)
      (dotimes (i 16) (when (zerop (modus-int::net-receive)) (return)))))

(defun %t4-media-p ()
  "Whether this image has warp's media player (not only t420.lisp's stand-in packages)."
  (let ((mk (and (find-package "WARP-MEDIA") (find-symbol "MAKE-LIBRARY" "WARP-MEDIA"))))
    (and mk (fboundp mk) t)))

(defun kiln-t420-main (&key max-w max-h)
  "The desk on this PC's screen, until Ctrl-Alt-Del.  MAX-W / MAX-H bound the VBE mode.
   Answers :NO-VBE where there is no VBE (QEMU's -kernel boot has no BIOS shim)."
  ;; THE NETWORK FIRST, before the screen and the 8042 are touched: the T420's 82579 shares its
  ;; PHY with the management engine, which parks it when no driver claims it -- run minutes
  ;; after boot (from the desk's Terminal), the pipeline found a PHY reading all zeros over MDIO
  ;; and no link; run at boot, as the r-t420n image did, it got DHCP.  No cable: the desk comes
  ;; up once DHCP's tries run out.
  (%t4-console-to-log t)                 ; the console ring on: the pipeline's own messages
  (setq *t4-8042* :unknown *t4-8042-cfg* nil)              ; asked again on this machine (t420.lisp)
  (%t4-phase "start")
  (when (fboundp 'pc-memmap-log) (ignore-errors (funcall 'pc-memmap-log)))   ; t420-x64.lisp
  ;; the boot card's CONFIG.TXT (pc-files.lisp): before the clock, which it can set the zone of
  (when (fboundp 'pc-files-config)
    (handler-case (funcall 'pc-files-config) (error (e) (t4-log "card: ~A" e))))
  (ignore-errors (t4-cmd-baseline))      ; commands written from now on run (t420.lisp)
  (%t4-phase "command baseline")
  (let ((ip (handler-case
                (or (%t4-net-up) (list :no-dhcp))
              (error (e) (list :error (princ-to-string e))))))
    (setf *t4-ip* ip)
    (%t4-phase "network")
    (t4-log "kiln t420: network ~S" ip)
    ;; the date: SNTP with an address, the CMOS clock without (t420.lisp)
    (t4-set-clock (and (integerp (first ip)) (plusp (first ip))))
    (%t4-phase "clock"))
  ;; this boot's randomness (t420-entropy.lisp: the disk's seed and timing jitter; no RDRAND
  ;; on a Sandy Bridge), before anything asks natrium for a key
  (when (fboundp 't4-entropy-boot)
    (handler-case (t4-entropy-boot)
      (error (e) (t4-log "entropy: ~A" e))))
  (%t4-phase "entropy")
  (unless (%t4-screen-up max-w max-h)
    (return-from kiln-t420-main :no-vbe))
  (%t4-phase "screen")
  (t4-gpu-dump "bios")
  (%t4-phase "gpu dump")
  (let ((native (and *t4-native* (%t4-native-panel))))
    (setf *t4-native-on* (and native t) *t4-beam-line* (and native '%t4-pipe-line))
    (t4-log "kiln t420: screen ~Dx~D~:[ (VBE)~; (native, the panel fitter off)~]" *t4-w* *t4-h* native))
  ;; a card whose firmware left a small picture scaled up: the monitor's own size (pc-kepler-desk.lisp)
  (when (and *t4-nvidia* (fboundp 'nvk-screen))
    (let ((s (handler-case (funcall 'nvk-screen) (error (c) (t4-log "nv: ~A" c) nil))))
      (when s
        (destructuring-bind (base w h pitch) s
          (setf *t4-base* base *t4-w* w *t4-h* h *t4-pitch* pitch
                ;; the stub's words, for its console and the crash report
                (mem-ref #x1B000 :u64) base (mem-ref #x1B008 :u32) (floor pitch 4)
                (mem-ref #x1B024 :u32) w (mem-ref #x1B028 :u32) h
                (mem-ref #x1B0D0 :u32) (floor pitch 4)))      ; the row as it measured GOP's: the report goes by this
        (t4-log "kiln t420: screen ~Dx~D (the NVIDIA card's own mode)" *t4-w* *t4-h*))))
  ;; ... or one its own firmware runs (pc-nv-run.lisp): the screen is then ordinary memory, copied to the card
  (let ((s (and *t4-nvidia* (fboundp 'nvr-screen)
                (handler-case (funcall 'nvr-screen) (error (c) (t4-log "nv: ~A" c) nil)))))
    (when s
      (destructuring-bind (base w h pitch) s
        (setf (mem-ref #x1B000 :u64) base (mem-ref #x1B008 :u32) (floor pitch 4)
              (mem-ref #x1B024 :u32) w (mem-ref #x1B028 :u32) h (mem-ref #x1B0D0 :u32) (floor pitch 4)))
      (t4-log "kiln t420: screen ~Dx~D (the NVIDIA card's, through its firmware)" *t4-w* *t4-h*))
    (%t4-phase "native panel")
    (unless s
      (setf *t4-wc-pages* (%t4-write-combining))
      (t4-log "kiln t420: screen write-combining (~D pages)" *t4-wc-pages*)))
  (%t4-phase "write-combining")
  (%t4-mouse-init)
  (when (%t4-8042-p) (t4-log "kiln t420: ps/2: ~A" (%t4-ps2-said)))
  (%t4-phase "ps/2 mouse")
  ;; USB keyboards and mice.  xHCI's first (pc-xhci.lisp; a newer PC's only USB): on some of Intel's
  ;; chipsets it takes ports the firmware had left to EHCI
  (when (fboundp 'px-start)
    (t4-log "kiln t420: xhci ~A" (handler-case (funcall 'px-start) (error (c) (princ-to-string c)))))
  ;; ... and the EHCI controllers the BIOS does not boot from (t420-usb.lisp)
  (when (fboundp 't4-usb-start)
    (t4-log "kiln t420: usb ~A" (handler-case (funcall 't4-usb-start) (error (c) (princ-to-string c)))))
  ;; a laptop's touchpad on I2C (pc-i2c-hid.lisp)
  (when (fboundp 'pc-i2c-hid-start)
    (handler-case (funcall 'pc-i2c-hid-start) (error (c) (t4-log "touchpad: ~A" c))))
  (%t4-phase "usb")
  ;; the boot disk, from the BIOS (t420-usb-disk.lisp): its USB code then goes quiet in SMM, as it
  ;; does under Linux, instead of re-arming the other controller's SMIs
  (when (fboundp 't4d-take)
    (t4-log "kiln t420: disk ~A" (handler-case (if (funcall 't4d-take) "ours" "the BIOS's")
                                    (error (c) (princ-to-string c)))))
  (%t4-phase "disk")
  ;; the data volume beside it (t420-data.lisp): test files and settings that are in no build,
  ;; mounted as the desk's file system -- "/" for OPEN, LOAD, DIRECTORY and Files
  (when (fboundp 't4-data-mount)
    (let ((mounted (or (ignore-errors (funcall 't4-data-mount))
                       ;; none: an empty one in memory (t420-data.lisp)
                       (handler-case (progn (funcall 't4-data-open-ram) (funcall 't4-data-mount))
                         (error (e) (t4-log "kiln t420: no volume in memory: ~A" e) nil)))))
      (t4-log "kiln t420: data volume ~A~:[~;, mounted at /~]" (ignore-errors (funcall 't4-data-status))
              mounted)))
  (when (fboundp 'pc-volumes-mount) (funcall 'pc-volumes-mount))       ; and other partitions of the boot disk
  (when (fboundp 't4-remote-boot) (ignore-errors (funcall 't4-remote-boot)))   ; on or off: t420-remote.lisp
  ;; THE PS/2 MOUSE AGAIN, now the BIOS's USB code is quiet: the TrackPoint did not answer at the
  ;; "ps/2 mouse" phase above (17 s of retries) while the BIOS still emulated an 8042 for its USB
  ;; keyboards from SMM, and its config byte came back as the BIOS's (aux clock off, IRQs on).  The
  ;; same init after the disk phase answered in 36 ms (2026-12-18).
  (when (and (%t4-8042-p) (not (and *t4-mouse-ok* *t4-kbd-ok*)))
    (ignore-errors (%t4-mouse-init))
    (t4-log "kiln t420: ps/2 again: ~A" (%t4-ps2-said)))
  ;; ...and again from the idle loop: on 2026-12-18 neither try at boot answered, and the same
  ;; call from the command channel, 215 s after the start, did at once
  (when (and (%t4-8042-p) (not (and *t4-mouse-ok* *t4-kbd-ok*)))
    (let ((now (get-internal-real-time)))
      (setq *t4-mouse-retry-at*
            (mapcar (lambda (s) (+ now (* s internal-time-units-per-second))) '(15 45 120))))
    (pushnew '%t4-mouse-retry *t4-idle-hooks*))
  (when *t4-ntp-server* (pushnew '%t4-clock-retry *t4-idle-hooks*))
  (when (and (fboundp 'gc-gen-reserve) (modus-int::%gc-old-space-p)) (pushnew '%t4-gen-gc-keep *t4-idle-hooks*))
  (when (fboundp '%t4-fault-watch) (pushnew '%t4-fault-watch *t4-idle-hooks*))   ; x64
  (when (fboundp 't4-ssh-tick) (pushnew 't4-ssh-tick *t4-idle-hooks*))   ; SSH, updates (pc-update.lisp)
  (when (and *t4-wired* (integerp (first *t4-ip*))) (pushnew '%t4-net-idle *t4-idle-hooks*))
  ;; a USB Ethernet adapter, kept open from the idle loop (pc-usb-net.lisp); the stack moves to it
  ;; only when the wired NIC got no address
  (when (fboundp 'pc-usb-net-keep)
    (setf (symbol-value '*pun-keep-ip*) (not (integerp (first *t4-ip*))))
    (pushnew 'pc-usb-net-keep *t4-idle-hooks*)
    (when (and *t4-wired* (not (integerp (first *t4-ip*)))) (pushnew 'pc-wired-keep *t4-idle-hooks*)))
  (when (fboundp '%t4-screen-scale)
    (setf *t4-scale* (handler-case (funcall '%t4-screen-scale) (error () 1))))
  (setf *t4-px* (floor *t4-w* 2) *t4-py* (floor *t4-h* 2))
  ;; a monitor on DVI or HDMI shows the desk as well (t420-dvi.lisp)
  (when (fboundp 't4-dvi-start)
    (handler-case (funcall 't4-dvi-start) (error (c) (t4-log "monitor: ~A" c)))
    (%t4-phase "monitor"))
  ;; the hardware cursor (t420-gpu.lisp), where there is an Intel display engine: the pointer
  ;; is then a plane the display blends, not pixels written into the screen and put back
  (when (and (fboundp 't4g-cursor-on) *t4-native-on*
             (ignore-errors (funcall 't4g-cursor-on *t4-px* *t4-py*)))
    (setf *t4-hw-pointer* (symbol-function 't4g-cursor-move))
    (t4-log "kiln t420: hardware cursor")
    ;; the blitter (t420-gpu.lisp): window moves copied on the screen by the GPU.  Only with the
    ;; hardware cursor -- a pointer drawn into the screen would be copied along with the window
    (if (ignore-errors (funcall 't4g-blitter-start))
        (progn (setf *kiln-show-move* (symbol-function 't4g-show-move))
               (t4-log "kiln t420: blitter ring running; window moves on the GPU"))
        (t4-log "kiln t420: no blitter")))
  ;; ... and a Kepler card's (pc-kepler-present.lisp), when the screen is ours
  (when (and (fboundp 'nvk-desk-up) (symbol-value '*nvk-screen*))
    (t4-log "nv: ~A" (handler-case (funcall 'nvk-desk-up) (error (c) c))))
  ;; ... and a card's that its own firmware runs (pc-nv-disp.lisp), where CONFIG.TXT has nvidia-pointer = card:
  ;; the RTX 4060 refuses it (Xid 56, invalid state 43 at the update that enables it, as it does an output LUT
  ;; with 41; a mode set of our own, other bounds, sizes and context DMAs changed nothing).  Drawn, it is cheap
  (when (and (fboundp 'nv-pointer-up) (symbol-value '*nv-desk*) (fboundp 'pc-config) (equal (funcall 'pc-config "nvidia-pointer") "card"))
    (t4-log "nv: ~A" (handler-case (progn (funcall 'nv-pointer-up *t4-px* *t4-py* *t4-scale*)
                                          (%t4-pointer-hide)
                                          (setf *t4-hw-pointer* 'nv-pointer-move)
                                          "hardware pointer")
                       (error (c) c))))
  (%t4-phase "cursor and blitter")
  ;; ... and its PEAS: installed before the tenure below, so what they bring is old space too
  (when (and (fboundp 'pc-files-peas) (fboundp 'pea-install-in-memory))
    (handler-case (funcall 'pc-files-peas) (serious-condition (e) (t4-log "card: peas: ~A" e))))
  (%t4-phase "card")
  ;; ... and the last update taken (pc-live.lisp), which outlives a restart
  (when (fboundp 'pc-live-boot)
    (handler-case (funcall 'pc-live-boot) (serious-condition (e) (t4-log "updates: ~A" e)))
    (%t4-phase "updates"))
  ;; GENERATIONAL GC (modus docs/generational-gc.md), where the image was built with it
  ;; (MODUS_X64_GEN=1): the restored core -- fonts, glyph caches, the desk's code and tables,
  ;; most of the heap -- becomes the OLD space, so a collection copies only what is young
  ;; instead of every live byte.  Once, here, as the Pi board does (zero.lisp KZ-GEN-GC-START).
  (t4-log "kiln t420: gc ~A" (%t4-gen-gc-start))
  (%t4-phase "gc")
  (t4-log "kiln t420: desk ~Dx~D, mouse ~:[off~;on~]" *t4-w* *t4-h* *t4-mouse-ok*)
  (t4-log-flush)
  (unwind-protect
       (progn
         ;; glass.wm where the image has it (app.lisp %KILN-MAKE-DESK): a laptop's screen and
         ;; mouse, so desktop density (1x OPEN LOOK, not the phone's touch-sized 2x), and no
         ;; wireframe drags -- they are for a link that falls behind, and this screen is local
         (setq *kiln-wm-scale* 1)
         (let ((s (and (find-package "GLASS.WM") (find-symbol "*DRAG-ADAPTIVE*" "GLASS.WM"))))
           (when s (setf (symbol-value s) nil)))
         ;; MEDIA where the image has warp's player (kiln t420 installs warp-media/glass with the
         ;; desk; t420.lisp's stand-in packages have no functions): glass's Media -- Music, Pictures,
         ;; Documents -- over the data volume, /Media/ when there is one
         (let ((media (%t4-media-p)))
           (when media (unless (t4-data-mounted-p) (ignore-errors (t4-data-mount))))
           ;; Media's pictures kept as planes, into an :I420 window the compositor converts once
           ;; (natively on x64: t420-x64.lisp's hook); the whole desk in Y'CbCr only with *T4-YUV*
           (let* ((yuv (and media *t4-yuv*))
                  (glass:*default-fb-format* (if yuv :i420 glass:*default-fb-format*))
                  (*kiln-media-format* (and media :i420)))
             (when media
               (setf (symbol-value (find-symbol "*FRAME-FORMAT*" "WARP-MEDIA")) :i420)
               (when (fboundp '%t4-i420-row-hook)
                 (setf glass:*i420-row-xrgb-hook* '%t4-i420-row-hook))
               ;; the film itself on the GPU's sprite plane, where there is one (t420-x64.lisp)
               (when (and (fboundp 't4p-install) (funcall 't4p-install))
                 (t4-log "kiln t420: Media's video on the sprite plane")))
             (t4-log "kiln t420: desk ~:[X8R8G8B8, Media's window Y'CbCr~;Y'CbCr (:I420)~]" yuv)
             (kiln-app-main :top 0 :bottom 0 :media media
                            :media-dir (and media (if (ignore-errors (probe-file "/Media/")) "/Media/" "/"))))))
    (%t4-console-to-log nil)
    (%t4-screen-down)))

;;; --- the desk to a remote viewer ---------------------------------------------------------------
;;; zero-rfbs.lisp's *SCREEN* for this desk: its framebuffer, not the screen -- the screen is
;;; uncached memory (a read is slow) and carries the drawn pointer, which a viewer draws itself.

(defvar *t4-rfb-fb* nil
  "The desk's framebuffer as of the server's last look at the geometry, which it takes before
   every update: %T4-DESK-FB is 20 us a call (the desk's slot, generically), and a call per row
   was 15 of the 18 ms a full frame took to copy.")

(defun %t4-rfb-geometry ()
  (let ((fb (setf *t4-rfb-fb* (%t4-desk-fb))))
    (values nil nil (glass:fb-width fb) (glass:fb-height fb))))

(defun %t4-rfb-copy-row (y address bytes)
  "Desk row Y to raw memory at ADDRESS (BYTES long), as 32-bit B,G,R,X."
  (let* ((fb (or *t4-rfb-fb* (setf *t4-rfb-fb* (%t4-desk-fb)))) (w (glass:fb-width fb)))
    (when (< y (glass:fb-height fb))
      (let ((n (min w (floor bytes 4))))
        (if (eq (glass:fb-format fb) :i420)
            (let ((row (%t4-yuv-row n)))
              (glass:fb-i420-row-xrgb fb y 0 n row)
              (%t4-row-to row n 0 n address))
            (%t4-row-to (glass:fb-pixels fb) w y n address))))))

(defun t4-rfb-screen ()
  "This desk, as zero-rfbs.lisp's *SCREEN*."
  (list :geometry '%t4-rfb-geometry :copy-row '%t4-rfb-copy-row :row-diff '%t4-row-diff))

