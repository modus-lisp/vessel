;;; pc-nv-disp.lisp -- the display through GSP-RM: outputs, EDID, a framebuffer of our own, modes
;;;
;;; GSP-RM knows the connectors, reads EDIDs, assigns SORs, trains links and runs the mode-set
;;; supervisor; the CPU fills the display channels' pushbuffers itself.  NVDisplay on a GA102 is
;;; class C670: a core channel (C67D: heads, rasters, SORs, who owns each window) and window
;;; channels (C67E: the surface shown).  Methods go to a channel's assembly state; UPDATE makes
;;; them what is shown, at vertical blank, together with the channels it is interlocked with.
;;; Buffers are named by context DMAs, found through a hash table in the display's instance memory.
;;;
;;; NV-DISP-UP       asks: heads, outputs, EDIDs, which head the firmware lit.  Changes nothing.
;;; NV-DISP-SHOW     puts a surface on the lit head keeping the firmware's raster and link (the
;;;                  head scales it to the panel), or sets a MODE from the EDID.
;;; NV-DISP-FLIP     another surface of the same size, at the next vertical blank.
;;; NV-DESK-START    the desk on it: draw in system memory, copy to the back buffer, flip.
;;; NV-DISP-DOWN     the firmware's console back, everything freed.
;;;
;;; Follows nouveau (nvkm/subdev/gsp/rm/r535 + r570 disp.c, dispnv50) and NVIDIA's nvkms, class
;;; headers and controls from open-gpu-kernel-modules 570.144.

(defvar *nvrd* nil "The display: a plist, from NV-DISP-UP.")

(defconstant +nvd-common+ #x00730000)
(defconstant +nvd-root+ #xC6700000)
(defun nv-ada-p () "An Ada card (RTX 40)?  Its display is class C770 with a core channel C77D; its windows are Ampere's (nouveau, ad10x.c)."
  (= #x19 (ash (getf *nv* :chipset 0) -4)))
(defconstant +nvd-sync+ #xF0000000 "The handle of each channel's context DMA for the notifier page.")
(defconstant +nvrd-vram+ #xF0000001 "... and for all of video memory.")

(defun %nvd-get (k) (getf *nvrd* k))

(defun %nvd-ctl (cmd size &rest fields)
  "A control on the display-common object: the params RM returns."
  (nv-rm-control (getf *nvc* :client) +nvd-common+ cmd (apply #'%nvc-params size fields)))

(defun %nvd-internal (cmd size &rest fields)
  "A control on GSP-RM's own subdevice."
  (destructuring-bind (client device subdevice) (getf (getf *nvc* :static) :internal)
    (declare (ignore device))
    (nv-rm-control client subdevice cmd (apply #'%nvc-params size fields))))

;;; ------------------------------------------------------------------
;;; EDID

(defparameter *nv-vics*
  ;; vic w h hfp hsw hbp vfp vsw vbp Hz(pixel clock) positive-syncs
  '((1 640 480 16 96 48 10 2 33 25175000 nil) (4 1280 720 110 40 220 5 5 20 74250000 t)
    (16 1920 1080 88 44 148 4 5 36 148500000 t) (31 1920 1080 528 44 148 4 5 36 148500000 t)
    (95 3840 2160 176 88 296 8 10 72 297000000 t) (97 3840 2160 176 88 296 8 10 72 594000000 t))
  "CTA-861 timings worth having by number.")

(defun %nvd-mode (w h hfp hsw hbp vfp vsw vbp hz hpos vpos &optional vic)
  (list :w w :h h :hfp hfp :hsw hsw :hbp hbp :vfp vfp :vsw vsw :vbp vbp :hz hz :hpos hpos :vpos vpos
        :vic (or vic
                 (first (find-if (lambda (v) (and (= (second v) w) (= (third v) h) (= (nth 9 v) hz) (= (fourth v) hfp)))
                                 *nv-vics*))
                 0)))

(defun nv-mode-refresh (m)
  "The mode's refresh rate, in hundredths of a hertz."
  (round (* 100 (getf m :hz)) (* (+ (getf m :w) (getf m :hfp) (getf m :hsw) (getf m :hbp))
                                 (+ (getf m :h) (getf m :vfp) (getf m :vsw) (getf m :vbp)))))

(defun nv-mode-name (m)
  (multiple-value-bind (i f) (floor (nv-mode-refresh m) 100)
    (format nil "~Dx~D@~D.~2,'0D" (getf m :w) (getf m :h) i f)))

(defun %nvd-dtd (e o)
  "The detailed timing at O of EDID E, or NIL when it is a descriptor or interlaced."
  (let ((khz (* 10 (%nvf-u16 e o))) (b (lambda (i) (aref e (+ o i)))))
    (flet ((b (i) (funcall b i)))
      (when (and (plusp khz) (not (logbitp 7 (b 17))))
        (let* ((w (logior (b 2) (ash (ash (b 4) -4) 8))) (hbl (logior (b 3) (ash (logand (b 4) 15) 8)))
               (h (logior (b 5) (ash (ash (b 7) -4) 8))) (vbl (logior (b 6) (ash (logand (b 7) 15) 8)))
               (hfp (logior (b 8) (ash (ldb (byte 2 6) (b 11)) 8))) (hsw (logior (b 9) (ash (ldb (byte 2 4) (b 11)) 8)))
               (vfp (logior (ash (b 10) -4) (ash (ldb (byte 2 2) (b 11)) 4)))
               (vsw (logior (logand (b 10) 15) (ash (ldb (byte 2 0) (b 11)) 4)))
               (sep (= (ldb (byte 2 3) (b 17)) 3)))        ; digital separate syncs
          (when (and (plusp w) (plusp h) (> hbl (+ hfp hsw)) (> vbl (+ vfp vsw)))
            (%nvd-mode w h hfp hsw (- hbl hfp hsw) vfp vsw (- vbl vfp vsw) (* 1000 khz)
                       (and sep (logbitp 1 (b 17))) (and sep (logbitp 2 (b 17))))))))))

(defun nv-edid-parse (e)
  "EDID E: (:name :modes (preferred first) :hdmi :scdc :max-tmds MHz), or NIL when it is not one."
  (when (and (>= (length e) 128) (zerop (aref e 0)) (= (aref e 1) #xFF) (= (aref e 6) #xFF)
             (zerop (logand #xFF (loop for i below 128 sum (aref e i)))))
    (let ((modes '()) (name nil) (hdmi nil) (scdc nil) (tmds 165))
      (flet ((add (m)
               (when (and m (not (find-if (lambda (x) (and (= (getf x :w) (getf m :w)) (= (getf x :h) (getf m :h))
                                                           (= (nv-mode-refresh x) (nv-mode-refresh m))))
                                          modes)))
                 (setq modes (append modes (list m))))))
        (loop for o from 54 to 108 by 18
              do (cond ((plusp (%nvf-u16 e o)) (add (%nvd-dtd e o)))
                       ((= (aref e (+ o 3)) #xFC)
                        (setq name (string-trim " " (map 'string #'code-char
                                                         (loop for i from 5 below 18 for c = (aref e (+ o i))
                                                               until (= c 10) collect c)))))))
        (loop for x from 128 below (min (length e) (* 128 (+ 1 (aref e 126)))) by 128
              when (and (<= (+ x 128) (length e)) (= (aref e x) 2)
                        (zerop (logand #xFF (loop for i below 128 sum (aref e (+ x i))))))
                do (let ((dtds (aref e (+ x 2))) (vics '()))
                     (loop with p = (+ x 4)
                           while (< p (+ x (min dtds 127)))
                           do (let* ((tag (ash (aref e p) -5)) (n (logand (aref e p) 31))
                                     (oui (and (= tag 3) (>= n 3)
                                               (logior (aref e (+ p 1)) (ash (aref e (+ p 2)) 8) (ash (aref e (+ p 3)) 16)))))
                                (cond ((= tag 2)
                                       (loop for i from 1 to n
                                             do (let ((v (aref e (+ p i))))
                                                  (push (if (<= 129 v 192) (logand v 127) v) vics))))
                                      ((eql oui #x000C03)
                                       (setq hdmi t)
                                       (when (>= n 7) (setq tmds (max tmds (* 5 (aref e (+ p 7)))))))
                                      ((eql oui #xC45DD8)
                                       (when (>= n 5) (setq tmds (max tmds (* 5 (aref e (+ p 5))))))
                                       (when (>= n 6) (setq scdc (logbitp 7 (aref e (+ p 6)))))))
                                (incf p (+ 1 n))))
                     (when (>= dtds 4)
                       (loop for o from (+ x dtds) to (+ x 109) by 18
                             while (plusp (%nvf-u16 e o)) do (add (%nvd-dtd e o))))
                     (dolist (v (reverse vics))
                       (let ((r (assoc v *nv-vics*)))
                         (when r
                           (destructuring-bind (vic w h hfp hsw hbp vfp vsw vbp hz pos) r
                             (add (%nvd-mode w h hfp hsw hbp vfp vsw vbp hz pos pos vic)))))))))
      (list :name name :modes (remove-if (lambda (m) (> (getf m :hz) (* tmds 1000000))) modes)
            :hdmi hdmi :scdc scdc :max-tmds tmds))))

;;; ------------------------------------------------------------------
;;; The questions: nothing here changes what is shown

(defun %nvd-output (id)
  "The output with display ID bit ID."
  (let* ((or-info (%nvd-ctl #x73028B #x38 (list 4 id)))
         (conn (%nvd-ctl #x730250 #x48 (list 4 id)))
         (connected (plusp (logand id (%nvf-u32 (%nvd-ctl #x730108 #x10 (list 8 id)) 8))))
         (edid (and connected
                    (handler-case
                        (let* ((p (%nvd-ctl #x730245 #x810 (list 4 id))) (n (min 2048 (%nvf-u32 p 8))))
                          (subseq p #x10 (+ #x10 n)))
                      (error (e) (%nv-say "display ~X: EDID: ~A" id e) nil)))))
    (list :id id :sor (%nvf-u32 or-info 8) :or-type (%nvf-u32 or-info #xC) :protocol (%nvf-u32 or-info #x10)
          :lit-by-vbios (aref or-info #x30)
          :connector (%nvf-u32 conn #x14) :connector-type (%nvf-u32 conn #x18)
          :connected connected :edid edid :panel (and edid (nv-edid-parse edid)))))

(defun nv-disp-up ()
  "After NV-CE-UP: hand GSP-RM the display's instance memory, then ask it what there is.  *NVD*."
  (unless *nvc* (error "nv: the RM objects are not up (NV-CE-UP)"))
  (let* ((client (getf *nvc* :client)) (device #xDE1D0000)
         (inst (nv-vram-alloc #x10000 #x10000)))
    (setq *nvrd* (list :inst inst :inst-next #x2000 :console (nv-console-state)))
    (%nvd-internal #x20800A49 #x18 (list 0 inst 8) (list 8 #x10000 8) (list #x10 2) (list #x14 2))
    (nv-rm-alloc client device +nvd-common+ #x73 (%nvc-octets 0))
    (setf (getf *nvrd* :common) t)
    (let ((static (%nvd-internal #x20800A01 #x24)))
      (setf (getf *nvrd* :window-mask) (%nvf-u32 static 4)))
    (%nvd-internal #x20800AC6 #x1008 (list 0 #x56))          ; no ACPI backlight: NOT_SUPPORTED
    (%nvd-ctl #x731365 4)                                    ; DisplayPort by hand
    (let ((heads (%nvf-u32 (%nvd-ctl #x730102 #xC) 8))
          (mask (%nvf-u32 (%nvd-ctl #x730107 #xC) 4)))
      (setf (getf *nvrd* :heads) heads
            (getf *nvrd* :head-mask) (%nvf-u32 (%nvd-ctl #x730287 8) 4)
            (getf *nvrd* :outputs) (loop for b below 32 when (logbitp b mask) collect (%nvd-output (ash 1 b))))
      (nv-disp-read-active))
    *nvrd*))

(defun nv-disp-read-active ()
  "The heads that are lit: ((head . display-id) ...)."
  (setf (getf *nvrd* :active)
        (loop for h below (%nvd-get :heads)
              for id = (%nvf-u32 (%nvd-ctl #x73010C #x10 (list 4 h)) #xC)
              when (plusp id) collect (cons h id))))

(defun %nvd-connector-name (type)
  (case type (#x61 "HDMI") (#x63 "mini HDMI") (#x46 "DisplayPort") (#x48 "mini DisplayPort") (#x30 "DVI-I")
    (#x31 "DVI-D") (t (format nil "connector type ~X" type))))

(defun nv-disp-report ()
  "What NV-DISP-UP found, a string a line."
  (append
   (list (format nil "~D heads, windows ~X; lit: ~:[none~;~:*~{~A~^, ~}~]" (%nvd-get :heads) (%nvd-get :window-mask)
                 (loop for (h . id) in (%nvd-get :active) collect (format nil "head ~D on display ~X" h id))))
   (loop for o in (%nvd-get :outputs)
         collect (let ((p (getf o :panel)))
                   (format nil "display ~X: ~A ~D, SOR ~D protocol ~D~:[, nothing on it~;~]~@[: ~A~]"
                           (getf o :id) (%nvd-connector-name (getf o :connector-type)) (getf o :connector) (getf o :sor)
                           (getf o :protocol) (getf o :connected)
                           (and p (format nil "~A~:[~; HDMI~]~:[~; SCDC~], TMDS to ~D MHz; ~{~A~^ ~}" (getf p :name)
                                          (getf p :hdmi) (getf p :scdc) (getf p :max-tmds)
                                          (mapcar #'nv-mode-name (getf p :modes)))))))))

;;; ------------------------------------------------------------------
;;; Channels: #(name chid user-area pushbuffer put exception-found-there)

(defun %nvd-chan-chid (c) (svref c 1))
(defun %nvd-chan-user (c) (svref c 2))

(defun %nvd-ctxdma (chan handle target start limit)
  "Name [START, LIMIT] of memory TARGET (1 VRAM, 3 system memory, snooped) HANDLE for CHAN: a
24-byte object in instance memory, and its entry in the hash table at instance memory's start."
  (let* ((inst (%nvd-get :inst)) (off (%nvd-get :inst-next)) (o (+ inst off)) (chid (%nvd-chan-chid chan))
         (client (logand (getf *nvc* :client) #x3FFF))
         ;; the engine's hash (instmemHashFunc_v03_00) takes the client in too; an entry elsewhere is
         ;; not found, and nothing says so: the notifier just stays empty
         (slot (logand #x3FF (logxor handle (ash handle -10) (ash handle -20)
                                     (logior (ash (logand client #xFF) 2) (ash handle -30))
                                     (logior (ash (logand chid 15) 6) (ash client -8))
                                     (ash chid -4)))))
    (setf (getf *nvrd* :inst-next) (+ off 32) (getf *nvc* :window) nil)
    (nv-vram-w32 o (logior #x44 target))                    ; read-write, small pages, pitch
    (nv-vram-w64 (+ o 4) (ash start -8))
    (nv-vram-w64 (+ o 12) (ash limit -8))
    (loop repeat #x400 until (zerop (nv-vram-r32 (+ inst (* 8 slot) 4)))
          do (setq slot (logand (+ slot 1) #x3FF)))
    (nv-vram-w32 (+ inst (* 8 slot)) handle)
    (nv-vram-w32 (+ inst (* 8 slot) 4)
                 (logior (ash chid 25) (ash off 9) client))
    (nv-vram-r32 (+ inst (* 8 slot) 4))                     ; flush
    handle))

(defun %nvd-chan (name class inst chid user)
  "A DMA channel of the display: its pushbuffer told to RM, the channel allocated, the two
context DMAs it uses."
  (let ((pb (nv-dma-alloc #x1000)) (client (getf *nvc* :client)))
    (%nvd-internal #x20800A58 #x38 (list 0 1) (list 8 pb 8) (list #x10 #xFFF 8) (list #x18 1 1) (list #x1C class)
                   (list #x20 inst) (list #x24 1 1) (list #x28 3) (list #x30 1))
    (let ((handle (logior (ash class 16) inst)) (c (vector name chid user pb 0 nil)))
      (nv-rm-alloc client +nvd-root+ handle class (%nvc-params #x28 (list 0 inst) (list #x20 1)))
      (setf (svref c 5) (%nvd-exception-words chid))
      (push handle (getf *nvrd* :chan-handles))
      (%nvd-ctxdma c +nvd-sync+ 3 (%nvd-get :sync) (+ (%nvd-get :sync) #xFFF))
      (%nvd-ctxdma c +nvrd-vram+ 1 0 (- (ash (nv-r #x1183A4) 20) 1))    ; VRAM's size in MB
      c)))

(defun %nvd-exception-words (chid)
  "CHID's latched exception: (reason data code)."
  (let ((r (+ #x611020 (* 12 chid)))) (list (ldb (byte 3 12) (nv-r r)) (nv-r (+ r 4)) (nv-r (+ r 8)))))

(defun nv-disp-exception (chan)
  "CHAN's exception as the display engine latched it, or NIL.  The card's own firmware leaves one
behind, which stays; that one is not ours."
  (let* ((r (+ #x611020 (* 12 (%nvd-chan-chid chan)))) (stat (nv-r r)))
    (when (and (plusp (ldb (byte 3 12) stat)) (not (equal (%nvd-exception-words (%nvd-chan-chid chan)) (svref chan 5))))
      (format nil "~A: ~A at method ~4,'0X, data ~8,'0X, code ~X" (svref chan 0)
              (nth (ldb (byte 3 12) stat) '("none" "pushbuffer error" "trap" "reserved method" "invalid argument"
                                            "invalid state" "6" "unresolvable handle"))
              (ash (logand stat #xFFF) 2) (nv-r (+ r 4)) (nv-r (+ r 8))))))

(defun %nvd-idle (chan &optional (ms 200))
  "Wait until CHAN has fetched everything it was given."
  (or (%nv-wait (lambda () (= (logand (nv-r (+ (%nvd-chan-user chan) 4)) #xFFC) (svref chan 4))) ms)
      (error "nv: display channel ~A stuck at ~X of ~X~@[ -- ~A~]" (svref chan 0)
             (logand (nv-r (+ (%nvd-chan-user chan) 4)) #xFFC) (svref chan 4) (nv-disp-exception chan))))

(defun %nvd-m (method &rest data)
  "A display method header (count 27:18, byte offset 13:2) and its data, to consecutive methods."
  (cons (logior (ash (length data) 18) method) data))

(defun %nvd-push (chan words)
  "WORDS into CHAN's pushbuffer, and PUT past them.  At the page's end a jump to its start, once
the channel has caught up."
  (let ((n (* 4 (length words))) (pb (svref chan 3)))
    (when (> n #xF00) (error "nv: ~D words is too much for one display push" (length words)))
    (when (> (+ (svref chan 4) n) #xFF0)
      (%nvd-idle chan)
      (%nvg-w32 (+ pb (svref chan 4)) #x20000000)
      (%nvg-r32 (+ pb (svref chan 4)))
      (setf (svref chan 4) 0)
      (nv-w (%nvd-chan-user chan) 0)
      (%nvd-idle chan))
    (let ((at (+ pb (svref chan 4))))
      (dolist (w words) (%nvg-w32 at w) (incf at 4))
      (%nvg-r32 (- at 4)))
    (incf (svref chan 4) n)
    (nv-w (%nvd-chan-user chan) (svref chan 4))))

(defun nv-disp-channels ()
  "NVDisplay, its core channel, and the window channel of the lit head's window; the windows'
usage bounds, in an update of the core alone.  The core channel starts out with nothing set, so
that update has the firmware's mode in it too, or it would turn the head off.  Does nothing when
they are up."
  (unless (%nvd-get :core)
    (let* ((client (getf *nvc* :client)) (head (or (car (first (%nvd-get :active))) 0))
           ;; the window the firmware gave this head, or the one GV100's fixed mapping would
           (win (or (position-if (lambda (w) (= (logand (nv-r (+ #x689000 (* w #x80))) 15) head)) '(0 1 2 3 4 5 6 7))
                    (* 2 head))))
      (setf (getf *nvrd* :head) head (getf *nvrd* :win) win
            (getf *nvrd* :sync) (nv-dma-alloc #x1000))
      (dotimes (i #x400) (%nvg-w32 (+ (%nvd-get :sync) (* 4 i)) 0))
      (nv-rm-alloc client #xDE1D0000 +nvd-root+ (if (nv-ada-p) #xC770 #xC670) (%nvc-octets 0))
      (setf (getf *nvrd* :root) t)
      (setf (getf *nvrd* :core) (%nvd-chan "core" (if (nv-ada-p) #xC77D #xC67D) 0 0 #x680000))
      (setf (getf *nvrd* :window) (%nvd-chan (format nil "window ~D" win) #xC67E win (+ 1 win) (+ #x690000 (* win #x1000))))
      (%nvd-core-update
       (append (%nvd-m #x208 +nvd-sync+)
               (loop for w below 8
                     append (%nvd-m (+ #x1004 (* w #x80)) #xF 0)            ; RGB formats; none rotated
                     append (%nvd-m (+ #x1010 (* w #x80)) #x00117FFF))      ; any width, input LUT, 2 taps
               ;; owners only change in an update not interlocked with the window
               (%nvd-m (+ #x1000 (* win #x80)) head)
               (when (%nvd-get :active) (%nvd-firmware-mode-words head)))
       0)))
  *nvrd*)

(defun %nvd-core-update (words windows &key (wait t))
  "WORDS on the core channel, then UPDATE interlocked with the WINDOWS mask, its completion
notified; WAIT for that."
  (let ((core (%nvd-get :core)) (sync (%nvd-get :sync)))
    (%nvg-w32 sync 0)
    (%nvg-r32 sync)
    (%nvd-push core (append words
                            (%nvd-m #x20C #x1000)            ; notify, at offset 0
                            (%nvd-m #x218 0 windows)
                            (%nvd-m #x200 1)
                            (%nvd-m #x20C 0)))
    (when wait (%nvd-core-wait))))

(defun %nvd-core-wait (&optional (ms 2000))
  (or (%nv-wait (lambda () (= (ash (%nvg-r32 (%nvd-get :sync)) -30) 2)) ms)
      (error "nv: the display's core update did not finish~@[ -- ~A~]~@[ -- ~A~]"
             (nv-disp-exception (%nvd-get :core)) (nv-disp-exception (%nvd-get :window)))))

;;; ------------------------------------------------------------------
;;; A surface on the window

(defun %nvd-window-image (surf)
  "The window methods that show SURF whole, unscaled, straight through (no LUT, no blending), at
the next vertical blank; its notifier the one after the last."
  (let ((size (logior (getf surf :w) (ash (getf surf :h) 16)))
        (n (setf (getf *nvrd* :flip) (logxor 1 (or (%nvd-get :flip) 0)))))
    (%nvg-w32 (+ (%nvd-get :sync) #x10 (* n #x10)) 0)
    (%nvg-r32 (+ (%nvd-get :sync) #x10 (* n #x10)))
    (append (%nvd-m #x308 1)
            (%nvd-m #x21C +nvd-sync+ (+ #x10 (* n #x10)))
            (%nvd-m #x224 size 0 #xCF (ash (getf surf :pitch) -6))
            (%nvd-m #x240 +nvrd-vram+)
            (%nvd-m #x260 (ash (getf surf :pa) -8))
            (%nvd-m #x290 0)
            (%nvd-m #x298 size)
            (%nvd-m #x2A4 size #x11)
            (%nvd-m #x2EC #x00010000))))

(defun %nvd-window-update (words core)
  "WORDS on the window channel, then its UPDATE, interlocked with the core's when CORE."
  (%nvd-push (%nvd-get :window)
             (append words (%nvd-m #x370 (if core 1 0) (if core (ash 1 (%nvd-get :win)) 0)) (%nvd-m #x200 1))))

(defun nv-disp-flipped-p ()
  "Has the last surface given to the window reached the screen?"
  (let ((n (%nvd-get :flip)))
    (or (null n) (plusp (ash (%nvg-r32 (+ (%nvd-get :sync) #x10 (* n #x10))) -30)))))

(defun nv-disp-flip-wait (&optional (ms 500))
  (or (%nv-wait #'nv-disp-flipped-p ms)
      (error "nv: a flip did not happen~@[ -- ~A~]" (nv-disp-exception (%nvd-get :window)))))

(defun nv-disp-flip (surf)
  "Show SURF (the shown one's size) from the next vertical blank.  Waits for the flip before it."
  (nv-disp-flip-wait)
  (%nvd-window-update (%nvd-window-image surf) nil)
  surf)

;;; ------------------------------------------------------------------
;;; The pointer: the head's own cursor, a small picture it blends in, moved by a register.

(defun nv-pointer-move (x y)
  "The pointer's tip at screen (X, Y), from the next refresh on."
  (let ((user (+ #x6D8000 (* #x1000 (%nvd-get :head)))))
    (nv-w (+ user #x208) (logior (logand x #xFFFF) (ash (logand y #xFFFF) 16)))
    (nv-w (+ user #x200) 1)))

(defun nv-pointer-up (x y &optional (scale 1))
  "The pointer (*T4-ARROW*, SCALE times) on the lit head's cursor, at X, Y.  After NV-DISP-CHANNELS."
  (let* ((head (%nvd-get :head)) (pa (nv-vram-alloc #x4000 #x1000)) (b (+ #x2000 (* head #x400))))
    (dotimes (r 64)
      (let ((line (nth (floor r scale) *t4-arrow*)))
        (dotimes (c 64)
          (case (and line (< (floor c scale) (length line)) (char line (floor c scale)))
            (#\2 (nv-vram-w32 (+ pa (* 4 (+ c (* 64 r)))) #xFF000000))
            (#\1 (nv-vram-w32 (+ pa (* 4 (+ c (* 64 r)))) #xFFFFFFFF))))))
    ;; its channel takes no words of ours, only the registers above
    (%nvd-internal #x20800A58 #x38 (list #x1C #xC67A) (list #x20 head))
    (let ((handle (logior #xC67A0000 head)))
      (nv-rm-alloc (getf *nvc* :client) +nvd-root+ handle #xC67A (%nvc-params #x10 (list 0 head)))
      (push handle (getf *nvrd* :chan-handles)))
    (nv-pointer-move x y)
    ;; the bounds that let a head have one are its mode's (%NVD-VIEWPORT).  This update is not interlocked with
    ;; the cursor's: that one, the move above, has gone already, and the core would wait for another for ever
    (setf (getf *nvrd* :pointer) pa)
    (handler-case
        (%nvd-core-update (append (%nvd-m (+ b #x9C) #x800001CF #x000072FF)  ; 64 x 64 ARGB; it as it is, the rest less by its alpha
                                  (%nvd-m (+ b #x88) +nvrd-vram+) (%nvd-m (+ b #x90) (ash pa -8)))
                          0)
      ;; what was refused stays set, and every update after it would be refused for it
      (error (e) (nv-pointer-down) (error e)))))

(defun nv-pointer-down ()
  "No cursor on the head."
  (when (%nvd-get :pointer)
    (let ((b (+ #x2000 (* #x400 (%nvd-get :head)))))
      (%nvd-core-update (append (%nvd-m (+ b #x9C) #xCF) (%nvd-m (+ b #x88) 0)) 0))
    (setf (getf *nvrd* :pointer) nil)))

;;; ------------------------------------------------------------------
;;; Heads

(defun %nvd-fit (w h pw ph)
  "The largest W:H rectangle in PW x PH, even-sized: (values w h)."
  (if (> (* w ph) (* h pw))
      (values pw (* 2 (floor (* h pw) (* 2 w))))
      (values (* 2 (floor (* w ph) (* 2 h))) ph)))

(defun %nvd-viewport (head w h pw ph stretch)
  "Core methods: a W x H viewport scaled onto the PW x PH raster, centred, its shape kept unless
STRETCH."
  (let ((b (+ #x2000 (* head #x400))))
    (multiple-value-bind (ow oh) (if stretch (values pw ph) (%nvd-fit w h pw ph))
      (append (%nvd-m (+ b #x14) #x11)                          ; scaler: 2 taps each way
              (%nvd-m (+ b #x2C) #x04000400 #x00001112)         ; no downscaling; OLUT, upscaling, 2 taps; a cursor to 64 x 64
              (%nvd-m (+ b #x48) 0 (logior w (ash h 16)))
              (%nvd-m (+ b #x58) (logior ow (ash oh 16)) 0)))))

(defun %nvd-raster (head)
  "HEAD's armed raster: (values width height), as shown."
  (let ((be (nv-r (+ #x68A06C (* head #x400)))) (bs (nv-r (+ #x68A070 (* head #x400)))))
    (values (- (logand bs #xFFFF) (logand be #xFFFF)) (- (ash bs -16) (ash be -16)))))

(defun nv-disp-output (&optional id)
  "The output with display ID; else the lit one; else the first with a panel."
  (let ((outs (%nvd-get :outputs)) (lit (cdr (first (%nvd-get :active)))))
    (or (and id (find id outs :key (lambda (o) (getf o :id))))
        (and lit (find lit outs :key (lambda (o) (getf o :id))))
        (find-if (lambda (o) (getf o :panel)) outs))))

(defun nv-disp-find-mode (w h &optional (output (nv-disp-output)))
  "The fastest W x H mode OUTPUT's panel lists, or NIL."
  (first (sort (remove-if-not (lambda (m) (and (= (getf m :w) w) (= (getf m :h) h)))
                              (copy-list (getf (getf output :panel) :modes)))
               #'> :key #'nv-mode-refresh)))

(defun %nvd-infoframe (head m)
  "HEAD's AVI infoframe for mode M: RGB, full range, 16:9 (or 4:3), its CTA number."
  (let ((f (%nvc-octets 17)) (r (+ #x6F0000 (* head #x400))))
    (setf (aref f 0) #x82 (aref f 1) 2 (aref f 2) 13
          (aref f 4) #x10                                    ; RGB, active format present
          (aref f 5) (logior (if (> (* 3 (getf m :w)) (* 4 (getf m :h))) #x20 #x10) 8)
          (aref f 6) #x08                                    ; full range
          (aref f 7) (getf m :vic))
    (setf (aref f 3) (logand #xFF (- (reduce #'+ f))))
    (nv-mask r 1 0)
    (nv-w (+ r 8) (logior (aref f 0) (ash (aref f 1) 8) (ash (aref f 2) 16)))
    (nv-w (+ r #xC) (%nvf-u32 f 3))
    (nv-w (+ r #x10) (logior (aref f 7) (ash (aref f 8) 8) (ash (aref f 9) 16)))
    (nv-w (+ r #x14) (%nvf-u32 f 10))
    (nv-w (+ r #x18) (logior (aref f 14) (ash (aref f 15) 8) (ash (aref f 16) 16)))
    (nv-mask r 1 1)))

(defun %nvd-head-off (head)
  "Take HEAD's window and its SOR away: dark, its clocks free for another mode."
  (let ((sor (%nvd-head-sor head)))
    (when sor
      (%nvd-window-update (append (%nvd-m #x308 0) (%nvd-m #x21C 0) (%nvd-m #x240 0)) t)
      (setf (getf *nvrd* :flip) nil)
      (%nvd-core-update (%nvd-m (+ #x300 (* sor #x20)) 0) (ash 1 (%nvd-get :win))))
    sor))

(defun %nvd-mode-words (head sor output m w h stretch)
  "The core methods of a mode set: SOR to HEAD, HEAD's raster and clock from M, a W x H viewport."
  (let* ((b (+ #x2000 (* head #x400))) (hz (getf m :hz))
         (xy (lambda (x y) (logior x (ash y 16))))
         (hs (- (getf m :hsw) 1)) (vs (- (getf m :vsw) 1))
         (hbe (+ hs (getf m :hbp))) (vbe (+ vs (getf m :vbp))))
    (append (%nvd-m (+ #x300 (* sor #x20)) (logior (ash (getf output :protocol) 8) (ash 1 head)))
            (%nvd-m b 0 (logior #xFC000040 (if (getf m :hpos) 0 4) (if (getf m :vpos) 0 8)) 0 hz)
            (%nvd-m (+ b #x18) 0)                              ; no dither
            (%nvd-m (+ b #x20) (getf output :id))
            (%nvd-m (+ b #x28) hz)
            (%nvd-viewport head w h (getf m :w) (getf m :h) stretch)
            (%nvd-m (+ b #x64)
                    (funcall xy (+ (getf m :w) (getf m :hfp) (getf m :hsw) (getf m :hbp))
                             (+ (getf m :h) (getf m :vfp) (getf m :vsw) (getf m :vbp)))
                    (funcall xy hs vs) (funcall xy hbe vbe)
                    (funcall xy (+ hbe (getf m :w)) (+ vbe (getf m :h)))
                    1)
            (%nvd-m (+ b #x218) #x00010002)                    ; as the firmware leaves it
            (%nvd-m (+ b #x288) 0))))                          ; no output LUT

(defun %nvd-head-sor (head)
  "The SOR armed for HEAD, or NIL."
  (loop for o below 4 when (logtest (ash 1 head) (logand (nv-r (+ #x688300 (* o #x20))) #xFF)) return o))

(defun %nvd-armed-mode (head)
  "The mode HEAD shows, from its armed registers."
  (flet ((xy (m) (let ((v (nv-r (+ #x688000 m (* head #x400))))) (list (logand v #x7FFF) (logand (ash v -16) #x7FFF)))))
    (destructuring-bind ((ht vt) (hs vs) (hbe vbe) (hbs vbs)) (mapcar #'xy '(#x2064 #x2068 #x206C #x2070))
      (let ((pol (nv-r (+ #x68A004 (* head #x400)))) (w (- hbs hbe)) (h (- vbs vbe)))
        (list :w w :hfp (- ht 1 hbs) :hsw (+ hs 1) :hbp (- hbe hs)
              :h h :vfp (- vt 1 vbs) :vsw (+ vs 1) :vbp (- vbe vs)
              :hz (nv-r (+ #x68A00C (* head #x400))) :hpos (not (logbitp 2 pol)) :vpos (not (logbitp 3 pol)))))))

(defun %nvd-firmware-mode-words (head)
  "The core methods that keep HEAD as the firmware lit it, its console's viewport too."
  (let ((sor (%nvd-head-sor head)) (output (nv-disp-output)) (size (nv-r (+ #x68A04C (* head #x400)))))
    (when (and sor output)
      (%nvd-mode-words head sor output (%nvd-armed-mode head) (logand size #x7FFF) (logand (ash size -16) #x7FFF) t))))

(defun nv-disp-show (surf &key mode output stretch)
  "Show SURF (VRAM, 4 bytes a pixel) on the lit head, scaled up to its raster.  With no MODE the
firmware's raster, clock and link stay as they are; with one (from NV-DISP-FIND-MODE) the head
goes dark, RM routes and enables the output, and the head comes up in that mode."
  (nv-disp-channels)
  (let* ((head (%nvd-get :head)) (winmask (ash 1 (%nvd-get :win))) (w (getf surf :w)) (h (getf surf :h))
         (output (or output (nv-disp-output))))
    (nv-disp-flip-wait)
    (cond (mode
           (unless (and output (member (getf output :protocol) '(1 2)))
             (error "nv: mode setting is for HDMI/DVI outputs only so far (~A)"
                    (if output (%nvd-connector-name (getf output :connector-type)) "no output")))
           (%nvd-head-off head)
           (let* ((id (getf output :id)) (panel (getf output :panel))
                  (list (%nvd-ctl #x731152 #x50 (list 4 id)))
                  (sor (or (loop for o below 4 when (logtest id (%nvf-u32 list (+ #x28 (* 8 o)))) return o)
                           (error "nv: RM assigned no SOR to display ~X" id))))
             ;; SCDC, clocks above 340 MHz, scrambling below: RM talks to the sink from this
             (%nvd-ctl #x730293 #xC (list 4 id)
                       (list 8 (if (getf panel :scdc) (logior 4 (if (> (getf panel :max-tmds) 340) 1 0)) 0)))
             (%nvd-ctl #x730273 #xC (list 4 id) (list 8 (if (getf panel :hdmi) 1 0) 1))
             (when (getf panel :hdmi) (%nvd-infoframe head mode))
             (%nvd-window-update (%nvd-window-image surf) t)
             (%nvd-core-update (%nvd-mode-words head sor output mode w h stretch) winmask)))
          ((null (%nvd-get :active)) (error "nv: no head is lit: a MODE is needed"))
          (t
           (multiple-value-bind (pw ph) (%nvd-raster head)
             (%nvd-window-update (%nvd-window-image surf) t)
             (%nvd-core-update (%nvd-viewport head w h pw ph stretch) winmask))))
    (nv-disp-flip-wait)
    (nv-disp-read-active)
    (setf (getf *nvrd* :shown) surf)
    (multiple-value-bind (pw ph) (%nvd-raster head)
      (format nil "~Dx~D at VRAM ~X on head ~D's ~Dx~D raster" w h (getf surf :pa) head pw ph))))

(defun nv-disp-console-back ()
  "The firmware's own console on its window again, in the raster that is up now."
  (let ((c (%nvd-get :console)))
    (when (and c (%nvd-get :core))
      (nv-disp-show (list :pa (ash (getf c :offset) 8) :pitch (getf c :pitch) :w (getf c :w) :h (getf c :h))
                    :stretch t))))

(defun nv-disp-down ()
  "The firmware's console back (it outlives the driver), then the channels, NVDisplay and the
display-common object freed.  Before NV-CE-DOWN."
  (when *nvrd*
    (let ((client (getf *nvc* :client)))
      (when (%nvd-get :shown)
        (handler-case (progn (nv-disp-console-back) (%nvd-idle (%nvd-get :core)) (%nvd-idle (%nvd-get :window)))
          (error (e) (%nv-say "display: the console did not come back: ~A" e))))
      (dolist (h (%nvd-get :chan-handles)) (nv-rm-free client h))
      (when (%nvd-get :root) (nv-rm-free client +nvd-root+))
      (when (%nvd-get :common) (nv-rm-free client +nvd-common+))
      (setq *nvrd* nil))))

;;; ------------------------------------------------------------------
;;; Tests

(defun %nvd-bars (surf)
  "Colour bars, a white frame and a grey middle: orientation, colour order, edges and scaling."
  (let* ((w (getf surf :w)) (h (getf surf :h)) (n 8) (bw (ceiling w n)))
    (loop for c in '(#xFFFFFFFF #xFFFFFF00 #xFF00FFFF #xFF00FF00 #xFFFF00FF #xFFFF0000 #xFF0000FF #xFF000000)
          for x from 0 by bw
          do (when (< x w) (nv-fill-rect surf x 0 (min bw (- w x)) h c)))
    (nv-fill-rect surf (floor w 4) (floor h 4) (floor w 2) (floor h 2) #xFF808080)
    (nv-fill-rect surf 0 0 w 4 #xFFFFFFFF) (nv-fill-rect surf 0 (- h 4) w 4 #xFFFFFFFF)
    (nv-fill-rect surf 0 0 4 h #xFFFFFFFF) (nv-fill-rect surf (- w 4) 0 4 h #xFFFFFFFF)
    (nvr-ce-sync)
    surf))

(defun nv-disp-flip-test (a b &optional (n 60))
  "Flip between A and B N times, each waited for: flips a second, in hundredths."
  (let ((t0 (progn (nv-disp-flip-wait) (get-internal-real-time))))
    (dotimes (i n) (nv-disp-flip (if (evenp i) b a)) (nv-disp-flip-wait))
    (let ((ms (max 1 (%nv-ms-since t0)))) (round (* 100000 n) ms))))

(defun nv-disp-test (&key (say #'%nv-say) (hold 2))
  "Our own framebuffer on the firmware's raster; then, on HDMI, each of 1920x1080 and the panel's
first mode set from its EDID; flips timed in each; the console put back.  Each step to SAY."
  (flet ((try (w h mode)
           (let ((a (%nvd-bars (nv-surface w h))) (b (nv-surface w h)))
             (nv-copy-rect a 0 0 b 0 0 w h)
             (nv-fill-rect b (floor w 3) (floor h 3) (floor w 3) (floor h 3) #xFF2040A0)
             (nvr-ce-sync)
             (let* ((s (nv-disp-show a :mode mode)) (hz (nv-disp-flip-test a b)))
               (funcall say "display: ~A~@[, mode ~A~]; ~D.~2,'0D flips a second" s (and mode (nv-mode-name mode))
                        (floor hz 100) (mod hz 100))
               (nv-disp-flip a) (nv-disp-flip-wait)
               (sleep hold)
               hz))))
    (let ((rates (list (try 1280 800 nil))) (out (nv-disp-output)))
      (when (and out (member (getf out :protocol) '(1 2)) (getf out :panel))
        (let ((hd (nv-disp-find-mode 1920 1080 out)) (first-mode (first (getf (getf out :panel) :modes))))
          (when hd (push (try 1920 1080 hd) rates))
          (when first-mode (push (try (getf first-mode :w) (getf first-mode :h) first-mode) rates))))
      (nv-disp-console-back)
      (reverse rates))))

;;; ------------------------------------------------------------------
;;; The desk

(defvar *nv-desk* nil "(:src SURFACE :front S :back S :frames N :skipped N) while the desk is on the card's display.")

(defvar *nv-overlays* nil
  "Functions of nothing that answer what lies over the desk's picture, pictures of the card's own: a list of
(surface x y w h to-x to-y) each.")

(defun %nv-box-union (a b)
  "The box around boxes A and B, each (X0 Y0 X1 Y1) or NIL."
  (if (and a b)
      (list (min (first a) (first b)) (min (second a) (second b)) (max (third a) (third b)) (max (fourth a) (fourth b)))
      (or a b)))

(defun nv-desk-changed (x0 y0 x1 y1)
  "*T4-PRESENT* of a desk on the card's display: this box was drawn, for the next NV-DESK-FRAME."
  (setf (getf *nv-desk* :dirty) (%nv-box-union (getf *nv-desk* :dirty) (list x0 y0 x1 y1))))

(defun %nv-arrow-over (surf over)
  "The drawn pointer on SURF where OVER's pictures were laid over it: the desk's own is under them.  The next
frame lays them again, which is what takes it away."
  (let ((k *t4-scale*))
    (loop for (nil nil nil w h to-x to-y) in over
          do (loop for y from (max to-y *t4-under-y*) below (min (+ to-y h) (+ *t4-under-y* (* 16 k)))
                   for line = (nth (floor (- y *t4-under-y*) k) *t4-arrow*)
                   do (loop for x from (max to-x *t4-under-x*) below (min (+ to-x w) (+ *t4-under-x* (* 11 k)))
                            for c = (char line (floor (- x *t4-under-x*) k))
                            when (find c "12")
                              do (nv-vram-w32 (+ (getf surf :pa) (* y (getf surf :pitch)) (* 4 x))
                                              (if (char= c #\1) #xFFFFFFFF #xFF000000)))))))

(defun nv-desk-frame ()
  "A frame hook: what the desk drew to the back buffer, then flip.  The back buffer is a frame behind the
one shown, so it gets what changed for that one too.  Nothing when nothing changed.  Skipped while the last
flip is still to come: the next frame carries what this one had."
  (%t4-present)                                             ; the pointer may have moved since the desk drew
  (let ((d *nv-desk*))
    (when (and d (not (getf d :held)))                      ; not while a view has the whole screen
      (if (not (nv-disp-flipped-p))
          (incf (getf *nv-desk* :skipped))
          (let* ((src (getf d :src)) (back (getf d :back)) (w (getf src :w)) (h (getf src :h))
                 (over (loop for f in *nv-overlays* append (ignore-errors (funcall f)))) (laid (mapcar #'cdr over))
                 (dirty (if (and *t4-present* (equal laid (getf d :laid)))
                            (getf d :dirty)
                            (list 0 0 w h))))               ; what lay over the desk moved
            (when (or dirty over)
              (let ((box (%nv-box-union dirty (getf d :stale))))
                (when box
                  (destructuring-bind (x0 y0 x1 y1) box
                    (let ((x0 (max 0 x0)) (y0 (max 0 y0)) (x1 (min w x1)) (y1 (min h y1)))
                      (when (and (< x0 x1) (< y0 y1)) (nv-copy-rect src x0 y0 back x0 y0 (- x1 x0) (- y1 y0)))))))
              (loop for (s x y w h to-x to-y) in over do (nv-copy-rect s x y back to-x to-y w h))
              (nvr-ce-sync)
              (when (and over *t4-under*) (%nv-arrow-over back over))
              (nv-disp-flip back)
              (setf (getf *nv-desk* :back) (getf d :front) (getf *nv-desk* :front) back
                    (getf *nv-desk* :stale) dirty (getf *nv-desk* :dirty) nil (getf *nv-desk* :laid) laid)
              (incf (getf *nv-desk* :frames))))))))

(defun %nv-desk-blank (w h)
  "A black screen of W x H in system memory, which the desk draws in from now on: the surface."
  (let* ((src (nv-surface w h :sysmem t)) (at (getf src :pa)) (row (getf src :pitch)))
    (dotimes (i (floor (* row h) 8)) (setf (mem-ref (+ at (* 8 i)) :u64) 0))
    (setq *t4-base* at *t4-pitch* row *t4-w* w *t4-h* h)
    src))

(defun nv-desk-start (&key mode fresh)
  "The desk on the card's display: it draws in system memory, each frame is copied to a buffer in
video memory and flipped to.  MODE: a mode to set, else the firmware's.  FRESH, before there is a
desk: its screen is black and the size of the raster, whatever the firmware's was."
  (nv-disp-channels)
  (let ((src (if fresh
                 (multiple-value-bind (rw rh) (if mode (values (getf mode :w) (getf mode :h)) (%nvd-raster (%nvd-get :head)))
                   (if (and (<= 640 rw 4096) (<= 480 rh 2400))
                       (%nv-desk-blank rw rh)
                       (%nv-desk-blank *t4-w* *t4-h*)))
                 (nv-desk-to-sysmem))))
    (let* ((w *t4-w*) (h *t4-h*) (a (nv-surface w h)) (b (nv-surface w h)))
      (nv-copy-rect src 0 0 a 0 0 w h)
      (nvr-ce-sync)
      (let ((s (nv-disp-show a :mode mode)))
        (setq *nv-desk* (list :src src :front a :back b :frames 0 :skipped 0 :dirty nil :stale (list 0 0 w h) :laid nil)
              *t4-present* 'nv-desk-changed)
        (pushnew 'nv-desk-frame *kiln-frame-hooks*)
        (format nil "desk ~A~@[, mode ~A~]" s (and mode (nv-mode-name mode)))))))

(defun nv-desk-stop ()
  "The desk no longer sent to the card (it keeps drawing in system memory)."
  (setq *kiln-frame-hooks* (remove 'nv-desk-frame *kiln-frame-hooks*))
  (setq *nv-desk* nil *t4-present* nil))
