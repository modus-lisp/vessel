;;;; t420-settings.lisp -- the T420's Settings window: Display, USB and Network.
;;;;
;;;; The Zero's Settings window (zero-display.lisp) sets its HDMI resolution, density and overscan
;;;; through the Pi's firmware; none of that is a PC's.  This is the same window -- the same look,
;;;; the same hit-tested buttons drawn with glass primitives -- over the T420's own facts:
;;;;   Display  the panel's native mode (or the BIOS's VBE one), the fitter, write-combining
;;;;   USB      each EHCI controller and who owns it (modus, or the BIOS: the boot disk's), the
;;;;            bus walked by t420-usb.lisp -- hubs, speeds, names -- the keyboard and mouse bound,
;;;;            the PS/2 keyboard and TrackPoint beside them, the data volume on the boot disk's
;;;;            second unit (t420-data.lisp), and Rescan.
;;;;   Network  the address the desk has and over what; the wired port; and Wi-Fi, set up here: on and
;;;;            off, the networks in range (signal, lock, saved, joined), a password typed for one, a
;;;;            network that hides its name, disconnect, forget, and whether the cable or Wi-Fi is
;;;;            used when there are both.  It shows and asks t420-wifi-keep.lisp (WK-VIEW, WK-JOIN ...),
;;;;            which does the work; redrawn a few times a second while shown.  A typed password is dots
;;;;            unless Show is on, and is wiped from here when it is handed over.
;;;;   Remote   who owns this desk over the nostr gateway (t420-gateway.lisp): the data volume's
;;;;            :OWNER, typed here as an npub, a hex key or a NIP-05 name and saved to
;;;;            /settings.lisp (T4-SET-OWNER), the gateway's state, and Send link.
;;;; Registered on the desk through app.lisp's *KILN-DESK-SETUP-HOOKS*, as the Zero's is.

(defparameter +t4s-bg+ #x10141a)
(defparameter +t4s-ink+ #xe6ebf2)
(defparameter +t4s-dim+ #x8b949e)
(defparameter +t4s-button+ #x2f3b4d)
(defparameter +t4s-accent+ #x5abe82)

(defun %t4s-ehci-controllers ()
  "Every EHCI controller on bus 0: ((dev fn id) ...)."
  (let ((out nil))
    (dotimes (dev 32)
      (dotimes (fn 8)
        (let ((id (ignore-errors (modus-int::pci-config-read 0 dev fn 0))))
          (when (and id (/= (logand id #xFFFF) #xFFFF)
                     (= (ash (modus-int::pci-config-read 0 dev fn 8) -8) #x0C0320))
            (push (list dev fn id) out)))))
    (nreverse out)))

(defun %t4s-speed (s) (case s (0 "full") (1 "low") (2 "high") (t "?")))

(defun %t4s-depth (dev)
  "How many hubs above DEV on its bus."
  (let ((d 0) (p (getf dev :parent)))
    (loop while (and p (plusp p))
          do (incf d)
             (setq p (let ((up (find p *t4-usb-devices* :key (lambda (x) (getf x :addr)))))
                       (and up (getf up :parent)))))
    d))

(defun %t4s-ip (n)
  "The u32 N (network order, as ip.lisp stores it) as a dotted quad, or NIL for 0."
  (unless (zerop n)
    (format nil "~D.~D.~D.~D" (ldb (byte 8 24) n) (ldb (byte 8 16) n) (ldb (byte 8 8) n) (ldb (byte 8 0) n))))

(defun %t4s-stack ()
  "What the IP stack's state block holds: a plist (:mac :ip :mask :gw :dns :gw-mac), or NIL."
  (let ((s (ignore-errors (modus-int::e1000-state-base))))
    (when s
      ;; ip.lisp keeps our address as four bytes in network order, but stores the mask, the
      ;; router and the DNS server DHCP gave as native words (BUF-READ-U32-MEM, then :U32)
      (flet ((bytes (o) (logior (ash (mem-ref (+ s o) :u8) 24) (ash (mem-ref (+ s o 1) :u8) 16)
                                (ash (mem-ref (+ s o 2) :u8) 8) (mem-ref (+ s o 3) :u8)))
             (word (o) (mem-ref (+ s o) :u32))
             (mac (o) (format nil "~{~2,'0X~^:~}" (loop for i below 6 collect (mem-ref (+ s o i) :u8)))))
        (list :mac (mac 8) :ip (%t4s-ip (bytes #x18)) :mask (%t4s-ip (word #x5C))
              :gw (%t4s-ip (word #x1C)) :dns (%t4s-ip (word #x58))
              :gw-mac (unless (every #'zerop (loop for i below 6 collect (mem-ref (+ s #x28 i) :u8)))
                        (mac #x28)))))))

;;; ---- remote access (t420-remote.lisp) -----------------------------------------------------------

(defun %t4s-call (pkg name &rest args)
  "PKG::NAME applied to ARGS when the package and function exist (the gateway is a separate
   system, in a build only with glass-webrtc/nostr-lean), else NIL."
  (let* ((p (find-package pkg)) (f (and p (find-symbol name p))))
    (when (and f (fboundp f)) (apply f args))))

(defun %t4s-keysym-char (ks)
  "The character an X11 KEYSYM types, or NIL."
  (cond ((<= #x20 ks #x7e) (code-char ks))
        ((<= #xa0 ks #xff) (code-char ks))
        ((<= #x1000000 ks #x110ffff) (code-char (- ks #x1000000)))))

(defun %t4s-wk (name &rest args)
  "The Wi-Fi keeper's function NAME (t420-wifi-keep.lisp, in the x64 desk), or NIL without it."
  (and (fboundp name) (apply name args)))

(defun %t4s-link-line (first)
  "(values TEXT IN-P) about the wired port or a USB adapter; FIRST: the stack is on it."
  (let ((usb (and (boundp '*pun*) (symbol-value '*pun*))))
    (cond (usb (let ((up (not (eq (getf usb :link) :down))))
                 (values (if up "USB adapter, connected" "USB adapter, no cable") up)))
          ((not *t4-wired*) (values "no port this desk has a driver for" nil))
          ((%t4s-wk '%wk-link-p) (values (if first "connected" "a cable is in") t))
          ((fboundp '%wk-link-p) (values "no cable" nil))
          (t (values (if (integerp (first *t4-ip*)) "connected" "no address") nil)))))

(defun t420-settings-app (fb &optional (tab :usb))
  "The Settings window, TAB shown first.  A desk make-fn."
  (let ((hits '()) (dirty t) (drawn-at 0) (was nil) (busy nil) (ctrls (ignore-errors (%t4s-ehci-controllers)))
        (editing nil) (typed (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)) (said nil)
        ;; Network: the network picked (an SSID, :OTHER or NIL), the hidden one's name, what is typed
        ;; into (:PASSWORD or :NAME), whether it shows, and the list's first row
        (picked nil) (name (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (into :password) (show nil) (top 0) (width 560) (height 400) (asked-at nil) (retype nil))
    (labels ((text (x y s &key (size 13) (color +t4s-ink+) bold)
               (glass:fb-text fb x y s :size size :color color :font (glass:default-font bold)))
             (button (x y w h label kind &key on (size 13))
               (glass:fb-rect fb x y w h (if on +t4s-accent+ +t4s-button+))
               (text (+ x 10) (+ y (floor (- h size) 2) -1) label :size size
                     :color (if on +t4s-bg+ +t4s-ink+))
               (push (list kind x y w h) hits))
             (display-panel (y)
               (text 12 y "Panel" :size 13 :bold t)
               (text 112 y (format nil "~D x ~D, ~:[the BIOS's VBE mode~;native, the panel fitter off~]"
                                   *t4-w* *t4-h* *t4-native-on*))
               (incf y 22)
               (text 12 y "Framebuffer" :size 13 :bold t)
               (text 112 y (format nil "~D bytes a row, ~:[uncached~;write-combining (~:*~D pages)~]"
                                   *t4-pitch* *t4-wc-pages*))
               (incf y 22)
               (multiple-value-bind (ew eh) (ignore-errors (modus-int::%vbe-edid-size))
                 (text 12 y "EDID" :size 13 :bold t)
                 (text 112 y (if ew (format nil "~D x ~D preferred" ew eh) "none read")))
               (incf y 22)
               (text 12 y "Chrome" :size 13 :bold t)
               (text 112 y (format nil "~Dx (glass.wm density)" *kiln-wm-scale*)))
             (usb-panel (y)
               (text 12 y "Controllers" :size 13 :bold t)
               (incf y 20)
               (dolist (c ctrls)
                 (destructuring-bind (dev fn id) c
                   (let ((ours (and *t4-usb* (equal (getf *t4-usb* :bdf) (list 0 dev fn)))))
                     (text 24 y (format nil "EHCI 00:~2,'0X.~D  ~4,'0X:~4,'0X  ~A" dev fn
                                        (logand id #xFFFF) (ash id -16)
                                        (cond (ours "modus") ((member (list 0 dev fn) (%t4u-controllers) :test #'equal)
                                                              "modus (not started)")
                                              (t "the BIOS (the boot disk)")))
                           :size 12 :color (if ours +t4s-ink+ +t4s-dim+))
                     (incf y 18))))
               (incf y 6)
               (text 12 y "Devices" :size 13 :bold t)
               (button 112 (- y 4) 84 22 (if busy "..." "Rescan") (list :rescan) :size 12)
               (incf y 22)
               (if (null *t4-usb-devices*)
                   (progn (text 24 y "none found" :size 12 :color +t4s-dim+) (incf y 18))
                   (dolist (d *t4-usb-devices*)
                     (let* ((role (cond ((find d *t4u-hid* :key #'first)
                                         (let ((kinds (loop for h across *t4u-hid* when (and h (eq d (first h))) collect (fifth h))))
                                           (format nil "~:[~;keyboard~]~:[~; and ~]~:[~;mouse~]" (member 0 kinds)
                                                   (and (member 0 kinds) (member 1 kinds)) (member 1 kinds))))
                                        ((= (getf d :class) 9) (format nil "hub, ~D ports" (or (getf d :hub-ports) 0)))
                                        (t nil))))
                       (text (+ 24 (* 16 (%t4s-depth d))) y
                             (format nil "~A  ~4,'0X:~4,'0X  ~A speed~@[  -- ~A~]"
                                     (string-trim " " (or (getf d :name) "?"))
                                     (ash (or (getf d :id) 0) -16) (logand (or (getf d :id) 0) #xFFFF)
                                     (%t4s-speed (getf d :speed)) role)
                             :size 12 :color (if role +t4s-ink+ +t4s-dim+))
                       (incf y 18))))
               (incf y 6)
               (text 12 y "Data" :size 13 :bold t)
               (text 112 y (format nil "~A~@[  -- ~D entr~:@P at the top~]"
                                   (if (fboundp 't4-data-status) (funcall 't4-data-status) "?")
                                   (and (boundp '*t4-data*) *t4-data*
                                        (length (ignore-errors (funcall 't4-data-list "/")))))
                     :size 12)
               (incf y 20)
               (text 12 y "PS/2" :size 13 :bold t)
               (text 112 y (format nil "keyboard ~:[not answering~;on~]; TrackPoint / touchpad ~:[not answering~;on~]"
                                   *t4-kbd-ok* *t4-mouse-ok*)
                     :size 12))
             (row (y label value &key (color +t4s-ink+))
               (text 12 y label :size 13 :bold t)
               (text 112 y value :size 12 :color color)
               (+ y 20))
             (bars (x y rssi color)
               ;; four bars, those the signal reaches in COLOR
               (let ((n (or (%t4s-wk 'wk-bars rssi) 0)))
                 (dotimes (i 4)
                   (let ((h (+ 3 (* 3 i))))
                     (glass:fb-rect fb (+ x (* 5 i)) (+ y (- 13 h)) 3 h (if (< i n) color #x30363d))))))
             (padlock (x y color)
               (glass:fb-rect fb x (+ y 6) 9 7 color)
               (glass:fb-rect fb (+ x 1) (+ y 1) 1 5 color) (glass:fb-rect fb (+ x 7) (+ y 1) 1 5 color)
               (glass:fb-rect fb (+ x 2) y 5 1 color))
             (fit (s size w &optional bold)
               ;; S, or as much of it as W pixels hold
               (let ((font (glass:default-font bold)))
                 (loop until (or (<= (length s) 1) (<= (glass:text-width s :size size :font font) w))
                       do (setq s (if (> (length s) 4) (concatenate 'string (subseq s 0 (- (length s) 4)) "...") "")))
                 s))
             (typing (x y w what shown label)
               ;; a box typed into: SHOWN is its text, or LABEL when it is empty
               (let ((on (eq into what)))
                 (glass:fb-rect fb x y w 24 (if on #x0b0f14 #x161c24))
                 (when on (glass:fb-rect fb x (+ y 23) w 1 +t4s-accent+))
                 (if (and (zerop (length shown)) (not on))
                     (text (+ x 6) (+ y 5) label :size 12 :color +t4s-dim+)
                     ;; its end, when it is longer than the box
                     (let ((s (concatenate 'string shown (if on "_" ""))))
                       (loop while (and (> (length s) 1) (> (glass:text-width s :size 12) (- w 12)))
                             do (setq s (subseq s 1)))
                       (text (+ x 6) (+ y 5) s :size 12)))
                 (push (list (list :into what) x y w 24) hits)))
             (secret () (if show (coerce typed 'simple-string) (make-string (length typed) :initial-element #\*)))
             (network-panel (y)
               (let* ((ip (%t4s-stack)) (v (%t4s-wk 'wk-view)) (nets (getf v :networks))
                      (over (getf v :has-stack)) (real (and (getf ip :ip) (or (not over) (getf v :ssid)))))
                 (setq y (row y "Address" (if real (format nil "~A over ~:[Ethernet~;Wi-Fi~]" (getf ip :ip) over) "none")
                              :color (if real +t4s-ink+ +t4s-dim+)))
                 (when real
                   (text 112 (- y 2) (format nil "~@[mask ~A~]~@[   router ~A~]~@[   DNS ~A~]" (getf ip :mask) (getf ip :gw) (getf ip :dns))
                         :size 11 :color +t4s-dim+)
                   (incf y 16))
                 (multiple-value-bind (line in) (%t4s-link-line (not over))
                   (setq y (row y "Ethernet" line :color (if in +t4s-ink+ +t4s-dim+))))
                 (incf y 6)
                 (glass:fb-rect fb 12 y (- width 24) 1 #x21262d)
                 (incf y 10)
                 (text 12 (+ y 4) "Wi-Fi" :size 13 :bold t)
                 (if (null v)
                     (text 112 (+ y 4) "not in this desk" :size 12 :color +t4s-dim+)
                     (let ((able (not (member (getf v :phase) '(:no-card :no-station)))))
                       (when able
                         (button 60 y 44 22 (if (getf v :on) "On" "Off") (list :wifi (not (getf v :on))) :size 12 :on (getf v :on))
                         (when (and (getf v :on) (not (member (getf v :phase) '(:switch :no-firmware))))
                           (button (- width 74) y 62 22 "Refresh" (list :look) :size 12)))
                       (text (if able 112 60) (+ y 5) (fit (getf v :line) 12 (- width (if able 196 72))) :size 12
                             :color (ecase (getf v :kind) (:good +t4s-accent+) (:bad #xff7b72) (:busy #xf2c14e) (:plain +t4s-dim+)))
                       (incf y 30)
                       (when (and able (getf v :on)) (wifi-list y v nets))))))
             (wifi-list (y v nets)
               ;; the networks, then what can be done with the one picked
               (let* ((foot (- height 74)) (rows (max 1 (floor (- foot y) 22)))
                      (pick (and (stringp picked) (find-if (lambda (n) (and (equal (getf n :ssid) picked))) nets))))
                 (setf top (max 0 (min top (- (1+ (length nets)) rows))))
                 (loop for i from top for n in (nthcdr top nets) repeat rows
                       do (let* ((ssid (getf n :ssid)) (sec (getf n :security)) (cannot (%t4s-wk 'wk-cannot sec))
                                 (ink (cond ((getf n :joined) +t4s-accent+) (cannot +t4s-dim+) (t +t4s-ink+)))
                                 (note (cond ((getf n :joined) "joined") (cannot cannot) ((getf n :saved) "saved") ((eq sec :open) "open") (t ""))))
                            (when (equal ssid picked) (glass:fb-rect fb 12 y (- width 24) 21 #x1f2937))
                            (bars 18 (+ y 4) (getf n :rssi) ink)
                            (unless (eq sec :open) (padlock 44 (+ y 4) ink))
                            (text 62 (+ y 4) (fit (getf n :name) 12 (- width 62 24 (glass:text-width note :size 11))) :size 12 :color ink)
                            (text (- width 18 (glass:text-width note :size 11)) (+ y 5) note :size 11 :color +t4s-dim+)
                            (push (list (list :pick ssid) 12 y (- width 24) 22) hits)
                            (incf y 22)))
                 (when (< (- (length nets) top) rows)
                   (when (eq picked :other) (glass:fb-rect fb 12 y (- width 24) 21 #x1f2937))
                   (text 62 (+ y 4) "Another network..." :size 12 :color +t4s-dim+)
                   (push (list (list :pick :other) 12 y (- width 24) 22) hits))
                 (when (> (1+ (length nets)) rows)
                   ;; more than fit: the wheel, or these
                   (button (- width 34) (- foot 1) 22 20 "v" (list :scroll rows) :size 11)
                   (button (- width 60) (- foot 1) 22 20 "^" (list :scroll (- rows)) :size 11))
                 (glass:fb-rect fb 12 (- foot 2) (- width 80) 1 #x21262d)
                 (setq y (+ foot 8))
                 (cond
                   ((eq picked :other)
                    (typing 12 y 180 :name (coerce name 'simple-string) "network name")
                    (typing 198 y 164 :password (secret) "password (none if open)")
                    (button 368 y 52 24 (if show "Hide" "Show") (list :show) :size 12)
                    (button 426 y 50 24 "Join" (list :join) :size 12 :on (plusp (length name))))
                   ((null pick)
                    (text 12 (+ y 5) (if nets "Pick a network to join it." "") :size 12 :color +t4s-dim+))
                   ((getf pick :joined)
                    (button 12 y 90 24 "Disconnect" (list :leave) :size 12)
                    (button 108 y 62 24 "Forget" (list :forget) :size 12)
                    (if (eq (getf v :first) :wifi)
                        (button 176 y 120 24 "Use the cable first" (list :first :cable) :size 11)
                        (unless (getf v :has-stack) (button 176 y 120 24 "Use Wi-Fi now" (list :first :wifi) :size 12))))
                   ((%t4s-wk 'wk-cannot (getf pick :security))
                    (text 12 (+ y 5) (fit (format nil "This desk cannot join it: ~A." (%t4s-wk 'wk-cannot (getf pick :security))) 12 (- width 24))
                          :size 12 :color +t4s-dim+))
                   ((and (getf pick :saved) (not (equal retype picked)))
                    (button 12 y 50 24 "Join" (list :join) :size 12 :on t)
                    (button 68 y 62 24 "Forget" (list :forget) :size 12)
                    (button 136 y 130 24 "Another password" (list :retype) :size 12))
                   ((eq (getf pick :security) :open)
                    (button 12 y 50 24 "Join" (list :join) :size 12 :on t)
                    (text 72 (+ y 5) "No password: others can read what is not encrypted." :size 11 :color +t4s-dim+))
                   (t
                    (typing 12 y 290 :password (secret) "password")
                    (button 308 y 52 24 (if show "Hide" "Show") (list :show) :size 12)
                    (button 366 y 50 24 "Join" (list :join) :size 12 :on (<= 8 (length typed) 63))))
                 (text 12 (+ y 32) (cond (said said)
                                         ((not (getf v :kept)) "Joined networks are remembered until this machine restarts: nothing here keeps settings.")
                                         ((or (eq picked :other) (and pick (not (getf pick :joined))))
                                          "Remembered once joined, and joined by itself from then on.")
                                         (t ""))
                       :size 11 :color +t4s-dim+)))
             (pick (what)
               (wipe) (setf (fill-pointer name) 0)
               (setf picked what said nil show nil retype nil into (if (eq what :other) :name :password)))
             (join ()
               (let* ((hidden (eq picked :other)) (net (find picked (getf (%t4s-wk 'wk-view) :networks) :key (lambda (n) (getf n :ssid)) :test #'equal))
                      (ssid (cond (hidden (%t4s-wk 'wk-ssid (coerce name 'simple-string))) ((stringp picked) picked)))
                      (n (length typed)))
                 (cond ((or (null ssid) (zerop (length ssid))) (setf said "Type the network's name."))
                       ((and (plusp n) (not (<= 8 n 63))) (setf said "A password has 8 to 63 characters."))
                       ((and net (zerop n) (eq (getf net :security) :wpa2) (not (getf net :saved))) (setf said "Type its password."))
                       (t (let ((p (and (plusp n) (copy-seq (coerce typed 'simple-string)))))
                            (%t4s-wk 'wk-join ssid p)
                            (when p (fill p #\Nul)))
                          (wipe) (setf said nil show nil retype nil into :password)
                          (when hidden (setf picked ssid top 0) (setf (fill-pointer name) 0))))))
             (network-key (ks)
               (let ((s (if (eq into :name) name typed)))
                 (cond ((= ks #xff0d) (if (and (eq picked :other) (eq into :name)) (setf into :password) (join)))
                       ((= ks #xff09) (when (eq picked :other) (setf into (if (eq into :name) :password :name))))
                       ((= ks #xff08) (when (plusp (fill-pointer s))
                                        (setf (char s (1- (fill-pointer s))) #\Nul) (decf (fill-pointer s))))
                       ((= ks #xff1b) (pick nil))
                       (t (let ((c (%t4s-keysym-char ks)))
                            (when (and c (< (fill-pointer s) (if (eq into :name) 32 64))) (vector-push-extend c s)))))))
             (field (y key label)
               ;; a setting: what it is, or what is being typed (an nsec shown only as dots)
               (let* ((on (eq editing key)) (v (if on nil (t4-remote-setting key)))
                      (s (cond (on (coerce typed 'simple-string)) ((null v) nil)
                               ((eq key :turn) (t4-remote-turn-shown v)) ((consp v) (format nil "~{~A~^ ~}" v)) (v))))
                 (text 12 (+ y 5) label :size 13 :bold t)
                 (glass:fb-rect fb 90 y 360 24 (if on #x0b0f14 #x161c24))
                 (when on (glass:fb-rect fb 90 (+ y 23) 360 1 +t4s-accent+))
                 (text 96 (+ y 5)
                       (cond ((and on (> (length s) 3) (string-equal "nsec" s :end2 4))
                              (format nil "nsec~A_" (make-string (min 44 (- (length s) 4)) :initial-element #\*)))
                             ;; the third word of a TURN setting, its password, as dots too
                             (on (let* ((a (and (eq key :turn) (position #\Space s)))
                                        (b (and a (position #\Space s :start (+ a 1))))
                                        (s (if b (concatenate 'string (subseq s 0 (+ b 1))
                                                              (make-string (- (length s) b 1) :initial-element #\*))
                                               s)))
                                   (format nil "~A_" (subseq s (max 0 (- (length s) 48))))))
                             ((and (null s) (eq key :turn)) "none (optional)")
                             ((null s) "click to type it")
                             ((> (length s) 49) (format nil "~A..." (subseq s 0 46)))
                             (t s))
                       :size 12 :color (if (or on s) +t4s-ink+ +t4s-dim+))
                 (push (list (list :field key) 90 y 360 24) hits)
                 (when on (button 458 y 60 24 (if busy "..." "Save") (list :save) :size 12))
                 (+ y 30)))
             (remote-panel (y)
               (multiple-value-bind (line kind) (t4-remote-line)
                 (text 12 (+ y 5) "Access" :size 13 :bold t)
                 (when (find-package "T420-GATEWAY")
                   (button 90 y 76 24 (if *t4-remote-on* "Turn off" "Turn on") (list :switch) :size 12 :on *t4-remote-on*))
                 (text (if (find-package "T420-GATEWAY") 176 90) (+ y 5) (if (> (length line) 58) (subseq line 0 58) line) :size 12
                       :color (ecase kind (:on +t4s-accent+) (:waiting #xf2c14e) (:failed #xff7b72) (:off +t4s-dim+)))
                 (incf y 34)
                 (setq y (field y :owner "Owner"))
                 (setq y (field y :relays "Relays"))
                 (setq y (field y :page "Page"))
                 (setq y (field y :turn "TURN"))
                 (dolist (s (case editing
                              (:owner '("Who may connect, and is sent the link: an npub, a hex key or a"
                                        "name@domain. An nsec is kept only as its npub."))
                              (:relays '("The servers the two ends find each other through: wss://..."
                                         "with a space between two. They learn that this desk exists."))
                              (:page '("The web page the link opens: https://..."))
                              (:turn '("Carries the traffic when the two ends cannot reach each other, as"
                                       "from a phone: turn:host:port user password. It goes in the link."))
                              (t '("While this is on, the owner can see and use this desk from a"
                                   "browser, and so can anybody the owner's link reaches."))))
                   (text 90 y s :size 11 :color +t4s-dim+) (incf y 15))
                 (incf y 8)
                 (when said (text 12 y said :size 12 :color (if (eql (char said 0) #\!) #xff7b72 +t4s-accent+)))
                 (incf y 22)
                 (when (eq kind :on) (button 12 y 100 24 "Send link" (list :send-link) :size 12))
                 (unless (t4-data-kept-p)
                   (text 12 (+ y 34) "Kept until this machine restarts. To keep it, write it in CONFIG.TXT on the card:"
                         :size 11 :color +t4s-dim+)
                   (text 12 (+ y 49) "remote-access, remote-owner, remote-relays, remote-page, remote-turn." :size 11 :color +t4s-dim+))))
             (redraw ()
               (setf hits '())
               (glass:fb-fill fb +t4s-bg+)
               (button 12 10 90 24 "Display" (list :tab :display) :on (eq tab :display))
               (button 108 10 60 24 "USB" (list :tab :usb) :on (eq tab :usb))
               (button 174 10 90 24 "Network" (list :tab :network) :on (eq tab :network))
               (button 270 10 80 24 "Remote" (list :tab :remote) :on (eq tab :remote))
               (case tab
                 (:display (display-panel 48))
                 (:network (network-panel 48))
                 (:remote (remote-panel 48))
                 (t (usb-panel 48))))
             (wipe () (fill typed #\Nul) (setf (fill-pointer typed) 0))
             (save ()
               ;; shown as busy for one frame, then the check (a NIP-05 name is a network lookup)
               (setf busy t)
               (let ((text (copy-seq (coerce typed 'simple-string))) (key editing))
                 (wipe)
                 (push (lambda ()
                         (multiple-value-bind (ok what)
                             (handler-case (t4-remote-set key text) (error (e) (values nil (princ-to-string e))))
                           (setf said (if ok "saved" (format nil "! ~A" what)))
                           (when ok (setf editing nil)))
                         (fill text #\Nul)
                         (setf busy nil dirty t))
                       *kiln-frame-queue*)))
             (key (down ks)
               (when (and down (eq tab :network) picked) (network-key ks) (setf dirty t))
               (when (and down (eq tab :remote) editing (not busy))
                 (cond ((= ks #xff0d) (save))
                       ((= ks #xff08) (when (plusp (fill-pointer typed))
                                        (setf (char typed (1- (fill-pointer typed))) #\Nul)
                                        (decf (fill-pointer typed))))
                       ((= ks #xff1b) (wipe) (setf editing nil))
                       (t (let ((c (%t4s-keysym-char ks)))
                            (when (and c (< (fill-pointer typed) 400)) (vector-push-extend c typed)))))
                 (setf dirty t)))
             (press (x y)
               (let ((h (find-if (lambda (h) (destructuring-bind (k hx hy hw hh) h
                                               (declare (ignore k))
                                               (and (<= hx x (+ hx hw)) (<= hy y (+ hy hh)))))
                                 hits)))
                 (when h
                   (let ((k (first h)))
                     (case (first k)
                       (:tab (wipe) (setf (fill-pointer name) 0)
                        (setf tab (second k) editing nil picked nil said nil))
                       (:wifi (%t4s-wk 'wk-on (second k)) (pick nil))
                       (:look (%t4s-wk 'wk-scan))
                       (:pick (unless (equal picked (second k)) (pick (second k))))
                       (:into (setf into (second k)))
                       (:show (setf show (not show)))
                       (:retype (wipe) (setf into :password show nil retype picked))
                       (:scroll (setf top (max 0 (+ top (second k)))))
                       (:join (join))
                       (:leave (%t4s-wk 'wk-leave))
                       (:forget (%t4s-wk 'wk-forget picked) (pick nil))
                       (:first (%t4s-wk 'wk-first (second k)))
                       (:field (unless (or busy (eq editing (second k))) (wipe) (setf editing (second k) said nil)))
                       (:save (save))
                       (:switch
                        ;; turning off says goodbye to whoever is connected: a frame later, shown as busy
                        (unless busy
                          (setf busy t said nil)
                          (push (lambda ()
                                  (handler-case (t4-remote-switch (not *t4-remote-on*))
                                    (error (e) (setf said (format nil "! ~A" e))))
                                  (setf busy nil dirty t))
                                *kiln-frame-queue*)))
                       (:send-link
                        (setf said (if (t4-send-owner-link) "sending the login link"
                                       "! no gateway running to send it")))
                       (:rescan
                        ;; shown as busy for one frame, then the walk (it blocks the desk a second or two)
                        (setf busy t)
                        (push (lambda ()
                                (ignore-errors (t4-usb-start))
                                (setf busy nil dirty t))
                              *kiln-frame-queue*))))
                   (setf dirty t)))))
      (values (lambda (down keysym) (key down keysym))
              (lambda (mask x y)
                ;; the wheel (buttons 4 and 5) moves the list
                (when (and (eq tab :network) (logtest mask 24))
                  (setf top (max 0 (+ top (if (logbitp 3 mask) -1 1))) dirty t))
                (let ((now (logbitp 0 mask)))
                  (when (and now (not was)) (press x y))
                  (setf was now)))
              (lambda ()
                ;; Network and Remote follow what they show: redrawn while shown
                (when (and (member tab '(:network :remote))
                           (> (- (get-internal-real-time) drawn-at)
                              (if (eq tab :network) (floor internal-time-units-per-second 3) internal-time-units-per-second)))
                  (setf dirty t))
                ;; what is in range, asked when the tab is opened and each 20 s until a network is joined
                (when (and (eq tab :network)
                           (or (null asked-at) (> (- (get-internal-real-time) asked-at) (* 20 internal-time-units-per-second)))
                           (eq (getf (%t4s-wk 'wk-view) :phase) :idle))
                  (setf asked-at (get-internal-real-time))
                  (%t4s-wk 'wk-scan))
                (when dirty
                  (setf dirty nil drawn-at (get-internal-real-time))
                  (redraw)
                  t))
              nil nil
              (lambda (w h) (glass:fb-resize fb w h +t4s-bg+) (setf width w height h dirty t))
              t))))

(defun %t4s-network-app (fb) (t420-settings-app fb :network))
(defun %t4s-on-desk (desk dw dh)
  "app.lisp's desk-setup hook: Settings on the root menu, and Network, which is its Network tab."
  (%kiln-desk-register-app desk "Settings" #'t420-settings-app
                           :width (min dw 560) :height (min (- dh 60) 400))
  (%kiln-desk-register-app desk "Network" #'%t4s-network-app
                           :width (min dw 560) :height (min (- dh 60) 400)))

(pushnew '%t4s-on-desk *kiln-desk-setup-hooks*)

(defun %t4s-first-windows (desk dw dh)
  "app.lisp's desk-setup hook: the desk starts with the Station Clock at the left and Activity at the
   right -- open from the start, they hold the desk's recent past (the sweep's hitches, the last
   120 s of frames and memory) for whoever looks, or a webcam's recording, after a freeze."
  (declare (ignore desk dh))
  (setq *kiln-desk-first-windows* (list (list "Station Clock" 16 48)
                                        (list "Activity" (max 16 (- dw 460 16)) 48))))

(pushnew '%t4s-first-windows *kiln-desk-setup-hooks*)
