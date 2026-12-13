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
;;;;   Network  what the IP stack has (address, gateway, DNS, over which link), the wired port's
;;;;            boot result, and the Intel 6205: the card, its firmware's health, the network
;;;;            joined (signal, WPA2, traffic) and the networks heard.  Read only; redrawn every
;;;;            second while shown.  The station is net/wifi.lisp's, loaded when WiFi is wanted,
;;;;            so its functions are called by name here.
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

(defun %t4s-wifi ()
  "The 6205 and its station, for the Network panel: a plist."
  (let* ((dev (and (boundp '*t4i-dev*) *t4i-dev*))
         (st (and dev (fboundp 'wifi-status) (ignore-errors (funcall 'wifi-status dev))))
         (bss (getf st :bss))
         (table (and dev (fboundp 'wifi-dev-bss-table) (ignore-errors (funcall 'wifi-dev-bss-table dev))))
         (ap (and bss (cdr (assoc (second bss) table :test #'string=)))))
    (list :card *t4i*
          :fw (cond (*t4i-fw* (format nil "~D KB loaded" (floor (length *t4i-fw*) 1024)))
                    (*t4i-fw-lba* "on the disk")
                    (t "not on this disk (kiln t420 --wifi-firmware)"))
          :sw-err (and *t4i* (ignore-errors (logtest (%t4i-r 8) #x02000000)))
          :mac (and *t4i-otp* (ignore-errors (format nil "~{~2,'0X~^:~}" (coerce (getf (t4i-otp-info) :mac) 'list))))
          :status st :rssi (getf ap :rssi)
          :networks (sort (copy-list (if table (mapcar #'cdr table) *t4i-bss*)) #'>
                          :key (lambda (b) (or (getf b :rssi) -200)))
          :said (first *t4i-log*))))

;;; ---- the owner: who the gateway serves and sends the login link -----------------------------

(defun %t4s-call (pkg name &rest args)
  "PKG::NAME applied to ARGS when the package and function exist (the gateway is a separate
   system, in a build only with glass-webrtc/nostr-lean), else NIL."
  (let* ((p (find-package pkg)) (f (and p (find-symbol name p))))
    (when (and f (fboundp f)) (apply f args))))

(defun %t4s-owner-from-nsec (text)
  "The npub of the nsec TEXT.  The secret's bytes are zeroed before this returns; only the public
   key leaves.  An owner is a public key, and a box holding someone's secret would be a box that
   could sign as them."
  (let ((sk (funcall (find-symbol "NSEC-DECODE" "CL-NOSTR.BECH32") text)))
    (unwind-protect
         (funcall (find-symbol "NPUB-ENCODE" "CL-NOSTR.BECH32")
                  (funcall (find-symbol "PUBLIC-KEY-OF-SECRET" "CL-NOSTR.KEYS") sk))
      (when (vectorp sk) (fill sk 0)))))

(defun t4-set-owner (text)
  "Make TEXT -- an npub, 64 hex, a NIP-05 name, or an nsec (kept only as its npub) -- the desk's
   owner: checked (a NIP-05 name is resolved, which needs the network), written to the data
   volume's settings as :OWNER, and given to the gateway: a running one allows the new owner and
   sends them a login link, one that was off starts.  (values T what-was-saved) or (values NIL
   why).  Every other setting is kept."
  (let* ((text (string-trim '(#\Space #\Tab #\Newline #\Return) text))
         (owner (cond ((zerop (length text)) nil)
                      ((and (> (length text) 4) (string-equal "nsec" text :end2 4))
                       (ignore-errors (%t4s-owner-from-nsec text)))
                      (t text))))
    (cond
      ((null owner) (values nil (if (zerop (length text)) "nothing typed" "not a valid nsec")))
      ((not (find-package "GLASS")) (values nil "this desk has no glass/nostr to check it with"))
      ((null (%t4s-call "GLASS" "NORMALIZE-PUBKEY" owner))
       (values nil (if (find #\@ owner)
                       "that NIP-05 name did not resolve (is the network up?)"
                       "not an npub, a hex key or a NIP-05 name")))
      ((not (and (boundp '*t4-data*) *t4-data*)) (values nil "no data volume to keep it on"))
      (t
       (let ((settings (copy-list (t4-settings))))
         (setf (getf settings :owner) owner)
         (t4-data-write *t4-data-settings*
                        (let ((*package* (find-package :keyword))) (prin1-to-string settings))))
       (let ((gw (find-package "T420-GATEWAY")))
         (when gw
           (let ((state (symbol-value (find-symbol "*STATE*" gw))))
             (cond ((eq state :running)
                    (%t4s-call "ZERO-GATEWAY" "SETENV" "GLASS_NOSTR_ALLOW" owner)
                    (%t4s-call "GLASS" "REFRESH-NOSTR-ALLOW")
                    (t4-send-owner-link owner))
                   ((eq state :waiting))
                   (t (setf (symbol-value (find-symbol "*FIRST-TICK-AT*" gw)) nil
                            (symbol-value (find-symbol "*STATE*" gw)) :waiting))))))
       (values t owner)))))

(defun t4-send-owner-link (&optional (owner (t4-setting :owner)))
  "Have the running gateway send OWNER a login link (its tries, every few seconds, until a relay
   takes it).  NIL when there is no gateway running."
  (let ((gw (find-package "T420-GATEWAY")))
    (when (and gw owner (eq (symbol-value (find-symbol "*STATE*" gw)) :running))
      (flet ((set (name v) (setf (symbol-value (find-symbol name gw)) v)))
        (set "*LINK-OWNER*" owner) (set "*LINK-TRIES*" 0) (set "*LINK-AT*" 0)
        (set "*LINK-RESULT*" nil) (set "*LINK-DUE*" t))
      t)))

(defun %t4s-gateway-line ()
  "The gateway's state in a line, for Remote."
  (let ((st (%t4s-call "T420-GATEWAY" "STATUS")))
    (cond ((not (find-package "T420-GATEWAY")) "not in this build (kiln t420 --with glass-webrtc/nostr-lean)")
          ((null st) "?")
          (t (let ((state (getf st :state)) (link (getf st :link)) (viewers (getf st :viewers)))
               (format nil "~(~A~)~@[  -- link ~(~A~)~]~:[~;  -- ~:*~D viewer~:P~]"
                       (if (consp state) (first state) state)
                       (cond ((consp link) (format nil "being sent (try ~D)" (getf (rest link) :tries)))
                             (link link))
                       (and (listp viewers) viewers (length viewers))))))))

(defun %t4s-keysym-char (ks)
  "The character an X11 KEYSYM types, or NIL."
  (cond ((<= #x20 ks #x7e) (code-char ks))
        ((<= #xa0 ks #xff) (code-char ks))
        ((<= #x1000000 ks #x110ffff) (code-char (- ks #x1000000)))))

(defun t420-settings-app (fb)
  "The Settings window.  A desk make-fn."
  (let ((tab :usb) (hits '()) (dirty t) (drawn-at 0) (was nil) (busy nil) (ctrls (ignore-errors (%t4s-ehci-controllers)))
        (typed (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)) (said nil))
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
                                        (cond (ours "modus") ((member (list 0 dev fn) *t4-usb-controllers* :test #'equal)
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
                     (let* ((role (cond ((and (aref *t4u-hid* 0) (eq d (first (aref *t4u-hid* 0)))) "keyboard")
                                        ((and (aref *t4u-hid* 1) (eq d (first (aref *t4u-hid* 1)))) "mouse")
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
               (text 112 y (format nil "keyboard; TrackPoint / touchpad ~:[not answering~;on~]" *t4-mouse-ok*)
                     :size 12))
             (row (y label value &key (color +t4s-ink+))
               (text 12 y label :size 13 :bold t)
               (text 112 y value :size 12 :color color)
               (+ y 20))
             (network-panel (y)
               (let ((ip (%t4s-stack)) (w (ignore-errors (%t4s-wifi)))
                     (wired (and (boundp '*t4-ip*) (symbol-value '*t4-ip*))))
                 (setq y (row y "Address"
                              (cond ((null (getf ip :ip)) "none")
                                    (t (format nil "~A~@[ / ~A~]  over ~A" (getf ip :ip) (getf ip :mask)
                                               (if (and (boundp '*t4i-net-on*) *t4i-net-on*)
                                                   "WiFi" "Ethernet"))))
                              :color (if (getf ip :ip) +t4s-ink+ +t4s-dim+)))
                 (setq y (row y "Gateway" (format nil "~:[none~;~:*~A~]~@[  (~A)~]~@[   DNS ~A~]"
                                                 (getf ip :gw) (getf ip :gw-mac) (getf ip :dns))))
                 (setq y (row y "Ethernet" (cond ((consp wired) (format nil "~{~D~^.~} at boot" wired))
                                                (wired (format nil "~A" wired))
                                                (t "not started"))
                              :color +t4s-dim+))
                 (incf y 6)
                 (text 12 y "WiFi" :size 13 :bold t)
                 (text 112 y (cond ((null w) "?")
                                   ((getf w :card) (format nil "Intel 6205 at ~{~2,'0X:~2,'0X.~D~}~@[  ~A~]"
                                                           (getf (getf w :card) :bdf) (getf w :mac)))
                                   (t "Intel 6205: not started"))
                       :size 12)
                 (incf y 20)
                 (when w
                   (setq y (row y "Firmware" (format nil "~A~:[~;  -- ERROR (SW_ERR): restart with T4I-START~]"
                                                     (getf w :fw) (getf w :sw-err))
                                :color (if (getf w :sw-err) #xff7b72 +t4s-ink+)))
                   (let* ((st (getf w :status)) (bss (getf st :bss)) (stats (getf st :stats)))
                     (setq y (row y "Network"
                                  (cond ((null st) "no station (net/wifi.lisp not loaded or not joined)")
                                        ((and bss (eq (getf st :state) :associated))
                                         (format nil "~A  ch ~D~@[  ~D dBm~]  ~:[WPA2 handshake pending~;WPA2, port open~]"
                                                 (first bss) (third bss) (getf w :rssi) (getf st :port)))
                                        (t (format nil "~(~A~)" (getf st :state))))
                                  :color (if (getf st :port) +t4s-accent+ +t4s-ink+)))
                     (when stats
                       (setq y (row y "Traffic" (format nil "~D in (~D data), ~D out (~D data), ~D dropped"
                                                        (getf stats :rx 0) (getf stats :rx-data 0)
                                                        (getf stats :tx 0) (getf stats :tx-data 0)
                                                        (getf stats :dropped 0))
                                    :color +t4s-dim+))))
                   (when (getf w :networks)
                     (text 12 y "Heard" :size 13 :bold t)
                     (loop for b in (getf w :networks) for i below 5
                           do (text 112 y (format nil "~A  ch ~D~@[  ~D dBm~]~:[~;  secured~]"
                                                  (let ((n (getf b :ssid))) (if (and n (plusp (length n))) n "(hidden)"))
                                                  (getf b :channel) (getf b :rssi)
                                                  (or (getf b :rsn) (getf b :rsn-ie) (getf b :privacy)))
                                    :size 12 :color +t4s-dim+)
                              (incf y 17))
                     (incf y 3))
                   (when (getf w :said)
                     (row y "Driver" (getf w :said) :color +t4s-dim+)))))
             (remote-panel (y)
               (let ((owner (ignore-errors (t4-setting :owner))))
                 (setq y (row y "Owner" (or owner "none -- the gateway does not run")
                              :color (if owner +t4s-ink+ +t4s-dim+)))
                 (setq y (row y "Gateway" (%t4s-gateway-line)))
                 (incf y 10)
                 (text 12 y "New owner" :size 13 :bold t)
                 (incf y 20)
                 ;; the field: what is typed, an nsec shown only as dots
                 (glass:fb-rect fb 12 y 400 24 #x0b0f14)
                 (text 18 (+ y 5)
                       (let ((s (coerce typed 'simple-string)))
                         (format nil "~A_" (if (and (> (length s) 3) (string-equal "nsec" s :end2 4))
                                               (concatenate 'string "nsec" (make-string (- (length s) 4) :initial-element #\*))
                                               (if (> (length s) 52) (subseq s (- (length s) 52)) s))))
                       :size 12)
                 (push (list (list :field) 12 y 400 24) hits)
                 (button 420 y 60 24 (if busy "..." "Save") (list :save-owner) :size 12)
                 (incf y 30)
                 (text 12 y "an npub, a hex key or a NIP-05 name (name@domain); an nsec is kept only as its npub"
                       :size 11 :color +t4s-dim+)
                 (incf y 18)
                 (when said (text 12 y said :size 12 :color (if (eql (char said 0) #\!) #xff7b72 +t4s-accent+)))
                 (incf y 26)
                 (button 12 y 100 24 "Send link" (list :send-link) :size 12)))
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
             (save-owner ()
               ;; shown as busy for one frame, then the check (a NIP-05 name is a network lookup)
               (setf busy t)
               (let ((text (coerce typed 'simple-string)))
                 (fill typed #\Nul) (setf (fill-pointer typed) 0)
                 (push (lambda ()
                         (multiple-value-bind (ok what) (ignore-errors (t4-set-owner text))
                           (setf said (cond (ok (format nil "saved: the owner is ~A" what))
                                            (what (format nil "! ~A" what))
                                            (t "! could not save it"))))
                         (fill text #\Nul)
                         (setf busy nil dirty t))
                       *kiln-frame-queue*)))
             (key (down ks)
               (when (and down (eq tab :remote) (not busy))
                 (cond ((= ks #xff0d) (save-owner))
                       ((= ks #xff08) (when (plusp (fill-pointer typed))
                                        (setf (char typed (1- (fill-pointer typed))) #\Nul)
                                        (decf (fill-pointer typed))))
                       ((= ks #xff1b) (fill typed #\Nul) (setf (fill-pointer typed) 0))
                       (t (let ((c (%t4s-keysym-char ks)))
                            (when (and c (< (fill-pointer typed) 200)) (vector-push-extend c typed)))))
                 (setf dirty t)))
             (press (x y)
               (let ((h (find-if (lambda (h) (destructuring-bind (k hx hy hw hh) h
                                               (declare (ignore k))
                                               (and (<= hx x (+ hx hw)) (<= hy y (+ hy hh)))))
                                 hits)))
                 (when h
                   (let ((k (first h)))
                     (case (first k)
                       (:tab (setf tab (second k)))
                       (:save-owner (save-owner))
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
                (let ((now (logbitp 0 mask)))
                  (when (and now (not was)) (press x y))
                  (setf was now)))
              (lambda ()
                ;; the Network tab follows the link: redrawn each second while shown
                (when (and (member tab '(:network :remote))
                           (> (- (get-internal-real-time) drawn-at) internal-time-units-per-second))
                  (setf dirty t))
                (when dirty
                  (setf dirty nil drawn-at (get-internal-real-time))
                  (redraw)
                  t))
              nil nil
              (lambda (w h) (glass:fb-resize fb w h +t4s-bg+) (setf dirty t))
              t))))

(defun %t4s-on-desk (desk dw dh)
  "app.lisp's desk-setup hook: Settings on the root menu."
  (%kiln-desk-register-app desk "Settings" #'t420-settings-app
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
