;;;; desk-settings.lisp -- the Settings window of every bare desk: Network, Remote, Shares and Desk, and before them the
;;;; tabs of the machine it runs on (*T4S-TABS*: a PC's Display and USB are t420-settings.lisp's, a PowerPC Mac's is
;;;; modus scripts/ppcmac/ppcmac-settings.lisp's).
;;;;
;;;;   Network  the address the desk has and over what; the wired port; and Wi-Fi, set up here: on and
;;;;            off, the networks in range (signal, lock, saved, joined), a password typed for one, a
;;;;            network that hides its name, disconnect, forget, and whether the cable or Wi-Fi is
;;;;            used when there are both.  It shows and asks t420-wifi-keep.lisp (WK-VIEW, WK-JOIN ...),
;;;;            which does the work; redrawn a few times a second while shown.  A typed password is dots
;;;;            unless Show is on, and is wiped from here when it is handed over.
;;;;   Remote   who owns this desk over the nostr gateway (t420-gateway.lisp): the data volume's
;;;;            :OWNER, typed here as an npub, a hex key or a NIP-05 name and saved to
;;;;            /settings.lisp (T4-SET-OWNER), the gateway's state, and Send link.
;;;;   Shares   the file servers Files shows under Network (t420-shares.lisp): connect, disconnect, forget,
;;;;            and a new one typed in.
;;;;   Other desks  the desks this one knows, which may run anything here (desk-desks.lisp).
;;;;   Desk     dark or light (pc-look.lisp), and the time zone.
;;;; Registered on the desk through app.lisp's *KILN-DESK-SETUP-HOOKS*.

(define-symbol-macro +t4s-bg+ (glass:look :paper))
(define-symbol-macro +t4s-ink+ (glass:look :ink))
(define-symbol-macro +t4s-dim+ (glass:look :dim))
(define-symbol-macro +t4s-button+ (glass:look :plate))
(define-symbol-macro +t4s-accent+ (glass:look :good))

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

;;; ---- a machine's tabs ----------------------------------------------------------------------------

(defvar *t4s-tabs* '()
  "The machine's own tabs, before the shared ones: (KEY LABEL WIDTH PANEL LIVE) each, PANEL a function of the y it
   starts at, called to draw with the functions below; LIVE: each second while it is shown.  A sixth, if there is
   one, is a function of each keysym pressed there.")
(defvar *t4s-first-tab* nil "The tab Settings opens with; NIL: the first.")
(defvar *t4s-aside* nil
  "What is slow -- a name looked up, a server asked -- is given to this function to call.  NIL: the desk calls it after
   the next frame, and stands still meanwhile.")
(defun %t4s-later (f) (if *t4s-aside* (funcall *t4s-aside* f) (push f *kiln-frame-queue*)))

(defvar *t4s-fb* nil "While a panel draws: the window,")
(defvar *t4s-hits* '() "what can be clicked in it, ((KIND . MORE) X Y W H) each,")
(defvar *t4s-busy* nil "whether something slow is under way,")
(defvar *t4s-said* nil "and what the last of that said, a string or NIL; an error begins with !.")
(defvar *t4s-width* 560)
(defun %t4s-text (x y s &key (size 13) (color +t4s-ink+) bold)
  (glass:fb-text *t4s-fb* x y s :size size :color color :font (glass:default-font bold)))
(defun %t4s-button (x y w h label does &key on default)
  "DOES: a function called when it is clicked; (:LATER F): F is slow, and every button waits for it."
  (glass:fb-button *t4s-fb* x y w h label :on on :default default)
  (push (list (if (functionp does) (list :do does) does) x y w h) *t4s-hits*))
(defun %t4s-row (y label value &key (color +t4s-ink+))
  "A line of facts.  The y of the next."
  (%t4s-text 12 y label :bold t)
  (%t4s-text 112 y value :size 12 :color color)
  (+ y 20))

;;; ---- the Desk tab --------------------------------------------------------------------------------

(defun %t4s-zone-set (west)
  "The clock's zone, WEST hours west of UTC as CL counts them; kept."
  (setq *kiln-time-zone* (max -14 (min 12 west)))
  (t4-setting-keep :time-zone *kiln-time-zone*))
(defun %t4s-zone-text (west)
  (multiple-value-bind (h part) (floor (abs west))
    (format nil "UTC~:[~:[-~;+~]~D~@[:~2,'0D~]~;~]" (zerop west) (minusp west) h (and (plusp part) (floor (* 60 part))))))

(defun %t4s-desk-panel (y)
  (let ((desk *kiln-desk*))
    (when (and (fboundp '%pc-look-asked) (%wm-desk-p desk) (%wm-sym "WM-SET-LOOK"))
      (let ((dark (not (eq glass:*look* :light))))
        (%t4s-text 12 (+ y 5) "Look" :bold t)
        (flet ((to (look) (lambda () (%wm-call "WM-SET-LOOK" desk look) (t4-setting-keep :look look))))
          (%t4s-button 112 y 60 24 "Dark" (to :dark) :on dark)
          (%t4s-button 178 y 60 24 "Light" (to :light) :on (not dark))))
      (incf y 36))
    (%t4s-text 12 (+ y 5) "Time zone" :bold t)
    (%t4s-button 112 y 28 24 "-" (lambda () (%t4s-zone-set (+ *kiln-time-zone* 1))))
    (%t4s-text 150 (+ y 5) (%t4s-zone-text *kiln-time-zone*))
    (%t4s-button 220 y 28 24 "+" (lambda () (%t4s-zone-set (- *kiln-time-zone* 1))))
    (multiple-value-bind (s m h) (decode-universal-time (get-universal-time) *kiln-time-zone*)
      (%t4s-text 262 (+ y 5) (format nil "~2,'0D:~2,'0D:~2,'0D" h m s) :color +t4s-dim+))
    (incf y 34)
    (unless (t4-data-kept-p)
      (%t4s-text 12 y "Kept until this machine restarts: nothing here keeps settings." :size 11 :color +t4s-dim+))))

;;; ---- the window ----------------------------------------------------------------------------------

(defun desk-settings-app (fb &optional (tab (or *t4s-first-tab* (first (first *t4s-tabs*)) :network)))
  "The Settings window, TAB shown first.  A desk make-fn."
  (let ((hits '()) (dirty t) (drawn-at 0) (was nil) (busy nil)
        ;; Shares: what is typed, a string a field, and the field typed into
        (form (loop for k in '(:name :host :share :user :password)
                    collect (cons k (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))))
        (at :name)
        (editing nil) (typed (make-array 0 :element-type 'character :adjustable t :fill-pointer 0)) (said nil)
        ;; Network: the network picked (an SSID, :OTHER or NIL), the hidden one's name, what is typed
        ;; into (:PASSWORD or :NAME), whether it shows, and the list's first row
        (picked nil) (name (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
        (into :password) (show nil) (top 0) (width 560) (height 400) (asked-at nil) (retype nil)
        (tabs (append *t4s-tabs* '((:network "Network" 72) (:remote "Remote" 66))
                      (when (fboundp 't4-share-servers) '((:shares "Shares" 64)))
                      (when (fboundp '%t4s-desks-panel) '((:desks "Other desks" 92 %t4s-desks-panel t %t4s-desks-key)))
                      '((:desk "Desk" 52 %t4s-desk-panel t)))))
    (labels ((text (x y s &key (size 13) (color +t4s-ink+) bold)
               (glass:fb-text fb x y s :size size :color color :font (glass:default-font bold)))
             (button (x y w h label kind &key on default)
               (glass:fb-button fb x y w h label :on on :default default)
               (push (list kind x y w h) hits))
             (row (y label value &key (color +t4s-ink+))
               (text 12 y label :size 13 :bold t)
               (text 112 y value :size 12 :color color)
               (+ y 20))
             (bars (x y rssi color)
               ;; four bars, those the signal reaches in COLOR
               (let ((n (or (%t4s-wk 'wk-bars rssi) 0)))
                 (dotimes (i 4)
                   (let ((h (+ 3 (* 3 i))))
                     (glass:fb-rect fb (+ x (* 5 i)) (+ y (- 13 h)) 3 h (if (< i n) color (glass:look :grid)))))))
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
                 (glass:fb-field fb x y w 24 shown :on on :hint label)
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
                 (glass:fb-rect fb 12 y (- width 24) 1 (glass:look :grid))
                 (incf y 10)
                 (text 12 (+ y 4) "Wi-Fi" :size 13 :bold t)
                 (if (null v)
                     (text 112 (+ y 4) "not in this desk" :size 12 :color +t4s-dim+)
                     (let ((able (not (member (getf v :phase) '(:no-card :no-station)))))
                       (when able
                         (button 60 y 44 22 (if (getf v :on) "On" "Off") (list :wifi (not (getf v :on))) :on (getf v :on))
                         (when (and (getf v :on) (not (member (getf v :phase) '(:switch :no-firmware))))
                           (button (- width 74) y 62 22 "Refresh" (list :look))))
                       (text (if able 112 60) (+ y 5) (fit (getf v :line) 12 (- width (if able 196 72))) :size 12
                             :color (ecase (getf v :kind) (:good +t4s-accent+) (:bad (glass:look :bad)) (:busy (glass:look :busy)) (:plain +t4s-dim+)))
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
                            (when (equal ssid picked) (glass:fb-rect fb 12 y (- width 24) 21 (glass:look :grid)))
                            (bars 18 (+ y 4) (getf n :rssi) ink)
                            (unless (eq sec :open) (padlock 44 (+ y 4) ink))
                            (text 62 (+ y 4) (fit (getf n :name) 12 (- width 62 24 (glass:text-width note :size 11))) :size 12 :color ink)
                            (text (- width 18 (glass:text-width note :size 11)) (+ y 5) note :size 11 :color +t4s-dim+)
                            (push (list (list :pick ssid) 12 y (- width 24) 22) hits)
                            (incf y 22)))
                 (when (< (- (length nets) top) rows)
                   (when (eq picked :other) (glass:fb-rect fb 12 y (- width 24) 21 (glass:look :grid)))
                   (text 62 (+ y 4) "Another network..." :size 12 :color +t4s-dim+)
                   (push (list (list :pick :other) 12 y (- width 24) 22) hits))
                 (when (> (1+ (length nets)) rows)
                   ;; more than fit: the wheel, or these
                   (button (- width 34) (- foot 1) 22 20 "v" (list :scroll rows))
                   (button (- width 60) (- foot 1) 22 20 "^" (list :scroll (- rows))))
                 (glass:fb-rect fb 12 (- foot 2) (- width 80) 1 (glass:look :grid))
                 (setq y (+ foot 8))
                 (cond
                   ((eq picked :other)
                    (typing 12 y 180 :name (coerce name 'simple-string) "network name")
                    (typing 198 y 164 :password (secret) "password (none if open)")
                    (button 368 y 52 24 (if show "Hide" "Show") (list :show))
                    (button 426 y 50 24 "Join" (list :join) :default (plusp (length name))))
                   ((null pick)
                    (text 12 (+ y 5) (if nets "Pick a network to join it." "") :size 12 :color +t4s-dim+))
                   ((getf pick :joined)
                    (button 12 y 90 24 "Disconnect" (list :leave))
                    (button 108 y 62 24 "Forget" (list :forget))
                    (if (eq (getf v :first) :wifi)
                        (button 176 y 120 24 "Use the cable first" (list :first :cable))
                        (unless (getf v :has-stack) (button 176 y 120 24 "Use Wi-Fi now" (list :first :wifi)))))
                   ((%t4s-wk 'wk-cannot (getf pick :security))
                    (text 12 (+ y 5) (fit (format nil "This desk cannot join it: ~A." (%t4s-wk 'wk-cannot (getf pick :security))) 12 (- width 24))
                          :size 12 :color +t4s-dim+))
                   ((and (getf pick :saved) (not (equal retype picked)))
                    (button 12 y 50 24 "Join" (list :join) :default t)
                    (button 68 y 62 24 "Forget" (list :forget))
                    (button 136 y 130 24 "Another password" (list :retype)))
                   ((eq (getf pick :security) :open)
                    (button 12 y 50 24 "Join" (list :join) :default t)
                    (text 72 (+ y 5) "No password: others can read what is not encrypted." :size 11 :color +t4s-dim+))
                   (t
                    (typing 12 y 290 :password (secret) "password")
                    (button 308 y 52 24 (if show "Hide" "Show") (list :show))
                    (button 366 y 50 24 "Join" (list :join) :default (<= 8 (length typed) 63))))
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
                 (glass:fb-field fb 90 y 360 24
                       (cond ((and on (> (length s) 3) (string-equal "nsec" s :end2 4))
                              (concatenate 'string "nsec" (make-string (- (length s) 4) :initial-element #\*)))
                             ;; the third word of a TURN setting, its password, as dots too
                             (on (let* ((a (and (eq key :turn) (position #\Space s)))
                                        (b (and a (position #\Space s :start (+ a 1)))))
                                   (if b (concatenate 'string (subseq s 0 (+ b 1))
                                                      (make-string (- (length s) b 1) :initial-element #\*))
                                       (copy-seq s))))
                             ((null s) "")
                             ((> (length s) 49) (format nil "~A..." (subseq s 0 46)))
                             (t s))
                       :on on :hint (if (eq key :turn) "none (optional)" "click to type it"))
                 (push (list (list :field key) 90 y 360 24) hits)
                 (when on (button 458 y 60 24 (if busy "..." "Save") (list :save)))
                 (+ y 30)))
             (remote-panel (y)
               (multiple-value-bind (line kind) (t4-remote-line)
                 (text 12 (+ y 5) "Access" :size 13 :bold t)
                 (when (find-package "T420-GATEWAY")
                   (button 90 y 76 24 (if *t4-remote-on* "Turn off" "Turn on") (list :switch) :on *t4-remote-on*))
                 (text (if (find-package "T420-GATEWAY") 176 90) (+ y 5) (if (> (length line) 58) (subseq line 0 58) line) :size 12
                       :color (ecase kind (:on +t4s-accent+) (:waiting (glass:look :busy)) (:failed (glass:look :bad)) (:off +t4s-dim+)))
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
                 (when said (text 12 y said :size 12 :color (if (eql (char said 0) #\!) (glass:look :bad) +t4s-accent+)))
                 (incf y 22)
                 (when (eq kind :on) (button 12 y 100 24 "Send link" (list :send-link)))
                 (unless (t4-data-kept-p)
                   (text 12 (+ y 34) "Kept until this machine restarts. To keep it, write it in CONFIG.TXT on the card:"
                         :size 11 :color +t4s-dim+)
                   (text 12 (+ y 49) "remote-access, remote-owner, remote-relays, remote-page, remote-turn." :size 11 :color +t4s-dim+))))
             ;; ---- Shares
             (form-text (k) (coerce (cdr (assoc k form)) 'simple-string))
             (form-wipe () (dolist (f form) (fill (cdr f) #\Nul) (setf (fill-pointer (cdr f)) 0)) (setf at :name))
             (form-field (x y w k label)
               (let ((s (form-text k)))
                 (glass:fb-field fb x y w 24 (if (eq k :password) (make-string (length s) :initial-element #\*) (fit s 13 (- w 12)))
                                 :on (eq at k) :hint label)
                 (push (list (list :at k) x y w 24) hits)))
             (shares-panel (y)
               (let ((servers (%t4s-wk 't4-share-servers)))
                 (cond ((not (fboundp 't4-share-servers)) (text 12 y "This desk has no file shares." :size 12 :color +t4s-dim+))
                       ((null servers) (text 12 y "No servers yet. Files shows them under Network." :size 12 :color +t4s-dim+) (incf y 24)))
                 (loop for s in servers repeat 6
                       do (let* ((s s) (n (getf s :name)) (up (%t4s-wk 't4-share-mounted-p n)))
                            (text 12 (+ y 4) (fit n 13 116 t) :bold t)
                            (text 134 (+ y 5) (fit (or (getf s :url) (format nil "~A/~@[~A~]" (getf s :host) (getf s :share))) 12 (- width 134 190))
                                  :size 12 :color (if up +t4s-accent+ +t4s-dim+))
                            (button (- width 178) y 90 24 (cond (busy "...") (up "Disconnect") (t "Connect"))
                                    (list :later (if up (lambda () (%t4s-wk 't4-share-unmount n) nil)
                                                     (lambda () (format nil "~A is at ~A" n (%t4s-wk 't4-share-mount s))))))
                            (button (- width 82) y 70 24 "Forget" (list :later (lambda () (%t4s-wk 't4-share-forget n) nil)))
                            (incf y 28)))
                 (when (fboundp 't4-share-add)
                   (glass:fb-rect fb 12 (+ y 4) (- width 24) 1 (glass:look :grid))
                   (incf y 14)
                   (text 12 y "A server to add (SMB: Windows, a Mac, a NAS)" :size 12 :color +t4s-dim+) (incf y 20)
                   (form-field 12 y 170 :name "what to call it") (form-field 188 y 200 :host "address or name")
                   (form-field 394 y 150 :share "the share's name") (incf y 30)
                   (form-field 12 y 170 :user "user (none: guest)") (form-field 188 y 200 :password "password")
                   (button 394 y 60 24 "Add" (list :share-add) :default (every (lambda (k) (plusp (length (form-text k)))) '(:name :host :share)))
                   (incf y 32)
                   (text 12 y "Kept in settings.lisp on the data volume, the password as it is." :size 11 :color +t4s-dim+) (incf y 20))
                 (when said (text 12 y (fit said 12 (- width 24)) :size 12 :color (if (eql (char said 0) #\!) (glass:look :bad) +t4s-accent+)))))
             (share-add ()
               (multiple-value-bind (ok why) (funcall 't4-share-add (form-text :name) (form-text :host) (form-text :share)
                                                      (copy-seq (form-text :user)) (copy-seq (form-text :password)))
                 (setf said (if ok "Added. Connect here, or choose it in Files." (format nil "! ~A" why)))
                 (when ok (form-wipe))))
             (form-key (ks)
               (let ((s (cdr (assoc at form))) (keys (mapcar #'car form)))
                 (cond ((= ks #xff0d) (if (eq at :password) (share-add) (setf at (second (member at keys)))))
                       ((= ks #xff09) (setf at (or (second (member at keys)) :name)))
                       ((= ks #xff08) (when (plusp (fill-pointer s)) (setf (char s (1- (fill-pointer s))) #\Nul) (decf (fill-pointer s))))
                       (t (let ((c (%t4s-keysym-char ks))) (when (and c (< (fill-pointer s) 120)) (vector-push-extend c s)))))))
             ;; ---- all of them
             (later (f)
               ;; shown as busy, then F, which answers what there is to say of it; an error is said
               (unless busy
                 (setf busy t said nil)
                 (%t4s-later (lambda ()
                               (let ((v (handler-case (funcall f) (error (e) (format nil "! ~A" e)))))
                                 (setf said (and (stringp v) (plusp (length v)) v) busy nil dirty t))))))
             (redraw ()
               (setf hits '())
               (glass:fb-fill fb +t4s-bg+)
               (let ((x 12))
                 (loop for (k label w) in tabs
                       do (button x 10 w 24 label (list :tab k) :on (eq tab k))
                          (incf x (+ w 6))))
               (case tab
                 (:network (network-panel 48))
                 (:remote (remote-panel 48))
                 (:shares (shares-panel 52))
                 (t (let ((*t4s-fb* fb) (*t4s-hits* '()) (*t4s-busy* busy) (*t4s-said* said) (*t4s-width* width))
                      (funcall (fourth (assoc tab tabs)) 48)
                      (setf hits (append *t4s-hits* hits))))))
             (wipe () (fill typed #\Nul) (setf (fill-pointer typed) 0))
             (save ()
               ;; shown as busy for one frame, then the check (a NIP-05 name is a network lookup)
               (setf busy t)
               (let ((text (copy-seq (coerce typed 'simple-string))) (key editing))
                 (wipe)
                 (%t4s-later
                       (lambda ()
                         (multiple-value-bind (ok what)
                             (handler-case (t4-remote-set key text) (error (e) (values nil (princ-to-string e))))
                           (setf said (if ok "saved" (format nil "! ~A" what)))
                           (when ok (setf editing nil)))
                         (fill text #\Nul)
                         (setf busy nil dirty t)))))
             (key (down ks)
               (when (and down (eq tab :network) picked) (network-key ks) (setf dirty t))
               (when (and down (eq tab :shares) (not busy)) (form-key ks) (setf dirty t))
               (let ((f (sixth (assoc tab tabs)))) (when (and down f (not busy)) (funcall f ks) (setf dirty t)))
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
                       (:do (funcall (second k)))
                       (:later (later (second k)))
                       (:at (setf at (second k)))
                       (:share-add (share-add))
                       (:tab (wipe) (setf (fill-pointer name) 0) (form-wipe)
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
                       ;; turning off says goodbye to whoever is connected
                       (:switch (later (lambda () (t4-remote-switch (not *t4-remote-on*)) nil)))
                       (:send-link
                        (setf said (if (t4-send-owner-link) "sending the login link"
                                       "! no gateway running to send it")))))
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
                ;; Network and Remote follow what they show, and so do other live tabs: redrawn while shown
                (when (and (or (member tab '(:network :remote)) (fifth (assoc tab tabs)))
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

(defun %t4s-network-app (fb) (desk-settings-app fb :network))
(defun t4-clock-settings ()
  "The time zone and the time server the settings name, for the desk's start and for whoever asks that server first."
  (let ((z (ignore-errors (t4-setting :time-zone)))) (when (and (realp z) (<= -14 z 12)) (setq *kiln-time-zone* z)))
  (let ((s (ignore-errors (t4-setting :time-server)))) (when (stringp s) (setq *t4-ntp-server* s))))
(defun %t4s-on-desk (desk dw dh)
  "app.lisp's desk-setup hook: Settings on the root menu, and Network, which is its Network tab."
  (t4-clock-settings)
  (%kiln-desk-register-app desk "Settings" #'desk-settings-app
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
