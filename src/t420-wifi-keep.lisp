;;;; t420-wifi-keep.lisp -- the desk's Wi-Fi: on, joined, and kept that way, with the desk running.
;;;;
;;;; The driver (t420-wifi.lisp) and the station (modus net/wifi.lisp, net/wpa.lisp) do one thing at a
;;;; time and wait for it.  This runs them on a COROUTINE the idle loop resumes once a pass
;;;; (WK-TICK): each of their waits goes back to the desk, so bring-up, a scan, the passphrase's key and
;;;; a join never hold a frame up.  What a person asks for (Settings, Network) is an ORDER on a list;
;;;; between orders the coroutine keeps what was asked for true: the card up, the best saved network in
;;;; range joined, joined again when it is lost, the firmware started again when it stops.
;;;;
;;;; ONE IP STACK.  modus.net has one address and one NIC.  The cable has it while there is one (or a USB
;;;; adapter); Wi-Fi joined meanwhile stands by, and gets the stack two seconds after the cable is out.
;;;; It goes back when the cable has a link again.  "Use Wi-Fi" (WK-FIRST :WIFI) turns that round until
;;;; the next start.  The wired driver keeps its place in the stack's state block, so the block is put
;;;; aside whole and comes back whole.  A move ends the TCP connections of the address it left: their
;;;; owners see an end and connect again, rather than wait minutes for a timeout.
;;;;
;;;; WHO MAY TOUCH THE CARD.  Any thread may run the network under MODUS-INT's *NET-LOCK*
;;;; (tcp-conns.lisp), and that sends and receives through this driver.  So a pass of the coroutine is
;;;; run with the lock held, and nothing of it is kept from pass to pass but the driver's own state,
;;;; which is whole at every wait.
;;;;
;;;; SECRETS.  What is saved for a network is its pairwise master key, not its passphrase: enough to join
;;;; that network and no use for anything else.  A typed passphrase is wiped once the key is made.
;;;; Neither is ever logged.  A saved network is only joined by itself where the network in range asks for
;;;; the same thing it did (an open one with a saved name is somebody else's).

(in-package :cl-user)

(defvar *wk-co* nil "The coroutine, :NONE where there can be none, or NIL before the first pass.")
(defvar *wk-orders* nil "What was asked for, oldest first: (:SCAN), (:JOIN SSID SECRET KEEP), (:LEAVE), ...")
(defvar *wk-phase* :new
  "What it is doing or stands at: :NEW, :NO-STATION (an image without it), :NO-CARD, :NO-FIRMWARE, :SWITCH (the radio switch is off), :OFF,
   :STARTING, :IDLE, :SCANNING, :KEY, :JOINING, :ADDRESS, :JOINED, :FAILED.")
(defvar *wk-ssid* nil "The network being joined, or joined.")
(defvar *wk-said* nil "(KIND . TEXT) about the last thing asked for: KIND :BAD or :GOOD.")
(defvar *wk-networks* nil "The last scan's: plists (:SSID :RSSI :SECURITY :BSS), strongest first.")
(defvar *wk-scanned-at* nil)
(defvar *wk-first* :cable "Who has the IP stack when both could: :CABLE or :WIFI.")
(defvar *wk-hold* nil "T after Disconnect: no network is joined by itself until one is asked for.")
(defvar *wk-bad* nil "SSIDs whose saved key was refused: not tried again by themselves.")
(defvar *wk-next* 0 "When (ms) the next try by itself is due.")
(defvar *wk-wait* 0 "How long (ms) the last wait for it was.")
(defvar *wk-cable* nil "The wired stack put aside: a plist, :USB, or NIL.")
(defvar *wk-moved* nil "T once the stack has been moved: DHCP on the wire is this file's from then on.")
(defvar *wk-dhcp-got* nil "The last DHCP reply for us: a plist.")
(defvar *wk-address* nil "Whether the stack's NIC of now has its address: T, or NIL.")
(defvar *wk-heard-at* 0 "When (ms) a frame last came from the network joined.")
(defvar *wk-alive-at* 0)
(defvar *wk-unanswered* 0 "Frames in a row the network did not acknowledge.")

(defun %wk-ms () (floor (get-internal-real-time) (floor internal-time-units-per-second 1000)))

;;; ---- the coroutine --------------------------------------------------------------------------------

(defun %wk-inside-p () (plusp (modus-int::coroutine-current)))
(defun %wk-yield ()
  "Back to the desk until its next idle pass, when called on the coroutine."
  (when (%wk-inside-p) (modus-int::coroutine-transfer 0 nil)))
(defun %wk-pause (ms)
  "Wait on the coroutine, the card's ring drained meanwhile, until MS pass or something is asked for."
  (let ((end (+ (%wk-ms) ms)))
    (loop until (or *wk-orders* (>= (%wk-ms) end)) do (%wk-pump) (%wk-yield))))

(defun %wk-net-lock () (and (boundp 'modus-int::*net-lock*) (symbol-value 'modus-int::*net-lock*)))

(defun wk-tick ()
  "The idle hook: one pass of the coroutine; then, with the stack on Wi-Fi, what came in through it."
  (unless (or (eq *wk-co* :none) (and *wk-co* (%wk-inside-p)))
    (unless *wk-co*
      (cond ((not (and (fboundp 'modus-int::coroutine-create) (fboundp 'wifi-join)))
             (setq *wk-co* :none *wk-phase* :no-station))
            ((not (or *t4i* (%t4i-find))) (setq *wk-co* :none *wk-phase* :no-card))
            (t (setq *t4i-yield* '%wk-yield *wpa-random-octets* '%wk-random)
               (setq *wk-co* (modus-int::coroutine-create '%wk-run)))))
    (when (integerp *wk-co*)
      (let ((lock (%wk-net-lock)))
        (if lock
            (sb-thread:with-recursive-lock (lock) (modus-int::coroutine-transfer *wk-co* nil))
            (modus-int::coroutine-transfer *wk-co* nil)))
      (when *t4i-net-on* (%t4-net-idle)))))

(defun %wk-random (n)
  (let* ((p (find-package "NATRIUM")) (f (and p (find-symbol "RANDOM-BYTES" p))))
    (if (and f (fboundp f)) (funcall f n) (error "no randomness for the handshake"))))

(defun %wk-run (value)
  (declare (ignore value))
  (loop
    (handler-case (%wk-pass)
      (error (e)
        (%t4i-say "~A" e)
        (setq *wk-phase* :failed *wk-said* (cons :bad "The Wi-Fi driver had an error; it tries again."))
        (%wk-card-down) (setq *wk-next* (+ (%wk-ms) 10000))
        (%wk-pause 10000)))
    (%wk-yield)))

;;; ---- saved networks -------------------------------------------------------------------------------
;;; /settings.lisp's :WIFI: (:ON :NO) when it was turned off, and :KNOWN, ((SSID . KEY) ...), the one
;;; joined last first; KEY is the PMK in hex, or :OPEN.  SSIDs are strings of an octet a character.

(defvar *wk-saved* :unread)
(defvar *wk-kept* nil "Whether what was saved last is on the disk.")
(defun %wk-saved ()
  (when (eq *wk-saved* :unread)
    (setq *wk-kept* (t4-data-kept-p))
    (setq *wk-saved* (let ((v (ignore-errors (t4-setting :wifi)))) (and (listp v) (evenp (length v)) v))))
  *wk-saved*)
(defun %wk-save (key value)
  (let ((v (copy-list (%wk-saved))))
    (setf (getf v key) value)
    (setq *wk-saved* v *wk-kept* (t4-setting-keep :wifi v))))
(defun %wk-known () (getf (%wk-saved) :known))
(defun %wk-key (ssid) (cdr (assoc ssid (%wk-known) :test #'equal)))
(defun %wk-remember (ssid key)
  (%wk-save :known (cons (cons ssid key) (remove ssid (%wk-known) :key #'car :test #'equal))))
(defun wk-on-p () (not (eq (getf (%wk-saved) :on) :no)))

(defun %wk-hex (octets) (format nil "~(~{~2,'0X~}~)" (coerce octets 'list)))
(defun %wk-unhex (s)
  (let ((v (make-array (floor (length s) 2) :element-type '(unsigned-byte 8))))
    (dotimes (i (length v) v) (setf (aref v i) (parse-integer s :start (* 2 i) :end (* 2 (1+ i)) :radix 16)))))

;;; ---- names ----------------------------------------------------------------------------------------

(defun wk-name (ssid)
  "SSID as a person reads it: UTF-8 where it is that, controls left out."
  (let* ((octets (map '(vector (unsigned-byte 8)) (lambda (c) (logand (char-code c) #xFF)) ssid))
         (s (or (ignore-errors (%wk-utf8 octets)) ssid)))
    (remove-if (lambda (c) (or (< (char-code c) 32) (<= 127 (char-code c) 159))) s)))
(defun %wk-utf8 (v)
  "The string V is in UTF-8, or an error."
  (let ((out nil) (i 0) (n (length v)))
    (loop while (< i n)
          do (let* ((b (aref v i)) (k (cond ((< b #x80) 0) ((<= #xC2 b #xDF) 1) ((<= #xE0 b #xEF) 2)
                                            ((<= #xF0 b #xF4) 3) (t (error "not UTF-8"))))
                    (c (if (zerop k) b (logand b (ash #x3F (- k))))))
               (loop for j from 1 to k
                     do (let ((x (aref v (+ i j)))) (unless (= (logand x #xC0) #x80) (error "not UTF-8"))
                          (setq c (logior (ash c 6) (logand x #x3F)))))
               (push (code-char c) out) (incf i (1+ k))))
    (coerce (nreverse out) 'string)))
(defun wk-ssid (typed)
  "What a person typed as a network's name, an octet a character."
  (let ((out nil))
    (loop for ch across typed
          do (let ((c (char-code ch)))
               (cond ((< c #x80) (push c out))
                     ((< c #x800) (push (logior #xC0 (ash c -6)) out) (push (logior #x80 (logand c #x3F)) out))
                     ((< c #x10000) (push (logior #xE0 (ash c -12)) out)
                      (push (logior #x80 (logand (ash c -6) #x3F)) out) (push (logior #x80 (logand c #x3F)) out))
                     (t (push (logior #xF0 (ash c -18)) out) (push (logior #x80 (logand (ash c -12) #x3F)) out)
                        (push (logior #x80 (logand (ash c -6) #x3F)) out) (push (logior #x80 (logand c #x3F)) out)))))
    (map 'string #'code-char (nreverse out))))

;;; ---- the card -------------------------------------------------------------------------------------

(defun %wk-joined-p ()
  (and *t4i-dev* (eq (wifi-dev-state *t4i-dev*) :associated) (wifi-dev-port-open *t4i-dev*)))

(defun %wk-pump ()
  "What the card has, taken in.  Data nobody will read (the stack is on the cable) is dropped."
  (when (and *t4i-dev* (%wk-card-up-p))
    (%t4i-pump)
    (unless *t4i-net-on* (setf (wifi-dev-eth-queue *t4i-dev*) nil))))

(defvar *wk-up* nil "T while the runtime firmware runs, as far as this knows.")
(defun %wk-card-up-p () *wk-up*)
(defun %wk-switch-on-p () (logbitp 27 (%t4i-r #x024)))

(defun %wk-card-down ()
  "The firmware stopped, the radio with it.  The stack stays where it is."
  (when *t4i-dev* (setf (wifi-dev-state *t4i-dev*) :idle (wifi-dev-port-open *t4i-dev*) nil))
  (when *t4i* (ignore-errors (%t4i-disable-ints) (%t4i-set #x020 #x1) (%t4i-sw-reset)))
  (setq *wk-up* nil))

(defun %wk-card-start ()
  "The card up and scannable: T, or NIL with *WK-PHASE* saying why."
  ;; found off before, and off still: no bring-up to say so again
  (when (and *t4i* (eq *wk-phase* :switch) (not (%wk-switch-on-p))) (return-from %wk-card-start nil))
  (setq *wk-phase* :starting)
  (cond ((not (or *t4i* (t4i-take))) (setq *wk-phase* :no-card) nil)
        ((not (or *t4i-fw* (t4i-read-firmware))) (setq *wk-phase* :no-firmware) nil)
        ((t4i-start 1)
         (let ((old *t4i-dev*))
           (if old
               (setf (wifi-dev-state old) :idle (wifi-dev-port-open old) nil)
               (t4i-wifi-dev))
           (setq *t4-idle-hooks* (remove '%t4i-idle *t4-idle-hooks*)))   ; WK-TICK is that, and more
         (let ((dev *t4i-dev*))
           (setq *t4i-frame-sink* (lambda (f rssi)
                                    (setq *wk-heard-at* (%wk-ms))
                                    (wifi-input dev f :rssi rssi))))
         (setq *wk-up* t *wk-phase* :idle)
         t)
        ;; bring-up stops at the switch: said as that
        ((and *t4i* (not (%wk-switch-on-p))) (setq *wk-phase* :switch *wk-networks* nil) nil)
        (t (setq *wk-phase* :failed *wk-said* (cons :bad "The Wi-Fi card did not start.")) nil)))

;;; ---- scanning and joining -------------------------------------------------------------------------

(defun %wk-scan (&optional ssid)
  "Scan, for SSID by name when given; *WK-NETWORKS* from everything heard."
  (setq *wk-phase* :scanning)
  (wifi-scan *t4i-dev* :ssid ssid)
  (let ((nets nil))
    (dolist (c (wifi-dev-bss-table *t4i-dev*))
      (let* ((b (cdr c)) (name (getf b :ssid)))
        (unless (wf-hidden-ssid-p name)
          (let* ((sec (wifi-bss-security b)) (rssi (or (getf b :rssi) -99))
                 (old (find-if (lambda (n) (and (equal (getf n :ssid) name) (eq (getf n :security) sec))) nets)))
            (cond ((null old) (push (list :ssid name :rssi rssi :security sec :bss b) nets))
                  ((> rssi (getf old :rssi)) (setf (getf old :rssi) rssi (getf old :bss) b)))))))
    (setq *wk-networks* (sort nets #'> :key (lambda (n) (getf n :rssi)))
          *wk-scanned-at* (%wk-ms))
    (setq *wk-phase* (if (%wk-joined-p) :joined :idle))
    *wk-networks*))

(defun %wk-find (ssid &optional security)
  (find-if (lambda (n) (and (equal (getf n :ssid) ssid)
                            (if security (eq (getf n :security) security)
                                (member (getf n :security) '(:wpa2 :open)))))
           *wk-networks*))

(defun %wk-bad (fmt &rest args)
  (setq *wk-said* (cons :bad (apply #'format nil fmt args)) *wk-phase* :idle)
  nil)

(defun wk-cannot (security)
  "Why a network that asks for SECURITY cannot be joined, or NIL."
  (case security
    (:wpa3 "WPA3 only: this desk joins WPA2")
    (:enterprise "asks for a user name (802.1X)")
    (:tkip "old WPA (TKIP)")
    (:wep "WEP")))

(defun %wk-join (ssid secret keep)
  "Join SSID.  SECRET is a passphrase (wiped here), a PMK in hex as (:PMK . HEX), or NIL.  T when joined."
  (setq *wk-ssid* ssid *wk-said* nil *wk-phase* :joining)
  (let ((name (wk-name ssid)) (net nil))
    (unwind-protect
         (progn
           (when (%wk-joined-p) (wifi-leave *t4i-dev*))
           ;; a scan of its own unless one just heard it: the channel and the strongest of its radios
           (unless (and *wk-scanned-at* (< (- (%wk-ms) *wk-scanned-at*) 20000) (%wk-find ssid))
             (%wk-scan ssid)
             (setq *wk-phase* :joining))
           (setq net (%wk-find ssid))
           (unless net
             (let ((other (find ssid *wk-networks* :key (lambda (n) (getf n :ssid)) :test #'equal)))
               (return-from %wk-join
                 (if other
                     (%wk-bad "~A cannot be joined: ~A." name (wk-cannot (getf other :security)))
                     (%wk-bad "~A is not in range (this card hears 2.4 GHz only)." name)))))
           (let* ((wpa2 (eq (getf net :security) :wpa2)) (pmk nil))
             (when wpa2
               (cond ((consp secret) (setq pmk (%wk-unhex (cdr secret))))
                     ((and (stringp secret) (<= 8 (length secret) 63))
                      (setq *wk-phase* :key)
                      (setq pmk (wpa2-psk secret ssid '%wk-key-pause)))
                     (t (return-from %wk-join (%wk-bad "A password has 8 to 63 characters.")))))
             (setq *wk-phase* :joining)
             (let ((r (%wk-join-tries (getf net :bss) ssid pmk)))
               (case r
                 (:connected
                  (when keep (%wk-remember ssid (if wpa2 (%wk-hex pmk) :open)))
                  (setq *wk-bad* (remove ssid *wk-bad* :test #'equal) *wk-hold* nil *wk-phase* :joined
                        *wk-wait* 0 *wk-unanswered* 0 *wk-heard-at* (%wk-ms) *wk-address* (and *wk-address* (not *t4i-net-on*)))
                  t)
                 (:wrong-key
                  (when (consp secret) (pushnew ssid *wk-bad* :test #'equal))
                  (%wk-bad "~A refused the password." name))
                 (:no-association (%wk-bad "~A did not answer." name))
                 (t (%wk-bad "~A: the join did not finish." name))))))
      (when (stringp secret) (fill secret #\Nul)))))

(defun %wk-join-tries (bss ssid pmk)
  "WIFI-JOIN, twice when the first is lost on the air."
  (let ((r nil))
    (dotimes (k 2 r)
      (setq r (wifi-join *t4i-dev* ssid :bss bss :psk pmk))
      (when (member r '(:connected :wrong-key)) (return r)))))

(defun %wk-key-pause () (%wk-pump) (%wk-yield))

(defun %wk-by-itself ()
  "The best saved network in range, joined; or the wait until the next look."
  (let ((known (and (not *wk-hold*) (%wk-known))) (done nil))
    (when known
      (%wk-scan)
      (dolist (k (sort (remove-if (lambda (k) (or (member (car k) *wk-bad* :test #'equal)
                                                  (null (%wk-find (car k) (if (eq (cdr k) :open) :open :wpa2)))))
                                  (copy-list known))
                       #'> :key (lambda (k) (getf (%wk-find (car k)) :rssi))))
        (when *wk-orders* (return))
        (when (%wk-join (car k) (if (eq (cdr k) :open) nil (cons :pmk (cdr k))) nil)
          (setq done t) (return))))
    (setq *wk-wait* (if done 0 (min 60000 (max 5000 (* 2 *wk-wait*))))
          *wk-next* (+ (%wk-ms) *wk-wait*))))

;;; ---- is it still there ----------------------------------------------------------------------------

(defun %wk-alive-check ()
  "A network that went away without a word: nothing heard for some seconds, and frames to it not
   acknowledged.  An empty frame every five quiet seconds asks (and tells it we are here)."
  (let ((now (%wk-ms)))
    (when (and (> (- now *wk-heard-at*) 5000) (> (- now *wk-alive-at*) (if (plusp *wk-unanswered*) 500 5000)))
      (setq *wk-alive-at* now)
      (let ((dev *t4i-dev*) (before (first *t4i-tx-status*)))
        (%tx dev (wf-octets #x48 1 0 0 (getf (wifi-dev-bss dev) :bssid) (wifi-dev-mac dev)
                            (getf (wifi-dev-bss dev) :bssid) (wf-le16 (ash (%next-seq dev) 4))))
        (%t4i-wait (lambda () (%t4i-pump) (not (eq before (first *t4i-tx-status*)))) 300)
        (let ((st (first *t4i-tx-status*)))
          (cond ((and st (not (eq st before)) (member (logand (first st) #x7F) '(1 2)) (< (first st) #x80))
                 (setq *wk-unanswered* 0))
                ((>= (incf *wk-unanswered*) 6)
                 (wifi-log dev "gone: ~D frames without an answer" *wk-unanswered*)
                 (%lost dev))))))))

;;; ---- DHCP -----------------------------------------------------------------------------------------
;;; Any thread's poll may be the one that takes a DHCP reply off the card, and the TCP layer's pump drops
;;; it (it is not to our address: we have none).  So the NIC's receive function looks first.

(defun %wk-look-at (n)
  "The N-byte frame just received: a DHCP reply to us is noted, and the frame is nobody else's (0)."
  (let ((b (modus.net:nic-rx-buf)))
    (flet ((u8 (o) (mem-ref (+ b o) :u8)))
      (flet ((u32 (o) (logior (ash (u8 o) 24) (ash (u8 (+ o 1)) 16) (ash (u8 (+ o 2)) 8) (u8 (+ o 3)))))
        (let* ((ihl (if (> n 34) (* 4 (logand (u8 14) 15)) 0)) (udp (+ 14 ihl)) (d (+ udp 8)))
          (if (and (> n (+ d 240)) (= (u8 12) 8) (= (u8 13) 0) (= (u8 23) 17) (>= ihl 20)
                   (= (u8 udp) 0) (= (u8 (+ udp 1)) 67) (= (u8 (+ udp 3)) 68) (= (u8 d) 2)
                   (= (u32 (+ d 236)) #x63825363)
                   (let ((s (modus-int::e1000-state-base)))
                     (loop for i below 6 always (= (u8 (+ d 28 i)) (mem-ref (+ s 8 i) :u8)))))
              (let ((r (list :ip (u32 (+ d 16)))) (o (+ d 240)))
                (loop while (< (+ o 1) n)
                      do (let ((k (u8 o)) (len (u8 (+ o 1))))
                           (cond ((= k 0) (incf o))
                                 ((= k 255) (return))
                                 ((> (+ o 2 len) n) (return))
                                 (t (case k
                                      (53 (setf (getf r :type) (u8 (+ o 2))))
                                      ((1 3 6 54) (when (>= len 4)
                                                    (setf (getf r (ecase k (1 :mask) (3 :gateway) (6 :dns) (54 :server)))
                                                          (u32 (+ o 2))))))
                                    (incf o (+ 2 len))))))
                (setq *wk-dhcp-got* r)
                0)
              n))))))

;;; While the firmware is being started (again) the ring is bring-up's alone: the stack, still on Wi-Fi,
;;; took the ALIVE off it.
(defun %wk-wifi-receive ()
  (if *wk-up*
      (let ((n (%t4i-nic-receive))) (if (plusp n) (%wk-look-at n) 0))
      0))
(defun %wk-wifi-send (buffer length)
  (if (and *wk-up* (%wk-joined-p)) (wifi-nic-send buffer length) 0))
(defun %wk-cable-receive ()
  (let ((n (funcall (getf (if (listp *wk-cable*) *wk-cable* nil) :receive))))
    (if (and (integerp n) (plusp n)) (%wk-look-at n) n)))

(defun %wk-set-address (r)
  "The stack's address and what came with it, from the DHCP reply R; the old address's connections end."
  (let* ((s (modus-int::e1000-state-base)) (ip (getf r :ip))
         (new (loop for k from 24 downto 0 by 8 collect (ldb (byte 8 k) ip)))
         (old (loop for k from #x18 to #x1B collect (mem-ref (+ s k) :u8))))
    (loop for b in new for k from #x18 do (setf (mem-ref (+ s k) :u8) b))
    (setf (mem-ref (+ s #x5C) :u32) (or (getf r :mask) #xFFFFFF00)
          (mem-ref (+ s #x1C) :u32) (or (getf r :gateway) (getf r :server) 0)
          (mem-ref (+ s #x58) :u32) (or (getf r :dns) (getf r :gateway) 0)
          (mem-ref (+ s #x60) :u32) 3)
    (unless (equal new old) (%wk-cut))
    (setq *t4-ip* new *wk-address* t)
    (t4-log "network: over ~:[the cable~;Wi-Fi~], ~{~D~^.~}" *t4i-net-on* new)
    new))

(defun %wk-gateway-mac ()
  "Ask for the gateway's MAC (every packet goes to it), a few times.  T when it is there."
  (let ((s (modus-int::e1000-state-base)))
    (dotimes (i 6) (setf (mem-ref (+ s #x28 i) :u8) 0))
    (dotimes (k 5 nil)
      (modus-int::arp-request (mem-ref (+ s #x1C) :u32))
      (when (%t4i-wait (lambda ()
                         (dotimes (i 16) (when (zerop (modus-int::net-receive)) (return)))
                         (loop for i below 6 thereis (plusp (mem-ref (+ s #x28 i) :u8))))
                       400)
        (return t)))))

(defun %wk-dhcp (still)
  "An address for the stack's NIC of now: asked until one is there or STILL answers NIL.  T, or NIL after
   four tries."
  (flet ((answer (types)
           (%t4i-wait (lambda ()
                        (dotimes (i 16) (when (or *wk-dhcp-got* (zerop (modus.net:nic-receive))) (return)))
                        (when (and *wk-dhcp-got* (not (member (getf *wk-dhcp-got* :type) types)))
                          (setq *wk-dhcp-got* nil))
                        *wk-dhcp-got*)
                      2500)
           (shiftf *wk-dhcp-got* nil)))
    (dotimes (try 4 nil)
      (unless (funcall still) (return nil))
      (setq *wk-dhcp-got* nil)
      (modus-int::dhcp-discover)
      (let ((offer (answer '(2))))
        (when offer
          (modus-int::dhcp-request (getf offer :ip) (or (getf offer :server) 0))
          (let ((ack (answer '(5 6))))
            (when (and ack (eql (getf ack :type) 5))
              (%wk-set-address ack)
              (%wk-gateway-mac)
              (%wk-tell)
              (return t))))))))

(defun %wk-cut ()
  "Every TCP connection over the network ends, as if its peer had closed it (not a LOOPBACK pair)."
  (when (boundp 'modus-int::*tcp-conns*)
    (dolist (c (symbol-value 'modus-int::*tcp-conns*))
      (unless (funcall 'modus-int::tc-peer c)
        (funcall #'(setf modus-int::tc-unacked) nil c)
        (funcall #'(setf modus-int::tc-state) :closed c)
        (funcall #'(setf modus-int::tc-rx-eof) t c)))))

(defun %wk-tell ()
  "The rest of the desk hears of a new address: the resolver, the clock, a gateway that gave up."
  (let ((gw (find-package "T420-GATEWAY")))
    (when gw
      (ignore-errors (funcall (find-symbol "%DHCP-DNS-FIRST" gw)))
      (when (and *t4-remote-on* (eq (symbol-value (find-symbol "*STATE*" gw)) :off))
        (setf (symbol-value (find-symbol "*FIRST-TICK-AT*" gw)) nil
              (symbol-value (find-symbol "*STATE*" gw)) :waiting))))
  (unless (eq *t4-clock-source* :sntp)
    (setq *t4-clock-retry-at* (list (+ 3 (floor (get-internal-real-time) internal-time-units-per-second))))))

;;; ---- the stack, on the cable or on Wi-Fi ----------------------------------------------------------

(defvar *wk-no-cable-at* nil "When (ms) the cable was first seen out, or NIL.")
(defvar *wk-cable-at* nil "When (ms) it was first seen in, or NIL.")
(defvar *wk-dead-cable* nil "T for a cable nobody gives an address on: as if it were not there.")

(defun %wk-usb-p () (and *pun* (not (eq (getf *pun* :link) :down)) t))

(defun %wk-link-p ()
  "Whether a cable is in, on the wired port or a USB adapter that has or had the stack."
  (cond ((and (%wk-usb-p) (or *pun-net-on* *pun-dhcp* (eq *wk-cable* :usb))) t)
        ((not *t4-wired*) nil)
        ((not *t4i-net-on*) (%t4-carrier-p))
        (*t4-carrier* (funcall *t4-carrier*))
        ;; the kernel's e1000: its registers' address was put aside
        ((consp *wk-cable*)
         (let ((base (getf *wk-cable* :base)))
           (if (plusp base) (logbitp 1 (modus-int::%mmio-read32 (+ base 8))) t)))))

(defun %wk-cable-p ()
  "Whether there is a cable to use: in for three seconds, or out for less than two; not a dead one."
  (let ((now (%wk-ms)) (link (%wk-link-p)))
    (if link
        (setq *wk-no-cable-at* nil *wk-cable-at* (or *wk-cable-at* now))
        (setq *wk-cable-at* nil *wk-dead-cable* nil *wk-no-cable-at* (or *wk-no-cable-at* now)))
    (and (not *wk-dead-cable*)
         (if *t4i-net-on*
             (and link (> (- now *wk-cable-at*) 3000))
             (or link (< (- now *wk-no-cable-at*) 2000))))))

(defun %wk-block (&optional from)
  "The stack's 8 KB state block as a vector of its words; with FROM, such a vector put back."
  (let ((s (modus-int::e1000-state-base)))
    (if from
        (dotimes (i 2048 from) (setf (mem-ref (+ s (* i 4)) :u32) (aref from i)))
        (let ((v (make-array 2048)))
          (dotimes (i 2048 v) (setf (aref v i) (mem-ref (+ s (* i 4)) :u32)))))))

(defun %wk-to-wifi ()
  (let ((dev *t4i-dev*) (s (modus-int::e1000-state-base)))
    (setq *wk-cable* (cond ((and *pun* (or *pun-net-on* *pun-dhcp*)) :usb)
                           (*t4-wired*
                            (list :block (%wk-block) :base (mem-ref s :u64) :send (fdefinition 'modus.net:nic-send)
                                  :receive (or (and (consp *wk-cable*) (getf *wk-cable* :receive))
                                               (fdefinition 'modus.net:nic-receive))
                                  :rx-buf (fdefinition 'modus.net:nic-rx-buf)))))
    (dotimes (i 2048) (setf (mem-ref (+ s (* i 4)) :u32) 0))
    (dotimes (i 6) (setf (mem-ref (+ s 8 i) :u8) (aref (wifi-dev-mac dev) i)))
    (setf (wifi-dev-eth-queue dev) nil)
    (wifi-nic-attach dev (+ +t4i-area+ #x48000))         ; the firmware upload buffer, free now
    (setf (fdefinition 'modus.net:nic-receive) #'%wk-wifi-receive
          (fdefinition 'modus.net:nic-send) #'%wk-wifi-send)
    (setq *pun-dhcp* nil *pun-net-on* nil *t4i-net-on* t *wk-moved* t *wk-address* nil)
    (%wk-cut)
    (t4-log "network: to Wi-Fi")))

(defun %wk-to-cable ()
  (let ((c *wk-cable*))
    (setq *t4i-net-on* nil *wk-address* nil)
    (cond ((and *pun* (or (eq c :usb) (null c)))
           (%pun-bind-stack *pun*) (setq *pun-dhcp* (cons :start 0) *wk-address* t))   ; its keeper asks
          ((consp c)
           (%wk-block (getf c :block))
           (setf (fdefinition 'modus.net:nic-send) (getf c :send)
                 (fdefinition 'modus.net:nic-rx-buf) (getf c :rx-buf)
                 (fdefinition 'modus.net:nic-receive) #'%wk-cable-receive)
           ;; what its ring kept from before is old news
           (dotimes (i 300) (when (eql 0 (modus.net:nic-receive)) (return)))
           (%wk-cut)))
    (t4-log "network: to the cable")))

(defun wk-wired-p ()
  "Whether DHCP on the wired port is this file's (PC-WIRED-KEEP asks: two would take each other's answers)."
  *wk-moved*)

(defun %wk-route ()
  "The stack where it belongs, with an address."
  (let* ((joined (%wk-joined-p)) (cable (%wk-cable-p))
         (wifi (and joined (or (eq *wk-first* :wifi) (not cable)))))
    (cond ((and *t4i-net-on* *pun* (or *pun-net-on* *pun-dhcp*))      ; a USB adapter's keeper took it
           (setq *t4i-net-on* nil *wk-address* t *wk-cable* nil))
          ((and wifi (not *t4i-net-on*)) (%wk-to-wifi))
          ((and *t4i-net-on* cable (not wifi)) (%wk-to-cable)))
    (cond (*wk-address*)
          (*t4i-net-on*
           (when joined
             (setq *wk-phase* :address)
             (let ((ok (%wk-dhcp (lambda () (and (%wk-joined-p) (null *wk-orders*))))))
               (setq *wk-phase* (if (%wk-joined-p) :joined :idle))
               (cond (ok (setq *wk-said* nil))
                     ((%wk-joined-p)
                      (setq *wk-said* (cons :bad "Joined, but the network gave no address; asking again."))
                      (%wk-pause 5000))))))
          ;; back on the wire: its address again, or another where the cable now goes
          ((and *wk-moved* (consp *wk-cable*) (%wk-link-p))
           (unless (%wk-dhcp (lambda () (and (%wk-link-p) (null *wk-orders*))))
             (when (%wk-link-p) (setq *wk-dead-cable* t))))
          ;; a start with a cable that leads nowhere: PC-WIRED-KEEP asks there; ten seconds are enough
          ((and (not *wk-moved*) *t4-wired* (integerp (first *t4-ip*))) (setq *wk-address* t))
          ((and (not *wk-moved*) *wk-cable-at* (> (- (%wk-ms) *wk-cable-at*) 10000)) (setq *wk-dead-cable* t)))))

;;; ---- one pass -------------------------------------------------------------------------------------

(defun %wk-order (o)
  (setq *wk-next* 0 *wk-wait* 0)
  (ecase (first o)
    (:on (%wk-save :on :yes) (setq *wk-hold* nil *wk-said* nil))
    (:off (%wk-save :on :no)
     (when (%wk-joined-p) (ignore-errors (wifi-leave *t4i-dev*)))
     (setq *wk-said* nil *wk-networks* nil *wk-ssid* nil))
    (:scan (when *wk-up* (%wk-scan)))
    (:join (when (or *wk-up* (%wk-card-start)) (%wk-join (second o) (third o) (fourth o)))
     (setq *wk-next* (+ (%wk-ms) 8000)))                 ; a refused one stays said for a while
    (:leave (setq *wk-hold* t *wk-said* nil *wk-ssid* nil)
     (when *wk-up* (wifi-leave *t4i-dev*)) (setq *wk-phase* :idle))
    (:forget (%wk-save :known (remove (second o) (%wk-known) :key #'car :test #'equal))
     (when (equal (second o) *wk-ssid*)
       (when *wk-up* (wifi-leave *t4i-dev*)) (setq *wk-phase* :idle *wk-ssid* nil *wk-said* nil)))
    (:first (setq *wk-first* (second o)))))

(defun %wk-pass ()
  (when *wk-orders* (%wk-order (pop *wk-orders*)))
  (cond
    ((not (wk-on-p))
     (when *wk-up* (%wk-card-down))
     (setq *wk-phase* :off)
     (%wk-route) (%wk-pause 1000))
    ((and *wk-up* (not (%wk-switch-on-p)))
     (%wk-card-down) (setq *wk-phase* :starting))   ; the next pass finds it off
    ((and *wk-up* (logtest (%t4i-r 8) #x02000000))
     (%t4i-say "the firmware stopped (SW_ERR): starting it again")
     (%wk-card-down) (setq *wk-next* 0 *wk-wait* 0))
    ((not *wk-up*)
     (unless (%wk-card-start)
       (%wk-route)
       (%wk-pause (case *wk-phase* (:switch 1000) (:no-firmware 15000) (t 30000)))))
    ((%wk-joined-p)
     (setq *wk-phase* :joined)
     (%wk-pump) (%wk-alive-check) (%wk-route))
    (t
     (when (eq *wk-phase* :joined)
       (setq *wk-phase* :idle *wk-next* 0 *wk-wait* 0
             *wk-said* (cons :bad (format nil "~A was lost; looking for it." (wk-name (or *wk-ssid* ""))))))
     (%wk-pump)
     (cond ((>= (%wk-ms) *wk-next*) (%wk-by-itself))
           ((null *wk-scanned-at*) (%wk-scan)))
     (%wk-route))))

;;; ---- for Settings, and a prompt -------------------------------------------------------------------

(defun %wk-ask (&rest order)
  (setq *wk-orders* (append *wk-orders* (list order))) t)
(defun wk-on (on) (%wk-ask (if on :on :off)))
(defun wk-scan () (%wk-ask :scan))
(defun wk-join (ssid &optional passphrase (keep t))
  "Join the network named SSID (WK-SSID of what was typed), with its PASSPHRASE, or the saved key."
  (%wk-ask :join ssid (if passphrase (copy-seq passphrase)
                          (let ((k (%wk-key ssid))) (and (stringp k) (cons :pmk k))))
           keep))
(defun wk-leave () (%wk-ask :leave))
(defun wk-forget (ssid) (%wk-ask :forget ssid))
(defun wk-first (who) (%wk-ask :first who))

(defun wk-bars (rssi) (cond ((null rssi) 0) ((>= rssi -55) 4) ((>= rssi -65) 3) ((>= rssi -75) 2) (t 1)))

(defun wk-view ()
  "What Settings shows, a plist: :PHASE, :LINE (a sentence, :KIND :GOOD, :BAD, :BUSY or :PLAIN), :SSID when joined,
   :RSSI, :HAS-STACK, :NETWORKS ((:SSID :NAME :RSSI :SECURITY :SAVED :JOINED) ...), :ON, :KEPT."
  (let* ((joined (and (integerp *wk-co*) *wk-up* (%wk-joined-p))) (name (and *wk-ssid* (wk-name *wk-ssid*)))
         (line (case *wk-phase*
                 (:new "Starting")
                 (:no-station "This desk was built without Wi-Fi.")
                 (:no-card "No Wi-Fi card this desk can drive (it drives Intel's 6205).")
                 (:no-firmware (format nil "The card needs Intel's firmware: put it at ~A" *t4i-fw-file*))
                 (:switch "The radio switch on this computer is off.")
                 (:off "Off")
                 (:starting "Starting the card")
                 (:scanning (if joined (format nil "Joined ~A; looking around" name) "Looking for networks"))
                 (:key (format nil "Joining ~A: making the key" name))
                 (:joining (format nil "Joining ~A" name))
                 (:address (format nil "Joined ~A; asking for an address" name))
                 (:joined (cond (*t4i-net-on* (format nil "Connected to ~A" name))
                                (t (format nil "Joined ~A; the cable is in use" name))))
                 (t "Not connected")))
         (busy (member *wk-phase* '(:new :starting :scanning :key :joining :address)))
         (said (and (not busy) *wk-said*)))
    (list :phase *wk-phase* :line (if said (cdr said) line)
          :kind (cond (said (car said)) (busy :busy) ((eq *wk-phase* :joined) :good)
                      ((member *wk-phase* '(:no-station :no-card :no-firmware :switch :failed)) :bad) (t :plain))
          :ssid (and joined *wk-ssid*) :rssi (and joined *t4i-last-rssi*) :has-stack *t4i-net-on*
          :on (wk-on-p) :kept (t4-data-kept-p) :first *wk-first*
          :networks
          (mapcar (lambda (n)
                    (let ((ssid (getf n :ssid)))
                      (list :ssid ssid :name (wk-name ssid) :rssi (getf n :rssi) :security (getf n :security)
                            :saved (and (assoc ssid (%wk-known) :test #'equal) t)
                            :joined (and joined (equal ssid *wk-ssid*)))))
                  ;; the one joined first, whatever is louder
                  (let ((j (and joined (find-if (lambda (n) (and (equal (getf n :ssid) *wk-ssid*)
                                                                 (member (getf n :security) '(:wpa2 :open))))
                                                *wk-networks*))))
                    (if j (cons j (remove j *wk-networks*)) *wk-networks*))))))

(pushnew 'wk-tick *t4-idle-hooks*)
