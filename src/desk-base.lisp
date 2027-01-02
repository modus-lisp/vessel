;;;; desk-base.lisp -- the names every desk's files share with their machine, and the date.  Loaded before the machine's own
;;;; files, which say otherwise where theirs is otherwise.  Their T4 is the first desk that had them, a ThinkPad T420.
;;;;
;;;; A machine also has these, which are its own: T4-LOG (a format string and its arguments, a line for its log),
;;;; %T4H-LOG-TEXT (that log, for SSH's "log"), T4-RTC-TIME (its clock as a universal time, or NIL), T4-ENTROPY-READY and
;;;; T4-ENTROPY-RENEW (whether natrium has enough randomness for a key that lasts, in per cent; more of it), T4-RFB-SCREEN
;;;; (the screen as a remote viewer's sender reads it).

(in-package :cl-user)

;;; ---- the machine and the desk -------------------------------------------------------------------------
(defvar *t4-idle-hooks* nil
  "Functions of no arguments called all the time, each under IGNORE-ERRORS: on a PC at every pass of the desk's idle
   wait, before the command channel, so a driver that must be drained while nothing else runs can be one (the 6205's RX
   ring: its firmware asserts when the ring stays full); on a Mac twice a second, on the gateway's thread.")
(defvar *t4-ip* nil "The address the network got at boot (four octets), or why not.")
(defvar *t4-wired* nil
  "Whether MODUS.NET's NIC functions are a wired NIC's: PC-WIRED-KEEP (pc-usb-net.lisp) asks for an address there once a
   cable is in, when the start got none.")
(defvar *t4d* nil
  "The boot disk once a driver of the desk's has it (t420-usb-disk.lisp): a plist (:ctl :devices :dev :in :out :mps :tag
   :blocks :ok :errors).")
(defvar *t4-disk-own* nil
  "(read . write): the desk's own driver for the boot disk, once it has taken the disk's controller from the BIOS; NIL:
   INT 13h, or what the machine has instead.")
(defvar *t4-key-filter* nil
  "A function of (KEYSYM TYPE) asked about every key before the desk or a game has it, TYPE 4 typed, 8 pressed, 9 let
   go; true when it takes the key for itself (Print Screen: pc-screenshot.lisp).")
(defvar *t4-pointer-off* nil
  "True while something draws a pointer of its own on the desk (glass.wm's WM-CAPTURE: pc-screenshot.lisp).")
(defvar *t4-remote-default* nil
  "Whether remote access is on where neither CONFIG.TXT nor a setting says: NIL for other people's machines.")
(defvar *t4-remote-on* nil "Whether remote access is on (t420-remote.lisp): while NIL, *T4-REMOTE-TICK* is not called.")

(defun %t4-media-p ()
  "Whether this image has warp's media player."
  (let ((mk (and (find-package "WARP-MEDIA") (find-symbol "MAKE-LIBRARY" "WARP-MEDIA"))))
    (and mk (fboundp mk) t)))

;;; ---- the date -----------------------------------------------------------------------------------------
;;; Modus counts GET-UNIVERSAL-TIME from boot until something sets it.  The machine's own clock (T4-RTC-TIME) makes it
;;; right before the network answers, and a time server properly once it does -- where CONFIG.TXT or a setting names one.
(defvar *kiln-time-zone* 0 "Hours west of Greenwich, as CL counts them: what the desk's clocks show.")
(defvar *t4-clock-source* nil ":SNTP, :RTC or NIL.")
(defvar *t4-ntp-server* nil "The time server asked at the desk's start, a name; NIL: none, the machine's own clock.")

(defun %t4-kfn (name)
  "The kernel function NAME (a string), from whichever kernel package holds it, or NIL."
  (dolist (p '("MODUS-INT" "MODUS.NET" "MODUS.MVM" "MODUS.RUNTIME" "COMMON-LISP-USER") nil)
    ;; INTERN, not FIND-SYMBOL: a baked kernel function's symbol exists only once something has
    ;; read its name (as the REPL does for modus-int::udp-send), and the call resolves by name.
    (let ((sym (and (find-package p)
                    (if (string= p "MODUS-INT") (intern name p) (find-symbol name p)))))
      (when (and sym (fboundp sym)) (return (symbol-function sym))))))

(defun t4-sntp (&key (server *t4-ntp-server*) (tries 3))
  "Universal time from SNTP (RFC 4330) over modus's own UDP (net/ip.lisp), or NIL.  Needs the
   network up (KILN-T420-MAIN brings it up first)."
  (let ((dns (%t4-kfn "DNS-RESOLVE")) (send (%t4-kfn "UDP-SEND")) (recv (%t4-kfn "UDP-RECEIVE"))
        (ref (%t4-kfn "UDP-RX-DATA-REF")) (base (%t4-kfn "E1000-STATE-BASE")))
    (unless (and dns send recv ref base)
      (t4-log "sntp: missing ~S" (list :dns dns :send send :recv recv :ref ref :base base))
      (return-from t4-sntp nil))
    (let* ((n (length server)) (name (make-array n)))
      (dotimes (i n) (setf (aref name i) (char-code (char server i))))
      ;; the first lookup after DHCP can go unanswered (one boot logged DNS:F): try again
      (let ((ip (dotimes (k 3 nil)
                  (let ((a (ignore-errors (funcall dns name n))))
                    (when (and a (not (eql a 0))) (return a))
                    (modus-int::%sleep-ms 500)))))
        (if (or (null ip) (zerop ip))
            (progn (t4-log "sntp: no address for ~A" server) nil)
            (let ((q (make-array 48 :initial-element 0)))
              (setf (aref q 0) #x23)                               ; LI 0, VN 4, mode 3
              (dotimes (k tries (progn (t4-log "sntp: no answer from ~A" server) nil))
                (funcall send ip 123 12399 q 48)
                ;; a second by the clock: RECV counts polls, 2000 of them 25 ms on a fast PC, and an
                ;; answer from the Internet took 58
                (let* ((end (+ (get-internal-real-time) internal-time-units-per-second))
                       (got (loop (let ((n (funcall recv 200)))
                                    (cond ((and n (>= n 48)
                                                (= (mem-ref (+ (funcall base) #x74) :u16) 123))   ; from port 123
                                           (return n))
                                          ((> (get-internal-real-time) end) (return nil)))))))
                  (when got
                    (let ((ut (logior (ash (funcall ref 40) 24) (ash (funcall ref 41) 16)
                                      (ash (funcall ref 42) 8) (funcall ref 43))))
                      (when (> ut 3900000000) (return ut))))))))))))

;;; The bare i386 image has no SET-UNIVERSAL-TIME (its GET-UNIVERSAL-TIME answers 0: no RTC is
;;; read).  GET-UNIVERSAL-TIME is a CL symbol, so redefining it reaches every caller compiled at
;;; run time -- the desk's clock among them: UT now, counted on by GET-INTERNAL-REAL-TIME.
(defun %t4-set-ut (ut)
  (let ((base (- ut (floor (get-internal-real-time) internal-time-units-per-second))))
    (setf (fdefinition 'get-universal-time)
          (lambda () (+ base (floor (get-internal-real-time) internal-time-units-per-second))))
    ut))

(defun t4-set-clock (&optional network-up)
  "Set the date: SNTP when the network is up, else the machine's own clock.  The source, or NIL."
  (let ((set (%t4-kfn "SET-UNIVERSAL-TIME"))
        (ut nil) (src nil))
    (when (and network-up *t4-ntp-server*) (setq ut (ignore-errors (t4-sntp)) src :sntp))
    (unless ut (setq ut (ignore-errors (t4-rtc-time)) src :rtc))
    (cond ((null ut) (t4-log "clock: neither SNTP nor this machine's clock answered") nil)
          (t (if set (funcall set ut) (%t4-set-ut ut))
             (setf *t4-clock-source* src)
             (multiple-value-bind (s m h d mo y) (decode-universal-time ut *kiln-time-zone*)
               (t4-log "clock: ~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d:~2,'0d (UTC-~d) from ~(~a~)"
                       y mo d h m s *kiln-time-zone* src))
             src))))

(defvar *t4-clock-retry-at* '(10 60 300 1800) "Seconds after the start to ask for the time again.")
(defun %t4-clock-retry ()
  "An idle hook: a desk whose clock no server has set asks again, a few times."
  (when (and *t4-clock-retry-at*
             (>= (get-internal-real-time) (* (first *t4-clock-retry-at*) internal-time-units-per-second)))
    (cond ((or (eq *t4-clock-source* :sntp) (null *t4-ntp-server*)) (setq *t4-clock-retry-at* nil))
          ((not (integerp (first *t4-ip*))) (pop *t4-clock-retry-at*))
          (t (pop *t4-clock-retry-at*) (t4-set-clock t)))))
