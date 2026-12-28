;;;; tools/palm/signer/signer.lisp -- the Signer: the Palm Tungsten|E2 as a NIP-46 bunker (a boot
;;;; payload's --extra file, after cl-nostr/nip46).  The key never leaves the Palm: requests come in
;;;; over the USB serial port from a bridge (tools/palm/nip46-bridge.py on the computer at the other
;;;; end of the cable, which alone talks to relays), are checked and decrypted here, and what needs
;;;; the user -- connecting an app, signing an event, encrypting or decrypting for it -- waits on the
;;;; screen for Approve or Deny.  Answers go back the same way, signed and encrypted here.
;;;;
;;;; THE LINK, one line each way (LF; the Palm's CR before it is the bridge's to drop):
;;;;   bridge -> Palm   HELLO                  who are you (sent until SIGNER comes back)
;;;;                    RELAYS <url> ...       where the bridge listens: the bunker URI names them
;;;;                    EVENT <json>           a kind-24133 event addressed to this signer
;;;;   Palm -> bridge   SIGNER <pubkey-hex>    the signer's (and the user's) public key
;;;;                    URI <bunker-uri>       for the person setting up a client (with a secret
;;;;                                           while one is open, which a connect then spends)
;;;;                    PUBLISH <json>         a response event, for the relays
;;;;                    LOG <text>             what happened, for the bridge's terminal
;;;; The app has the port to itself while it is open (palm-desk *PD-USB-OWNER*: the REPL's console
;;;; leaves it alone); the bridge opens it as a terminal would (DTR), as the Lisp console's is.
;;;; With relays.lisp loaded after this, and a network, the Signer also reaches relays by itself;
;;;; with notes.lisp after that, it writes and posts notes of its own (kind 1).
;;;;
;;;; THE STORE: MODUS.DAT's sectors 96..103 (the desk's own end at 87): "MODUSSIG", the text's
;;;; length (u32 at +8), then the text from sector 97 -- (:key HEX :clients (HEX ...) :secret S
;;;; :relays (URL ...)).
;;;; THE KEY IS IN THE CLEAR ON THE CARD: whoever has the card has the key.  Nor is it in fixed
;;;; memory (below): a collection can leave copies of it in RAM.

(in-package :modus.mvm)

;; The Palm has no fixed memory (no static region: gossamer's FIXED-BACKEND is :NONE), so the key's
;; buffers are ordinary heap vectors, which a collection copies, leaving the old copy behind until
;; it is written over.  gossamer's checks would refuse every key; they are told not to, here only.
;; Against a key in the clear on the card, a stale copy in RAM adds little.
(when (eq (gossamer:fixed-backend) :none)
  (setq gossamer:*allow-unfixed* t))

(defvar *sg-signer* nil "The cl-nostr.nip46 signer, once there is a key.")
(defvar *sg-queue* '() "Requests waiting for the user, oldest first.")
(defvar *sg-log* '() "Recent lines for the screen, newest first.")
(defvar *sg-line* nil "The line coming in from the bridge.")
(defvar *sg-linked* nil "The bridge has said HELLO since the app opened.")
(defvar *sg-why* "" "Why there is no key, or what went wrong.")
(defvar *sg-console-was* nil "The Lisp console's state before the app took the port.")
(defvar *sg-shown* nil)
(defvar *sg-handled* 0)

(defvar *sg-direct* '() "The ws:// relays the Palm reaches itself (relays.lisp).")
(defvar *sg-bridge-relays* '() "The relays the bridge listens on.")
(defvar *sg-clock* nil "The clock has been set since boot, from the bridge or a relay.")
(defvar *sg-seen* '() "The ids of the last events taken, newest first: relays repeat them.")
(defvar *sg-editing* nil "The Relays screen is up: nothing else draws.")
(defvar *sg-update* nil "An update of Modus under way (release.lisp), or NIL.")
(defvar *sg-echo* nil "True: the lines for the bridge go to the Lisp console too (the test reads them).")

(defconstant +sg-sector+ 96)

;;; ---- the store -------------------------------------------------------------------------------

(defun sg-store-load ()
  "The store's plist, or NIL (no MODUS.DAT, or nothing of the Signer's in it)."
  (handler-case
      (when (and (or *sd-file* (sd-open-file)) (>= (length *sd-file*) (+ +sg-sector+ 8)))
        (let ((b (sd-read (nth +sg-sector+ *sd-file*))))
          (when (and b (dotimes (i 8 t) (unless (= (aref b i) (char-code (char "MODUSSIG" i))) (return nil))))
            (let* ((n (min (* 7 512) (%le b 8 4))) (text (make-string n)) (at 0))
              (loop for s in (subseq *sd-file* (+ +sg-sector+ 1) (+ +sg-sector+ 8)) while (< at n)
                    do (let ((d (sd-read s)))
                         (dotimes (i 512) (when (< at n) (setf (char text at) (code-char (aref d i))) (incf at)))))
              (let ((*read-eval* nil)) (read-from-string text))))))
    (t () nil)))

(defun sg-store-save ()
  "The key, the clients and the open secret to MODUS.DAT: true if written."
  (when (and *sg-signer* (or *sd-file* (sd-open-file)) (>= (length *sd-file*) (+ +sg-sector+ 8)))
    (handler-case
        (let* ((s *sg-signer*)
               (text (prin1-to-string (list :key (cl-nostr.keys:secret-hex (cl-nostr.nip46:signer-keypair s))
                                            :clients (cl-nostr.nip46:signer-clients s)
                                            :secret (cl-nostr.nip46:signer-secret s)
                                            :relays *sg-direct*)))
               (n (min (length text) (* 7 512)))
               (b (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0)))
          (dotimes (i 8) (setf (aref b i) (char-code (char "MODUSSIG" i))))
          (setf (aref b 8) (logand n 255) (aref b 9) (ash n -8))
          (unless (sd-write (nth +sg-sector+ *sd-file*) b) (error "header"))
          (let ((at 0))
            (loop for sec in (subseq *sd-file* (+ +sg-sector+ 1) (+ +sg-sector+ 8))
                  do (fill b 0)
                     (dotimes (i 512) (when (< at n) (setf (aref b i) (logand (char-code (char text at)) #xFF)) (incf at)))
                     (unless (sd-write sec b) (error "text"))))
          (fill text #\Space)
          t)
      (t () (setq *sg-why* "card error while saving") nil))))

(defun sg-load-signer ()
  "The signer from the store, if it holds a key."
  (let ((pl (sg-store-load)))
    (when (getf pl :key)
      (setq *sg-signer*
            (cl-nostr.nip46:make-signer (cl-nostr.keys:keypair-from-secret (getf pl :key))
                                        :clients (getf pl :clients)))
      (setf (cl-nostr.nip46:signer-secret *sg-signer*) (getf pl :secret))
      (setq *sg-direct* (getf pl :relays))
      (sg-name-relays)
      (setf (getf pl :key) nil))
    *sg-signer*))

;;; ---- the link --------------------------------------------------------------------------------

(defvar *sg-out* nil "Bytes for the bridge not yet taken by the host.")
(defvar *sg-out-at* 0 "How many of *SG-OUT* the host has taken.")

(defun sg-send (tag text)
  "One line to the bridge: TAG, a space, TEXT, CR LF -- queued, every byte kept, and sent by
SG-DRAIN as fast as the host takes it.  Never waiting here: a slow host (a busy bridge, QEMU under
load) would stall the desk -- the pen and the serial REPL -- for as long as it dawdled; the
console's own sends drop instead, which a signed event cannot have."
  (when *sg-echo* (format t "~&~A ~A~%" tag text))
  (when *usb-console*
    (unless *sg-out*
      (setq *sg-out* (make-array 1024 :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t)
            *sg-out-at* 0))
    (loop for c across tag do (vector-push-extend (char-code c) *sg-out*))
    (vector-push-extend 32 *sg-out*)
    (loop for c across text do (vector-push-extend (logand (char-code c) #xFF) *sg-out*))
    (vector-push-extend 13 *sg-out*)
    (vector-push-extend 10 *sg-out*)
    (sg-drain)))

(defun sg-drain ()
  "As much of *SG-OUT* as the host takes now, a short packet at a time; none of it waits.  With no
bridge listening (no DTR) what waits is dropped: the bridge asks again (HELLO) when it comes."
  (when *sg-out*
    (cond ((not (and *usb-console* (plusp *usb-config*) *usb-dtr*))
           (setf (fill-pointer *sg-out*) 0 *sg-out-at* 0))
          (t
           (loop while (and (< *sg-out-at* (fill-pointer *sg-out*)) (logtest (%ud-r #x14) 1))
                 do (let ((n (min 63 (- (fill-pointer *sg-out*) *sg-out-at*))))
                      (replace *usb-tx* *sg-out* :start2 *sg-out-at* :end2 (+ *sg-out-at* n))
                      (%usb-fill *usb-tx* 0 n)
                      (%ud-w #x14 2) (%ud-w #x14 #x80)          ; TPC, TSP: a short packet
                      (incf *sg-out-at* n)))
           (when (>= *sg-out-at* (fill-pointer *sg-out*))
             (setf (fill-pointer *sg-out*) 0 *sg-out-at* 0))))))

(defun sg-note (fmt &rest args)
  (let ((s (apply #'format nil fmt args)))
    (push s *sg-log*)
    (when (> (length *sg-log*) 20) (setq *sg-log* (subseq *sg-log* 0 20)))
    (sg-send "LOG" s)))

(defun sg-announce ()
  (when *sg-signer*
    (sg-send "SIGNER" (cl-nostr.nip46:signer-pubkey *sg-signer*))
    (sg-send "URI" (cl-nostr.nip46:bunker-uri *sg-signer*))))

(defun sg-name-relays ()
  "The bunker URI names the bridge's relays and the Palm's own: announced again if that changes it."
  (when *sg-signer*
    (let ((all (remove-duplicates (append *sg-bridge-relays*
                                          (if (fboundp 'sg-relay-names) (sg-relay-names) *sg-direct*)) :test #'string= :from-end t)))
      (unless (equal all (cl-nostr.nip46:signer-relays *sg-signer*))
        (setf (cl-nostr.nip46:signer-relays *sg-signer*) all)
        (sg-announce)))))

(defun sg-publish (event)
  (let ((json (cl-nostr.event:event->json event)))
    (sg-seen-p json)                    ; a relay may send it back to us
    (sg-send "PUBLISH" json)
    (when (fboundp 'sg-relays-publish) (sg-relays-publish event json))))

(defun sg-seen-p (json)
  "True if the event in JSON has come before (by its id): else it is remembered."
  (let* ((k (search "\"id\"" json)) (a (and k (position #\" json :start (+ k 4))))
         (b (and a (position #\" json :start (1+ a)))) (id (and b (subseq json (1+ a) b))))
    (cond ((null id) nil)
          ((member id *sg-seen* :test #'string=) t)
          (t (push id *sg-seen*)
             (when (> (length *sg-seen*) 32) (setq *sg-seen* (subseq *sg-seen* 0 32)))
             nil))))

(defun sg-event (json)
  "A kind-24133 event from the bridge: answered now, refused now, or queued for the user."
  (when (or (null *sg-signer*) (sg-seen-p json)) (return-from sg-event nil))
  (sg-status "Working...")
  (let ((r (cl-nostr.nip46:signer-open *sg-signer* json)))
    (if (null r)
        (sg-note "an event that is not a request for this signer")
        (multiple-value-bind (action why) (cl-nostr.nip46:request-action *sg-signer* r)
          (ecase action
            (:answer (sg-publish (cl-nostr.nip46:signer-reply *sg-signer* r t))
                     (incf *sg-handled*)
                     (sg-note "~A: answered" (cl-nostr.nip46:request-method r)))
            (:refuse (sg-publish (cl-nostr.nip46:signer-reply *sg-signer* r nil why))
                     (sg-note "~A: refused (~A)" (cl-nostr.nip46:request-method r) why))
            (:ask (setq *sg-queue* (append *sg-queue* (list r)))
                  (pd-wanted)                                ; the screen, should it have turned itself off
                  (sg-note "~A: waiting for you" (cl-nostr.nip46:request-method r))))))
    (sg-draw)))

(defun sg-line (line)
  (let* ((sp (position #\Space line)) (tag (subseq line 0 sp)) (rest (if sp (subseq line (1+ sp)) "")))
    (cond ((string= tag "HELLO") (setq *sg-linked* t) (sg-announce) (sg-draw))
          ((string= tag "RELAYS")
           ;; announced again only when they changed: the URI carries them, and a bridge that
           ;; answers each SIGNER with RELAYS would otherwise go round with this for ever
           (setq *sg-bridge-relays*
                 (let ((out '()) (start 0))
                   (loop (let ((e (position #\Space rest :start start)))
                           (when (< start (or e (length rest))) (push (subseq rest start e) out))
                           (if e (setq start (1+ e)) (return))))
                   (nreverse out)))
           (sg-name-relays))
          ((string= tag "TIME")
           ;; the bridge's clock, Unix seconds: Palm OS keeps the RTC in local time, which the desk
           ;; reads as universal -- hours off, and relays drop a reply whose created_at is that old
           (let ((u (ignore-errors (parse-integer rest))))
             (when (and u (> u 1700000000))
               (set-universal-time (+ u 2208988800))
               (setq *sg-clock* t)
               (sg-note "clock set from the bridge"))))
          ((string= tag "EVENT") (sg-event rest))
          (t (sg-note "the bridge said ~A" tag)))))

(defun sg-poll ()
  "The bytes the bridge sent since the last look; each whole line handled."
  ;; one handler for the reads, entered only with a console to read: a handler costs ~400 bytes of
  ;; garbage on the Palm even when nothing is signalled (measured), and this runs every tick
  (when *usb-console*
    (handler-case
        (loop
          (let ((c (usb-console-read)))
            (unless c (return))
            (cond ((or (= c 10) (= c 13))
                   (when (plusp (fill-pointer *sg-line*))
                     (let ((line (coerce *sg-line* 'simple-string)))
                       (setf (fill-pointer *sg-line*) 0)
                       (handler-case (sg-line line)
                         (error (e) (sg-note "error: ~A" e) (sg-draw))))))
                  ((< (fill-pointer *sg-line*) 65536)
                   (vector-push-extend (code-char c) *sg-line*)))))
      (t () nil))))

;;; ---- the screen ------------------------------------------------------------------------------

(defun sg-status (text)
  (unless *sg-editing*
    (pd-fill 0 56 320 20 *pd-paper*)
    (pd-text 8 56 text :fg *pd-accent*)))

(defun sg-short (hex) (format nil "~A...~A" (subseq hex 0 10) (subseq hex (- (length hex) 6))))

(defun sg-approve (yes)
  (let ((r (pop *sg-queue*)))
    (when r
      ;; the answer is seconds of crypto on the device: show the tap took before starting, the
      ;; buttons replaced (and unregistered) by a bar saying what is happening
      (setq *pd-buttons* '())
      (sg-status (if yes "Signing..." "Refusing..."))
      (pd-fill 8 238 304 34 *pd-paper*)
      (pd-rrect 8 238 304 34 *pd-grey*)
      (pd-text-c 8 304 (+ 238 (floor (- 34 (pd-line-h)) 2))
                 (if yes "Approved -- working..." "Denied -- answering...")
                 :fg *pd-white* :bg *pd-grey*)
      (handler-case
          (progn
            (sg-publish (cl-nostr.nip46:signer-reply *sg-signer* r yes))
            (incf *sg-handled*)
            (sg-note "~A: ~A" (cl-nostr.nip46:request-method r) (if yes "approved" "denied"))
            (when (and yes (string= (cl-nostr.nip46:request-method r) "connect"))
              (sg-store-save)
              (sg-announce)))
        (error (e) (sg-note "error: ~A" e)))))
  (sg-draw))

(defun sg-new-code ()
  (cl-nostr.nip46:signer-new-secret *sg-signer*)
  (sg-store-save)
  (sg-announce)
  (sg-note "a new connect code")
  (sg-draw))

(defun sg-make-key ()
  (sg-status "Making a key (entropy)...")
  (handler-case
      (progn
        (setq *sg-signer* (cl-nostr.nip46:make-signer (cl-nostr.keys:generate-keypair)))
        (sg-name-relays)
        (cl-nostr.nip46:signer-new-secret *sg-signer*)
        (if (sg-store-save)
            (sg-note "a new key, saved to MODUS.DAT")
            (sg-note "a new key -- NOT saved (no MODUS.DAT)"))
        (sg-announce))
    (error (e) (setq *sg-signer* nil *sg-why* (format nil "no key: ~A" e))))
  ;; drawn again in place: PD-GO would close and open the app, and with it the USB port, losing
  ;; what the bridge sends meanwhile (its RELAYS, answering the SIGNER just sent)
  (sg-draw))

(defun sg-draw ()
  (when *sg-editing* (return-from sg-draw nil))
  (setq *pd-buttons* '())
  (pd-fill 0 22 320 298 *pd-paper*)
  (cond
    ((null *sg-signer*)
     (pd-text 8 28 "No key on this Palm yet.")
     (pd-text 8 56 *sg-why* :fg *pd-grey*)
     (pd-text 8 90 "A new one is made from timing")
     (pd-text 8 110 "noise and kept in MODUS.DAT on")
     (pd-text 8 130 "the card -- in the clear.")
     (pd-button 8 238 304 34 "Make a key" #'sg-make-key :solid))
    (t
     (pd-text 8 28 (sg-short (cl-nostr.nip46:signer-pubkey *sg-signer*)))
     (pd-fill 8 50 304 1 *pd-grey*)
     (sg-status (cond (*sg-queue* (format nil "~D waiting for you" (length *sg-queue*)))
                      ((and (not *sg-linked*) (fboundp 'sg-relays-status) (sg-relays-status)))
                      (*sg-linked* (format nil "Bridge up, ~D answered" *sg-handled*))
                      (*usb-dtr* "Cable up, waiting for the bridge")
                      (t "Waiting for the bridge (USB)")))
     (let ((r (first *sg-queue*)) (y 84))
       (if r
           (progn
             (dolist (l (cl-nostr.nip46:request-summary r 200))
               (dolist (w (pd-wrap l 38))
                 (when (< y 216) (pd-text 8 y w) (incf y 20))))
             (pd-button 8 238 146 34 "Deny" (lambda () (sg-approve nil)))
             (pd-button 166 238 146 34 "Approve" (lambda () (sg-approve t)) :solid))
           (progn
             (dolist (l (reverse (subseq *sg-log* 0 (min 6 (length *sg-log*)))))
               (pd-text 8 y (if (> (length l) 38) (subseq l 0 38) l) :fg *pd-grey*) (incf y 20))
             (when (fboundp 'rl-button) (rl-button))
             (pd-button 8 238 (if (fboundp 'sg-note-screen) 146 304) 34
                        (cond ((cl-nostr.nip46:signer-secret *sg-signer*)
                               (format nil "Code ~A..." (subseq (cl-nostr.nip46:signer-secret *sg-signer*) 0 8)))
                              ((fboundp 'sg-note-screen) "New code")
                              (t "New connect code"))
                        #'sg-new-code)
             (when (fboundp 'sg-note-screen)
               (pd-button 166 238 146 34 (if (plusp (length (symbol-value (quote *sg-draft*)))) "Note (draft)" "Write a note")
                          'sg-note-screen)))))
     (pd-text 8 284 (format nil "~D app~:P connected" (length (cl-nostr.nip46:signer-clients *sg-signer*)))
              :fg *pd-grey*)
     (when (fboundp 'sg-relays-screen)
       (when (sg-access-point) (pd-button 144 282 94 30 "Go online" #'sg-go-online))
       (pd-button 244 282 68 30 "Relays" #'sg-relays-screen)))))

(defvar *sg-relays-p* nil
  "True once relays.lisp is in: SG-TICK's look at it every tick, without FBOUNDP's lookup by name.")

(defun sg-open ()
  (setq *sg-stat* nil *sg-editing* nil)
  (unless *sg-line* (setq *sg-line* (make-array 256 :element-type 'character :fill-pointer 0 :adjustable t)))
  (setf (fill-pointer *sg-line*) 0)
  (unless *sg-signer* (sg-load-signer))
  (setq *sg-console-was* *usb-console* *sg-linked* nil *sg-shown* nil)
  (usb-console-on)
  (setq *pd-usb-owner* :signer *pd-stay* t)
  (when *usb-dtr* (sg-announce))           ; a bridge already listening (the port was ours before)
  (when *sg-relays-p* (sg-dial-soon))
  (sg-draw))

(defvar *sg-stat* nil
  "Telemetry while the Signer is open, sent as a LOG line every 5 s: (at ticks longest-gap last pen
gcs).  The desk's ticks are its only look at the pen: a gap longer than a tap loses the tap.")

(defun sg-faults ()
  "The pager's faults since boot (boot-arm32-cl.lisp's vars +88): code pages decoded into the cache."
  (+ (* 65536 (mem-ref #x105A :u16)) (mem-ref #x1058 :u16)))

(defun sg-ms ()
  "Milliseconds, from any start, as WS-NOW (ws.lisp, loaded after this): on Modus the board's own
counter, a fixnum -- the microsecond clock is a bignum after nine minutes on the Palm."
  #+modus (let ((hz (cntfrq)))
            (if (and (integerp hz) (> hz 0))
                (let ((k (rdtsc))) (+ (* (floor k hz) 1000) (floor (* (mod k hz) 1000) hz)))
                (floor (get-internal-real-time) (max 1 (floor internal-time-units-per-second 1000)))))
  #-modus (floor (get-internal-real-time) (max 1 (floor internal-time-units-per-second 1000))))

(defun sg-stat ()
  "Every 5 s a LOG line: ticks, the longest, pen ticks, collections, the least the heap had free just
after one (a leak shows as it falling; \"-\" when every tick was long), frames dropped."
  (let ((now (sg-ms)) (st *sg-stat*) (gc (mem-ref #x10000060 :u16)))
    ;; (start ticks longest last pen gc0 least-free gc-seen faults0)
    (if (null st)
        (setq *sg-stat* (list now 0 0 now 0 gc nil gc (sg-faults)))
        (progn
          (incf (second st))
          ;; one collection in a short tick: the pointer read now is near where that collection left it
          ;; (in a long tick, seconds of allocation since: no reading)
          (when (and (= gc (logand #xFFFF (1+ (eighth st))))
                     (< (- now (fourth st)) 200))
            (let ((free (- (get-alloc-limit) (get-alloc-ptr))))
              (setf (seventh st) (if (seventh st) (min (seventh st) free) free))))
          (setf (eighth st) gc)
          (setf (third st) (max (third st) (- now (fourth st))) (fourth st) now)
          (when *pd-pen* (incf (fifth st)))
          (when (> (- now (first st)) 5000)
            (let ((ns (and (fboundp 'narm-status) (ignore-errors (narm-status)))))
              (sg-send "LOG" (format nil "stat ~D ticks/5s, longest ~D ms, pen ~D, gc ~D, free ~A, forms ~A, translated ~A, dropped ~D, faults ~D, ms ~{~D~^/~} (console/net/relays/screen)"
                                     (second st)
                                     (third st)
                                     (fifth st)
                                     (logand #xFFFF (- gc (sixth st)))
                                     (or (seventh st) "-")
                                     (getf ns :forms) (getf ns :translated)
                                     (if (boundp '*bt-net-dropped*) (symbol-value '*bt-net-dropped*) 0)
                                     (- (sg-faults) (ninth st))
                                     (coerce *sg-spent* 'list))))
            (fill *sg-spent* 0)
            (setq *sg-stat* (list now 0 0 now 0 gc nil gc (sg-faults))))))))

(defvar *sg-spent* (make-array 4 :initial-element 0)
  "Time in each part of the ticks since the last stat line: the console and queue, the network's
frames, the relays, the screen (milliseconds).")

(defun sg-spent (i t0)
  "The time since T0 added to part I: the time now."
  (let ((now (sg-ms)))
    (incf (svref *sg-spent* i) (- now t0))
    now))

(defun sg-tick ()
  (sg-stat)
  (let ((t0 (sg-ms)))
    (sg-poll)
    (sg-drain)
    (setq t0 (sg-spent 0 t0))
    (when *sg-relays-p* (sg-relays-tick))
    (when *sg-update* (rl-tick))
    (setq t0 (sg-ms))
    (let ((now (list *usb-dtr* *sg-linked* (if *sg-relays-p* (sg-relays-key) 0))))
      (unless (or *sg-queue* (equal now *sg-shown*))
        (setq *sg-shown* now)
        (sg-draw)))
    (sg-spent 3 t0)))

(defun sg-close ()
  (setq *pd-usb-owner* nil *pd-stay* nil)
  (when (fboundp 'sg-relays-close) (sg-relays-close))
  (unless *sg-console-was* (usb-console-off)))

(defun sg-icon (x y)
  "A key."
  (pd-disc (+ x 14) (+ y 24) 12 *pd-accent*) (pd-disc (+ x 14) (+ y 24) 5 *pd-white*)
  (pd-fill (+ x 24) (+ y 21) 22 6 *pd-accent*)
  (pd-fill (+ x 36) (+ y 27) 4 8 *pd-accent*) (pd-fill (+ x 42) (+ y 27) 4 6 *pd-accent*))

(dolist (f '(sg-ms sg-spent sg-faults sg-stat sg-store-load sg-store-save sg-load-signer sg-send sg-drain sg-note sg-announce sg-name-relays
             sg-publish sg-seen-p sg-event sg-line sg-poll sg-status sg-short sg-approve sg-new-code sg-make-key sg-draw
             sg-open sg-tick sg-close sg-icon))
  (compile f))

(pd-add-app "Signer" #'sg-icon #'sg-open :tick #'sg-tick :close #'sg-close)
