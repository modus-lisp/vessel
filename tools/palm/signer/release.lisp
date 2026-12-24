;;;; tools/palm/signer/release.lisp -- a new Modus offered on the Signer's relays, and taken at a tap
;;;; (update.lisp).  A boot payload's --extra file, the last; before it one that says whose releases, and
;;;; which build this is (tools/palm/palm-release.lisp --config writes it):
;;;;
;;;;   (defparameter *rl-key* "<64 hex>")  (defparameter *rl-name* "modus/palmte2")  (defparameter *rl-build* 7)
;;;;
;;;; Without it nothing is asked and nothing offered: no publisher is built in.
;;;;
;;;; A RELEASE is a Nostr event of that key: kind 30078, addressable, so a relay keeps the last one, with
;;;;   ["d" NAME] ["build" N] ["x" SHA-256] ["size" BYTES] ["server" URL] ...
;;;; its content a line for the screen.  Relays and servers are not trusted.  What an old event could do is
;;;; bring back an old image and its faults, so a build is offered only if it is greater than this one's.
;;;;
;;;; NOTHING BY ITSELF: a release puts a button on the Signer's screen.  The download goes on beside the
;;;; relays; a request that comes meanwhile waits.  The key that signs releases is nobody's identity and
;;;; is not on a Palm.

(in-package :modus.mvm)

(defvar *rl-key* nil)  (defvar *rl-name* nil)  (defvar *rl-build* 0)
(defvar *rl-offer* nil "The newest release seen, greater than this build: (:build :sha :size :servers :text).")
(defvar *rl-shown* nil "What the update's screen says now.")

(defun rl-opened (w)
  "W, a relay, is up: asked for the last release, and any made while it is."
  (when (and *rl-key* *rl-name*)
    (ws-send w (%ascii (format nil "[\"REQ\",\"release\",{\"kinds\":[30078],\"authors\":[\"~A\"],\"#d\":[\"~A\"],\"limit\":1}]"
                               *rl-key* *rl-name*)))))

(defun %rl-number (s)
  (and s (< 0 (length s) 12) (every #'digit-char-p s) (parse-integer s)))

(defun rl-read (json)
  "The release in JSON, signed by the key and for this machine, or NIL and why not."
  (when (> (length json) 4096) (return-from rl-read (values nil "too long")))
  (let ((e (ignore-errors (cl-nostr.event:json->event json))))
    (flet ((tag (n) (cl-nostr.event:first-tag-value e n)))
      (cond ((null e) (values nil "not an event"))
            ((not (equal (cl-nostr.event:event-pubkey e) *rl-key*)) (values nil "not the release key's"))
            ((not (and (eql (cl-nostr.event:event-kind e) 30078) (equal (tag "d") *rl-name*))) (values nil "not for this machine"))
            (t (let ((build (%rl-number (tag "build"))) (size (%rl-number (tag "size"))) (sha (tag "x"))
                     (servers (cl-nostr.event:tag-values e "server")))
                 (cond ((not (and build size (%bl-hex-p sha) servers)) (values nil "a part is missing"))
                       ((<= build (max *rl-build* (or (getf *rl-offer* :build) 0))) (values nil "not newer"))
                       ;; last, the seconds of arithmetic
                       ((not (cl-nostr.event:valid-event-p e)) (values nil "its signature is wrong"))
                       (t (list :build build :sha sha :size size :servers servers
                                :text (let ((c (cl-nostr.event:event-content e))) (subseq c 0 (min (length c) 114))))))))))))

(defun rl-event (json)
  (when *sg-update* (return-from rl-event nil))     ; one at a time: a relay says it again when it is next up
  (multiple-value-bind (r why) (rl-read json)
    (cond (r (setq *rl-offer* r)
             (sg-note "Modus build ~D is out" (getf r :build))
             (sg-draw))
          ((not (equal why "not newer")) (sg-note "a release refused: ~A" why)))))

(defun rl-button ()
  "The offer, on the Signer's screen."
  (when *rl-offer* (pd-button 8 206 304 28 (format nil "Update to build ~D" (getf *rl-offer* :build)) 'rl-screen :solid)))

;;; ---- the update's screen --------------------------------------------------------------------

(defun %rl-wrap (string)
  "STRING in lines of at most 38 characters, broken between words; a word longer than that, inside it."
  (let ((lines '()) (line ""))
    (dolist (w (sg-words string))
      (cond ((string= line "") (setq line w))
            ((<= (+ (length line) 1 (length w)) 38) (setq line (concatenate 'string line " " w)))
            (t (push line lines) (setq line w)))
      (loop while (> (length line) 38) do (push (subseq line 0 38) lines) (setq line (subseq line 38))))
    (nreverse (cons line lines))))

(defun %rl-page (lines)
  (setq *sg-editing* t *pd-buttons* '())
  (pd-fill 0 22 320 298 *pd-paper*)
  (let ((y 34)) (dolist (l lines) (dolist (w (%rl-wrap l)) (pd-text 8 y w) (incf y 20)))))

(defun %rl-back () (setq *sg-editing* nil *sg-update* nil) (sg-draw))

(defun rl-screen ()
  (let ((r *rl-offer*))
    (when r
      (%rl-page (list (format nil "Modus build ~D" (getf r :build)) (format nil "(this is build ~D)" *rl-build*) ""
                      (getf r :text) ""
                      (format nil "~,1F MB over Bluetooth. This Modus stays on the card as MODUS.OLD."
                              (/ (getf r :size) 1000000.0))))
      (pd-button 8 238 146 34 "Not now" #'%rl-back)
      (pd-button 166 238 146 34 "Update" #'rl-start :solid))))

(defun %rl-try (servers)
  (let ((u (up-for (first servers) (getf *rl-offer* :sha) (getf *rl-offer* :size))))
    (setq *sg-update* (cons u (rest servers)) *rl-shown* nil)))

(defun rl-start ()
  (%rl-page (list (format nil "Modus build ~D" (getf *rl-offer* :build))))
  (pd-rrect 8 90 304 20 *pd-grey*)
  (pd-button 8 238 304 34 "Stop" #'rl-stop)
  (%rl-try (getf *rl-offer* :servers)))

(defun rl-stop ()
  (let ((u (car *sg-update*))) (when (and u (up-bl u)) (%bl-close (up-bl u))))
  (sg-note "the update was stopped")
  (%rl-back))

(defun rl-restart () (%rl-page '("Restarting...")) (sg-close) (palm-restart))

(defun rl-tick ()
  "The update under way (*SG-UPDATE*, looked at by SG-TICK): on a step, and the screen."
  (let* ((u (car *sg-update*)) (was (up-state u)))
    (when (or (eq was :ready) (eq was :failed)) (return-from rl-tick nil))
    (when (or (eq was :checking) (sg-online-p)) (up-tick u #'sg-resolve))
    (let* ((now (up-state u)) (pc (floor (* 100 (up-done u)) (up-size u))) (key (+ pc (if (eq now :receiving) 0 1000))))
      (case now
        ((:receiving :checking)
         (unless (eql key *rl-shown*)
           (when (or (null *rl-shown*) (< *rl-shown* 1000 key)) (pd-rrect 8 90 304 20 *pd-grey*))
           (setq *rl-shown* key)
           (when (plusp pc) (pd-fill 10 92 (* 3 pc) 16 *pd-accent*))
           (pd-fill 0 60 320 20 *pd-paper*)
           (pd-text 8 60 (format nil "~:[Checking the card~;Receiving~]: ~D%" (eq now :receiving) pc))))
        (:ready
         (sg-note "build ~D is on the card" (getf *rl-offer* :build))
         (setq *rl-build* (getf *rl-offer* :build) *rl-offer* nil)
         (%rl-page '("The new Modus is on the card and checked." "" "If it does not start: reset, and press DOWN while it loads, for the old one."))
         (pd-button 8 238 146 34 "Later" #'%rl-back)
         (pd-button 166 238 146 34 "Restart" #'rl-restart :solid))
        (:failed
         (sg-note "update: ~A" (up-why u))
         (if (cdr *sg-update*)
             (%rl-try (cdr *sg-update*))
             (progn (%rl-page (list "The update did not come:" (or (up-why u) "") "" "This Modus is as it was."))
                    (pd-button 8 238 304 34 "Back" #'%rl-back :solid))))))))

(dolist (f '(rl-opened %rl-number rl-read rl-event rl-button %rl-wrap %rl-page %rl-back rl-screen %rl-try rl-start rl-stop rl-restart rl-tick))
  (compile f))
