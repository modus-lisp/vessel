;;;; notes.lisp: the Signer writes notes of its own -- kind 1, signed here with the Signer's key, sent
;;;; to its relays (and to the bridge, if one listens).  A note is written with the desk's keyboard or
;;;; pen pad, read back whole, and posted only by a second tap.  Loaded after signer.lisp and
;;;; relays.lisp.

(in-package :modus.mvm)

(defvar *sg-draft* "" "The note being written: kept when the screen is left, gone once posted.")
(defvar *sg-posted* nil "The last note posted: (ID OKS . RELAYS), OKS the relays that took it.")
(defconstant +sg-note-max+ 1000 "Characters a note may have: the screen's and the heap's sake.")

(defun sg-note-ok (w s)
  "An OK from relay W (its message S): counted if it takes our last note."
  (when (and *sg-posted* (search (first *sg-posted*) s) (search "true" s))
    (incf (second *sg-posted*))
    (sg-note "note taken by ~A" (or (ws-public w) (ws-host w)))
    t))

(defun sg-note-leave ()
  (setq *sg-editing* nil *pd-kbd-sink* nil *pd-text-redraw* nil)
  (sg-draw))

(defun sg-note-screen ()
  "The note, written: Cancel keeps the draft, Next shows it to be posted."
  (setq *sg-editing* t *pd-buttons* '() *pd-kbd-layer* 0)
  (pd-clear)
  (pd-button 112 26 66 26 "Cancel" #'sg-note-leave)
  (pd-button 184 26 66 26 "Clear" (lambda () (setq *sg-draft* "") (sg-note-draw)))
  (pd-button 256 26 60 26 "Next" (lambda () (when (plusp (length (string-trim " " *sg-draft*)))
                                              (setq *pd-kbd-sink* nil *pd-text-redraw* nil)
                                              (sg-note-check)))
             :solid)
  (setq *pd-kbd-sink*
        (lambda (k)
          (setq *sg-draft* (cond ((eq k :delete) (subseq *sg-draft* 0 (max 0 (1- (length *sg-draft*)))))
                                 ((>= (length *sg-draft*) +sg-note-max+) *sg-draft*)
                                 ((eq k :enter) (concatenate 'string *sg-draft* (string #\Newline)))
                                 ((characterp k) (concatenate 'string *sg-draft* (string k)))
                                 (t *sg-draft*)))
          (sg-note-draw)))
  (setq *pd-text-redraw* #'sg-note-draw)
  (sg-note-draw)
  (pd-input-draw))

(defun sg-note-draw ()
  (pd-text-area 4 56 38 6 *sg-draft* :cursor t)
  (pd-fill 4 26 104 26 *pd-paper*)                     ; the header, left of the buttons
  (pd-text 4 30 (format nil "~D/~D" (length *sg-draft*) +sg-note-max+) :fg *pd-grey*))

(defun sg-note-where ()
  "Where a note would go, in a few words."
  (let ((up (if (fboundp 'sg-relays-up) (sg-relays-up) 0)))
    (cond ((plusp up) (format nil "To ~D relay~:P now~:[~;, the others later~]." up (< up (length *sg-ws*))))
          (*sg-linked* "To the bridge's relays (USB).")
          (*sg-ws* "No relay is up: it waits for one.")
          (t nil))))

(defun sg-note-check ()
  "The note as it will be posted, and by whom; Post signs and sends it."
  (setq *pd-buttons* '())
  (pd-clear)
  (pd-text 4 28 (format nil "Post as ~A?" (sg-short (cl-nostr.nip46:signer-pubkey *sg-signer*))))
  (pd-fill 4 50 312 1 *pd-grey*)
  (let* ((lines (pd-wrap *sg-draft* 38)) (y 58))
    (dolist (l (subseq lines 0 (min 8 (length lines))))
      (pd-text 4 y l) (incf y 20))
    (when (> (length lines) 8)
      (pd-text 4 y (format nil "... and ~D more line~:P" (- (length lines) 8)) :fg *pd-grey*)))
  (let ((where (sg-note-where)))
    (pd-text 4 222 (or where "Nowhere to send it: no relay, no bridge.") :fg *pd-grey*)
    (pd-button 8 248 146 34 "Edit" #'sg-note-screen)
    (cond ((not *sg-clock*)
           (pd-text 4 290 "The clock is not set yet." :fg *pd-accent*))
          (where (pd-button 166 248 146 34 "Post" #'sg-note-post :solid)))))

(defun sg-note-post ()
  (setq *pd-buttons* '())
  (pd-fill 8 248 304 34 *pd-paper*)
  (pd-rrect 8 248 304 34 *pd-grey*)
  (pd-text-c 8 304 (+ 248 (floor (- 34 (pd-line-h)) 2)) "Signing..." :fg *pd-white* :bg *pd-grey*)
  (handler-case
      (let ((e (cl-nostr.event:build-event (cl-nostr.nip46:signer-keypair *sg-signer*) 1 *sg-draft*)))
        (setq *sg-posted* (list* (cl-nostr.event:event-id e) 0 (length *sg-ws*)))
        (sg-publish e)
        (let ((id (cl-nostr.event:event-id e))) (sg-note "note ~A posted" (subseq id 0 (min 8 (length id)))))
        (setq *sg-draft* ""))
    (error (e) (sg-note "note not posted: ~A" e)))
  (sg-note-leave))

(dolist (f '(sg-note-ok sg-note-leave sg-note-screen sg-note-draw sg-note-where sg-note-check sg-note-post))
  (compile f))
