;;;; desk-ssh.lisp -- the SSH a desk's Terminal uses where the desk has sockets and a data volume: conch over
;;;; its own transport (SB-BSD-SOCKETS), nothing replaced in it.
;;;;
;;;; The PowerPC Mac's desk and the PC's (app.lisp %KILN-SSH-PACKAGE takes this one when READY-P says so, else
;;;; zero-ssh.lisp's, over the board's one TCP connection, or the phone's).  That one points conch's transport
;;;; at the one connection for good, and an SSH server of the same conch (pc-update.lisp) with it.
;;;;
;;;; THE IDENTITY is an Ed25519 key: the boot disk's (t420-entropy.lisp *T4E-IDENTITY*) where there is one, else a
;;;; seed in *KEY-FILE* on the data volume, made at its first use.  (SSH-PUBKEY) is its line for a server's
;;;; authorized_keys.  With no volume that is kept, a key until the restart.  HOST KEYS are trusted at their
;;;; first use and remembered in the settings, :SSH-HOSTS ((HOST . SHA-256) ...); one that has changed is refused.

(defpackage #:kiln-desk-ssh
  (:use #:cl)
  (:export #:ready-p #:ssh-install #:ssh-pubkey #:*key-file*))
(in-package #:kiln-desk-ssh)

(defvar *key-file* "/glass/ssh.key" "The identity's seed, 32 bytes.")
(defvar *identity* nil "(SEED PUBLIC), once asked for.")
(defvar *hosts* nil "What :SSH-HOSTS has, or would if anything kept it: ((HOST . SHA-256 in hex) ...).")

(defun %fn (name pkg)
  (let ((s (and (find-package pkg) (find-symbol name pkg)))) (and s (fboundp s) (symbol-function s))))
(defun %desk (name &rest args)
  "The desk's function NAME (CL-USER's) of ARGS, or NIL where it has none."
  (let ((f (%fn name "CL-USER"))) (and f (apply f args))))

(defun ready-p ()
  "Whether this desk has conch, and sockets under it."
  (and (%fn "CONNECT" "CONCH") (%fn "%SBS-OPEN" "MODUS-INT") t))

(defun ssh-install () t)

(defun %disk-seed ()
  (let ((s (find-symbol "*T4E-IDENTITY*" "CL-USER")))
    (and s (boundp s) (symbol-value s))))

(defun %identity ()
  "(SEED PUBLIC), as conch's CONNECT takes one."
  (or *identity*
      (let ((seed (or (%disk-seed) (ignore-errors (%desk "T4-DATA-READ" *key-file*)))))
        (unless (and seed (= (length seed) 32))
          (let ((ready (or (%desk "T4-ENTROPY-READY") 100)))
            (when (< ready 100)
              (error "not enough randomness for a key yet (~D%): move the mouse or type, and try again" ready)))
          (setf seed (funcall (%fn "RANDOM-BYTES" "NATRIUM") 32))
          (when (%desk "T4-DATA-KEPT-P")
            (ignore-errors (%desk "T4-DATA-MKDIR" "/glass"))
            (%desk "T4-DATA-WRITE" *key-file* seed)))
        (setf *identity* (list seed (funcall (%fn "ED25519-PUBLIC-KEY" "NATRIUM") seed))))))

(defun %print (blob)
  "A host key's SHA-256, in hex."
  (format nil "~(~{~2,'0X~}~)" (coerce (funcall (%fn "SHA256" "NATRIUM") blob) 'list)))

(defun %verifier (host)
  (lambda (blob)
    (let* ((hosts (or (%desk "T4-SETTING" :ssh-hosts) *hosts*))
           (seen (cdr (assoc host hosts :test #'string=))) (now (%print blob)))
      (cond ((null seen)
             (setf *hosts* (acons host now hosts))
             (%desk "T4-SETTING-KEEP" :ssh-hosts *hosts*))
            ((not (equal seen now)) (error "~A's host key CHANGED: if that is meant, take it out of :ssh-hosts in the settings" host)))
      t)))

(defun ssh-pubkey ()
  "This desk's public key, as a line of a server's authorized_keys."
  (flet ((wire (bytes) (let ((n (length bytes))) (append (loop for s in '(-24 -16 -8 0) collect (logand (ash n s) 255)) (coerce bytes 'list)))))
    (let ((blob (append (wire (map 'vector #'char-code "ssh-ed25519")) (wire (second (%identity))))))
      (format nil "ssh-ed25519 ~A modus-desk"
              (funcall (%fn "BASE64-ENCODE" "CONCH") (coerce blob '(simple-array (unsigned-byte 8) (*))))))))
