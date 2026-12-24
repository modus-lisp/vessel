;;;; tools/palm/palm-release.lisp -- a Modus image released to Palms (signer/release.lisp says what a
;;;; release is, signer/update.lisp how a Palm takes one).  LISP_WORKSPACE names the workspace (cl-nostr).
;;;;
;;;;   sbcl --script palm-release.lisp --new-key KEYFILE
;;;;     a release key, for this alone: its secret in KEYFILE (mode 600, never overwritten), its public key said.
;;;;   sbcl --script palm-release.lisp --config OUT.lisp --pubkey HEX --build N [--name NAME]
;;;;     what an image's payload says of itself (palm-payload.lisp --extra OUT.lisp, before release.lisp).
;;;;   sbcl --script palm-release.lisp --image MODUS.BIN --build N --key-file KEYFILE --server URL ... --relay URL ...
;;;;                                   [--text LINE] [--name NAME] [--event OUT.json] [--publish]
;;;;     the release: only shown, unless --publish -- then the image goes to every server, is fetched back from
;;;;     each and compared, and the signed event goes to the relays, last.  No server or relay is assumed.
;;;;     --server PALM-URL=URL: the server is PALM-URL to a Palm (on its access point, say) and URL from here.
;;;; N is the image's --config N, and greater than the last release's.

(require :asdf) (require :sb-posix)
(asdf:initialize-source-registry
 `(:source-registry (:exclude "vendor" "deps" ".claude" ".git" "test-data")
                    (:tree ,(uiop:ensure-directory-pathname (or (sb-ext:posix-getenv "LISP_WORKSPACE") (error "set LISP_WORKSPACE"))))
                    :inherit-configuration))
(defvar *args* (rest sb-ext:*posix-argv*))
(defun args (name) (loop for (a b) on *args* when (string= a name) collect b))
(defun opt (name &optional default) (or (first (args name)) default))
(defun need (name) (or (opt name) (progn (format t "palm-release: ~A is missing~%" name) (uiop:quit 2))))
(defun n (pkg name &rest args) (apply (find-symbol name pkg) args))
(defun hex-p (s) (and (= (length s) 64) (every (lambda (c) (digit-char-p c 16)) s) (string= s (string-downcase s))))
(defun build () (let ((b (parse-integer (need "--build")))) (assert (< 0 b 100000000000)) b))
(defvar *name* (opt "--name" "modus/palmte2"))
(defun system (s)
  (let ((ql (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))) (when (and (string= s "cl-nostr") (probe-file ql)) (load ql)))
  (handler-bind ((warning #'muffle-warning)) (let ((*standard-output* (make-broadcast-stream))) (asdf:load-system s))))

(cond
  ((opt "--new-key")
   (system "cl-nostr/core")
   (let* ((kp (n "CL-NOSTR.KEYS" "GENERATE-KEYPAIR"))
          (fd (sb-posix:open (opt "--new-key") (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl) #o600)))
     (with-open-stream (o (sb-sys:make-fd-stream fd :output t)) (write-line (n "CL-NOSTR.KEYS" "SECRET-HEX" kp) o))
     (format t "release key ~A, its secret in ~A~%" (n "CL-NOSTR.KEYS" "PUBLIC-HEX" kp) (opt "--new-key"))))
  ((opt "--config")
   (assert (hex-p (need "--pubkey")))
   (with-open-file (o (opt "--config") :direction :output :if-exists :supersede)
     (format o "(in-package :modus.mvm)~%(defparameter *rl-key* ~S)~%(defparameter *rl-name* ~S)~%(defparameter *rl-build* ~D)~%"
             (opt "--pubkey") *name* (build)))
   (format t "~A: build ~D of ~A, releases by ~A~%" (opt "--config") (build) *name* (opt "--pubkey")))
  (t
   (let* ((publish (member "--publish" *args* :test #'string=)) (both (progn (need "--server")
                                                                                     (mapcar (lambda (s) (let ((e (position #\= s))) (cons (subseq s 0 e) (if e (subseq s (1+ e)) s))))
                                                                                             (args "--server"))))
          (named (mapcar #'car both)) (servers (mapcar #'cdr both)) (relays (args "--relay")))
     (when publish (need "--relay"))
     (system (if publish "cl-nostr" "cl-nostr/core"))
     (let* ((data (with-open-file (s (need "--image") :element-type '(unsigned-byte 8))
                    (let ((v (make-array (file-length s) :element-type '(unsigned-byte 8)))) (read-sequence v s) v)))
            (sha (n "CL-NOSTR.UTIL" "BYTES->HEX" (n "NATRIUM" "SHA256" data)))
            (kp (n "CL-NOSTR.KEYS" "KEYPAIR-FROM-SECRET" (string-trim '(#\Space #\Newline #\Return #\Tab) (uiop:read-file-string (need "--key-file")))))
            (event (n "CL-NOSTR.EVENT" "BUILD-EVENT" kp 30078 (opt "--text" "")
                      :tags `(("d" ,*name*) ("build" ,(format nil "~D" (build))) ("x" ,sha) ("size" ,(format nil "~D" (length data)))
                              ,@(mapcar (lambda (s) (list "server" (string-right-trim "/" s))) named))))
            (json (n "CL-NOSTR.EVENT" "EVENT->JSON" event)))
       (assert (<= (length data) #xE80000) () "the image is bigger than a Palm's second file")
       (format t "build ~D of ~A: ~D bytes, ~A~%by ~A~%~A~%" (build) *name* (length data) sha (n "CL-NOSTR.KEYS" "PUBLIC-HEX" kp) json)
       (when (opt "--event") (with-open-file (o (opt "--event") :direction :output :if-exists :supersede) (write-string json o)))
       (if (not publish)
           (format t "Nothing was sent (--publish does it): to ~{~A~^ ~}; then ~{~A~^ ~}~%" servers relays)
           (progn
             (dolist (s servers)
               (n "CL-NOSTR.BLOSSOM" "BLOSSOM-UPLOAD" s data kp :content-type "application/octet-stream")
               (assert (equalp data (n "CL-NOSTR.BLOSSOM" "FETCH-BYTES" (n "CL-NOSTR.BLOSSOM" "BLOSSOM-DOWNLOAD" s sha))) () "~A gives back something else" s)
               (format t "UP ~A~%" s))
             (let ((good 0))
               (dolist (u relays)
                 (handler-case
                     (let ((r (n "CL-NOSTR.RELAY" "CONNECT-RELAY" u)) (answer nil))
                       (n "CL-NOSTR.RELAY" "PUBLISH" r event :on-ok (lambda (ok why) (setq answer (list ok why))))
                       (loop repeat 100 until answer do (n "CL-NOSTR.RELAY" "PUMP" 0.1))
                       (when (first answer) (incf good))
                       (format t "~:[NO~;OK~] ~A ~@[~A~]~%" (first answer) u (second answer)))
                   (error (e) (format t "NO ~A ~A~%" u e))))
               (uiop:quit (if (plusp good) 0 1)))))))))
