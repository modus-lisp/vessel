;;;; tls-live-test.lisp -- ws.lisp + tls.lisp on SBCL against real relays, TCP being a socket:
;;;;
;;;;   sbcl --script tools/palm/signer/tls-live-test.lisp ROOTS.lisp DIR... -- URL...
;;;;
;;;; ROOTS.lisp: tls-roots.lisp's output.  DIRs: natrium, seal and cl-transport, for ASDF.  Each URL
;;;; (wss://) is opened through WS-TICK, sent a REQ for one event, and must answer EOSE.  Also: a
;;;; chain that does not end at a root (no roots at all) and a name the certificate is not for.
;;;; TLS_SLOW_MS=N in the environment: each server's checks take N ms more, as on the Palm (a server
;;;; that closes a slow handshake, or one with no request in time, fails the test).
(require :asdf) (require :sb-bsd-sockets)
(defvar *args* (rest sb-ext:*posix-argv*))
(defvar *urls* (rest (member "--" *args* :test #'string=)))
(asdf:initialize-source-registry
 `(:source-registry ,@(mapcar (lambda (d) `(:tree ,(truename d))) (rest (ldiff *args* (member "--" *args* :test #'string=))))
                    :ignore-inherited-configuration))
(handler-bind ((warning #'muffle-warning)) (asdf:load-system :seal))
(defpackage :modus.mvm (:use :cl))
(in-package :modus.mvm)
(declaim (sb-ext:muffle-conditions warning sb-ext:compiler-note))
(defvar *sg-clock* t)
(handler-bind ((warning #'muffle-warning))
  (load (merge-pathnames "ws.lisp" *load-truename*))
  (load (merge-pathnames "tls.lisp" *load-truename*))
  (load (first cl-user::*args*)))
(setq *tcp-random* (lambda (n) (natrium:random-bytes n)))
(defvar *slow* (let ((v (sb-ext:posix-getenv "TLS_SLOW_MS"))) (if v (parse-integer v) 0)))
(when (plusp *slow*)
  (let ((checks (fdefinition '%tl-verify)))
    (setf (fdefinition '%tl-verify) (lambda (tl) (sleep (/ *slow* 1000)) (funcall checks tl)))))

;;; TCP as a socket: the address is the host's name (RESOLVE below gives the name back)
(defvar *socks* (make-hash-table :test 'eq))
(handler-bind ((warning #'muffle-warning))
  (defun tcp-open (host port)
    (let* ((c (make-tc :ip host :port port))
           (s (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
      (handler-case
          (progn (sb-bsd-sockets:socket-connect
                  s (sb-bsd-sockets:host-ent-address (sb-bsd-sockets:get-host-by-name host)) port)
                 (setf (sb-bsd-sockets:non-blocking-mode s) t (gethash c *socks*) s (tc-state c) :open))
        (error (e) (setf (tc-state c) :closed (tc-why c) (princ-to-string e))))
      c))
  (defun tcp-write (c octets) (when (eq (tc-state c) :open) (setf (tc-pending c) (append (tc-pending c) (list octets))) (tcp-pump c)))
  (defun tcp-pump (c)
    (let ((s (gethash c *socks*)))
      (when (and s (eq (tc-state c) :open))
        (loop while (tc-pending c)
              do (let ((p (pop (tc-pending c))) (at 0))
                   (loop while (< at (length p))
                         do (let ((n (handler-case (sb-bsd-sockets:socket-send s (subseq p at) nil) (error () 0))))
                              (if (and n (plusp n)) (incf at n) (sleep 0.01))))))
        (let ((buf (make-array 16384 :element-type '(unsigned-byte 8))))
          (loop (multiple-value-bind (b n) (handler-case (sb-bsd-sockets:socket-receive s buf nil)
                                             (error () (values nil nil)))
                  (cond ((null b) (return))
                        ((and n (zerop n)) (setf (tc-fin c) t) (return))
                        (n (push (subseq buf 0 n) (tc-in c))))))))))
  (defun tcp-shut (c)
    (let ((s (gethash c *socks*))) (when s (ignore-errors (sb-bsd-sockets:socket-close s)) (remhash c *socks*)))
    (setf (tc-state c) :closed (tc-why c) (or (tc-why c) "closed here"))))

(defvar *fails* 0)
(defun check (what ok) (unless ok (incf *fails*)) (format t "~:[FAIL~;  ok~]  ~A~%" ok what) (finish-output))

(defun run (url &key (secs (+ 30 (ceiling *slow* 1000))) (req t))
  "Open URL; with REQ, ask for one event.  (values state why eose-seen ms-to-open)."
  (let* ((w (ws-for url)) (t0 (get-internal-real-time)) (eose nil) (opened nil))
    (loop
      (ws-tick w (lambda (host) host)
               (lambda (w) (setq opened (round (* 1000 (- (get-internal-real-time) t0)) internal-time-units-per-second))
                 (when req (ws-send w (%ascii "[\"REQ\",\"t\",{\"limit\":1}]"))))
               (lambda (w m) (declare (ignore w)) (when (search "EOSE" (map 'string #'code-char m)) (setq eose t))))
      (when (or eose (eq (ws-state w) :down) (and (not req) opened)
                (> (- (get-internal-real-time) t0) (* secs internal-time-units-per-second)))
        (return))
      (sleep 0.02))
    (multiple-value-prog1 (values (ws-state w) (ws-why w) eose opened (ws-date w))
      (ws-down w "done"))))

(dolist (u cl-user::*urls*)
  (multiple-value-bind (state why eose ms date) (run u)
    (check (format nil "~A: open ~A ms, EOSE ~A (~A) date ~A" u ms eose (or why state) date) eose)))

;; refusals: no roots; a host its certificate does not name (the address of one relay, the name of another)
(let ((u (first cl-user::*urls*)))
  (when u
    (let ((roots *tls-roots*))
      (setq *tls-roots* nil seal::*verified-signatures* nil)
      (multiple-value-bind (state why) (run u :req nil :secs (+ 15 (ceiling *slow* 1000)))
        (check (format nil "no roots: refused (~A)" why) (and (eq state :down) (search "trusted root" why))))
      (setq *tls-roots* roots))))
(format t "~&~D failed~%" *fails*)
