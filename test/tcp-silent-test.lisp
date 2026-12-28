;;;; tcp-silent-test.lisp — kernel/net/tcp-conns.lisp: a read that waits for a peer that is gone ends.
;;;;
;;;;   bin/test          (runs this file)
;;;;   sbcl --script test/tcp-silent-test.lisp
;;;;
;;;; On the host, with a clock that moves only while the network idles, and a peer in Lisp.  Checked: a peer that
;;;; lost its power ends a waiting read within a minute; one that is alive and has nothing to say does not, for an
;;;; hour; one that comes back in time carries on; and a silent connection nobody reads from is asked nothing.

(defpackage "MODUS.NET" (:use :cl) (:export "NIC-SEND" "NIC-RECEIVE" "NIC-RX-BUF"))
(defpackage "MODUS-INT" (:use :cl))
(in-package "MODUS-INT")

(defvar *ram* (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 0))
(defun mem-ref (a type) (if (eq type :u8) (aref *ram* a) 0))
(defun (setf mem-ref) (v a type) (assert (eq type :u8)) (setf (aref *ram* a) v))
(defun e1000-state-base () 4096)
(defvar *in* nil)
(defun modus.net:nic-rx-buf () 0)
(defun modus.net:nic-receive ()
  (let ((f (pop *in*))) (if f (progn (replace *ram* f) (length f)) 0)))
(defun modus.net:nic-send (pkt n) (declare (ignore pkt)) n)
(defvar *ms* 1000)
(defun io-delay () (incf *ms* 5))

(handler-bind ((warning #'muffle-warning))
  (let ((*error-output* (make-broadcast-stream)))
    (load (merge-pathnames "../kernel/net/tcp-conns.lisp" *load-truename*))))
(setq *net-ms-fn* (lambda () *ms*))
(replace *ram* #(2 0 0 0 0 9) :start1 (+ 4096 #x08))
(replace *ram* #(10 0 0 17) :start1 (+ 4096 #x18))

;;; ---- the peer, at 10.0.0.1 port 445: it answers every segment that is not the next one it expects --------------

(defvar *alive* t) (defvar *asked* 0) (defvar *peer-next* 5000)
(defun segment-from-peer (c &optional (data #()))
  (let* ((n (length data)) (f (make-array (+ 54 n) :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace f #(2 0 0 0 0 9 2 0 0 0 0 1 8 0 #x45))
    (%put16 f 16 (+ 40 n)) (setf (aref f 22) 64 (aref f 23) 6)
    (replace f #(10 0 0 1) :start1 26) (replace f #(10 0 0 17) :start1 30)
    (%put16 f 34 (tc-rport c)) (%put16 f 36 (tc-lport c))
    (%put32 f 38 *peer-next*) (%put32 f 42 (tc-snd-nxt c))
    (setf (aref f 46) #x50 (aref f 47) #x10) (%put16 f 48 65535)
    (replace f data :start1 54)
    (incf *peer-next* n)
    (setq *in* (append *in* (list f)))))
(defvar *c* nil)
(handler-bind ((warning #'muffle-warning))
  (defun ip-send (ip proto seg n)
    (declare (ignore ip proto))
    (let ((seq (logior (ash (aref seg 4) 24) (ash (aref seg 5) 16) (ash (aref seg 6) 8) (aref seg 7))))
      (when (and (= n 20) (= seq (- (tc-snd-nxt *c*) 1)))
        (incf *asked*)
        (when *alive* (segment-from-peer *c*))))
    1))

(defun connection ()
  (setq *in* nil *asked* 0 *alive* t *peer-next* 5000
        *c* (make-instance 'tcp-conn :lport 40000 :rip #x0A000001 :rport 445 :snd-nxt 9000 :state :established)
        *tcp-conns* (list *c*))
  (setf (tc-rcv-nxt *c*) *peer-next* (tc-heard *c*) *ms*)
  *c*)

(defun read-all (c seconds)
  "What a stream's read does: again and again until data, the end, or SECONDS: (values what milliseconds)."
  (let ((t0 *ms*))
    (loop (let ((r (tcpc-read c :timeout-ms 1000)))
            (when (or (eq r :eof) (plusp (length r)) (> (- *ms* t0) (* 1000 seconds))) (return (values r (- *ms* t0))))))))

(defvar *fails* 0)
(defun check (label ok) (format t "~:[FAIL~;PASS~] ~a~%" ok label) (unless ok (incf *fails*)))

(let ((c (connection)))
  (segment-from-peer c #(1 2 3))
  (check "data arrives" (equalp (read-all c 5) #(1 2 3)))
  (setq *alive* nil)
  (multiple-value-bind (r ms) (read-all c 600)
    (check (format nil "a peer without power: the read ends (after ~,1F s, ~D questions)" (/ ms 1000.0) *asked*)
           (and (eq r :eof) (< 15000 ms 60000) (= *asked* *tcp-probes*)))))

(let ((c (connection)))
  (check "a peer with nothing to say is waited for, an hour" (equalp (read-all c 3600) #()))
  (check (format nil "and asked now and then (~D times)" *asked*) (< 100 *asked* 400))
  (segment-from-peer c #(7))
  (check "and heard after it" (equalp (read-all c 5) #(7))))

(let ((c (connection)))
  (setq *alive* nil)
  (check "a peer away for 20 s: still waited for" (equalp (read-all c 20) #()))
  (setq *alive* t)
  (check "and when it is back" (equalp (read-all c 600) #()))
  (segment-from-peer c #(9))
  (check "it is heard" (equalp (read-all c 5) #(9))))

(let ((c (connection)))
  (setq *alive* nil)
  (loop repeat 100000 do (net-pump) (io-delay))
  (check "a silent connection nobody reads from is asked nothing and stays" (and (zerop *asked*) (eq (tc-state c) :established))))

(sb-ext:exit :code (if (zerop *fails*) 0 1))
