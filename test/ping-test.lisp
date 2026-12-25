;;;; ping-test.lisp — kernel/net/tcp-conns.lisp answers an ICMP echo request, on the host.
;;;;
;;;;   bin/test          (runs this file)
;;;;   sbcl --script test/ping-test.lisp
;;;;
;;;; The whole file is loaded over a byte array for memory and a list for the NIC, and frames are
;;;; given to NET-PUMP.  Checked: the reply (addresses, type, both checksums, the data back), odd
;;;; and largest sizes, options in the IP header -- and that nothing answers a request for another
;;;; address, a fragment, a reply, or a header claiming more than the frame that brought it.

(defpackage "MODUS.NET" (:use :cl) (:export "NIC-SEND" "NIC-RECEIVE" "NIC-RX-BUF"))
(defpackage "MODUS-INT" (:use :cl))
(in-package "MODUS-INT")

(defvar *ram* (make-array 8192 :element-type '(unsigned-byte 8) :initial-element 0))
(defun mem-ref (a type) (assert (eq type :u8)) (aref *ram* a))
(defun (setf mem-ref) (v a type) (assert (eq type :u8)) (setf (aref *ram* a) v))
(defun e1000-state-base () 4096)
(defvar *in* nil) (defvar *out* nil)
(defun modus.net:nic-rx-buf () 0)
(defun modus.net:nic-receive ()
  (let ((f (pop *in*))) (if f (progn (replace *ram* f) (length f)) 0)))
(defun modus.net:nic-send (pkt n) (push (subseq pkt 0 n) *out*) 1)

(handler-bind ((warning #'muffle-warning))
  (let ((*error-output* (make-broadcast-stream)))
    (load (merge-pathnames "../kernel/net/tcp-conns.lisp" *load-truename*))))

(replace *ram* #(2 0 0 0 0 9) :start1 (+ 4096 #x08))      ; our MAC and address
(replace *ram* #(10 0 0 17) :start1 (+ 4096 #x18))

(defun sum-ok (v start n)
  "Whether the ones'-complement sum of N bytes at START, checksum included, is right."
  (let ((s 0))
    (dotimes (i n) (incf s (ash (aref v (+ start i)) (if (evenp i) 8 0))))
    (loop while (> s #xFFFF) do (setq s (+ (logand s #xFFFF) (ash s -16))))
    (= s #xFFFF)))

(defun request (n &key (type 8) (dst #(10 0 0 17)) (claim n) (frag 0) (opts 0) (pad 0))
  "An echo request with an ICMP message of N bytes."
  (let* ((ihl (+ 20 opts)) (f (make-array (+ 14 ihl n pad) :element-type '(unsigned-byte 8) :initial-element 0))
         (at (+ 14 ihl)))
    (replace f #(2 0 0 0 0 9 2 0 0 0 0 1 8 0))
    (setf (aref f 14) (+ #x40 (/ ihl 4)) (aref f 22) 64 (aref f 23) 1)
    (%put16 f 16 (+ ihl claim)) (%put16 f 20 frag)
    (replace f #(10 0 0 1) :start1 26) (replace f dst :start1 30)
    (loop for i from 4 below n do (setf (aref f (+ at i)) (mod (* 7 i) 251)))
    (setf (aref f at) type)
    f))

(defun ping (f) (setq *in* (list f) *out* nil) (net-pump) *out*)

(defvar *fails* 0)
(defun check (label ok) (format t "~:[FAIL~;PASS~] ~a~%" ok label) (unless ok (incf *fails*)))

(defun answered (n &rest args)
  (let* ((f (apply #'request n args)) (out (ping f)) (r (first out))
         (at (+ 34 (getf args :opts 0))))
    (and (= (length out) 1) (= (length r) (+ 34 n))
         (equalp (subseq r 0 14) #(2 0 0 0 0 1 2 0 0 0 0 9 8 0))
         (= (aref r 14) #x45) (= (aref r 23) 1)
         (equalp (subseq r 26 34) #(10 0 0 17 10 0 0 1))
         (= (aref r 34) 0)
         (equalp (subseq r 38) (subseq f (+ at 4) (+ at n)))
         (sum-ok r 14 20) (sum-ok r 34 n))))

(check "an echo request is answered" (answered 64))
(check "one of the least size, padded by Ethernet" (answered 8 :pad 18))
(check "one of odd length" (answered 41))
(check "the largest that fits a frame" (answered 1480))
(check "one with IP options" (answered 64 :opts 8))
(check "not one for another address" (null (ping (request 64 :dst #(10 0 0 18)))))
(check "not a fragment" (and (null (ping (request 64 :frag #x2000))) (null (ping (request 64 :frag 100)))))
(check "not an echo reply" (null (ping (request 64 :type 0))))
(check "not one claiming more than its frame" (and (null (ping (request 64 :claim 65))) (null (ping (request 64 :claim 60000)))))
(check "not one too short to be a request" (null (ping (request 7 :pad 20))))
(sb-ext:exit :code (if (zerop *fails*) 0 1))
