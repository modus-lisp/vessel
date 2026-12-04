;;;; link.lisp -- a phone app and its watch app talking, from Lisp: a term sent from one arrives at the other as an
;;;; event (WatchConnectivity: from here on the phone, darwin-c.lisp; on the watch vessel's host/watch/Link.swift).  Sent only while both apps are running and the
;;;; watch is near: a sensor's readings, not a store of record.  The same on the phone and the watch.
;;;;
;;;;   (link-open)                  start the link: T if this device can have one
;;;;   (link-send term)             send TERM (fixnums, strings, symbols, conses, doubles -- not single-floats);
;;;;                                T if it went, NIL while the other side is not reachable
;;;;   (link-state)                 :reachable, :linked (the other app is there, not running now), or NIL
;;;;   (on-link fn)                 FN called with each term that arrives
;;;;   (on-link-state fn)           FN called with the new state when it changes

(defpackage #:kiln-link
  (:use #:cl)
  (:export #:link-open #:link-send #:link-state #:on-link #:on-link-state))

(in-package #:kiln-link)

;;; ON THE PHONE, WatchConnectivity from here (darwin-c.lisp): WCSession's calls by objc_msgSend, its delegate an
;;; object of a class made here whose methods the host records, read each frame from swift-pump -- a message's
;;; bytes decoded as a term and given to ON-LINK, a change of state to ON-LINK-STATE, a reply handler answered.
;;; Nothing native.  A Mac has no WCSession: LINK-OPEN is NIL there.  On the watch (its world has no darwin-c.lisp)
;;; the host's link_* calls, by SWIFT-CALL, as before.

(defun %darwin-p ()
  "True where darwin-c.lisp was loaded first (it pushes :KILN-C): the phone, the Mac, the TV.  Elsewhere -- Windows,
   the watch -- the code below is not even read."
  #+kiln-c t #-kiln-c nil)

#+kiln-c
(progn

(defparameter +link-methods+
  '(("session:activationDidCompleteWithState:error:" . "v@:@q@")
    ("sessionReachabilityDidChange:" . "v@:@")
    ("session:didReceiveMessageData:" . "v@:@@")
    ("session:didReceiveMessageData:replyHandler:" . "v@:@@@?")
    ("sessionDidBecomeInactive:" . "v@:@")
    ("sessionDidDeactivate:" . "v@:@")
    ("sessionWatchStateDidChange:" . "v@:@")))

(defconstant +handle+ 7001 "the handle the link's events come from, as kiln-swift's on-event keys them")
(defvar *wc* (make-array 2 :initial-element 0) "0 the default WCSession, 1 our delegate")
(defvar *wc-reader* (kiln-c:make-ring-reader))

(defun %session () (svref *wc* 0))

(defun %darwin-state ()
  (let ((s (%session)))
    (cond ((zerop s) 0)
          ((/= 2 (kiln-c:objc-send s "activationState" :s64)) 0)                ; WCSessionActivationStateActivated
          ((not (and (kiln-c:objc-send s "isPaired" :bool) (kiln-c:objc-send s "isWatchAppInstalled" :bool))) 0)
          ((kiln-c:objc-send s "isReachable" :bool) 2)
          (t 1))))

(defun %state-changed ()
  (let ((s (%session)))
    (format t "~&modus link: activated ~d, paired ~d, watch app installed ~d, reachable ~d~%"
            (kiln-c:objc-send s "activationState" :s64) (if (kiln-c:objc-send s "isPaired" :bool) 1 0)
            (if (kiln-c:objc-send s "isWatchAppInstalled" :bool) 1 0) (if (kiln-c:objc-send s "isReachable" :bool) 1 0)))
  (kiln-swift::%deliver :linkstate +handle+ (%darwin-state)))

(defun %received (data)
  "DATA, an NSData holding an encoded term: the term, given to ON-LINK's function."
  (let* ((n (kiln-c:objc-send data "length" :u64))
         (p (and (plusp n) (kiln-c:c-alloc n))))
    (when p
      (unwind-protect
           (progn
             (kiln-c:objc-send data "getBytes:length:" :void p n)
             ;; the decoder reads where its cursor says: C memory, which no collection moves
             (setf (cl-user::mem-ref (cl-user::decode-ptr-addr) :u64) p)
             (let ((term (ignore-errors (cl-user::term-decode-step))))
               (kiln-swift::%deliver :link +handle+ term)))
        (kiln-c:c-free p)))))

(defun %link-poll ()
  (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (svref *wc* 1)) *wc-reader*))
    (let ((sel (second call)))
      (flet ((is (name) (= sel (kiln-c:objc-sel name))))
        (cond ((or (is "session:activationDidCompleteWithState:error:") (is "sessionReachabilityDidChange:")
                   (is "sessionWatchStateDidChange:"))
               (%state-changed))
              ((is "session:didReceiveMessageData:") (%received (fourth call)))
              ((is "session:didReceiveMessageData:replyHandler:")
               (kiln-c:c-call-block (fifth call) :void (kiln-c:objc-send (kiln-c:objc-class "NSData") "data" :pointer))
               (%received (fourth call)))
              ((is "sessionDidDeactivate:") (kiln-c:objc-send (%session) "activateSession" :void))))   ; another watch
      (kiln-c:objc-release-recorded call)))
  nil)

(defun %darwin-open ()
  (when (zerop (%session))
    (kiln-c:c-library "/System/Library/Frameworks/WatchConnectivity.framework/WatchConnectivity")
    (let ((cls (kiln-c:objc-class "WCSession")))
      (when (and (plusp cls) (kiln-c:objc-send cls "isSupported" :bool))
        (let* ((s (kiln-c:objc-send cls "defaultSession" :pointer))
               (d (kiln-c:objc-recorder (kiln-c:objc-define-recorder-class "ModusLinkDelegate" "WCSessionDelegate"
                                                                         +link-methods+)
                                        32)))
          (setf (svref *wc* 1) d)
          (kiln-swift:add-poller '%link-poll)
          (kiln-c:objc-send s "setDelegate:" :void d)
          (kiln-c:objc-send s "activateSession" :void)
          (setf (svref *wc* 0) s)))))
  (and (plusp (%session)) +handle+))

(defun %darwin-send (term)
  (when (= 2 (%darwin-state))
    (let ((b (kiln-swift::%term-octets term)))
      (kiln-c:with-autorelease-pool ()
        (let ((data (kiln-c:objc-send (kiln-c:objc-class "NSData") "dataWithBytes:length:" :pointer b (length b))))
          (kiln-c:objc-send (%session) "sendMessageData:replyHandler:errorHandler:" :void data 0 0)))
      t)))

(defvar *link* nil "The link's handle, once open: its events come from it.")
)   ; #+kiln-c

(defun %call (name &rest args)
  (and (find-package "KILN-SWIFT") (apply #'kiln-swift:swift-call name args)))

(defun link-open ()
  "Start the link.  T if there can be one here (a phone or a watch; not a Mac)."
  (unless *link*
    (let ((h (if (%darwin-p) (%darwin-open) (%call "link_open"))))
      (when (and h (plusp h)) (setf *link* h))))
  (and *link* t))

(defun link-send (term)
  "Send TERM to the other side: T if it went, NIL if it is not reachable now."
  (when *link*
    (if (%darwin-p)
        (%darwin-send term)
        (let ((b (kiln-swift::%term-octets term)))
          (eql 1 (%call "link_send" (kiln-swift::%addr b) (length b)))))))

(defun %state (n) (case n (2 :reachable) (1 :linked) (t nil)))

(defun link-state ()
  "How the link is now: :REACHABLE (both apps running), :LINKED (the other is installed), or NIL."
  (%state (if (%darwin-p) (%darwin-state) (%call "link_state"))))

(defun on-link (fn)
  "Call FN with each term the other side sends."
  (when *link*
    (kiln-swift:on-event :link *link* (lambda (term h) (declare (ignore h)) (funcall fn term)))))

(defun on-link-state (fn)
  "Call FN with the link's state (as LINK-STATE says it) each time it changes."
  (when *link*
    (kiln-swift:on-event :linkstate *link* (lambda (n h) (declare (ignore h)) (funcall fn (%state n))))))
