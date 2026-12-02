;;;; notify.lisp -- the system's notifications from Lisp, on the Mac and the phone: say what they are for, ask, send
;;;; one (now or later), hear it clicked.  UserNotifications called from here (darwin-c.lisp); win-host.lisp's
;;;; notify_* on Windows.
;;;;
;;;;   (notify-permission)                       :not-asked :allowed :refused
;;;;   (notify-ask fn)                           the system's question (once); FN gets T or NIL as answered
;;;;   (notify "Title" "Body" &key after on-click)   a notification, now or AFTER seconds; ON-CLICK, of no
;;;;                                             arguments, is called if it is clicked
;;;;   (notify-badge 3)                          the app icon's number (0 clears it)
;;;;
;;;; Ask only when the person has asked for something that needs it, and say first what for (an alert of the app's
;;;; own, as hello3d's head-following does): the system asks once, and a refusal is for good.

(defpackage #:kiln-notify
  (:use #:cl)
  (:export #:notify-permission #:notify-ask #:notify #:notify-badge))

(in-package #:kiln-notify)

;;; ON APPLE'S SYSTEMS, UserNotifications from here (darwin-c.lisp): the center's calls by objc_msgSend, its
;;; completion handlers blocks the host records (C-BLOCK), and its delegate an object of a class made here whose
;;; methods the host records too (OBJC-RECORDER) -- read each frame from swift-pump, where the presentation and the
;;; click are answered and ON-CLICK called.  Nothing native of ours.  Elsewhere (Windows: win-host.lisp answers
;;; the same names) the host's notify_* calls, by SWIFT-CALL, as before.

(defun %darwin-p ()
  "True where darwin-c.lisp was loaded first (it pushes :KILN-C): the phone, the Mac, the TV.  Elsewhere -- Windows,
   the watch -- the code below is not even read."
  #+kiln-c t #-kiln-c nil)

#+kiln-c
(progn

(defvar *state* (make-array 4 :initial-element 0)
  "0 the center, 1 its delegate (ours), 2 the permission as last known (0 not asked, 1 allowed, 2 refused),
   3 the next notification's handle: fixnums")
(defvar *delegate-reader* (kiln-c:make-ring-reader))

(defparameter +will-present+ "userNotificationCenter:willPresentNotification:withCompletionHandler:")
(defparameter +did-receive+ "userNotificationCenter:didReceiveNotificationResponse:withCompletionHandler:")

(defun %center ()
  "The notification center, with our delegate, made when notifications are first used (not when loaded)."
  (if (plusp (svref *state* 0))
      (svref *state* 0)
      (progn
        (kiln-c:c-library "/System/Library/Frameworks/UserNotifications.framework/UserNotifications")
        (let* ((c (kiln-c:objc-send (kiln-c:objc-class "UNUserNotificationCenter") "currentNotificationCenter" :pointer))
               (cls (kiln-c:objc-define-recorder-class
                     "ModusNotifyDelegate" "UNUserNotificationCenterDelegate"
                     (list (cons +will-present+ "v@:@@@?") (cons +did-receive+ "v@:@@@?"))))
               ;; both methods' center, notification (or response) and completion handler are kept for us
               (d (kiln-c:objc-recorder cls 16)))
          (kiln-c:objc-send c "setDelegate:" :void d)
          (setf (svref *state* 1) d (svref *state* 3) 1)
          (kiln-swift:add-poller '%delegate-poll)
          (setf (svref *state* 0) c)))))

(defun %delegate-poll ()
  "The delegate's calls since the last frame: shown while in front (a banner, the sound, the list), and a click
   given to the notification's ON-CLICK.  Never done (NIL): it looks every frame."
  (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (svref *state* 1)) *delegate-reader*))
    (destructuring-bind (self sel center what done &rest rest) call
      (declare (ignore self center rest))
      (cond ((= sel (kiln-c:objc-sel +will-present+))
             (kiln-c:c-call-block done :void (logior 16 2 8)))       ; Banner, Sound, List
            ((= sel (kiln-c:objc-sel +did-receive+))
             (let ((h (kiln-c:with-autorelease-pool ()
                        (kiln-c:objc-send
                         (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-send what "notification" :pointer)
                                                             "request" :pointer)
                                           "identifier" :pointer)
                         "integerValue" :s64))))
               (kiln-c:c-call-block done :void)
               (kiln-swift::%deliver :notified h nil))))
      (kiln-c:objc-release-recorded call)))
  nil)

(defun %await-block (block seconds)
  "The first call of BLOCK, waited for up to SECONDS here (a completion handler the system calls soon): its x0..x7,
   or NIL."
  (let ((reader (kiln-c:make-ring-reader)) (until (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (loop (let ((calls (kiln-c:c-ring-take (kiln-c:c-block-ring block) reader)))
            (when calls (return (first calls)))
            (when (> (get-internal-real-time) until) (return nil))
            (sleep 0.01)))))

(defun %darwin-permission ()
  (let ((b (kiln-c:c-block 2 :retain '(1))))                            ; x1 the settings, kept for us
    (kiln-c:objc-send (%center) "getNotificationSettingsWithCompletionHandler:" :void b)
    (let ((call (%await-block b 2)))
      (if (null call)
          (svref *state* 2)                                              ; no answer in time: the last known
          (let* ((settings (second call))
                 (st (kiln-c:objc-send settings "authorizationStatus" :s64)))  ; 0 not determined, 1 denied, 2.. allowed
            (kiln-c:objc-release settings)
            (kiln-c:c-free b)
            (setf (svref *state* 2) (case st (0 0) (1 2) (t 1))))))))

(defun %darwin-ask (fn)
  (let ((b (kiln-c:c-block 2)) (reader (kiln-c:make-ring-reader)))
    (kiln-c:objc-send (%center) "requestAuthorizationWithOptions:completionHandler:" :void (logior 4 2 1) b)  ; alert sound badge
    (kiln-swift:add-poller (lambda ()
                             (let ((call (first (kiln-c:c-ring-take (kiln-c:c-block-ring b) reader))))
                               (when call
                                 (let ((ok (/= 0 (ldb (byte 8 0) (second call)))))   ; x1, the BOOL granted
                                   (setf (svref *state* 2) (if ok 1 2))
                                   (kiln-c:c-free b)
                                   (funcall fn ok))
                                 t))))))

(defun %darwin-post (title body after)
  (let ((h (svref *state* 3)) (center (%center)))
    (setf (svref *state* 3) (1+ h))
    (kiln-c:with-autorelease-pool ()
      (let ((content (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "UNMutableNotificationContent") "alloc" :pointer)
                                       "init" :pointer)))
        (kiln-c:objc-send content "setTitle:" :void (kiln-c:objc-string title))
        (kiln-c:objc-send content "setBody:" :void (kiln-c:objc-string body))
        (kiln-c:objc-send content "setSound:" :void (kiln-c:objc-send (kiln-c:objc-class "UNNotificationSound") "defaultSound" :pointer))
        (let* ((trigger (if (plusp after)
                            (kiln-c:objc-send (kiln-c:objc-class "UNTimeIntervalNotificationTrigger")
                                              "triggerWithTimeInterval:repeats:" :pointer (float after 1d0) 0)
                            0))
               (request (kiln-c:objc-send (kiln-c:objc-class "UNNotificationRequest")
                                          "requestWithIdentifier:content:trigger:" :pointer
                                          (kiln-c:objc-string (princ-to-string h)) content trigger)))
          (let ((done (kiln-c:c-block 1 :retain '(1))) (reader (kiln-c:make-ring-reader)))   ; x1 an NSError, or nil
            (kiln-c:objc-send center "addNotificationRequest:withCompletionHandler:" :void request done)
            ;; said if it failed: the system's reason, on standard output
            (kiln-swift:add-poller
             (lambda ()
               (let ((call (first (kiln-c:c-ring-take (kiln-c:c-block-ring done) reader))))
                 (when call
                   (let ((err (second call)))
                     (unless (zerop err)
                       (format t "~&notify: not added: ~a~%"
                               (kiln-c:with-autorelease-pool ()
                                 (kiln-c:c-string (kiln-c:objc-send (kiln-c:objc-send err "localizedDescription" :pointer)
                                                                    "UTF8String" :pointer))))
                       (kiln-c:objc-release err))
                     (kiln-c:c-free done))
                   t))))))
        (kiln-c:objc-release content)))
    h))

(defun %darwin-badge (count)
  (kiln-c:objc-send (%center) "setBadgeCount:withCompletionHandler:" :void (max 0 count) 0))
)   ; #+kiln-c

(defun %call (name &rest args) (apply #'kiln-swift:swift-call name args))

(defun notify-permission ()
  (case (if (%darwin-p) (%darwin-permission) (%call "notify_permission")) (0 :not-asked) (1 :allowed) (t :refused)))

(defun notify-ask (fn)
  "Ask the system for notifications; FN gets T if allowed, NIL if not."
  (if (not (%darwin-p))
      (progn
        (kiln-swift:on-event :notifyask 0 (lambda (ok h) (declare (ignore h)) (funcall fn (eql ok 1))))
        (%call "notify_ask"))
      (%darwin-ask fn)))

(defun notify (title body &key (after 0) on-click)
  "A notification with TITLE and BODY, now or AFTER seconds; ON-CLICK is called if it is clicked.  Its handle."
  (let ((h (if (%darwin-p)
               (%darwin-post title body (max 0 (round after)))
               (let ((tb (kiln-swift::%octets title)) (bb (kiln-swift::%octets body)))
                 (%call "notify_post" (kiln-swift::%addr tb) (length tb) (kiln-swift::%addr bb) (length bb)
                        (max 0 (round after)))))))
    (when on-click
      (kiln-swift:on-event :notified h (lambda (v h) (declare (ignore v h)) (funcall on-click))))
    h))

(defun notify-badge (count)
  (if (%darwin-p)
      (%darwin-badge count)
      (%call "notify_badge" (max 0 count))))
