;;;; darwin-ble.lisp -- Bluetooth LE links for a mesh, from Lisp (CoreBluetooth by C-CALL): Bluetooth.swift's ble_*, on
;;;; the phone and on the Mac alike.  The calls register with whichever host is loaded -- the phone's components
;;;; (darwin-ui.lisp's table) or the Mac's (mac-host.lisp's) -- so load it after that one.  A TV has no peripheral role.

(defpackage #:kiln-ble (:use #:cl))
(in-package #:kiln-ble)

#+kiln-c
(progn

(defmacro main (object selector return &rest args) `(kiln-c:objc-send-main ,object ,selector ,return ,@args))

(defmacro with-objects ((&rest bindings) &body body)
  `(let ,bindings (unwind-protect (progn ,@body) (mapc #'kiln-c:objc-release (list ,@(mapcar #'first bindings))))))

(defun %new (class &optional (init "init") &rest args)
  "[[CLASS alloc] INIT args...], made on the main thread (+1)."
  (let ((o (main (kiln-c:objc-class class) "alloc" :pointer)))
    (kiln-c::%call-main (kiln-c:c-symbol "objc_msgSend") :pointer (list* o (kiln-c:objc-sel init) args))))

(defun %string (text)
  (kiln-c:objc-retain (kiln-c:with-autorelease-pool () (kiln-c:objc-retain (kiln-c:objc-string text)))))

(defun %ns-string-of (ns) (if (zerop ns) "" (kiln-c:c-string (kiln-c:objc-send ns "UTF8String" :pointer))))

(defun %text (bytes n)
  (if (and (vectorp bytes) (plusp n)) (seal:utf8-decode bytes :end (min n (length bytes))) ""))

(defun %tv-p ()
  (let ((device (kiln-c:objc-class "UIDevice")))
    (and (plusp device)
         (= 2 (kiln-c:objc-send (kiln-c:objc-send device "currentDevice" :pointer) "userInterfaceIdiom" :s64)))))

(defvar *calls* (make-hash-table :test 'equal))

(defmacro defui (name args &body body)
  `(setf (gethash ,name *calls*)
         (lambda (&optional ,@(loop for a in args collect `(,a 0)) &rest more)
           (declare (ignore more) (ignorable ,@args))
           ,@body)))

;;; ---- Bluetooth LE links for a mesh (Bluetooth.swift's ble_*) ----------------------------------------------------
;;; This phone both a central (it finds and connects to others offering a service) and a peripheral (it offers the
;;; service, for others to connect to), each link a number, its bytes handed to Lisp as they come: (:ble 0 value),
;;; value (:state on), (:link link up max), (:data link bytes) or (:log text).  One service with one characteristic: a
;;; peer writes to it, and is told of what this side sends by notification; as a central this side writes to the
;;; other's and subscribes to it.  The managers' delegate is a recorder, its calls taken each frame -- but for a
;;; notification's value, which the characteristic holds only until the next: that one Lisp is asked as it comes.

(defstruct (radio (:conc-name radio%-)) delegate central peripheral service characteristic offered
  (reader (kiln-c:make-ring-reader))
  (links (make-hash-table)) (next-link 1)      ; link -> (:to peripheral characteristic) or (:from central)
  (of-peripheral (make-hash-table :test 'equal)) (of-central (make-hash-table :test 'equal))   ; identifier -> link
  (connecting (make-hash-table :test 'equal))  ; identifier -> peripheral (retained: CoreBluetooth holds it weakly)
  (keep (make-hash-table :test 'equal))        ; a linked peripheral, held
  (pending '())                                ; notifications waiting for room: (bytes . central)
  (data '()))                                  ; notifications' bytes, as they came: (peripheral-id . bytes), newest first

(defvar *radio* (make-array 1 :initial-element nil))

(defun %ble-send (&rest items) (kiln-swift::%deliver :ble 0 items))
(defun %ble-log (text) (%ble-send :log text))

(defun %ns-id (o) "An object's identifier (an NSUUID), as text." (%ns-string-of (kiln-c:objc-send (kiln-c:objc-send o "identifier" :pointer) "UUIDString" :pointer)))

(defun %data-bytes (data)
  (let* ((n (if (zerop data) 0 (kiln-c:objc-send data "length" :u64)))
         (v (make-array n :element-type '(unsigned-byte 8))))
    (when (plusp n) (kiln-c:c-copy-out (kiln-c:objc-send data "bytes" :pointer) v))
    v))

(defun %radio-class ()
  (kiln-c:c-library "/System/Library/Frameworks/CoreBluetooth.framework/CoreBluetooth")
  (let ((existing (kiln-c:objc-class "ModusRadio")))
    (if (plusp existing)
        existing
        (let ((cls (kiln-c:objc-define-recorder-class
                    "ModusRadio" nil
                    '(("centralManagerDidUpdateState:" . "v@:@")
                      ("centralManager:didDiscoverPeripheral:advertisementData:RSSI:" . "v@:@@@@")
                      ("centralManager:didConnectPeripheral:" . "v@:@@")
                      ("centralManager:didFailToConnectPeripheral:error:" . "v@:@@@")
                      ("centralManager:didDisconnectPeripheral:error:" . "v@:@@@")
                      ("peripheral:didDiscoverServices:" . "v@:@@")
                      ("peripheral:didDiscoverCharacteristicsForService:error:" . "v@:@@@")
                      ("peripheral:didUpdateNotificationStateForCharacteristic:error:" . "v@:@@@")
                      ("peripheralManagerDidUpdateState:" . "v@:@")
                      ("peripheralManager:didAddService:error:" . "v@:@@@")
                      ("peripheralManager:central:didSubscribeToCharacteristic:" . "v@:@@@")
                      ("peripheralManager:central:didUnsubscribeFromCharacteristic:" . "v@:@@@")
                      ("peripheralManager:didReceiveWriteRequests:" . "v@:@@")
                      ("peripheralManagerIsReadyToUpdateSubscribers:" . "v@:@")))))
          ;; a notification's value: copied as it comes (the next one replaces it)
          (kiln-c:objc-callback-method
           cls "peripheral:didUpdateValueForCharacteristic:error:" "v@:@@@"
           (lambda (xs ds) (declare (ignore ds))
             (let ((r (svref *radio* 0)))
               (when (and r (= (first xs) (radio%-delegate r)))
                 (push (cons (%ns-id (third xs)) (%data-bytes (kiln-c:objc-send (fourth xs) "value" :pointer))) (radio%-data r))))
             0))
          cls))))

(defun %uuid-array (uuid)
  (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained uuid))

(defun %scan (r)
  (with-objects ((services (%uuid-array (radio%-service r))) (no (main (kiln-c:objc-class "NSNumber") "numberWithBool:" :retained 0)))
    (with-objects ((options (main (kiln-c:objc-class "NSDictionary") "dictionaryWithObject:forKey:" :retained
                                  no (kiln-c:c-variable "CBCentralManagerScanOptionAllowDuplicatesKey"))))
      (main (radio%-central r) "scanForPeripheralsWithServices:options:" :void services options))))

(defun %link-up (r link max) (%ble-send :link link 1 max))
(defun %link-down (r link)
  (when (remhash link (radio%-links r)) (%ble-send :link link 0 0)))

(defun %new-link (r what)
  (let ((l (radio%-next-link r))) (incf (radio%-next-link r)) (setf (gethash l (radio%-links r)) what) l))

(defun %find-uuid (array uuid)
  (find-if (lambda (o) (main (main o "UUID" :pointer) "isEqual:" :bool uuid)) (%array-of array)))
(defun %array-of (a) (if (zerop a) '() (loop for i below (main a "count" :u64) collect (main a "objectAtIndex:" :pointer i))))

(defun %poll-radio ()
  (let ((r (svref *radio* 0)))
    (if (null r)
        t
        (progn
          (dolist (d (reverse (shiftf (radio%-data r) '())))
            (let ((l (gethash (car d) (radio%-of-peripheral r)))) (when l (%ble-send :data l (cdr d)))))
          (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (radio%-delegate r)) (radio%-reader r)))
            (handler-case (%radio-call r call)
              (serious-condition (e) (format t "~&ble: ~a~%" e)))
            (kiln-c:objc-release-recorded call))
          nil))))

(defun %radio-call (r call)
  (let ((name (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call))))
        (a (third call)) (b (fourth call)) (c (fifth call)))
    (macrolet ((is (s) `(string= name ,s)))
      (cond
        ;; ---- the central: finding peers that offer the service
        ((is "centralManagerDidUpdateState:")
         (let ((state (main a "state" :s64)))
           (%ble-send :state (if (= state 5) 1 0))                       ; powered on
           (%ble-log (format nil "central ~d" state))
           (when (= state 5) (%scan r))))
        ((is "centralManager:didDiscoverPeripheral:advertisementData:RSSI:")
         (let ((id (%ns-id b)))
           (unless (or (gethash id (radio%-of-peripheral r)) (gethash id (radio%-connecting r)))
             (let ((ours (loop for v being the hash-values of (radio%-links r) count (eq (first v) :to))))
               (when (< (+ ours (hash-table-count (radio%-connecting r))) 6)
                 (%ble-log (format nil "found ~a rssi ~d" (subseq id 0 8) (main (fifth call) "integerValue" :s64)))
                 (setf (gethash id (radio%-connecting r)) (kiln-c:objc-retain b))
                 (main b "setDelegate:" :void (radio%-delegate r))
                 (main (radio%-central r) "connectPeripheral:options:" :void b 0))))))
        ((is "centralManager:didConnectPeripheral:")
         (with-objects ((services (%uuid-array (radio%-service r)))) (main b "discoverServices:" :void services)))
        ((is "centralManager:didFailToConnectPeripheral:error:")
         (let ((p (gethash (%ns-id b) (radio%-connecting r))))
           (remhash (%ns-id b) (radio%-connecting r))
           (when p (kiln-c:objc-release p)))
         (%ble-log (format nil "connect failed ~a" (if (zerop c) "" (%ns-string-of (main c "localizedDescription" :pointer))))))
        ((is "centralManager:didDisconnectPeripheral:error:")
         (let* ((id (%ns-id b)) (p (gethash id (radio%-connecting r))) (kept (gethash id (radio%-keep r)))
                (l (gethash id (radio%-of-peripheral r))))
           (remhash id (radio%-connecting r)) (remhash id (radio%-keep r)) (remhash id (radio%-of-peripheral r))
           (when p (kiln-c:objc-release p))
           (when kept (kiln-c:objc-release kept))
           (when l (%link-down r l))
           ;; scanning again, so it is found when it comes back
           (main (radio%-central r) "stopScan" :void)
           (%scan r)))
        ((is "peripheral:didDiscoverServices:")
         (let ((s (%find-uuid (main a "services" :pointer) (radio%-service r))))
           (if (null s)
               (main (radio%-central r) "cancelPeripheralConnection:" :void a)
               (with-objects ((chars (%uuid-array (radio%-characteristic r))))
                 (main a "discoverCharacteristics:forService:" :void chars s)))))
        ((is "peripheral:didDiscoverCharacteristicsForService:error:")
         (let ((ch (%find-uuid (main b "characteristics" :pointer) (radio%-characteristic r))))
           (if (null ch)
               (main (radio%-central r) "cancelPeripheralConnection:" :void a)
               (main a "setNotifyValue:forCharacteristic:" :void 1 ch))))
        ((is "peripheral:didUpdateNotificationStateForCharacteristic:error:")
         (let ((id (%ns-id a)))
           (when (and (main b "isNotifying" :bool) (null (gethash id (radio%-of-peripheral r))))
             (let ((p (gethash id (radio%-connecting r))))
               (remhash id (radio%-connecting r))
               (let ((l (%new-link r (list :to (kiln-c:objc-retain a) (kiln-c:objc-retain b)))))
                 (setf (gethash id (radio%-of-peripheral r)) l
                       (gethash id (radio%-keep r)) (or p (kiln-c:objc-retain a)))
                 (%link-up r l (main a "maximumWriteValueLengthForType:" :s64 1)))))))
        ;; ---- the peripheral: offering the service
        ((is "peripheralManagerDidUpdateState:")
         (%ble-log (format nil "peripheral ~d" (main a "state" :s64)))
         (when (= 5 (main a "state" :s64))
           (let ((ch (%new "CBMutableCharacteristic" "initWithType:properties:value:permissions:"
                           (radio%-characteristic r) (logior 2 4 8 16) 0 3))   ; read, write (both), notify; rw
                 (service (%new "CBMutableService" "initWithType:primary:" (radio%-service r) 1)))
             (with-objects ((chars (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained ch)))
               (main service "setCharacteristics:" :void chars))
             (when (radio%-offered r) (kiln-c:objc-release (radio%-offered r)))
             (setf (radio%-offered r) ch)
             (main a "removeAllServices" :void)
             (main a "addService:" :void service)
             (kiln-c:objc-release service))))
        ((is "peripheralManager:didAddService:error:")
         (if (plusp c)
             (%ble-log (format nil "service: ~a" (%ns-string-of (main c "localizedDescription" :pointer))))
             ;; no local name: as bitchat advertises, the service only
             (with-objects ((services (%uuid-array (radio%-service r))))
               (with-objects ((ad (main (kiln-c:objc-class "NSDictionary") "dictionaryWithObject:forKey:" :retained
                                        services (kiln-c:c-variable "CBAdvertisementDataServiceUUIDsKey"))))
                 (main a "startAdvertising:" :void ad)))))
        ((is "peripheralManager:central:didSubscribeToCharacteristic:")
         (let ((id (%ns-id b)))
           (unless (gethash id (radio%-of-central r))
             (let ((l (%new-link r (list :from (kiln-c:objc-retain b)))))
               (setf (gethash id (radio%-of-central r)) l)
               (%link-up r l (main b "maximumUpdateValueLength" :s64))))))
        ((is "peripheralManager:central:didUnsubscribeFromCharacteristic:")
         (let ((l (gethash (%ns-id b) (radio%-of-central r))))
           (remhash (%ns-id b) (radio%-of-central r))
           (when l (%link-down r l))))
        ((is "peripheralManager:didReceiveWriteRequests:")
         (let ((requests (%array-of b)))
           (dolist (q requests)
             (let ((value (main q "value" :pointer)))
               (unless (zerop value)
                 ;; a write from a central that has not subscribed (yet): its link all the same
                 (let* ((central (main q "central" :pointer)) (id (%ns-id central))
                        (l (or (gethash id (radio%-of-central r))
                               (let ((l (%new-link r (list :from (kiln-c:objc-retain central)))))
                                 (setf (gethash id (radio%-of-central r)) l)
                                 (%link-up r l (main central "maximumUpdateValueLength" :s64))
                                 l))))
                   (%ble-send :data l (%data-bytes value))))))
           (when requests (main a "respondToRequest:withResult:" :void (first requests) 0))))   ; success
        ((is "peripheralManagerIsReadyToUpdateSubscribers:")
         (%flush-pending r))))))

(defun %notify (r bytes central)
  "BYTES to CENTRAL by notification: true if it went now."
  (with-objects ((data (main (kiln-c:objc-class "NSData") "dataWithBytes:length:" :retained bytes (length bytes)))
                 (to (main (kiln-c:objc-class "NSArray") "arrayWithObject:" :retained central)))
    (main (radio%-peripheral r) "updateValue:forCharacteristic:onSubscribedCentrals:" :bool data (radio%-offered r) to)))

(defun %flush-pending (r)
  (loop while (radio%-pending r)
        do (destructuring-bind (bytes . central) (first (radio%-pending r))
             (unless (%notify r bytes central) (return))
             (pop (radio%-pending r)))))

(defun %radio-stop (r)
  (main (radio%-central r) "stopScan" :void)
  (loop for p being the hash-values of (radio%-connecting r)
        do (main (radio%-central r) "cancelPeripheralConnection:" :void p))
  (loop for v being the hash-values of (radio%-links r)
        when (eq (first v) :to) do (main (radio%-central r) "cancelPeripheralConnection:" :void (second v)))
  (main (radio%-peripheral r) "stopAdvertising" :void)
  (main (radio%-peripheral r) "removeAllServices" :void)
  (loop for l in (loop for k being the hash-keys of (radio%-links r) collect k) do (%link-down r l))
  (main (radio%-central r) "setDelegate:" :void 0)
  (main (radio%-peripheral r) "setDelegate:" :void 0)
  (setf (svref *radio* 0) nil))

(defui "ble_start" (sp sn cp cn)
  (if (%tv-p)
      0                                                                  ; a TV cannot be a peripheral
      (let ((old (svref *radio* 0)))
        (when old (%radio-stop old))
        (let* ((cls (%radio-class))
               (delegate (kiln-c:objc-recorder cls 128))
               (uuid (lambda (text) (with-objects ((s (%string text)))
                                      (main (kiln-c:objc-class "CBUUID") "UUIDWithString:" :retained s))))
               (r (make-radio :delegate delegate :service (funcall uuid (%text sp sn)) :characteristic (funcall uuid (%text cp cn)))))
          (setf (svref *radio* 0) r)
          (setf (radio%-central r) (%new "CBCentralManager" "initWithDelegate:queue:" delegate 0)
                (radio%-peripheral r) (%new "CBPeripheralManager" "initWithDelegate:queue:" delegate 0))
          (kiln-swift:add-poller '%poll-radio)
          1))))

(defui "ble_send" (link p n)
  (let* ((r (svref *radio* 0)) (what (and r (gethash link (radio%-links r)))) (bytes (if (vectorp p) (subseq p 0 n) nil)))
    (cond ((or (null what) (null bytes) (zerop n)) 0)
          ((eq (first what) :to)
           (destructuring-bind (peripheral ch) (rest what)
             (let* ((fits (<= n (main peripheral "maximumWriteValueLengthForType:" :s64 1)))
                    (no-response (and fits (logtest 4 (main ch "properties" :u64)))))
               (with-objects ((data (main (kiln-c:objc-class "NSData") "dataWithBytes:length:" :retained bytes n)))
                 (main peripheral "writeValue:forCharacteristic:type:" :void data ch (if no-response 1 0))))
             1))
          (t (unless (and (radio%-offered r) (%notify r bytes (second what)))
               (setf (radio%-pending r) (append (radio%-pending r) (list (cons bytes (second what))))))
             1))))

(defui "ble_stop" ()
  (let ((r (svref *radio* 0))) (when r (%radio-stop r)) 1))

;; into the components' tables that are loaded: the phone's, the Mac's
(dolist (pkg '("KILN-UI" "KILN-MAC-HOST"))
  (let ((sym (and (find-package pkg) (find-symbol "*CALLS*" pkg))))
    (when (and sym (boundp sym))
      (maphash (lambda (name fn) (setf (gethash name (symbol-value sym)) fn)) *calls*))))

) ; #+kiln-c
