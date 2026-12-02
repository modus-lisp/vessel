;;;; location.lisp -- where the device is, from Lisp, on the Mac and the phone: CoreLocation called from here
;;;; (darwin-c.lisp), and win-host.lisp's location_* on Windows.  Ask (saying first what for), start, then read the
;;;; latest fix.
;;;;
;;;;   (location-permission)            :not-asked :allowed :refused
;;;;   (location-ask fn)                the system's question (once); FN gets T or NIL as answered
;;;;   (location-start)  (location-stop)
;;;;   (location)                       the latest fix: (values latitude longitude accuracy altitude), or NIL
;;;;   (sun-position latitude longitude &optional universal-time)
;;;;                                    where the sun is in that sky: (values elevation azimuth), degrees -- above
;;;;                                    the horizon, and clockwise from north

(defpackage #:kiln-location
  (:use #:cl)
  (:export #:location-permission #:location-ask #:location-start #:location-stop #:location #:sun-position))

(in-package #:kiln-location)

;;; ON APPLE'S SYSTEMS, CoreLocation from here (darwin-c.lisp: C-CALL and objc_msgSend): a CLLocationManager made on
;;; the main thread, its state read when asked -- the latest fix is its LOCATION, the answer to the question its
;;; AUTHORIZATIONSTATUS -- so no delegate and no native code.  Elsewhere (Windows: win-host.lisp answers the same
;;; names) the host's location_* calls, by SWIFT-CALL, as before.

(defun %darwin-p ()
  "True where darwin-c.lisp was loaded first (it pushes :KILN-C): the phone, the Mac, the TV.  Elsewhere -- Windows,
   the watch -- the code below is not even read."
  #+kiln-c t #-kiln-c nil)

#+kiln-c
(progn

(defvar *manager* (make-array 1 :initial-element 0) "the CLLocationManager (retained): an address")

(defun %manager ()
  (if (plusp (svref *manager* 0))
      (svref *manager* 0)
      (progn
        (kiln-c:c-library "/System/Library/Frameworks/CoreLocation.framework/CoreLocation")
        (let ((m (kiln-c:objc-send-main (kiln-c:objc-send (kiln-c:objc-class "CLLocationManager") "alloc" :pointer)
                                        "init" :pointer)))
          (kiln-c:objc-send-main m "setDesiredAccuracy:" :void 100d0)   ; kCLLocationAccuracyHundredMeters
          (setf (svref *manager* 0) m)))))

(defun %darwin-permission ()
  ;; CLAuthorizationStatus: 0 not determined, 1 restricted, 2 denied, 3 always, 4 when in use
  (let ((st (kiln-c:objc-send (%manager) "authorizationStatus" :s32)))
    (cond ((= st 0) 0)
          ((member st '(1 2)) 2)
          ((kiln-c:objc-send (kiln-c:objc-class "CLLocationManager") "locationServicesEnabled" :bool) 1)
          (t 2))))

(defun %darwin-ask (fn)
  (let ((now (%darwin-permission)))
    (if (/= now 0)
        (funcall fn (= now 1))                  ; answered before: say so at once
        (progn
          ;; a Mac asks once, for always; a phone for while in use
          (kiln-c:objc-send-main (%manager) (if (zerop (kiln-c:objc-class "UIApplication"))
                                                "requestAlwaysAuthorization"
                                                "requestWhenInUseAuthorization")
                                 :void)
          (kiln-swift:add-poller (lambda ()
                                   (let ((p (%darwin-permission)))
                                     (when (/= p 0) (funcall fn (= p 1)) t))))))))

(defun %darwin-start () (kiln-c:objc-send-main (%manager) "startUpdatingLocation" :void))
(defun %darwin-stop () (kiln-c:objc-send-main (%manager) "stopUpdatingLocation" :void))

(defun %darwin-location ()
  (kiln-c:with-autorelease-pool ()
    (let ((fix (kiln-c:objc-send (%manager) "location" :pointer)))
      (unless (zerop fix)
        (multiple-value-bind (lat lon) (kiln-c:objc-send fix "coordinate" :doubles)
          (values (float lat 1.0) (float lon 1.0)
                  (float (kiln-c:objc-send fix "horizontalAccuracy" :double) 1.0)
                  (float (kiln-c:objc-send fix "altitude" :double) 1.0)))))))
)   ; #+kiln-c

(defun %call (name &rest args) (apply #'kiln-swift:swift-call name args))

(defun location-permission ()
  (case (if (%darwin-p) (%darwin-permission) (%call "location_permission")) (0 :not-asked) (1 :allowed) (t :refused)))

(defun location-ask (fn)
  "Ask the system for the device's location; FN gets T if allowed, NIL if not."
  (if (not (%darwin-p))
      (progn
        (kiln-swift:on-event :locationask 0 (lambda (ok h) (declare (ignore h)) (funcall fn (eql ok 1))))
        (%call "location_ask"))
      (%darwin-ask fn)))

(defun location-start ()
  (if (%darwin-p) (%darwin-start) (%call "location_start")))

(defun location-stop ()
  (if (%darwin-p) (%darwin-stop) (%call "location_stop")))

(defvar *fix* (make-array 4 :element-type 'single-float :initial-element 0.0))

(defun location ()
  "The latest fix: (values latitude longitude accuracy altitude) -- degrees, then metres -- or NIL if none yet."
  (if (%darwin-p)
      (%darwin-location)
      (when (eql 1 (%call "location_get" (kiln-swift::%addr *fix*)))
        (values (aref *fix* 0) (aref *fix* 1) (aref *fix* 2) (aref *fix* 3)))))

(defun sun-position (latitude longitude &optional (universal-time (get-universal-time)))
  "Where the sun is seen from LATITUDE LONGITUDE (degrees, east positive) at UNIVERSAL-TIME: (values elevation
   azimuth) in degrees, elevation above the horizon and azimuth clockwise from north.  The astronomers' low-precision
   formulas: good to a fraction of a degree, plenty for a light."
  (flet ((rad (d) (* d (/ pi 180))) (deg (r) (* r (/ 180 pi))))
    (let* ((d (- (+ (/ (- universal-time 2208988800) 86400d0) 2440587.5d0) 2451545d0))  ; days from J2000
           (g (rad (+ 357.529d0 (* 0.98560028d0 d))))
           (q (+ 280.459d0 (* 0.98564736d0 d)))
           (l (rad (+ q (* 1.915d0 (sin g)) (* 0.020d0 (sin (* 2 g))))))
           (e (rad (- 23.439d0 (* 0.00000036d0 d))))
           (ra (atan (* (cos e) (sin l)) (cos l)))
           (dec (asin (* (sin e) (sin l))))
           (gmst (mod (+ 18.697374558d0 (* 24.06570982441908d0 d)) 24))
           (ha (- (rad (+ (* gmst 15) longitude)) ra))
           (lat (rad latitude))
           (el (asin (+ (* (sin lat) (sin dec)) (* (cos lat) (cos dec) (cos ha)))))
           (az (atan (- (sin ha)) (- (* (tan dec) (cos lat)) (* (sin lat) (cos ha))))))
      (values (deg el) (mod (deg az) 360)))))
