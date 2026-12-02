;;;; native-video.lisp -- the platform's video decoder offered to cassette: H.264 and HEVC in the hardware the phone,
;;;; the TV and the Mac have for it, VideoToolbox called from here through darwin-c.lisp -- no native code of ours.
;;;;
;;;; Loading this sets CASSETTE:*NATIVE-VIDEO-DECODER*.  cassette keeps the container, the timing and the seeking; a
;;;; track this takes is decoded by VideoToolbox, and a track it declines -- a codec it does not know, a host without
;;;; C-CALL, a configuration the platform refuses -- is decoded by reel as before.  reel is the decoder that always
;;;; works; this is the one that is there when it is there.
;;;;
;;;;   (native-video-available-p codec-id)  -> true if this device decodes CODEC-ID in hardware
;;;;   *native-video* -- NIL turns it off: every track to reel (so does KILN_NATIVE_VIDEO=0 in the environment)
;;;;   *native-video-max* -- NIL, or (W H): a larger picture is scaled down by the decoder to fit, keeping its shape
;;;;
;;;; HOW A PICTURE COMES BACK.  A decompression session hands each picture to a C callback.  Ours is the host's
;;;; MODUS_RECORD_CALLBACK over a ring of C memory: it keeps each call's arguments and retains the picture (its fifth,
;;;; the CVImageBuffer).  Decoding is synchronous (no kVTDecodeFrame_EnableAsynchronousDecompression), so the
;;;; callback runs inside DecodeFrame, on this thread, and the ring is read right after.  Each sample's
;;;; presentation time, in microseconds, rides as its source-frame context and comes back as the callback's second
;;;; argument.
;;;;
;;;; DISPLAY ORDER IS OURS TO KEEP.  The session hands pictures out in DECODING order -- with temporal processing
;;;; asked for, synchronous or not, and with every sample's timing given (measured, macOS 26: High-profile H.264 and
;;;; HEVC with B-frames came out I P B B ...).  So pictures wait here, sorted by presentation time, and the earliest
;;;; goes out when more are waiting than the sequence says display order can run behind decoding -- the bumping rule
;;;; of reel's own decoders, with the depth read by reel's parsers from the track's configuration record.

(defpackage #:kiln-native-video
  (:use #:cl #:kiln-c)
  (:export #:native-video-available-p #:*native-video* #:*native-video-max*))

(in-package #:kiln-native-video)

(defvar *native-video* t "NIL: the platform's decoder is not offered, and reel decodes everything.")

(defvar *native-video-max* nil
  "NIL, or (W H): the largest picture to hand out.  A larger one is scaled down to fit, keeping its shape, by the
   decoder itself (the session's output size), so no full-size picture is ever copied, converted or drawn here.
   A phone sets it to what its player shows: Media's 1080p film is 6 MB a picture in RGB, a worker's heap is 16,
   and the window it plays in is 400 points wide.")

(defun %output-size (width height)
  "WIDTH x HEIGHT, fitted within *NATIVE-VIDEO-MAX* if it is larger, both even; NIL if it already fits."
  (when *native-video-max*
    (destructuring-bind (mw mh) *native-video-max*
      (when (or (> width mw) (> height mh))
        (let ((k (min (/ mw width) (/ mh height))))
          (values (max 2 (* 2 (floor (* width k) 2))) (max 2 (* 2 (floor (* height k) 2)))))))))

(defconstant +ring-entries+ 32)
(defconstant +ring-bytes+ (+ 32 (* 64 +ring-entries+)))
(defconstant +y420+ #x79343230)               ; kCVPixelFormatType_420YpCbCr8Planar: three planes, as reel's
(defconstant +utf8+ #x08000100)               ; kCFStringEncodingUTF8
(defconstant +sint32+ 3)                      ; kCFNumberSInt32Type

(defun %codec (codec-id)
  "CODEC-ID's codec type and its configuration atom's name, or NIL."
  (cond ((equal codec-id "V_MPEG4/ISO/AVC") (values #x61766331 "avcC"))     ; 'avc1'
        ((equal codec-id "V_MPEGH/ISO/HEVC") (values #x68766331 "hvcC"))))  ; 'hvc1'

(defvar *loaded* nil)
(defun %frameworks ()
  "VideoToolbox and what it stands on, loaded into the process (dlopen; nothing if they are already)."
  (or *loaded*
      (dolist (f '("CoreFoundation" "CoreVideo" "CoreMedia" "VideoToolbox") t)
        (unless (c-library (format nil "/System/Library/Frameworks/~a.framework/~a" f f)) (return nil)))))

(defun native-video-available-p (codec-id)
  (let ((c (%codec codec-id)))
    (and c (%frameworks) (c-call "VTIsHardwareDecodeSupported" :bool c))))

;;; ------------------------------------------------------------------ Core Foundation, briefly

(defun %cfstring (text)
  (let ((b (map '(simple-array (unsigned-byte 8) (*)) #'char-code (concatenate 'string text (string (code-char 0))))))
    (c-call "CFStringCreateWithCString" :pointer 0 b +utf8+)))

(defun %cfdict (pairs)
  "A CFDictionary of PAIRS ((key . value) ...), both CF objects, which it retains."
  (let* ((n (length pairs)) (keys (c-alloc (* 8 n))) (vals (c-alloc (* 8 n))))
    (loop for (k . v) in pairs for i from 0
          do (c-set keys (* 8 i) k) (c-set vals (* 8 i) v))
    (prog1 (c-call "CFDictionaryCreate" :pointer 0 keys vals n
                   (c-symbol "kCFTypeDictionaryKeyCallBacks") (c-symbol "kCFTypeDictionaryValueCallBacks"))
      (c-free keys) (c-free vals))))

(defun %cfnumber (n)
  (let ((p (c-alloc 8)))
    (c-set p 0 n)
    (prog1 (c-call "CFNumberCreate" :pointer 0 +sint32+ p) (c-free p))))

(defun %release (&rest objects)
  (dolist (o objects) (unless (or (null o) (zerop o)) (c-call "CFRelease" :void o))))

;;; ------------------------------------------------------------------ one track's decoder

(defun %first-sps (config hevc)
  "The first sequence parameter set in CONFIG (an avcC or hvcC record), as (start . end) of its NAL unit."
  (ignore-errors
   (flet ((u16 (i) (+ (ash (aref config i) 8) (aref config (1+ i)))))
     (if (not hevc)
         (when (plusp (logand (aref config 5) 31))
           (cons 8 (+ 8 (u16 6))))
         (let ((i 23))
           (dotimes (a (aref config 22))
             (let ((type (logand (aref config i) 63)) (n (u16 (+ i 1))))
               (incf i 3)
               (dotimes (k n)
                 (let ((len (u16 i)))
                   (when (= type 33) (return-from %first-sps (cons (+ i 2) (+ i 2 len))))
                   (incf i (+ 2 len)))))))))))

(defun %reorder-depth (config hevc)
  "How many pictures display order can run behind decoding, by the track's sequence parameter set; 16 (the most
   any level allows) if it cannot be read."
  (or (ignore-errors
       (let ((nal (%first-sps config hevc)))
         (when nal
           (if hevc
               (reel.hevc::sps-max-num-reorder
                (reel.hevc::parse-sps (reel.hevc::rbsp-from config (+ (car nal) 2) (cdr nal))))
               (reel.h264::%reorder-depth
                (reel.h264::parse-sps (reel.h264::rbsp-from config (+ (car nal) 1) (cdr nal))))))))
      16))

(defstruct (vt (:constructor %make-vt))
  session format ring
  (depth 16)                            ; the reorder depth (%REORDER-DEPTH)
  sizes                                 ; C scratch: two out-pointers, a sample's size, its CMSampleTimingInfo
  (queue '()) (flushed nil) y u v)

(defun %format (codec atom config width height)
  "A CMVideoFormatDescription for the track: its configuration record as the sample description's atom."
  (let* ((name (%cfstring atom))
         (data (c-call "CFDataCreate" :pointer 0 config (length config)))
         (atoms (%cfdict (list (cons name data))))
         (key (c-variable "kCMFormatDescriptionExtension_SampleDescriptionExtensionAtoms"))
         (ext (%cfdict (list (cons key atoms))))
         (out (c-alloc 8)))
    (unwind-protect
         (let ((st (c-call "CMVideoFormatDescriptionCreate" :s32 0 codec width height ext out)))
           (if (zerop st) (c-ref out) (progn (%log "format description: ~d" st) nil)))
      (%release ext atoms data name)
      (c-free out))))

(defun %session (format ring width height)
  (multiple-value-bind (ow oh) (%output-size width height)
  (let* ((key (c-variable "kCVPixelBufferPixelFormatTypeKey"))
         (fmt (%cfnumber +y420+))
         (size (and ow (list (cons (c-variable "kCVPixelBufferWidthKey") (%cfnumber ow))
                             (cons (c-variable "kCVPixelBufferHeightKey") (%cfnumber oh)))))
         (attrs (%cfdict (list* (cons key fmt) size)))
         (cb (c-alloc 16))
         (out (c-alloc 8)))
    (c-set cb 0 (c-symbol "modus_record_callback"))
    (c-set cb 8 ring)
    (unwind-protect
         (let ((st (c-call "VTDecompressionSessionCreate" :s32 0 format 0 attrs cb out)))
           (if (zerop st) (c-ref out) (progn (%log "session: ~d" st) nil)))
      (%release attrs fmt (cdr (first size)) (cdr (second size)))
      (c-free cb) (c-free out)))))

(defun %drain (vt)
  "Move what the callback recorded into VT's queue, in order: (microseconds . picture), picture 0 for a failure."
  (let* ((ring (vt-ring vt)) (n (min (c-ref ring 16) +ring-entries+)))
    (dotimes (i n)
      (let* ((e (+ ring 32 (* 64 i)))
             (status (ldb (byte 32 0) (c-ref e 16)))
             (pic (c-ref e 32)))
        (setf (vt-queue vt) (merge 'list (vt-queue vt) (list (cons (c-ref e 8) (if (zerop status) pic 0)))
                                   #'< :key #'car))
        (when (and (/= status 0) (/= pic 0)) (%release pic))))
    (c-set ring 16 0)))

(defun %feed (vt sample seconds)
  (let* ((n (length sample)) (us (max 0 (round (* seconds 1000000))))
         (bb-out (vt-sizes vt)) (sb-out (+ bb-out 8)) (size (+ bb-out 16)) (timing (+ bb-out 24))
         (bb 0) (sb 0))
    ;; THE SAMPLE'S TIMING, a CMSampleTimingInfo: its presentation time (microseconds, valid) between an unknown
    ;; duration and decode time.  Without it the session cannot put pictures in display order.
    (c-set timing 24 us) (c-set timing 32 (logior 1000000 (ash 1 32)))      ; value; timescale, kCMTimeFlags_Valid
    (unwind-protect
         (and (zerop (c-call "CMBlockBufferCreateWithMemoryBlock" :s32 0 0 n 0 0 0 n 1 bb-out))
              (progn (setf bb (c-ref bb-out)) t)
              (zerop (c-call "CMBlockBufferReplaceDataBytes" :s32 sample bb 0 n))
              (progn (c-set size 0 n) t)
              (zerop (c-call "CMSampleBufferCreateReady" :s32 0 bb (vt-format vt) 1 1 timing 1 size sb-out))
              (progn (setf sb (c-ref sb-out)) t)
              (let ((st (c-call "VTDecompressionSessionDecodeFrame" :s32 (vt-session vt) sb 0
                                us 0)))
                (%drain vt)
                (or (zerop st) (progn (%log "decode: ~d" st) nil))))
      (%release sb bb))))

(defun %plane (pic i vector w h)
  "Plane I of the locked picture PIC into VECTOR, W x H bytes, its rows without their padding."
  (let ((base (c-call "CVPixelBufferGetBaseAddressOfPlane" :pointer pic i))
        (stride (c-call "CVPixelBufferGetBytesPerRowOfPlane" :u64 pic i)))
    (if (= stride w)
        (c-copy-out base vector :end (* w h))
        (dotimes (r h) (c-copy-out (+ base (* r stride)) vector :start (* r w) :end (* (1+ r) w))))))

(defun %take (vt)
  "The next picture in display order, as cassette wants it, or NIL if none is ready: more waiting than the reorder
   depth, or the stream flushed."
  (loop
    (let ((next (and (or (vt-flushed vt) (> (length (vt-queue vt)) (vt-depth vt))) (pop (vt-queue vt)))))
      (unless next (return nil))
      (destructuring-bind (us . pic) next
        (unless (zerop pic)
          (unwind-protect
               (let* ((w (c-call "CVPixelBufferGetWidth" :u64 pic))
                      (h (c-call "CVPixelBufferGetHeight" :u64 pic))
                      (cw (ceiling w 2)) (ch (ceiling h 2)))
                 ;; THE PLANES ARE THE DECODER'S, filled again for each picture, as reel's are: a picture is
                 ;; copied out by whoever takes it before the next is asked for (warp's worker does at once), and
                 ;; a decoder's worker heap is small -- a fresh 1080p picture each frame would fill it in a few.
                 (unless (and (vt-y vt) (= (length (vt-y vt)) (* w h)) (= (length (vt-u vt)) (* cw ch)))
                   (setf (vt-y vt) (make-array (* w h) :element-type '(unsigned-byte 8))
                         (vt-u vt) (make-array (* cw ch) :element-type '(unsigned-byte 8))
                         (vt-v vt) (make-array (* cw ch) :element-type '(unsigned-byte 8))))
                 (c-call "CVPixelBufferLockBaseAddress" :s32 pic 1)          ; read only
                 (%plane pic 0 (vt-y vt) w h)
                 (%plane pic 1 (vt-u vt) cw ch)
                 (%plane pic 2 (vt-v vt) cw ch)
                 (c-call "CVPixelBufferUnlockBaseAddress" :s32 pic 1)
                 (return (values (vt-y vt) (vt-u vt) (vt-v vt) w h (/ us 1000000d0))))
            (%release pic)))))))

(defun %flush (vt)
  "The end of the stream: what the session holds, and then everything waiting here, goes out."
  (c-call "VTDecompressionSessionFinishDelayedFrames" :s32 (vt-session vt))
  (c-call "VTDecompressionSessionWaitForAsynchronousFrames" :s32 (vt-session vt))
  (%drain vt)
  (setf (vt-flushed vt) t))

(defun %drop (vt)
  "A seek: everything held is let go, and the stream starts again."
  (loop for (nil . pic) in (vt-queue vt) unless (zerop pic) do (%release pic))
  (setf (vt-queue vt) '() (vt-flushed vt) nil))

(defun %close (vt)
  (when (vt-session vt)
    (%flush vt) (%drop vt)
    (c-call "VTDecompressionSessionInvalidate" :void (vt-session vt))
    (%release (vt-session vt) (vt-format vt))
    (c-free (vt-ring vt)) (c-free (vt-sizes vt))
    (setf (vt-session vt) nil)))

(defun %log (fmt &rest args)
  "A line on standard error (the app's modus.log), written by write(2): a decoding worker cannot print, and what
   goes wrong in one is otherwise unseen."
  (ignore-errors
   (let ((b (map '(simple-array (unsigned-byte 8) (*)) (lambda (c) (min 255 (char-code c)))
                 (format nil "modus video: ~?~%" fmt args))))
     (c-call "write" :s64 2 b (length b)))))

(defun %decoder (codec-id config width height)
  "cassette's *NATIVE-VIDEO-DECODER*: a NATIVE-VIDEO over a VideoToolbox session, or NIL.  An error is a decline,
   said on standard error (cassette would decline it silently)."
  (handler-case (%open-decoder codec-id config width height)
    (error (e) (%log "~a: declined, ~a" codec-id e) nil)))

(defun %open-decoder (codec-id config width height)
  (multiple-value-bind (codec atom) (%codec codec-id)
    (when (and *native-video* codec
               (not (equal (ignore-errors (modus-int::%cli-getenv "KILN_NATIVE_VIDEO")) "0"))
               (%frameworks))
      (let* ((format (%format codec atom config width height))
             (ring (and format (c-alloc +ring-bytes+)))
             (session (and ring
                           (progn (c-set ring 0 (c-symbol "CFRetain")) (c-set ring 8 4)   ; retain the picture
                                  (c-set ring 24 +ring-entries+)
                                  (%session format ring width height)))))
        (%log "~a: ~:[declined~;decoding~] (~dx~d~@[ as ~{~dx~d~}~])" codec-id session width height
              (multiple-value-bind (ow oh) (%output-size width height) (and ow (list ow oh))))
        (if (not session)
            (progn (%release format) (c-free ring) nil)
            (let ((vt (%make-vt :session session :format format :ring ring :sizes (c-alloc 96)
                                :depth (%reorder-depth config (equal atom "hvcC")))))
              (cassette:make-native-video
               :feed (lambda (sample seconds)
                       (%feed vt (coerce sample '(simple-array (unsigned-byte 8) (*))) seconds))
               :next (lambda () (%take vt))
               :flush (lambda () (%flush vt))
               :reset (lambda () (%flush vt) (%drop vt))
               :close (lambda () (%close vt)))))))))

(setf cassette:*native-video-decoder* '%decoder)
