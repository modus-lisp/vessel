;;;; now-playing.lisp -- the system's Now Playing and the media keys, from Lisp: say what is playing, and hear the
;;;; play/pause, next and previous keys (a Mac's keyboard, headphone buttons, Control Center, the lock screen).
;;;; MediaPlayer called from here (darwin-c.lisp), the same on the phone and the Mac; the host's np_* elsewhere.
;;;;
;;;;   (now-playing &key title artist album duration position playing artwork)
;;;;        shown as what is playing: DURATION and POSITION in seconds, PLAYING true or false (the system moves the
;;;;        position on while it is), ARTWORK an image file's path or its bytes.  Call again when anything changes.
;;;;   (now-playing-clear)   nothing is playing
;;;;   (on-media fn)         FN is called with a command: :play :pause :toggle :stop :next :previous, or
;;;;                         (:seek seconds).  One FN at a time: the app that plays.
;;;;   (follow-player p)     a warp-media player (the desk's Media) shown as Now Playing, and driven by the keys

(defpackage #:kiln-media
  (:use #:cl)
  (:export #:now-playing #:now-playing-clear #:on-media #:follow-player))

(in-package #:kiln-media)

;;; ON APPLE'S SYSTEMS, MediaPlayer from here (darwin-c.lisp): MPNowPlayingInfoCenter given a dictionary, and the
;;; remote commands' target an object of a class made here whose methods the host records (each answers success, 0),
;;; read each frame from swift-pump into the MEDIA and SEEK events NowPlaying.swift sent.  An artwork's image is
;;; handed back by a constant block.  Nothing native.  Elsewhere (Windows) the host's np_* calls, as before.

(defun %darwin-p ()
  "True where darwin-c.lisp was loaded first (it pushes :KILN-C)."
  #+kiln-c t #-kiln-c nil)

#+kiln-c
(progn
(defconstant +np-handle+ 7002 "the handle the media commands' events come from")
(defvar *np* (make-array 4 :initial-element 0) "0 the info dictionary, 1 the commands' target, 2 the artwork's image, 3 enabled")
(defvar *np-reader* (kiln-c:make-ring-reader))
(defparameter +np-commands+
  '(("playCommand" . "play") ("pauseCommand" . "pause") ("togglePlayPauseCommand" . "toggle")
    ("stopCommand" . "stop") ("nextTrackCommand" . "next") ("previousTrackCommand" . "previous")
    ("changePlaybackPositionCommand" . "seek")))

(defun %mac-p () (zerop (kiln-c:objc-class "UIApplication")))

(defun %info ()
  (when (zerop (svref *np* 0))
    (kiln-c:c-library "/System/Library/Frameworks/MediaPlayer.framework/MediaPlayer")
    (setf (svref *np* 0) (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSMutableDictionary") "alloc" :pointer)
                                           "init" :pointer)))
  (svref *np* 0))

(defun %publish (&optional (playing nil playing-p))
  (let ((center (kiln-c:objc-send (kiln-c:objc-class "MPNowPlayingInfoCenter") "defaultCenter" :pointer))
        (info (%info)))
    (kiln-c:objc-send center "setNowPlayingInfo:" :void (if (zerop (kiln-c:objc-send info "count" :u64)) 0 info))
    ;; a Mac decides which app the media keys go to by its playback state
    (when (and playing-p (%mac-p)) (kiln-c:objc-send center "setPlaybackState:" :void (if playing 1 2)))))

(defun %put (key value)
  "KEY (a MediaPlayer constant's name) := VALUE (an object), or removed when VALUE is 0."
  (let ((k (kiln-c:c-variable key)))
    (if (zerop value)
        (kiln-c:objc-send (%info) "removeObjectForKey:" :void k)
        (kiln-c:objc-send (%info) "setObject:forKey:" :void value k))))

(defun %np-poll ()
  (dolist (call (kiln-c:c-ring-take (kiln-c:objc-recorder-ring (svref *np* 1)) *np-reader*))
    (let ((name (kiln-c:c-string (kiln-c:c-call "sel_getName" :pointer (second call)))))
      (if (string= name "seek:")
          (kiln-swift::%deliver :seek +np-handle+ (round (* 1000 (kiln-c:objc-send (third call) "positionTime" :double))))
          (kiln-swift::%deliver :media +np-handle+ (subseq name 0 (1- (length name))))))
    (kiln-c:objc-release-recorded call))
  nil)

(defun %darwin-enable ()
  (when (zerop (svref *np* 3))
    (%info)
    (let* ((cls (kiln-c:objc-define-recorder-class
                 "ModusMediaCommands" nil
                 (mapcar (lambda (c) (cons (concatenate 'string (cdr c) ":") "q@:@")) +np-commands+)))
           (target (kiln-c:objc-recorder cls 16))
           (cc (kiln-c:objc-send-main (kiln-c:objc-class "MPRemoteCommandCenter") "sharedCommandCenter" :pointer)))
      (setf (svref *np* 1) target)
      (kiln-swift:add-poller '%np-poll)
      (dolist (c +np-commands+)
        (let ((command (kiln-c:objc-send-main cc (car c) :pointer)))
          (kiln-c:objc-send-main command "setEnabled:" :void 1)
          (kiln-c:objc-send-main command "addTarget:action:" :pointer target (kiln-c:objc-sel (concatenate 'string (cdr c) ":")))))
      ;; the phone shows an app in Now Playing only while its audio session is playback, and not mixed with others
      (unless (%mac-p)
        (let ((session (kiln-c:objc-send (kiln-c:objc-class "AVAudioSession") "sharedInstance" :pointer)))
          (kiln-c:objc-send session "setCategory:mode:options:error:" :bool
                            (kiln-c:c-variable "AVAudioSessionCategoryPlayback") (kiln-c:c-variable "AVAudioSessionModeDefault") 0 0)
          (kiln-c:objc-send session "setActive:error:" :bool 1 0)))
      (setf (svref *np* 3) 1)))
  +np-handle+)

(defun %darwin-text (field text)
  (kiln-c:with-autorelease-pool ()
    (%put (case field (0 "MPMediaItemPropertyTitle") (1 "MPMediaItemPropertyArtist") (t "MPMediaItemPropertyAlbumTitle"))
          (if (zerop (length text)) 0 (kiln-c:objc-string text)))
    (%publish)))

(defun %darwin-times (duration-ms position-ms playing)
  (kiln-c:with-autorelease-pool ()
    (flet ((num (x) (kiln-c:objc-send (kiln-c:objc-class "NSNumber") "numberWithDouble:" :pointer (float x 1d0))))
      ;; no length: a live stream (a radio station), shown as live rather than as a track of no length
      (%put "MPMediaItemPropertyPlaybackDuration" (if (zerop duration-ms) 0 (num (/ duration-ms 1000))))
      (%put "MPNowPlayingInfoPropertyIsLiveStream"
            (kiln-c:objc-send (kiln-c:objc-class "NSNumber") "numberWithBool:" :pointer (if (zerop duration-ms) 1 0)))
      (%put "MPNowPlayingInfoPropertyElapsedPlaybackTime" (num (/ position-ms 1000)))
      (%put "MPNowPlayingInfoPropertyPlaybackRate" (num (if playing 1 0)))
      (%publish playing))))

(defun %darwin-artwork-image (image)
  "IMAGE (a UIImage or NSImage, +1, or 0) as the artwork, the last one let go."
  (kiln-c:objc-release (shiftf (svref *np* 2) image))
  (kiln-c:with-autorelease-pool ()
    (if (zerop image)
        (%put "MPMediaItemPropertyArtwork" 0)
        (multiple-value-bind (w h) (kiln-c:objc-send image "size" :doubles)
          (let ((art (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "MPMediaItemArtwork") "alloc" :pointer)
                                       "initWithBoundsSize:requestHandler:" :pointer w h (kiln-c:c-constant-block image))))
            (%put "MPMediaItemPropertyArtwork" art)
            (kiln-c:objc-release art))))
    (%publish))
  (if (zerop image) 0 1))

(defun %image-class () (kiln-c:objc-class (if (%mac-p) "NSImage" "UIImage")))

(defun %darwin-artwork (path)
  (%darwin-artwork-image
   (if (zerop (length path)) 0
       (kiln-c:with-autorelease-pool ()
         (kiln-c:objc-send (kiln-c:objc-send (%image-class) "alloc" :pointer) "initWithContentsOfFile:" :pointer
                           (kiln-c:objc-string path))))))

(defun %darwin-artwork-data (bytes)
  (%darwin-artwork-image
   (if (zerop (length bytes)) 0
       (kiln-c:with-autorelease-pool ()
         (kiln-c:objc-send (kiln-c:objc-send (%image-class) "alloc" :pointer) "initWithData:" :pointer
                           (kiln-c:objc-send (kiln-c:objc-class "NSData") "dataWithBytes:length:" :pointer
                                             bytes (length bytes)))))))

(defun %darwin-clear ()
  (kiln-c:objc-send (%info) "removeAllObjects" :void)
  (let ((center (kiln-c:objc-send (kiln-c:objc-class "MPNowPlayingInfoCenter") "defaultCenter" :pointer)))
    (kiln-c:objc-send center "setNowPlayingInfo:" :void 0)
    (when (%mac-p) (kiln-c:objc-send center "setPlaybackState:" :void 3))))   ; stopped
)   ; #+kiln-c

(defvar *handle* nil "The handle the media commands' events come from: taking them is asked for once.")

(defun %handle ()
  (or *handle* (setf *handle* (if (%darwin-p) (%darwin-enable) (kiln-swift:swift-call "np_enable")))))

(defun %text (field text)
  (if (%darwin-p)
      (%darwin-text field (or text ""))
      (let ((b (kiln-swift::%octets (or text ""))))
        (kiln-swift:swift-call "np_text" field (kiln-swift::%addr b) (length b)))))

(defun now-playing (&key title artist album (duration 0) (position 0) playing artwork)
  "Show TITLE, ARTIST and ALBUM as what is playing, DURATION seconds long, at POSITION, PLAYING or paused; ARTWORK
   an image file's path, or the image's own bytes (a cover read out of the track)."
  (%handle)
  (%text 0 title)
  (%text 1 artist)
  (%text 2 album)
  (let ((bytes (and (vectorp artwork) (not (stringp artwork))
                    (coerce artwork '(simple-array (unsigned-byte 8) (*))))))
    (cond ((%darwin-p) (if bytes (%darwin-artwork-data bytes) (%darwin-artwork (or artwork ""))))
          (bytes (kiln-swift:swift-call "np_artwork_data" (kiln-swift::%addr bytes) (length bytes)))
          (t (let ((b (kiln-swift::%octets (or artwork ""))))
               (kiln-swift:swift-call "np_artwork" (kiln-swift::%addr b) (length b))))))
  (let ((d (max 0 (round (* 1000 duration)))) (p (max 0 (round (* 1000 position)))))
    (if (%darwin-p) (%darwin-times d p playing) (kiln-swift:swift-call "np_times" d p (if playing 1 0))))
  t)

(defun now-playing-clear ()
  (if (%darwin-p) (%darwin-clear) (kiln-swift:swift-call "np_clear"))
  t)

;;; ---- a warp-media player as Now Playing -----------------------------------------------------------------------
;;;
;;; FOLLOW-PLAYER shows the desk's player (warp's, under glass's Media) as what is playing and lets the media keys
;;; drive it.  Nothing is claimed until it first plays: on the phone, taking the commands makes the audio session
;;; the unmixed playback kind, which stops another app's sound -- right when Media plays, wrong when the desk opens.

;;; MEDIA'S RADIO TOO: a station playing (glass's tuner, Media's Stations) is what plays -- Media pauses its files
;;; when a station starts, so one or the other.  A station is live: its title is what the stream says is on (or the
;;; station), its artist the station, and the system shows it as a live stream, with no length.

(defvar *followed* nil "The warp-media player shown as Now Playing.")
(defvar *radio* nil "Glass's radio tuner (Media's Stations), shown when a station plays.")
(defvar *claimed* nil "True once the commands are taken (something has played).")
(defvar *shown* nil "What was last told to the system: (title playing duration), the position, and when.")
(defvar *follow-tick* 0)

(defun %wm (name &rest args)
  (apply (symbol-function (find-symbol name "WARP-MEDIA")) args))

(defun %gd (name &rest args)
  (apply (symbol-function (find-symbol name "GLASS.DESK")) args))

(defun follow-player (player)
  "Show warp-media's PLAYER as Now Playing, and drive it with the media keys, from when it first plays; and Media's
   radio, when a station plays, where the image has it."
  (setf *followed* player *shown* nil
        *radio* (let ((tu (and (find-package "GLASS.DESK") (find-symbol "*RADIO-TUNER*" "GLASS.DESK"))))
                  (and tu (boundp tu) (symbol-value tu))))
  (pushnew '%follow-tick cl-user::*kiln-frame-hooks*)
  player)

(defun %radio-state ()
  (and *radio* (ignore-errors (%gd "%RA-STATE" *radio*))))

(defun %radio-on-p ()
  "Is a station what plays (playing, connecting, or paused)?"
  (member (%radio-state) '(:playing :buffering :paused)))

(defun %player-command (c)
  (format t "~&kiln: media command ~S, ~:[the player ~(~A~)~;the radio ~(~A~)~]~%" c (%radio-on-p)
          (if (%radio-on-p) (%radio-state) (and *followed* (%wm "PLAYER-STATE" *followed*))))
  (if (%radio-on-p)
      (let ((st (%radio-state)) (mixer (symbol-value (find-symbol "*MEDIA-MIXER*" "GLASS.DESK"))))
        (case (if (consp c) (car c) c)
          ;; a pause to a paused station is a resume, as a file's is (a headphone click)
          ((:play :pause :toggle) (when (or (member c '(:toggle :pause)) (eq st :paused))
                                    (%gd "RADIO-TOGGLE" *radio* mixer)))
          (:stop (when (eq st :playing) (%gd "RADIO-TOGGLE" *radio* mixer)))))
      (let ((p *followed*))
        (when p
          (case (if (consp c) (car c) c)
            (:play (if (eq (%wm "PLAYER-STATE" p) :paused) (%wm "RESUME" p) (%wm "TOGGLE" p)))
            ;; A PAUSE TO A PAUSED PLAYER IS A RESUME: no pause button is shown for what is paused, so it is a
            ;; headphone click, which the system sends as pause while it believes the app is playing
            (:pause (if (eq (%wm "PLAYER-STATE" p) :paused) (%wm "RESUME" p) (%wm "PAUSE" p)))
            (:stop (%wm "PAUSE" p))             ; STOP would forget the track: the system's stop is a pause
            (:toggle (%wm "TOGGLE" p))
            (:next (%wm "PLAY-NEXT" p))
            (:previous (%wm "PLAY-PREV" p))
            (:seek (%wm "SEEK" p (second c)))))))
  (%follow-tick t))

(defvar *artwork-of* nil "The track *ARTWORK* is for: a track's cover is looked for once.")
(defvar *artwork* nil)

(defun %artwork (track)
  "TRACK's cover: its own, read out of the file (warp-media's TRACK-ARTWORK: ID3, MP4, FLAC) as its bytes, else a
   cover beside it (cover, folder or front, .jpg or .png) as a path; NIL for none."
  (if (equal track *artwork-of*)
      *artwork*
      (setf *artwork-of* track
            *artwork*
            (when track
              (or (let ((read (find-symbol "TRACK-ARTWORK" "WARP-MEDIA")))
                    (and read (fboundp read) (values (funcall read track))))
                  (let ((dir (directory-namestring track)))
                    (dolist (name '("cover.jpg" "folder.jpg" "front.jpg" "cover.png" "folder.png" "front.png"))
                      (let ((f (concatenate 'string dir name)))
                        (when (probe-file f) (return f))))))))))

(defun %album (track)
  "TRACK's folder's name: what a music folder is named for."
  (when track
    (let* ((dir (string-right-trim "/" (directory-namestring track)))
           (slash (position #\/ dir :from-end t)))
      (if slash (subseq dir (1+ slash)) dir))))

(defun %what-plays ()
  "What to show: (values state title artist album artwork duration position), STATE :playing, :paused, :loading
   (between tracks: keep what is shown) or NIL (nothing).  DURATION 0 is a live stream."
  (if (%radio-on-p)
      (let* ((st (%radio-state))
             (station (or (ignore-errors (%gd "%RA-GET" *radio* "PLAYER-STATION")) (car (%gd "TUNER-STATION" *radio*))))
             (said (ignore-errors (%gd "%RA-GET" *radio* "PLAYER-STREAM-TITLE")))
             (said (and (stringp said) (plusp (length said)) said)))
        (values (case st (:playing :playing) (:paused :paused) (t :loading))
                (or said station "Radio") (and said station) "Stations" nil 0 0))
      (let ((p *followed*))
        (when p
          (let ((state (%wm "PLAYER-STATE" p)) (title (%wm "PLAYER-TITLE" p)))
            (cond ((eq state :loading) (values :loading))
                  ((or (null title) (member state '(:stopped :error))) (values nil))
                  (t (let ((track (%wm "PLAYER-TRACK" p)))
                       (values (if (eq state :playing) :playing :paused) title nil (%album track) (%artwork track)
                               (or (%wm "PLAYER-DURATION" p) 0)
                               (or (ignore-errors (%wm "PLAYER-POSITION" p)) 0))))))))))

(defun %follow-tick (&optional now)
  "A frame hook: twice a second (or NOW), what plays -- Media's file player or its radio -- told to the system when
   it changes (another track or station, what a station says is on, playing or paused), or a jump the system's own
   clock would not have made (a seek)."
  (when (and (or *followed* *radio*) (or now (zerop (mod (incf *follow-tick*) 30))))
    (multiple-value-bind (state title artist album artwork duration position) (%what-plays)
      (let ((playing (eq state :playing)))
        (cond ((eq state :loading))                ; between tracks, or a station connecting: keep what is shown
              ((null state)
               (when *shown* (now-playing-clear) (setf *shown* nil)))
              ((or (not (equal (list title artist playing duration) (first *shown*)))
                   (and (plusp duration) (> (abs (- position (%expected-position))) 2)))
               (unless *claimed*
                 (when playing (on-media #'%player-command) (setf *claimed* t)))
               (when *claimed*
                 (now-playing :title title :artist artist :album album :artwork artwork
                              :duration duration :position position :playing playing)
                 (setf *shown* (list (list title artist playing duration) position (get-internal-real-time))))))))))

(defun %expected-position ()
  "Where the system has the track now: where it was told, moved on by the time since if playing."
  (if (null *shown*)
      0
      (destructuring-bind ((title artist playing duration) at when) *shown*
        (declare (ignore title artist duration))
        (if playing (+ at (/ (- (get-internal-real-time) when) internal-time-units-per-second)) at))))

(defun on-media (fn)
  "Call FN with each media command: :play :pause :toggle :stop :next :previous, or (:seek seconds)."
  (let ((h (%handle)))
    (kiln-swift:on-event :media h
                         (lambda (value h)
                           (declare (ignore h))
                           (funcall fn (cond ((equal value "play") :play) ((equal value "pause") :pause)
                                             ((equal value "toggle") :toggle) ((equal value "stop") :stop)
                                             ((equal value "next") :next) ((equal value "previous") :previous)
                                             (t value)))))
    (kiln-swift:on-event :seek h
                         (lambda (value h)
                           (declare (ignore h))
                           (funcall fn (list :seek (/ value 1000.0)))))
    t))
