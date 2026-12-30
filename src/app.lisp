;;;; app.lisp — the phone app kiln builds: a glass desk on the phone's own screen.
;;;;
;;;; Shared by `kiln ios' (src/ios.lisp) and `kiln android' (src/android.lisp),
;;;; which each define %KILN-SYS -- the platform's way to the screen, touch,
;;;; keyboard and speaker -- and an entry point that calls KILN-APP-MAIN.  Loaded
;;;; into the world the build snapshots (kiln's boot/ios-world.lisp), so it is native code
;;;; by the time the phone runs it.  The calls, by number (iOS: modus's
;;;; host/ios/modus-ui.m; Android: vessel's host/android/modus-launcher.c):
;;;;   1001 size/scale  1002 fill  1003 present  1004 touch/key  1005 blit
;;;;   1006 keyboard  1010 speaker open  1011 speaker write  1012 samples queued
;;;;
;;;; In CL-USER on purpose: it calls modus internals (%GC-SAFE-BLOCK-6,
;;;; %GC-WORD-OF, %CLI-COLLECT-ARGV), which a script names unqualified.

(defvar *kiln-bundle-dir* nil
  "Overrides %KILN-BUNDLE-DIR: a platform with no --core argument says where its bundle is
   (the Zero: \"/\", the root of the cabinet it mounts).")

(defun %kiln-bundle-dir ()
  "The app bundle: the directory of the file after --core (the shim resolved
   @kiln.core to a path beside the executable)."
  (when *kiln-bundle-dir* (return-from %kiln-bundle-dir *kiln-bundle-dir*))
  (let ((args (and (fboundp 'modus-int::%cli-collect-argv) (modus-int::%cli-collect-argv))))
    (loop for (a b) on args
          when (and (stringp a) (string= a "--core") (stringp b))
            do (return (directory-namestring b)))))

(defun %kiln-px-bytes (px)
  "Bytes a pixel in glass pixel vector PX: 4 where (unsigned-byte 32) vectors are packed
   (subtag #x17), else 8, a tagged word."
  (if (eql (modus-int::obj-subtag px) #x17) 4 8))

(defun %kiln-blit (fb x y)
  "Copy glass framebuffer FB to the screen at (X, Y): pseudo-syscall 1005
   reads its pixel vector in place (element 0 is the vector's word + 7)."
  (let* ((px (glass::fb-pixels fb))
         (addr (+ (modus-int::%gc-word-of px (modus-int::%conv-addr #x100050A0)) 7)))
    (%kiln-sys 1005 addr (+ (glass::fb-width fb) (* (glass::fb-height fb) 65536))
               (+ x (* y 65536)) 0 (%kiln-px-bytes px))))

;;; THE SPEAKER.  glass's mixer normally runs its own 20 ms clock thread, and on modus that
;;; thread's frames cannot be stored into the shared mix (the store guard).  So here the MAIN
;;; loop is the clock: after each paint it tops the device's queue up to a cushion, one
;;; MIXER-TICK and one sink frame at a time.  The device -- an AudioQueue in the shim,
;;; pseudo-syscalls 1010-1012 -- keeps the real time and plays silence if the loop is late.
(defconstant +kiln-rate+ 48000)
;;; 400 ms.  The device takes its buffers 40 ms at a time and keeps up to three (modus-audio.c), so a
;;; 150 ms ring ran dry on a main-loop pass of only ~120 ms -- stutters every few seconds in the radio.
;;; Latency here costs little: a station holds seconds of its own (spool), and a file's pause and seek
;;; act on the player, whose clock is the samples handed out.
(defparameter *kiln-cushion* 19200 "Samples to keep queued: 400 ms.")

;;; KILN_AUDIO_STATS=1: once a second, how the loop that feeds the speaker is keeping up -- its
;;; longest and mean pass, the longest paint, how often the pump found the device's queue nearly
;;; dry (under one 20 ms frame), and collections.  The sound is only as steady as this loop.
;;;
;;; KILN_STATS_SINK=HOST:PORT, set when the WORLD IS BUILT (kiln ios), rides in the snapshot: the app
;;; then keeps these stats from launch and also sends every line over TCP to HOST:PORT -- a phone
;;; installed over the air, with no cable for its console, reports to a listener on the Mac
;;; (`nc -lk PORT').  Unset (the default), nothing is sent and the stats follow KILN_AUDIO_STATS.
(defvar *kiln-vsync-wait* nil
  "A function to wait for the display's refresh in place of pseudo-syscall 1008 alone -- darwin-c.lisp's, which answers
   the callbacks that come meanwhile (the main thread waits in each).")

(defvar *kiln-stats-sink* (let ((s (modus-int::%cli-getenv "KILN_STATS_SINK"))) (and s (plusp (length s)) s)))
(defvar *kiln-stats-stream* nil "The sink's connection, once made.")
(defvar *kiln-stats-retry* 0 "When (internal real time) to try the sink again after a failed connect.")
(defun %kiln-stats-say (fmt &rest args)
  "A stats line to stdout, and to the sink when there is one."
  (let ((line (apply #'format nil fmt args)))
    (format t "~&~A~%" line)
    ;; a failed connect is tried again 5 s later: the first one may lose to iOS's Local Network prompt
    (when (and *kiln-stats-sink* (null *kiln-stats-stream*)
               (>= (get-internal-real-time) *kiln-stats-retry*))
      (setf *kiln-stats-retry* (+ (get-internal-real-time) (* 5 internal-time-units-per-second)))
      (setf *kiln-stats-stream*
            (or (ignore-errors
                 (let* ((c (position #\: *kiln-stats-sink* :from-end t))
                        (host (subseq *kiln-stats-sink* 0 c))
                        (port (parse-integer *kiln-stats-sink* :start (1+ c))))
                   (funcall (find-symbol "OPEN-STREAM-FOR" "WEFT.FETCH") "http" host port 3)))
                nil)))
    (let ((st *kiln-stats-stream*))
      (when st
        (unless (ignore-errors
                 (write-sequence (map '(vector (unsigned-byte 8)) #'char-code
                                      (concatenate 'string line (string #\Newline)))
                                 st)
                 (finish-output st) t)
          (ignore-errors (close st :abort t))
          (setf *kiln-stats-stream* nil))))))
(defvar *kiln-stats* nil)
(defvar *kiln-stats-player* nil "The media player whose shown frames the stats count, or NIL.")
(defun %kiln-stats-print-p () (or (modus-int::%cli-getenv "KILN_AUDIO_STATS") *kiln-stats-sink*))
(defvar *kiln-stats-viewers* 0 "Open windows that read the stats (Activity): they keep them counting.")
(defun %kiln-stats-on-p () (or (plusp *kiln-stats-viewers*) (%kiln-stats-print-p)))
;;; THE LAST TWO MINUTES, one sample a second (a plist: %KILN-STATS-SAMPLE), for Activity: a ring,
;;; *KILN-ACTIVITY-N* samples taken so far
(defconstant +kiln-activity-len+ 120)
(defvar *kiln-activity* (make-array +kiln-activity-len+ :initial-element nil))
(defvar *kiln-activity-n* 0)
(defun %kiln-activity-sample (k)
  "The Kth newest sample (0 the latest), or NIL."
  (and (< k (min *kiln-activity-n* +kiln-activity-len+))
       (aref *kiln-activity* (mod (- *kiln-activity-n* 1 k) +kiln-activity-len+))))
(defun %kiln-radio-stats-reset ()
  "A fresh count for spool's radio, when this image has spool."
  (let ((v (find-symbol "*RADIO-STATS*" "SPOOL")) (mk (find-symbol "MAKE-RADIO-STATS" "SPOOL")))
    (when (and v mk (fboundp mk)) (setf (symbol-value v) (funcall mk)))))
(defun %kiln-stats-init ()
  (when (%kiln-stats-on-p) (%kiln-radio-stats-reset))
  (setf *kiln-gen-last* nil)
  (setf *kiln-stats* (and (%kiln-stats-on-p)
                          (list :t0 (get-internal-real-time) :passes 0 :sum 0 :max 0 :paint 0 :dry 0
                                :gc (modus-int::%gc-epoch) :frame (%kiln-stats-frame-no) :gap 0
                                :last-change (get-internal-real-time) :last-frame (%kiln-stats-frame-no)
                                :tick 0 :scale 0 :blit 0 :hooks 0 :px 0 :blits 0 :self 0 :input 0 :events 0 :wait 0
                                :qmin most-positive-fixnum
                                :underruns (max 0 (%kiln-sys 1013 0 0 0))))))
(defun %kiln-stats-add (key us)
  "Add US microseconds (or a count) to the stats' KEY, when stats are on."
  (when *kiln-stats* (incf (getf *kiln-stats* key) us)))
(defmacro %kiln-timed ((key) &body body)
  "BODY, its time added to the stats' KEY (microseconds)."
  (let ((t0 (gensym)))
    `(let ((,t0 (get-internal-real-time)))
       (multiple-value-prog1 (progn ,@body)
         (%kiln-stats-add ,key (- (get-internal-real-time) ,t0))))))
(defun %kiln-stats-frame-no ()
  (if *kiln-stats-player* (funcall (find-symbol "PLAYER-FRAME-NO" "WARP-MEDIA") *kiln-stats-player*) 0))
;;; THE GENERATIONAL COLLECTOR's figures, where the image has one (modus MODUS_X64_GEN=1, after
;;; GC-TENURE): the old space's use and room, the majors run and the bytes promoted so far
(defun %kiln-gc-fn (name)
  (let ((f (or (find-symbol name "MODUS-INT") (find-symbol name))))
    (and f (fboundp f) f)))
(defun %kiln-gen-figures ()
  "(values OLD-MB OLD-CAPACITY-MB MAJORS PROMOTED-KB), or NIL without an old space."
  (ignore-errors
   (let* ((rep (%kiln-gc-fn "GC-GEN-REPORT")) (room (%kiln-gc-fn "%GC-OLD-ROOM"))
          (g (and rep (funcall rep))))
     (when (and g (getf g :old))
       (let ((old (round (getf g :old))))
         (values old (+ old (if room (floor (funcall room) 1048576) 0))
                 (getf g :majors) (round (* 1024 (getf g :promoted)))))))))
(defvar *kiln-gen-last* nil "(MAJORS PROMOTED-KB) at the last sample, for the second's deltas.")
;;; ACTIVITY'S OWN FRAMES: it redraws once a second, so a desk otherwise still shows 1 fps that is
;;; only the watching.  Its DIRTY-P leaves its area here when it draws; a frame whose changed box
;;; is no bigger than that (a frame with only Activity in it) is counted :SELF, not shown as fps.
(defvar *kiln-activity-drew* nil)

(defun %kiln-stats-pass (pass-ms paint-ms queued)
  (let ((s *kiln-stats*))
    (incf (getf s :passes)) (incf (getf s :sum) pass-ms)
    (setf (getf s :max) (max (getf s :max) pass-ms) (getf s :paint) (max (getf s :paint) paint-ms))
    (when (and queued (< queued 960)) (incf (getf s :dry)))
    (when queued (setf (getf s :qmin) (min (getf s :qmin) queued)))
    ;; the longest the picture stood still: the gap between one new frame and the next
    (let ((f (%kiln-stats-frame-no)) (now (get-internal-real-time)))
      (when (/= f (getf s :last-frame))
        (setf (getf s :gap) (max (getf s :gap) (floor (- now (getf s :last-change)) 1000))
              (getf s :last-change) now (getf s :last-frame) f)))
    (when (>= (- (get-internal-real-time) (getf s :t0)) 1000000)
      (let ((us (max 1 (- (get-internal-real-time) (getf s :t0)))))
        (let ((sm (list :busy (max 0 (min 100 (round (* 100 (- us (getf s :wait))) us)))
                        :passes (getf s :passes) :mean (floor (getf s :sum) (max 1 (getf s :passes)))
                        :max (getf s :max) :events (getf s :events) :input (floor (getf s :input) 1000)
                        :tick (floor (getf s :tick) 1000) :blit (floor (+ (getf s :blit) (getf s :scale)) 1000)
                        :hooks (floor (getf s :hooks) 1000) :gc (- (modus-int::%gc-epoch) (getf s :gc))
                        :used (or (%kiln-r0-used-mb) 0) :size (or (%kiln-r0-size-mb) 0)
                        ;; frames shown in the second, Activity's own redraw left out
                        :fps (max 0 (round (* (- (getf s :blits) (getf s :self)) 1000000) us)))))
          ;; the generational collector: the old space, and the second's majors (the rest of
          ;; the collections were minors) and promotion
          (multiple-value-bind (old cap majors promoted) (%kiln-gen-figures)
            (when old
              (let* ((last *kiln-gen-last*)
                     (dmaj (if last (max 0 (- majors (first last))) 0))
                     (dpro (if last (max 0 (- promoted (second last))) 0)))
                (setf *kiln-gen-last* (list majors promoted)
                      sm (list* :old old :old-cap cap :majors dmaj :all-majors majors
                                :minors (max 0 (- (getf sm :gc) dmaj)) :promoted dpro sm)))))
          (setf (aref *kiln-activity* (mod *kiln-activity-n* +kiln-activity-len+)) sm))
        (incf *kiln-activity-n*))
      (when (%kiln-stats-print-p)
      (when *kiln-stats-player*
        (let ((pl *kiln-stats-player*))
          (%kiln-stats-say "kiln: player at ~,3F s, wall ~,3F s, queued audio ~D video ~D, state ~A"
                  (funcall (find-symbol "PLAYER-POSITION" "WARP-MEDIA") pl)
                  (/ (get-internal-real-time) (float internal-time-units-per-second 1d0))
                  (funcall (find-symbol "%AUDIO-N" "WARP-MEDIA") pl)
                  (funcall (find-symbol "%VIDEO-N" "WARP-MEDIA") pl)
                  (funcall (find-symbol "PLAYER-STATE" "WARP-MEDIA") pl))))
      (%kiln-stats-say "kiln: loop ~D passes, mean ~D ms, max ~D ms, paint max ~D ms, speaker dry ~D (queued min ~D, device underruns ~D), gc ~D, frames ~D, longest still ~D ms"
              (getf s :passes) (floor (getf s :sum) (max 1 (getf s :passes))) (getf s :max) (getf s :paint)
              (getf s :dry) (if (= (getf s :qmin) most-positive-fixnum) -1 (getf s :qmin))
              (- (max 0 (%kiln-sys 1013 0 0 0)) (getf s :underruns)) (- (modus-int::%gc-epoch) (getf s :gc))
              (- (%kiln-stats-frame-no) (getf s :frame)) (getf s :gap))
      (%kiln-stats-say "kiln: per second: input ~D ms (~D events), tick ~D ms, scale ~D ms, blit ~D ms, hooks ~D ms, waiting ~D ms; ~D blits, ~D Kpx shown"
              (floor (getf s :input) 1000) (getf s :events) (floor (getf s :tick) 1000) (floor (getf s :scale) 1000) (floor (getf s :blit) 1000)
              (floor (getf s :hooks) 1000) (floor (getf s :wait) 1000) (getf s :blits) (floor (getf s :px) 1000))
      (let ((rs (let ((v (find-symbol "*RADIO-STATS*" "SPOOL"))) (and v (symbol-value v)))))
        (when (and rs (plusp (+ (funcall (find-symbol "RADIO-STATS-IN" "SPOOL") rs)
                                (funcall (find-symbol "RADIO-STATS-WAITING" "SPOOL") rs)
                                (funcall (find-symbol "RADIO-STATS-OUT" "SPOOL") rs))))
          (%kiln-stats-say "kiln: ~A" (funcall (find-symbol "RADIO-STATS-LINE" "SPOOL") rs))))
      (%kiln-stats-say "kiln: region 0 young: ~D MB used of ~D (live after a collection is the floor)"
                       (%kiln-r0-used-mb) (%kiln-r0-size-mb))
      (let ((th (%kiln-thread-slots)))
        (unless (equal th *kiln-last-threads*)
          (setf *kiln-last-threads* th)
          (%kiln-stats-say "kiln: threads (slot heap-MB name) ~S" th))))
      (%kiln-stats-init))))

(defvar *kiln-last-threads* nil)
(defun %kiln-r0-size-mb ()
  (ignore-errors (let ((k (modus-int::%gc-meta-scale)) (r (modus-int::%gc-region-0)))
                   (floor (modus-int::%gc-meta-read (+ r #x10) k) #x100000))))
(defun %kiln-r0-used-mb ()
  "How far region 0's allocation has run into its from-space: a fresh object's address."
  (ignore-errors (let ((k (modus-int::%gc-meta-scale)) (r (modus-int::%gc-region-0)))
                   (floor (- (logand (modus-int::%val->word (make-array 1)) -16)
                             (modus-int::%gc-meta-read r k))
                          #x100000))))
(defun %kiln-thread-slots ()
  "The live threads as (SLOT HEAP-MB NAME): which heap each worker got -- a worker that runs out
   of its heap ends the app, and the log then says which one it was."
  (ignore-errors
   (let ((names (make-hash-table))
         (reg (find-symbol "*SB-ALL-THREADS*" "MODUS-INT"))
         (slot (find-symbol "%THREAD-SLOT" "MODUS-INT")))
     ;; modus's sb-thread has no LIST-ALL-THREADS: its registry is the list of threads it started
     (when (and reg slot (boundp reg))
       (dolist (th (symbol-value reg))
         (let ((s (ignore-errors (funcall slot th))))
           (when s (setf (gethash s names) (ignore-errors (sb-thread:thread-name th)))))))
     (loop for k from 1 below 16
           unless (zerop (modus-int::%gc-read64 (+ (modus-int::%thr-rec k) 0)))
             collect (list k (if (< k (modus-int::%ha-nregions)) (floor (modus-int::%ha-rsize k) #x100000) 0)
                           (gethash k names))))))

;;; KILN_AUDIO_TAP=SECONDS: the first SECONDS of what is written to the speaker, kept and then saved
;;; as Documents/audio-tap.raw (signed 16-bit little-endian, mono, +KILN-RATE+) -- exactly what the
;;; device was handed, to listen to off the phone (`devicectl device copy from').
(defvar *kiln-tap* nil "While tapping: (octets . fill).")
(defun %kiln-tap-start ()
  (let ((v (modus-int::%cli-getenv "KILN_AUDIO_TAP")))
    (when (and v (plusp (length v)))
      (let ((secs (or (ignore-errors (parse-integer v)) 20)))
        (setf *kiln-tap* (cons (make-array (* 2 +kiln-rate+ secs) :element-type '(unsigned-byte 8)) 0))
        (format t "~&kiln: tapping ~D s of the speaker~%" secs)))))
(defun %kiln-tap (frame)
  ;; from the first sound, not from launch: the silence before a station is tapped is no use
  (when (and (zerop (cdr *kiln-tap*)) (every #'zerop frame))
    (return-from %kiln-tap))
  (let* ((buf (car *kiln-tap*)) (at (cdr *kiln-tap*)) (n (min (length frame) (floor (- (length buf) at) 2))))
    (dotimes (i n)
      (let ((x (logand (aref frame i) #xffff)))
        (setf (aref buf (+ at (* 2 i))) (logand x 255) (aref buf (+ at (* 2 i) 1)) (ash x -8))))
    (setf (cdr *kiln-tap*) (+ at (* 2 n)))
    (when (>= (cdr *kiln-tap*) (length buf))
      (let ((dir (%kiln-documents-dir)))
        (setf *kiln-tap* nil)
        (when dir
          (with-open-file (o (concatenate 'string dir "audio-tap.raw") :direction :output
                                                                         :element-type '(unsigned-byte 8)
                                                                         :if-exists :supersede)
            (write-sequence buf o))
          (format t "~&kiln: speaker tap saved to ~Aaudio-tap.raw~%" dir))))))

(defun %kiln-audio-write (frame)
  (when *kiln-tap* (%kiln-tap frame))
  (%kiln-sys 1011 (+ (modus-int::%gc-word-of frame (modus-int::%conv-addr #x100050A0)) 7) (length frame) 0))

(defvar *kiln-phase* :input "Which step of the main loop is running: an error names it.")
(defvar *kiln-audio-frame* nil "The frame last written to the speaker, filled again for the next.")
(defun %kiln-pump-audio (mixer sink)
  "Mix and queue until the device holds *KILN-CUSHION* samples; at most a few ticks a call,
   so a long pause costs one cushion's catching-up and not a stall of the picture."
  (let ((q 0))
    (dotimes (i 30)
      (setq q (%kiln-sys 1012 0 0 0))
      (when (>= q *kiln-cushion*) (return))
      (glass:mixer-tick mixer)
      (let ((f (glass:sink-next-frame sink *kiln-audio-frame*)))
        (when f (%kiln-audio-write (setf *kiln-audio-frame* f)))))
    ;; what the speaker holds is not heard yet: a player timing its picture by the samples it
    ;; handed the mixer takes this off (glass MIXER-OUTPUT-LATENCY; warp's Media ran 0.4 s early)
    (when (fboundp 'glass::mixer-output-latency)
      (setf (glass::mixer-output-latency mixer) q))))

(defun %kiln-clock-app (fb)
  "A second window for the desk: the time, redrawn once a second."
  (let ((last -1))
    (values nil nil
            (lambda ()
              (let ((now (get-universal-time)))
                (when (/= now last)
                  (setf last now)
                  (multiple-value-bind (s m h)
                      ;; the platform's zone when it names one (hours west, as CL counts
                      ;; them): modus has no zone database and decodes in GMT otherwise
                      (decode-universal-time now (if (and (boundp '*kiln-time-zone*)
                                                          (symbol-value '*kiln-time-zone*))
                                                     (symbol-value '*kiln-time-zone*)
                                                     0))
                    (glass:fb-fill fb #x10141a)
                    (glass:fb-text fb 16 20 (format nil "~2,'0d:~2,'0d:~2,'0d" h m s)
                                   :size 40 :color #xe6ebf2))
                  t))))))

;;; ACTIVITY: what the desk is doing -- the processor's busy share and the heap over the last two
;;; minutes, the loop's figures for the last second, and the open windows.  While a window is open
;;; the stats count (*KILN-STATS-VIEWERS*); they are printed only as before (KILN_AUDIO_STATS).
(defun %kiln-activity-graph (fb x y w h key scale color)
  "The samples' KEY, newest at the right, as bars of W x H at X Y; SCALE is the full height's value
   (a number, or a key whose sample value it is)."
  (glass:fb-rect fb x y w h #x181e27)
  (dotimes (q 4) (glass:fb-hline fb x (+ y (floor (* q h) 4)) w #x222a35))
  (let ((n (min *kiln-activity-n* +kiln-activity-len+)))
    (dotimes (k n)
      (let* ((sm (%kiln-activity-sample k))
             (full (if (numberp scale) scale (getf sm scale)))
             (v (getf sm key))
             (x1 (+ x (- w (floor (* (1+ k) w) +kiln-activity-len+))))
             (x2 (+ x (- w (floor (* k w) +kiln-activity-len+))))
             (bh (if (and v full (plusp full)) (min h (round (* h v) full)) 0)))
        (when (plusp bh) (glass:fb-rect fb x1 (+ y (- h bh)) (max 1 (- x2 x1)) bh color))))))

(defun %kiln-activity-windows ()
  "The open windows' titles, when the desk is glass.wm's."
  (ignore-errors
   (let ((desk (symbol-value '*kiln-desk*)))       ; defined below, with the desk
     (when (%wm-desk-p desk)
       (let ((surfs (find-symbol "WM-SURFACES" "GLASS.WM")) (title (find-symbol "SURF-TITLE" "GLASS.WM")))
         (mapcar (lambda (sf) (funcall title sf)) (funcall surfs desk)))))))

(defun %kiln-activity-app (fb)
  "Activity: the processor, the heap and the loop, redrawn as each second's sample comes."
  (incf *kiln-stats-viewers*)
  (unless *kiln-stats* (%kiln-stats-init))
  (let ((seen -1) (closed nil))
    (values nil nil
            (lambda ()
              (when (/= seen *kiln-activity-n*)
                (setf seen *kiln-activity-n*
                      ;; this frame's change is (at least) all of Activity: see :SELF
                      *kiln-activity-drew* (floor (* 5 (glass:fb-width fb) (glass:fb-height fb)) 4))
                (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (gw (- w 24))
                       (sm (%kiln-activity-sample 0))
                       (fg #xe6ebf2) (dim #x8a94a3))
                 (flet ((right (y text)            ; dim, flush with the graphs' right edge
                          (glass:fb-text fb (max 12 (- w 12 (glass:text-width text :size 12))) y text
                                         :size 12 :color dim)))
                  (glass:fb-fill fb #x10141a)
                  (if (null sm)
                      (glass:fb-text fb 12 12 "Measuring..." :size 14 :color dim)
                      (let ((up (floor (get-internal-real-time) internal-time-units-per-second)))
                        (glass:fb-text fb 12 8 "Processor" :size 13 :color dim)
                        (glass:fb-text fb 12 24 (format nil "~D% busy" (getf sm :busy)) :size 22 :color fg)
                        (right 12 (format nil "~D passes/s, mean ~D ms, max ~D ms"
                                          (getf sm :passes) (getf sm :mean) (getf sm :max)))
                        (%kiln-activity-graph fb 12 54 gw 64 :busy 100 #x5fd38a)
                        ;; MEMORY: the young pair (region 0) and, generational, the old space
                        (glass:fb-text fb 12 128 (if (getf sm :old) "Memory: young" "Memory") :size 13 :color dim)
                        (glass:fb-text fb 12 144 (format nil "~D of ~D MB" (getf sm :used) (getf sm :size))
                                       :size 22 :color fg)
                        (if (getf sm :old)
                            (progn
                              (right 128 (format nil "old ~D of ~D MB, ~D major~:P in all"
                                                 (getf sm :old) (getf sm :old-cap) (getf sm :all-majors)))
                              (right 148 (format nil "~D minor, ~D major, ~D KB promoted"
                                                 (getf sm :minors) (getf sm :majors) (getf sm :promoted))))
                            (right 148 (format nil "~D collection~:P in the last second" (getf sm :gc))))
                        (%kiln-activity-graph fb 12 174 gw 48 :used :size #x6ab0ff)
                        (let ((y 230))
                          (when (getf sm :old)    ; the old space, filling toward its room
                            (%kiln-activity-graph fb 12 y gw 20 :old :old-cap #xc78bff)
                            (incf y 28))
                          ;; DISPLAY: frames shown a second -- the desk draws only what changed, so
                          ;; a still desk is 0 fps and the figure is what moved; Activity's own
                          ;; once-a-second redraw is left out
                          (glass:fb-text fb 12 y "Display" :size 13 :color dim)
                          (glass:fb-text fb 12 (+ y 16) (format nil "~D fps" (getf sm :fps)) :size 22 :color fg)
                          (let ((peak 0))
                            (dotimes (k (min *kiln-activity-n* +kiln-activity-len+))
                              (setf peak (max peak (or (getf (%kiln-activity-sample k) :fps) 0))))
                            (let ((top (* 30 (max 1 (ceiling peak 30)))))   ; 30, 60, 90 ...
                              (right y (format nil "scale ~D fps; slowest pass ~D ms" top (getf sm :max)))
                              (%kiln-activity-graph fb 12 (+ y 46) gw 40 :fps top #xffb454)))
                          (incf y 96)
                          (glass:fb-text fb 12 y
                                         (format nil "Last second: input ~D ms (~D events), windows ~D ms, show ~D ms, hooks ~D ms"
                                                 (getf sm :input) (getf sm :events) (getf sm :tick) (getf sm :blit) (getf sm :hooks))
                                         :size 12 :color fg)
                          (glass:fb-text fb 12 (+ y 18)
                                         (format nil "Up ~D:~2,'0D:~2,'0D" (floor up 3600) (mod (floor up 60) 60) (mod up 60))
                                         :size 12 :color fg)
                          (let ((ws (%kiln-activity-windows)) (y (+ y 42)))
                            (when ws
                              (glass:fb-text fb 12 y "Windows" :size 13 :color dim)
                              (dolist (title ws)
                                (incf y 17)
                                (when (> (+ y 14) h) (return))
                                (glass:fb-text fb 24 y (or title "(untitled)") :size 12 :color fg)))))))))
                t))
            nil
            (lambda ()
              (unless closed
                (setf closed t)
                (setf *kiln-stats-viewers* (max 0 (1- *kiln-stats-viewers*)))))
            (lambda (w h) (glass:fb-resize fb w h #x10141a) (setf seen -1)))))

(defun %kiln-keysym-char (ks)
  "The character an X11 KEYSYM types, or NIL."
  (cond ((= ks #xff0d) #\Newline)
        ((= ks #xff09) #\Space)
        ((<= #x20 ks #xff) (code-char ks))
        ((<= #x1000000 ks #x110ffff) (code-char (- ks #x1000000)))))

(defun %kiln-wrap (line width size font)
  "LINE broken into rows no wider than WIDTH at SIZE in FONT: at spaces, and inside a word only
   when the word alone is wider than a row."
  (let ((rows '()) (row ""))
    (flet ((fits (s) (<= (glass:text-width s :size size :font font) width)))
      (dolist (word (let ((acc '()) (start 0))          ; split, keeping each word's trailing space
                      (loop for k from 0 below (length line)
                            when (char= (char line k) #\Space)
                              do (push (subseq line start (1+ k)) acc) (setf start (1+ k)))
                      (push (subseq line start) acc)
                      (nreverse acc)))
        (cond ((fits (concatenate 'string row (string-right-trim " " word)))
               (setf row (concatenate 'string row word)))
              (t
               (when (plusp (length row)) (push row rows))
               (setf row "")
               ;; a word longer than a row: as many characters as fit, then the rest
               (loop for ch across word
                     do (if (fits (concatenate 'string row (string ch)))
                            (setf row (concatenate 'string row (string ch)))
                            (progn (push row rows) (setf row (string ch))))))))
      (push row rows)
      (nreverse rows))))

(defun %kiln-notes-app (fb)
  "Somewhere to type, looking like the phone's own notes: 17-point text on white, the first line
   a bold title, words wrapped whole, a thin gold caret.  The caret goes where you tap (and follows
   a drag), typing and Backspace work at it, a hardware keyboard's arrows move it, and the view
   scrolls to keep it in sight."
  (let ((lines (vector "")) (cl 0) (cc 0) (top-row 0) (dirty t)
        (body (glass:default-font)) (bold (glass:default-font t))
        (size 17) (lh 23) (tsize 22) (tlh 30) (margin 16) (top 14)
        (ink #x1c1c1e) (paper #xffffff) (caret #xe0a800)
        (layout nil))                     ; the visual rows, rebuilt when the text changes
    (labels ((style (li) (if (zerop li) (values bold tsize tlh) (values body size lh)))
             (rows ()
               ;; #((line start text font size height) ...): every visual row in order; a line's
               ;; rows partition it exactly, so START is the column its first character is at
               (or layout
                   (setf layout
                         (let ((w (- (glass:fb-width fb) (* 2 margin))) (out '()))
                           (dotimes (li (length lines) (coerce (nreverse out) 'vector))
                             (multiple-value-bind (font sz h) (style li)
                               (let ((start 0))
                                 (dolist (r (%kiln-wrap (aref lines li) w sz font))
                                   (push (list li start r font sz h) out)
                                   (incf start (length r))))))))))
             (changed () (setf layout nil dirty t))
             (caret-row ()
               ;; the row holding the caret: the last row of its line that starts at or before it
               (let ((rs (rows)) (best 0))
                 (dotimes (k (length rs) best)
                   (destructuring-bind (li start &rest _) (aref rs k)
                     (declare (ignore _))
                     (when (and (= li cl) (<= start cc)) (setf best k))))))
             (row-x (row col)
               ;; the x of column COL of ROW (COL relative to the line)
               (destructuring-bind (li start text font sz h) row
                 (declare (ignore li h))
                 (+ margin (glass:text-width (subseq text 0 (max 0 (min (length text) (- col start))))
                                             :size sz :font font))))
             (col-at (row x)
               ;; the column of ROW nearest the x coordinate X: the closest character boundary
               (destructuring-bind (li start text font sz h) row
                 (declare (ignore li h))
                 (let ((best 0) (bestd most-positive-fixnum) (w 0)
                       ;; a wrapped row's trailing space belongs before the next row, not after
                       (n (if (and (plusp (length text)) (char= (char text (1- (length text))) #\Space))
                              (1- (length text)) (length text))))
                   (loop for k from 0 to n
                         do (let ((d (abs (- (+ margin w) x))))
                              (when (< d bestd) (setf best k bestd d)))
                            (when (< k n)
                              (incf w (glass:text-width (string (char text k)) :size sz :font font))))
                   (+ start best))))
             (place (k x)
               ;; the caret onto visual row K at x X
               (let ((r (aref (rows) k))) (setf cl (first r) cc (col-at r x) dirty t)))
             (visible-count (from)
               (let ((room (- (glass:fb-height fb) top margin)) (used 0) (n 0) (rs (rows)))
                 (loop for k from from below (length rs)
                       do (incf used (sixth (aref rs k)))
                          (when (> used room) (return))
                          (incf n))
                 (max 1 n)))
             (scroll-to-caret ()
               (let ((k (caret-row)))
                 (when (< k top-row) (setf top-row k))
                 (loop while (>= k (+ top-row (visible-count top-row))) do (incf top-row))))
             (redraw ()
               (scroll-to-caret)
               (glass:fb-fill fb paper)
               (let ((rs (rows)) (ck (caret-row)) (y top))
                 (loop for k from top-row below (min (length rs) (+ top-row (visible-count top-row)))
                       do (destructuring-bind (li start text font sz h) (aref rs k)
                            (declare (ignore li start))
                            (glass:fb-text fb margin (+ y (floor (- h (* 1.2 sz)) 2)) text
                                           :size sz :color ink :font font)
                            (when (= k ck)
                              (glass:fb-rect fb (1+ (row-x (aref rs k) cc))
                                             (+ y (floor (- h (* 1.25 sz)) 2)) 2 (round (* 1.25 sz)) caret))
                            (incf y h)))))
             (row-at-y (py)
               ;; the visual row at local y PY, counting from the first shown; past the end, the last
               (let ((rs (rows)) (y top))
                 (loop for k from top-row below (length rs)
                       do (incf y (sixth (aref rs k)))
                          (when (< py y) (return-from row-at-y k)))
                 (1- (length rs))))
             (edit (ks)
               (let* ((line (aref lines cl)) (ch (%kiln-keysym-char ks)))
                 (cond
                   ((= ks #xff08)                                  ; BackSpace
                    (cond ((plusp cc)
                           (setf (aref lines cl) (concatenate 'string (subseq line 0 (1- cc)) (subseq line cc)))
                           (decf cc))
                          ((plusp cl)                              ; join with the line above
                           (let ((prev (aref lines (1- cl))))
                             (setf (aref lines (1- cl)) (concatenate 'string prev line)
                                   lines (concatenate 'vector (subseq lines 0 cl) (subseq lines (1+ cl))))
                             (decf cl) (setf cc (length prev))))))
                   ((= ks #xff51)                                  ; Left
                    (cond ((plusp cc) (decf cc))
                          ((plusp cl) (decf cl) (setf cc (length (aref lines cl))))))
                   ((= ks #xff53)                                  ; Right
                    (cond ((< cc (length line)) (incf cc))
                          ((< cl (1- (length lines))) (incf cl) (setf cc 0))))
                   ((or (= ks #xff52) (= ks #xff54))               ; Up, Down: the row above or below
                    (let* ((k (caret-row)) (x (row-x (aref (rows) k) cc))
                           (k2 (+ k (if (= ks #xff52) -1 1))))
                      (when (< -1 k2 (length (rows))) (place k2 x))))
                   ((eql ch #\Newline)                            ; split the line at the caret
                    (setf lines (concatenate 'vector (subseq lines 0 cl)
                                             (vector (subseq line 0 cc) (subseq line cc))
                                             (subseq lines (1+ cl))))
                    (incf cl) (setf cc 0))
                   (ch
                    (setf (aref lines cl) (concatenate 'string (subseq line 0 cc) (string ch) (subseq line cc)))
                    (incf cc))))
               (changed)))
      (values (lambda (down ks) (when down (edit ks)))
              ;; a press puts the caret where it lands, and a drag carries it along
              (lambda (mask x y)
                (when (logbitp 0 mask) (place (row-at-y y) x)))
              (lambda () (when dirty (setf dirty nil) (redraw) t))
              nil nil nil
              t))))                       ; it takes typing: focusing it brings up the keyboard

;;; THE TERMINAL: a Lisp listener in a window.  Enter evaluates what was typed once its
;;; parentheses balance (otherwise the input goes on, on the next line); what it printed and its
;;; values are added below it.  Up and Down walk the history.  It evaluates HERE, on the desk's
;;; thread -- the board's main thread, where evaluation belongs -- so a long evaluation holds the
;;; desk until it ends; (detach FORM :name "x") runs one as a background job instead (modus
;;; net/main-jobs.lisp: (jobs), (attach "x"), (stop-job "x")).
(defun %kiln-balanced-p (text)
  "TEXT holds at least one complete form: its parentheses close, outside strings and comments."
  (let ((depth 0) (in-string nil) (esc nil) (in-comment nil) (any nil))
    (loop for ch across text
          do (cond (in-comment (when (char= ch #\Newline) (setf in-comment nil)))
                   (esc (setf esc nil))
                   (in-string (cond ((char= ch #\\) (setf esc t))
                                    ((char= ch #\") (setf in-string nil))))
                   ((char= ch #\;) (setf in-comment t))
                   ((char= ch #\") (setf in-string t any t))
                   ((char= ch #\() (incf depth) (setf any t))
                   ((char= ch #\)) (decf depth))
                   ((not (member ch '(#\Space #\Tab #\Newline))) (setf any t))))
    (and any (not in-string) (<= depth 0))))

(defun %kiln-terminal-eval (text)
  "Evaluate every form in TEXT: the lines it printed, then `= value' for each value of the last."
  (let ((so (make-string-output-stream)) (vals nil) (out '()))
    (handler-case
        (let ((*standard-output* so) (pos 0) (eof (list nil)))
          (loop (multiple-value-bind (form next) (read-from-string text nil eof :start pos)
                  (when (eq form eof) (return))
                  (setf pos next
                        vals (multiple-value-list (eval form))))))
      (error (c) (setf vals (list (list :error (handler-case (princ-to-string c)
                                                  (error () "unprintable")))))))
    (let ((printed (get-output-stream-string so)))
      (with-input-from-string (in printed)
        (loop for l = (read-line in nil) while l do (push l out))))
    (if vals
        (dolist (v vals) (push (concatenate 'string "= " (handler-case (prin1-to-string v)
                                                          (error () "#<unprintable>")))
                               out))
        (push "; no values" out))
    (nreverse out)))

;;; SSH FROM THE TERMINAL: (ssh "host" :user "modus") typed into a Terminal takes that window
;;; over -- what you type goes to the remote shell a line at a time, what it prints comes back --
;;; until the remote end closes, or you type ~. on a line of its own.  conch is the client (kiln
;;; zero --with=conch puts it in the desk); the board's key and host-key checks are
;;; kiln-zero-ssh's.  Without a pty the remote shell prompts and echoes nothing, so the terminal
;;; shows what you typed itself.  conch reads block, so a core-0 thread reads the session and
;;; hands text to the window, which takes it each frame -- or, with no threads, the window pumps
;;; the session itself each frame (%KILN-SSH-READER).
(defvar *kiln-terminal-takeover* nil
  "Bound while a Terminal evaluates: a function of (conn chan host) that turns it into a session.")
(defvar *kiln-terminal-pty* nil
  "Bound while a terminal-emulating Terminal (zero-term.lisp) evaluates: (COLS ROWS), the size of
   the pseudo-terminal SSH asks for before the shell.")

(defun %kiln-c (name)
  (let ((sym (and (find-package "CONCH") (find-symbol name "CONCH"))))
    (unless (and sym (fboundp sym))
      (error "no SSH client in this desk (kiln zero --with=conch installs conch)"))
    (symbol-function sym)))

(defun %kiln-ssh-poll-fn ()
  "The SSH transport's look for waiting bytes that does not block (kiln-zero-ssh:SSH-POLL), or NIL."
  (let* ((zs (or (find-package "KILN-IOS-SSH") (find-package "KILN-ZERO-SSH")))
         (s (and zs (find-symbol "SSH-POLL" zs))))
    (and s (fboundp s) (symbol-function s))))

(defun %kiln-ssh-reader (chan box convert)
  "Read the session on CHAN into BOX: each piece, through CONVERT, pushed onto its CAR, and :EOF
   when the session ends.  On a thread where the image can start one (it reads block); NIL then.
   An image with no threads (the T420's bare x64) cannot, so the answer is a PUMP for the window
   to call each frame: it reads only while the transport says bytes are waiting (SSH-POLL), so
   the desk goes on between packets."
  (flet ((done-p () (or (funcall (%kiln-c "CHAN-EOF") chan) (funcall (%kiln-c "CHAN-CLOSED") chan)))
         (take () (let ((n (funcall (%kiln-c "CHAN-AVAIL") chan)))
                    (when (plusp n)
                      (push (funcall convert (funcall (%kiln-c "CHAN-READ-EXACT") chan n)) (car box))))))
    (handler-case
        ;; ON CORE 0, the default for a thread nothing pinned: the inbox is the desk's (main's)
        ;; object, and a thread on cores 1..3 may not store into it
        (progn (sb-thread:make-thread
                (lambda ()
                  (handler-case (loop (when (done-p) (return))
                                      (funcall (%kiln-c "CHAN-PUMP") chan)
                                      (take))
                    (error () nil))
                  (push :eof (car box)))
                :name "ssh reader")
               nil)
      (error (no-thread)
        (let ((poll (or (%kiln-ssh-poll-fn) (error no-thread))) (over nil))
          (lambda ()
            (unless over
              (handler-case
                  ;; a few packets a frame at most: a flood of output must not stop the desk
                  (loop repeat 32
                        do (cond ((done-p) (setq over t) (push :eof (car box)) (return))
                                 ((funcall poll) (funcall (%kiln-c "CHAN-PUMP") chan) (take))
                                 (t (return))))
                (error () (setq over t) (push :eof (car box)))))))))))

(defun %kiln-ssh-shell (conn chan)
  "Ask for a shell on CHAN (the request carries no argument, which conch's CHAN-REQUEST-1 adds)."
  (let ((w (funcall (%kiln-c "MAKE-WRITER"))))
    (funcall (%kiln-c "W-BYTE") w 98)                                  ; CHANNEL_REQUEST
    (funcall (%kiln-c "W-U32") w (funcall (%kiln-c "CHAN-REMOTE-ID") chan))
    (funcall (%kiln-c "W-STRING") w "shell")
    (funcall (%kiln-c "W-BOOL") w t)
    (funcall (%kiln-c "WRITE-PACKET") conn (funcall (%kiln-c "WRITER-BYTES") w)))
  (loop for pl = (funcall (%kiln-c "READ-PAYLOAD") conn) for msg = (aref pl 0)
        do (cond ((= msg 99) (return t))                               ; SUCCESS
                 ((= msg 100) (error "the server refused a shell"))  ; FAILURE
                 (t (funcall (%kiln-c "CHAN-PROCESS") chan pl)))))

(defun %kiln-ssh-target (target user port)
  "TARGET as [user@]host[:port]: (values host user port), the parts it names overriding USER
   and PORT."
  (let* ((at (position #\@ target))
         (u (if at (subseq target 0 at) user))
         (rest (if at (subseq target (1+ at)) target))
         (colon (position #\: rest))
         (h (if colon (subseq rest 0 colon) rest))
         (p (if colon (parse-integer rest :start (1+ colon)) port)))
    (values h u p)))

(defun ssh (target &optional port-arg &key (user "modus") (port 22))
  "In a Terminal: an SSH session in this window.  TARGET is [user@]host[:port]; a port may also
   be given after it, (ssh \"10.0.0.1\" 2222), or as :PORT."
  (unless *kiln-terminal-takeover* (error "SSH runs in a Terminal window"))
  (multiple-value-bind (host u p) (%kiln-ssh-target target user (or port-arg port))
    (%kiln-ssh-session host u p)))

(defun %kiln-ssh-session (host user port)
  (%kiln-c "CONNECT")                   ; no conch: say so, before anything else complains
  (let ((zs (or (find-package "KILN-IOS-SSH") (find-package "KILN-ZERO-SSH"))))
    (unless zs (error "no kiln-zero-ssh in this desk"))
    (funcall (find-symbol "SSH-INSTALL" zs))
    (let* ((conn (funcall (%kiln-c "CONNECT") host :port port :user user
                          :identity (funcall (find-symbol "%IDENTITY" zs))
                          :host-key-verifier (funcall (find-symbol "%VERIFIER" zs) host)))
           (chan (funcall (%kiln-c "OPEN-SESSION") conn)))
      (when (and *kiln-terminal-pty* (fboundp '%kiln-ssh-pty))
        (funcall '%kiln-ssh-pty conn chan (first *kiln-terminal-pty*) (second *kiln-terminal-pty*)))
      (%kiln-ssh-shell conn chan)
      (funcall *kiln-terminal-takeover* conn chan host)
      (intern (format nil "CONNECTED-TO-~:@(~A~)" host) "KEYWORD"))))

;; The Terminal's typeface: Liberation Mono when the image carries it (kiln zero's core build
;; loads it beside the desk's two faces), else the desk's own.
(defvar *kiln-mono-font* nil)
(defvar *kiln-desk* nil "The running desk, so an app can be registered on it from a REPL.")

;;; ---- THE DESKTOP: glass.wm where the image has it, else glass.desk -------------------------------
;;;
;;; The phone's desktop is GLASS.WM -- the window manager the served glass desktop runs (OPEN LOOK
;;; chrome, a window menu, raise/lower, Full Size), so the phone and the desktop are one window manager
;;; with one app contract.  An image without it (the Zero's bare-metal board) keeps glass.desk, the lean
;;; one.  Both take the same apps; these say the few things the loop and the apps ask of either, and
;;; name glass.wm by string so this file reads where glass.wm was never loaded.

;;; Found once each: FIND-PACKAGE and FIND-SYMBOL make lists at every call on modus, and the desk
;;; asks for glass.wm's functions every frame.  Only symbols found are kept (glass.wm may load later).
(defvar *wm-syms* nil "((name . symbol) ...) found in GLASS.WM.")
(defun %wm-sym (name)
  (let ((hit (dolist (e *wm-syms*) (when (string= (car e) name) (return e)))))   ; no keyword call:
    (if hit                                                                      ; that conses too
        (cdr hit)
        (let ((s (and (find-package "GLASS.WM") (find-symbol name "GLASS.WM"))))
          (when s (push (cons name s) *wm-syms*))
          s))))
(defun %wm-call (name &rest args) (apply (symbol-function (%wm-sym name)) args))
(defvar *wm-desk-last* nil "The last desk %WM-DESK-P said yes to.")
(defun %wm-desk-p (desk)
  (or (and desk (eq desk *wm-desk-last*))
      (let ((ty (%wm-sym "WM")))
        (when (and ty (typep desk ty))
          (setf *wm-desk-last* desk)
          t))))

(defvar *kiln-wm-scale* 2
  "glass.wm's density for the desk's chrome: 2, touch-sized, unless the platform says otherwise
   before the desk is made (the Zero's Settings: zero-display.lisp).")

(defvar *kiln-desk-layout* nil
  "glass.wm's layout for the desk: NIL, floating windows, or :RACK -- set by a platform whose screen
   is a phone's (ios.lisp) before the desk is made.")

(defvar *kiln-desk-size* nil "(WIDTH . HEIGHT) the desk's setup hooks were given, once it is up.")
(defvar *kiln-desk-setup-hooks* nil
  "Functions of (DESK DW DH) run once the desk's own apps are registered: a platform's own windows
   go on the desk here (the Zero's Settings).")

(defun %kiln-make-desk (fb)
  "A window manager over FB: glass.wm, at touch density, where the image has it."
  (if (%wm-sym "MAKE-WM")
      (progn
        ;; TOUCH-SIZED CHROME: 2x OPEN LOOK -- a 44-point title bar, 40-point menu rows
        (setf (symbol-value (%wm-sym "*WM-SCALE*")) *kiln-wm-scale*)
        (let ((wm (%wm-call "MAKE-WM" fb)))
          ;; THE RACK where the platform asks for it (iOS: ios.lisp): windows as rack units,
          ;; scrolled and turned with the phone (glass.wm's rack.lisp).  KILN_WM=float keeps the
          ;; desktop's floating windows.
          (when (and (eq *kiln-desk-layout* :rack) (%wm-sym "WM-SET-LAYOUT")
                     (not (equal (ignore-errors (modus-int::%cli-getenv "KILN_WM")) "float")))
            (%wm-call "WM-SET-LAYOUT" wm :rack))
          wm))
      (glass.desk:make-desk fb)))

(defun %kiln-desk-fb (desk)
  (if (%wm-desk-p desk) (%wm-call "WM-FB" desk) (glass.desk:desk-fb desk)))

(defvar *kiln-desk-place* '(1 0 0)
  "(MAG X0 Y0): where the running desk is on the screen -- each desk pixel MAG x MAG screen
   pixels, its corner at screen (X0, Y0).  For what draws on the screen beside it (a video plane).")

(defvar *kiln-media-format* nil
  "The surface format of Media's window: :I420 where a platform keeps decoded pictures as planes
   (the PC desk), so video reaches the window without RGB and the compositor converts it once,
   where it shows; NIL, the desk's own.")

(defun %kiln-desk-register-app (desk label make-fn &key (width 400) (height 300) density-aware format)
  "DENSITY-AWARE: MAKE-FN draws in screen pixels (glass.wm's WM-REGISTER-APP); glass.desk has one density.
   FORMAT: the window's surface format (:I420 for video), NIL for the desk's."
  (if (%wm-desk-p desk)
      (%wm-call "WM-REGISTER-APP" desk label make-fn :width width :height height :density-aware density-aware
                :format format)
      (glass.desk:desk-register-app desk label make-fn :width width :height height :format format)))

(defun %kiln-desk-register-action (desk label thunk)
  (if (%wm-desk-p desk)
      (%wm-call "WM-REGISTER-ACTION" desk label thunk)
      (glass.desk:desk-register-action desk label thunk)))

(defun %kiln-desk-open (desk label)
  (if (%wm-desk-p desk) (%wm-call "WM-OPEN" desk label) (glass.desk:desk-open desk label)))

(defun %kiln-desk-front (desk label)
  "LABEL's window in front, with the keys: on glass.wm an open one is raised, else a new one is opened (and on
   glass.desk, which cannot be asked for its windows, one is always opened).  The window."
  (let ((s (and (%wm-desk-p desk)
                (find label (%wm-call "WM-SURFACES" desk)
                      :test (lambda (l w) (equal l (or (and (%wm-sym "SURF-LABEL") (%wm-call "SURF-LABEL" w))
                                                             (%wm-call "SURF-TITLE" w))))))))
    (if s
        (progn (%wm-call "WM-RAISE" desk s) (%wm-call "%FOCUS" desk s) s)          ; with the keys, as a new one has them
        (%kiln-desk-open desk label))))

(defvar *kiln-desk-first-windows* nil
  "The windows the desk opens at its start, the last on top: each a menu label, or (LABEL X Y) to
   put its contents' top left at X, Y of the desk, in points (the frame is around them).  NIL: the desk's own
   choice.  A platform's desk setup hook (*KILN-DESK-SETUP-HOOKS*) sets it; it knows the screen.")

(defun %kiln-desk-open-at (desk spec)
  "Open SPEC, a label or (LABEL X Y) (*KILN-DESK-FIRST-WINDOWS*).  A label the desk has no app for
   opens nothing."
  (let* ((label (if (consp spec) (first spec) spec))
         (w (%kiln-desk-open desk label))
         (d (if (and (%wm-desk-p desk) (%wm-sym "WM-DENSITY")) (%wm-call "WM-DENSITY" desk) 1)))   ; pixels to a point
    (when (and w (consp spec) (%wm-desk-p desk))
      ;; through SETF: a structure's slot writers are SETF expansions on bare Modus, not functions
      ;; (FDEFINITION of (SETF SURF-X) is a TYPE-ERROR there); once per window, at the start
      (eval (list 'setf (list (%wm-sym "SURF-X") (list 'quote w)) (* d (second spec))
                        (list (%wm-sym "SURF-Y") (list 'quote w)) (* d (third spec)))))
    w))

(defun %kiln-desk-key (desk down keysym)
  (if (%wm-desk-p desk) (%wm-call "WM-KEY" desk down keysym) (glass.desk:desk-key desk down keysym)))

(defun %kiln-desk-pointer (desk mask x y)
  (if (%wm-desk-p desk) (%wm-call "WM-POINTER" desk mask x y) (glass.desk:desk-pointer desk mask x y)))

(defun %kiln-desk-keyboard (desk fn)
  "FN (lambda (on)) raises and lowers the host's keyboard as the focus takes text or not."
  (if (%wm-desk-p desk)
      (funcall (fdefinition (list 'setf (%wm-sym "WM-KEYBOARD-FN"))) fn desk)
      (setf (glass.desk:desk-keyboard-fn desk) fn)))

(defun %kiln-desk-focus-text-p (desk)
  "Does the focused window take typing?"
  (if (%wm-desk-p desk)
      (let ((f (%wm-call "WM-FOCUS" desk)))
        (and f (funcall (find-symbol "SURF-TEXT-P" "GLASS.WM") f)))
      (let ((f (glass.desk::desk-focus desk))) (and f (glass.desk::win-text-p f)))))

(defvar *kiln-show-move* nil
  "A platform's own way to show a window move, or NIL: a function of (FB DAMAGE COPY) -- DAMAGE
   (x0 y0 x1 y1) and COPY (sx sy dx dy w h) in screen pixels -- that moves COPY on the screen (a
   GPU's blitter: t420-gpu.lisp) and shows DAMAGE less COPY's destination from FB, answering T
   when it did.  Asked only for a frame glass marks EXACT (FB-TAKE-FRAME: nothing but moves), and
   only where the desk is the screen at 1x from its top left.")

(defun %kiln-desk-tick (desk)
  "Poll the windows and composite; (values CHANGED X Y W H), the rectangle to show.  glass.wm
   reports its damage on the screen framebuffer (FB-MARK-FRAME), as its RFB sender reads it."
  (if (%wm-desk-p desk)
      (let ((fb (%wm-call "WM-FB" desk)))
        ;; THE MOVES the events since the last tick made, first, before the windows' own changes
        ;; join them: a frame of moves alone goes to *KILN-SHOW-MOVE*; anything else is put back
        (when *kiln-show-move*
          (multiple-value-bind (no d copy mark-time exact) (glass:fb-take-frame fb)
            (declare (ignore no mark-time))
            (when d
              (unless (and exact copy (consp d)
                           (ignore-errors (funcall *kiln-show-move* fb d copy)))
                (glass:fb-mark-frame fb d copy)))))
        (%wm-call "WM-TICK" desk)
        (let ((d (nth-value 1 (glass:fb-take-frame fb)))
              (fw (glass:fb-width fb)) (fh (glass:fb-height fb)))
          (cond ((null d) nil)
                ((eq d :full) (values t 0 0 fw fh))
                (t (destructuring-bind (x0 y0 x1 y1) d
                     (let ((x0 (max 0 x0)) (y0 (max 0 y0)) (x1 (min fw x1)) (y1 (min fh y1)))
                       (if (and (< x0 x1) (< y0 y1))
                           (values t x0 y0 (- x1 x0) (- y1 y0))
                           nil)))))))
      (glass.desk:desk-tick desk)))

(defun %kiln-terminal-app (fb)
  "A Lisp listener: see %KILN-TERMINAL-EVAL."
  (let ((lines (list "Lisp.  Enter evaluates; (detach FORM :name \"x\") runs it in the background."
                     "(ssh \"user@host:port\") connects this window to a remote shell."))
        (input "") (pending "") (history '()) (hpos -1) (dirty t)
        ;; Control and Command (Super) held: a keyboard that sends its modifiers as keys (a Mac's) has them
        (ctrl nil) (super nil)
        ;; an SSH session in this window: (conn chan host), its reader's inbox (strings, newest
        ;; first, :EOF at the end), and the unfinished last line of what it printed
        (remote nil) (inbox (list nil)) (partial "") (pump nil)
        (font (or *kiln-mono-font* (glass:default-font))) (size 14) (lh 18) (margin 8)
        (ink #xe8e8e8) (dim #x9aa0a6) (paper #x16181c) (caret #xe0a800))
    (labels ((add (l) (setf lines (append lines (list l)))
                     (when (> (length lines) 400) (setf lines (last lines 400))))
             (prompt () (cond (remote "$ ") ((string= pending "") "> ") (t ". ")))
             (take-over (conn chan host)
               (setf remote (list conn chan host) inbox (list nil) partial "")
               (add (format nil "[connected to ~A -- ~~. on a line of its own ends it]" host))
               (setf pump (%kiln-ssh-reader chan inbox (lambda (b) (map 'string #'code-char b)))))
             (take-remote ()
               (when pump (funcall pump))
               ;; what the reader brought, oldest first, into lines
               (let ((got (nreverse (shiftf (car inbox) nil))))
                 (dolist (x got)
                   (setf dirty t)
                   (if (eq x :eof)
                       (progn (when (plusp (length partial)) (add partial))
                              (add (format nil "[~A closed the connection]" (third remote)))
                              (ignore-errors (funcall (%kiln-c "DISCONNECT") (first remote)))
                              (setf remote nil partial ""))
                       (loop for ch across x
                             do (cond ((char= ch #\Newline) (add partial) (setf partial ""))
                                      ((char= ch #\Return))
                                      (t (setf partial (concatenate 'string partial (string ch))))))))))
             (send-remote (text)
               (let ((bytes (map '(vector (unsigned-byte 8)) (lambda (ch) (logand (char-code ch) 255))
                                 (concatenate 'string text (string #\Newline)))))
                 (funcall (%kiln-c "CHAN-WRITE") (second remote) bytes)))
             (redraw ()
               (glass:fb-fill fb paper)
               (let* ((w (- (glass:fb-width fb) (* 2 margin)))
                      (rows (loop for l in lines append (or (%kiln-wrap l w size font) (list ""))))
                      (in-rows (or (%kiln-wrap (concatenate 'string (prompt) input) w size font) (list "")))
                      (fit (max 1 (floor (- (glass:fb-height fb) (* 2 margin)) lh)))
                      (shown (last (append rows in-rows) fit))
                      (y margin) (nshown (length shown)) (ninput (length in-rows)))
                 (loop for r in shown for k from 0
                       do (glass:fb-text fb margin y r :size size :color (if (>= k (- nshown ninput)) ink dim)
                                         :font font)
                          (incf y lh))
                 ;; the caret after the input's last row
                 (let ((last-row (car (last in-rows))))
                   (glass:fb-rect fb (+ margin 1 (glass:text-width last-row :size size :font font))
                                  (- y lh -2) 2 (- lh 3) caret))))
             (enter ()
               (when remote
                 (add (concatenate 'string "$ " input))
                 (if (string= input "~.")
                     (progn (ignore-errors (funcall (%kiln-c "DISCONNECT") (first remote)))
                            (add "[disconnected]") (setf remote nil))
                     (handler-case (send-remote input)
                       (error (c) (add (format nil "[~A]" c)) (setf remote nil))))
                 (setf input "")
                 (return-from enter))
               (let ((all (concatenate 'string pending input)))
                 (add (concatenate 'string (prompt) input))
                 (if (%kiln-balanced-p all)
                     (progn
                       (push all history) (setf hpos -1 pending "" input "")
                       (dolist (l (let ((*kiln-terminal-takeover* #'take-over))
                                    (%kiln-terminal-eval all)))
                         (add l)))
                     (setf pending (concatenate 'string all (string #\Newline)) input ""))))
             (key (ks)
               (let ((ch (%kiln-keysym-char ks)))
                 (cond (super nil)                          ; a Command key: the host's or an app's, not text
                       ((and ctrl (member ks '(#x63 #x43)))  ; C-c: the line is abandoned
                        (add (concatenate 'string (prompt) input "^C"))
                        (setf input "" pending "" hpos -1))
                       ((and ctrl (member ks '(#x75 #x55))) (setf input ""))    ; C-u: the line is cleared
                       ((and ctrl (member ks '(#x6c #x4c))) (setf lines '()))   ; C-l: the screen is
                       (ctrl nil)
                       ((= ks #xff08)                       ; BackSpace
                        (when (plusp (length input)) (setf input (subseq input 0 (1- (length input))))))
                       ((= ks #xff52)                       ; Up: the previous entry
                        (when (< (1+ hpos) (length history))
                          (incf hpos) (setf input (nth hpos history))))
                       ((= ks #xff54)                       ; Down
                        (if (plusp hpos)
                            (progn (decf hpos) (setf input (nth hpos history)))
                            (setf hpos -1 input "")))
                       ((eql ch #\Newline) (enter))
                       (ch (setf input (concatenate 'string input (string ch))))))
               (setf dirty t)))
      (values (lambda (down ks)
                (cond ((member ks '(#xffe3 #xffe4)) (setf ctrl down))        ; Control L/R
                      ((member ks '(#xffeb #xffec)) (setf super down))       ; Super L/R: a Mac's Command
                      (down (key ks))))
              nil
              (lambda () (when remote (take-remote)) (when dirty (setf dirty nil) (redraw) t))
              (lambda () (format nil "~{~a~%~}" (append lines (list input))))
              (lambda () (when remote (ignore-errors (funcall (%kiln-c "DISCONNECT") (first remote)))))
              ;; RESIZABLE: the lines are laid out from the framebuffer's size on every redraw
              (lambda (w h) (glass:fb-resize fb w h paper) (setf dirty t))
              t))))                       ; it takes typing

;; THE FRAME QUEUE: steps that run one per frame, after the frame before them has been shown.  A
;; step that changes the screen (a button's highlight, a key typed into the Terminal) is drawn
;; before the next step runs, so an action that blocks -- an ssh -- starts only once its own
;; press is on the screen.  The loop runs one step per iteration, after desk-tick presents.
(defvar *kiln-frame-queue* nil "Thunks to run, one per frame, after that frame is presented.")
(defvar *kiln-present-changes* nil
  "Shows what has changed on the desk now (set by kiln-app-main: it knows the screen's scaling).")

(defvar *kiln-frame-hooks* nil
  "Functions run once per frame, after the desk's: a platform's bridge polls its events here
   (ios-swift.lisp's SWIFT-PUMP).  A hook that signals is reported and dropped, not run again.")

(defun %kiln-run-frame-hooks ()
  (dolist (f *kiln-frame-hooks*)
    (handler-case (funcall f)
      (serious-condition (e) (format t "~&frame hook ~A: ~A~%" f e)))))

(defun %kiln-run-queued-frame ()
  (let ((next (pop *kiln-frame-queue*)))
    (when next (funcall next))))

(defun %kiln-show-i420 (fb k x0 y0 x y w h)
  "Show what changed of a Y'CbCr desk (glass :I420 framebuffer FB): rectangle (X,Y,W,H), at screen
   offset (X0,Y0), magnified K.  Here, the Zero's: pseudo-syscall 1007 hands the planes to a
   display that scans them out as they are (the Pi's HVS), the whole of them.  A platform whose
   screen is X8R8G8B8 converts (t420-desk.lisp's, loaded after this)."
  (declare (ignore k x0 y0 x y w h))
  (%kiln-sys 1007 fb 0 0))

(defun %kiln-big (dw dh k mag)
  "The magnified copy an X8R8G8B8 desk is shown from at MAG > 1, DW x DH points K times over;
   NIL at 1x, and for a Y'CbCr desk, which %KILN-SHOW-I420 magnifies as it converts."
  (and (/= mag 1) (eq glass:*default-fb-format* :xrgb)
       (glass:make-framebuffer (* dw k) (* dh k) glass:+black+ :xrgb)))

(defun %kiln-blit-region (big k x0 y0 x y w h)
  "Show desk rectangle (X,Y,W,H), already magnified by K into BIG, at screen offset (X0,Y0):
   pseudo-syscall 1005 reads the block in place, BIG's row length as its stride."
  (let* ((bw (glass:fb-width big))
         (px (glass:fb-pixels big)) (bpp (%kiln-px-bytes px))
         (base (+ (modus-int::%gc-word-of px (modus-int::%conv-addr #x100050A0)) 7))
         (addr (+ base (* bpp (+ (* y k bw) (* x k))))))
    (%kiln-sys 1005 addr (+ (* w k) (* (* h k) 65536))
               (+ (+ x0 (* x k)) (* (+ y0 (* y k)) 65536)) bw bpp)))

;;; ---- the phone's files: Documents, and the document picker (host/ios/swift/Files.swift) ----------

(defun %kiln-swift (name &rest args)
  "Call the Swift function NAME (kiln-swift's SWIFT-CALL), or answer NIL where the image has no Swift
   bridge or the host no such function (the Mac's modus-mac, the Zero)."
  (let ((call (and (find-package "KILN-SWIFT") (find-symbol "SWIFT-CALL" "KILN-SWIFT"))))
    (and call (fboundp call) (ignore-errors (apply call name args)))))

(defun %kiln-swift-text (name text &rest more)
  "Call NAME with TEXT's UTF-8 bytes (the vector, which the call addresses itself, and its length) then MORE."
  (let ((octets (find-symbol "%OCTETS" "KILN-SWIFT")))
    (when octets
      (let ((b (funcall octets text)))
        (apply #'%kiln-swift name b (length b) more)))))

(defun %kiln-documents-dir ()
  "The app's Documents folder, ending in /, which the Files app shows as On My iPhone > the app
   (Info.plist's UIFileSharingEnabled): or NIL without the Swift side."
  (let* ((buf (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
         (n (and (find-package "KILN-SWIFT") (%kiln-swift "files_documents" buf 1024))))
    (when (and n (< 0 n 1024))
      (let ((s (map 'string #'code-char (subseq buf 0 n))))
        (if (char= (char s (1- (length s))) #\/) s (concatenate 'string s "/"))))))

;;; MEDIA'S PLACES, on a computer with a person's home (the Mac; vessel's boot sets *KILN-HOME-PLACES*): at the
;;; root of Media's folder, their Music, Movies and Downloads, their home, and every folder they have chosen with
;;; + -- which on a Mac chooses a folder to open where it is (and keeps it as a place) rather than copying files in.
;;; The phone has none: its sandbox holds only the app's own folder, and its + copies in.

(defvar *kiln-home-places* nil "True where Media should offer the person's own folders (a Mac).")

(defun %kiln-places-file ()
  (let ((d (%kiln-documents-dir))) (and d (concatenate 'string d "media-places"))))

(defun %kiln-chosen-places ()
  "The folders chosen with Media's +, as directories, those that are still there."
  (let ((f (%kiln-places-file)))
    (when (and f (probe-file f))
      (with-open-file (in f)
        (loop for line = (read-line in nil) while line
              for d = (and (plusp (length line)) (uiop:directory-exists-p line))
              when d collect d)))))

(defun %kiln-remember-place (dir)
  (let ((f (%kiln-places-file)) (name (namestring dir)))
    (when (and f (not (member name (mapcar #'namestring (%kiln-chosen-places)) :test #'string=)))
      (with-open-file (o f :direction :output :if-exists :append :if-does-not-exist :create)
        (write-line name o)))))

(defun %kiln-media-places ()
  "(label . directory) for each of Media's places: the person's Music, Movies, Downloads and home, then what
   they chose."
  (let ((home (user-homedir-pathname)))
    (append (loop for (label sub) in '(("Music" "Music/") ("Movies" "Movies/") ("Downloads" "Downloads/"))
                  for d = (uiop:directory-exists-p (merge-pathnames sub home))
                  when d collect (cons label d))
            (list (cons "Home" home))
            (loop for d in (%kiln-chosen-places)
                  collect (cons (car (last (pathname-directory d))) d)))))

(defun %kiln-set-places (lib)
  (funcall (fdefinition (list 'setf (find-symbol "LIBRARY-PLACES" "WARP-MEDIA"))) (%kiln-media-places) lib))

(defun %kiln-choose-folder ()
  "Media's + on a Mac: the folder chooser; the folder chosen is opened where it is, and kept as a place."
  (let ((h (%kiln-swift "files_choose_folder")))
    (when (and h (plusp h))
      (funcall (find-symbol "ON-EVENT" "KILN-SWIFT") :folder h
               (lambda (path h)
                 (declare (ignore h))
                 (let ((lib glass.desk::*media-library*) (dir (uiop:directory-exists-p path)))
                   (when (and lib dir)
                     (%kiln-remember-place dir)
                     (%kiln-set-places lib)
                     (funcall (find-symbol "LIBRARY-OPEN" "WARP-MEDIA") lib dir))))))))

(defun %kiln-open-with (what desk)
  "A file or folder opened with the app (Files' Open In, a share sheet's Copy To), or a modus:// link: Media comes
   forward, a folder is opened in it, and a file's folder is opened there and the file played if Media plays it.
   The phone's half of what the Mac's desk does (kiln's boot/mac-desk.lisp)."
  (format t "~&kiln: opened ~A~%" what)
  (let* ((sym (find-symbol "*MEDIA-LIBRARY*" "GLASS.DESK"))
         (lib (and sym (boundp sym) (symbol-value sym))))
    (when (and lib (plusp (length what)) (char= (char what 0) #\/))
      ;; the tab that shows it -- Pictures, Documents, Music -- where glass's Media has MEDIA-SHOW
      (let ((show (find-symbol "MEDIA-SHOW" "GLASS.DESK")))
        (when (and show (fboundp show) (not (uiop:directory-exists-p what)))
          (ignore-errors (funcall show what))))
      ;; Media in front: the phone's opens it beside Actions; a desk with a window manager (the
      ;; PC's, where Files opens things here) raises the one it has
      (cond ((%wm-desk-p desk) (%kiln-desk-front desk "Media"))
            ((fboundp '%kiln-actions-app) (%kiln-desk-open desk "Media")))
      (let ((dir (uiop:directory-exists-p what)))
        (cond (dir (funcall (find-symbol "LIBRARY-OPEN" "WARP-MEDIA") lib dir))
              ((probe-file what)
               (funcall (find-symbol "LIBRARY-OPEN" "WARP-MEDIA") lib (directory-namestring what))
               (when (funcall (find-symbol "PLAYABLE-P" "WARP-MEDIA") what)
                 (funcall (find-symbol "PLAY-PATH" "WARP-MEDIA")
                          (funcall (find-symbol "LIBRARY-PLAYER" "WARP-MEDIA") lib) (probe-file what)))))))))

(defun %kiln-media-dir (bundle)
  "Where Media plays from: Documents/media/, which the Files app shows as On My iPhone > the app >
   media, and where the + picker puts what it brings in (iCloud Drive and the rest); the bundle's
   sample media are copied into its Samples folder the first time (a marker file remembers, so
   Samples deleted stay deleted).  Without the Swift side, the bundle's own media/ folder."
  (let ((docs (%kiln-documents-dir)))
    (if (null docs)
        (concatenate 'string bundle "media/")
        (let* ((root (concatenate 'string docs "media/"))
               (marker (concatenate 'string root ".kiln-seeded")))
          (ignore-errors (ensure-directories-exist root))
          (unless (probe-file marker)
            (let ((octets (find-symbol "%OCTETS" "KILN-SWIFT")))
              (let ((src (funcall octets (concatenate 'string bundle "media")))
                    (dst (funcall octets (concatenate 'string root "Samples"))))
                (%kiln-swift "files_copy" src (length src) dst (length dst))))
            (ignore-errors (with-open-file (o marker :direction :output :if-exists :supersede)
                             (write-line "seeded" o))))
          root))))

;;; GENERATIONAL GC FOR THE PHONE'S WORLD (modus docs/generational-gc.md).  The world core is
;;; ~280 MB that survives every collection, and every region-0 collection copied all of it: a
;;; film's pictures are shared arrays in the lock arena, which only a region-0 collection gives
;;; back, so playing one collected ~20 times a second at ~30 ms a time (Mac; more on the phone),
;;; and with the 64 MB worker regions carved region 0 had ~60 MB over its live data and starved.
;;; Tenured, the world is an OLD space collections scan by card and never copy (~2 ms each).
;;; FIRST A THREAD, so the regions and the lock arena are carved: region 0 cannot be carved once
;;; it has an old space.  NO PROMOTION: a major collection copies the old space into a young
;;; semispace, and the world (280 MB) does not fit in one (half of region 0's ~340 MB) -- so the
;;; world stays old for good and only what the desk makes since boot is ever copied.
;;; KILN_GC=plain leaves the plain collector.
(defun %kiln-gen-gc-start ()
  (cond ((not (fboundp 'gc-tenure)) nil)
        ((equal (modus-int::%cli-getenv "KILN_GC") "plain") (format t "~&kiln: gc plain~%") nil)
        ((ignore-errors (modus-int::%gc-old-space-p)) nil)
        (t (handler-case
               (progn
                 (sb-thread:join-thread (sb-thread:make-thread (lambda () nil) :name "kiln-carve"))
                 (let ((r (gc-tenure :promote nil)))
                   (format t "~&kiln: gc generational, old ~D MB, young 2 x ~D MB~%"
                           (floor (- (second r) (first r)) #x100000) (floor (third r) #x100000))
                   r))
             (error (e) (format t "~&kiln: gc tenure failed: ~A~%" e) nil)))))

;;; THE SCREEN'S LAYOUT, at start and whenever the phone turns: (Y0 X0 DW DH) -- where the desk's
;;; top-left device pixel is, and its size in desk pixels (K device pixels each).  PORTRAIT keeps
;;; TOP points for the status bar and BOTTOM (20) for the home indicator, the desk centred across;
;;; a laptop has neither (t420-desk.lisp: :top 0 :bottom 0).
;;; LANDSCAPE has no status bar, and the Dynamic Island and the home indicator are on the sides and
;;; the bottom: the desk goes inside the safe area (pseudo-syscall 1001, 3..6: its insets in pixels).
(defvar *kiln-safe-area* nil
  "True where pseudo-syscall 1001 answers 3..6 with the safe area's insets (iOS: src/ios.lisp).
   Elsewhere it answers something else for them -- the Zero, 1 -- and the layout is portrait's.")

(defun %kiln-move-kind (e)
  "What a run of events E must share to coalesce into its last, or NIL if E never does: a finger's
   move (type 2), or a Mac's pointer (type 12) with the same buttons held and no wheel step."
  (let ((type (logand (floor e 1099511627776) #xFF)))
    (cond ((= (floor e 1099511627776) 2) 2)
          ((= type 12)
           (let ((mask (logand (ash e -48) #xFF)))
             (and (zerop (logand mask #xF8)) (+ 1200 mask)))))))

(defun %kiln-layout (sw sh k top &optional full (bottom 20))
  (when full                                       ; over the whole screen: no margins at all
    (return-from %kiln-layout (list 0 0 (floor sw k) (floor sh k))))
  (flet ((inset (i) (and *kiln-safe-area*
                         (let ((v (%kiln-sys 1001 i 0 0))) (if (and (integerp v) (>= v 0)) v nil)))))
    (let ((st (inset 3)) (sl (inset 4)) (sb (inset 5)) (sr (inset 6)))
      (if (and (> sw sh) st sl sb sr)
          (let* ((uw (- sw sl sr)) (dw (floor uw k)) (dh (floor (- sh st sb) k)))
            (list st (+ sl (floor (- uw (* dw k)) 2)) dw dh))
          (let* ((y0 (* top k)) (dw (floor sw k)) (dh (floor (- sh y0 (* bottom k)) k)))
            (list y0 (floor (- sw (* dw k)) 2) dw dh))))))

(defun %kiln-apply-desk-size (desk sw sh dw dh)
  "The desk is now DW x DH desk pixels on a SW x SH screen: clear the screen, resize the window
   manager's (it lays its windows out again), and show all of it."
  (%kiln-sys 1002 0 (+ sw (* sh 65536)) #x1E2530)
  (if (%wm-desk-p desk)
      (%wm-call "WM-RESIZE-SCREEN" desk dw dh)
      (glass:fb-resize (%kiln-desk-fb desk) dw dh))
  (glass:fb-mark-frame (%kiln-desk-fb desk) :full)
  (when *kiln-present-changes* (funcall *kiln-present-changes*))
  (%kiln-sys 1003 0 0 0))

(defun kiln-app-main (&key autoplay (top 60) (bottom 20) (media t) media-dir)
  "The app: a glass desk (glass/desk) on the phone's screen -- windows dragged by their title
   bars, a root menu on the background -- with the Actions window open (the media player
   without it).  AUTOPLAY, a file name in
   the bundle's media folder, starts playing once the first picture is up (kiln ios
   --autoplay=FILE) -- for trying a build without touching it.  MEDIA NIL leaves out the
   player and its codecs (warp, reel, reed, cassette) and opens the Clock instead: the
   Zero's bare-metal image has no files to play and installs the desk over the network.
   Pointer events of type 5 move the pointer with no button down -- a mouse hovers, a
   finger cannot.  MEDIA-DIR: Media's folder, where the platform has one of its own (the PC desk's
   data volume) rather than the bundle's."
  (let* ((sw (%kiln-sys 1001 0 0 0))
         (sh (%kiln-sys 1001 1 0 0))
         (dir (or (%kiln-bundle-dir) "./"))
         ;; MEDIA'S FOLDER is the phone's Documents (Files: On My iPhone > the app), not the bundle
         (mdir (cond (media-dir) (media (%kiln-media-dir dir)) (t (concatenate 'string dir "media/"))))
         ;; THE SCREEN IS IN DEVICE PIXELS and the desk is laid out in desktop pixels, so glass
         ;; magnifies it, at the screen's own scale (3 on this phone): ONE DESK PIXEL IS ONE
         ;; POINT, and 16-pixel text is iOS's 16-point text.  At 2x it was two-thirds of that
         ;; and read as tiny.  Touches divide by the same K.
         (k (max 1 (%kiln-sys 1001 2 0 0)))
         ;; HIDPI: the desk is laid out in POINTS (DW x DH below) and drawn in the screen's own
         ;; pixels -- glass.wm's density (WM-SET-DENSITY) -- so what knows about density (a page, a
         ;; picture, a film) is sharp, and what does not is magnified by the window manager, as the
         ;; whole desk used to be.  KILN_HIDPI=0: the whole desk magnified K times, as before.
         (hidpi (and (%wm-sym "WM-SET-DENSITY") (> k 1)
                     (not (equal (ignore-errors (modus-int::%cli-getenv "KILN_HIDPI")) "0"))))
         (dens (if hidpi k 1))            ; desk pixels to a point
         (mag (if hidpi 1 k))             ; screen pixels to a desk pixel
         (lay (%kiln-layout sw sh k top nil bottom))
         (y0 (first lay)) (x0 (second lay)) (dw (third lay)) (dh (fourth lay))
         (big (progn (setq *kiln-desk-place* (list mag x0 y0)) (%kiln-big dw dh k mag)))
         ;; SOUND: a mixer whose clock is this loop (see %KILN-PUMP-AUDIO), and a
         ;; speaker at its rate.  No speaker, no mixer -- the player then paces the
         ;; picture by the wall clock, as it did before there was sound.
         (speaker (zerop (%kiln-sys 1010 +kiln-rate+ 0 0)))
         (mixer (and speaker (glass:make-mixer :rate +kiln-rate+)))
         (sink (and mixer (glass:mixer-subscribe mixer :name "speaker" :rate +kiln-rate+)))
         ;; warp is looked up when media is on: the iOS world may not carry it.  Its player lists
         ;; audio only now (a phone watching the DESKTOP over WebRTC cannot afford a video stream beside
         ;; it); here the films are on the phone itself, so their containers go back on, as the Zero's do
         (_ (when media
              (let ((ext (find-symbol "*EXTENSIONS*" "WARP-MEDIA")))
                (setf (symbol-value ext)
                      (remove-duplicates (append '("webm" "mkv" "mp4" "m4v" "mov" "mpg" "mpeg" "ts")
                                                 (symbol-value ext))
                                         :test #'string=)))))
         (lib (and media (funcall (find-symbol "MAKE-LIBRARY" "WARP-MEDIA")
                                  :root mdir :mixer mixer)))
         (desk (%kiln-make-desk (glass:make-framebuffer (* dw dens) (* dh dens)))))
    (declare (ignorable _))
    ;; NOW PLAYING: Media's player shown where the system shows what plays, and driven by the media keys
    ;; (vessel's now-playing.lisp, where the world has it)
    (when (and lib *kiln-home-places* (find-symbol "LIBRARY-PLACES" "WARP-MEDIA"))
      (%kiln-set-places lib))
    (let ((follow (and (find-package "KILN-MEDIA") (find-symbol "FOLLOW-PLAYER" "KILN-MEDIA"))))
      (when (and lib follow (fboundp follow))
        (funcall follow (funcall (find-symbol "LIBRARY-PLAYER" "WARP-MEDIA") lib))))
    (setf *kiln-desk* desk)
    (when hidpi
      ;; the window manager's chrome and units in points at this density; a screen this many
      ;; pixels across is not an RFB client's to refuse (*SCREEN-MAX*)
      (%wm-call "WM-SET-DENSITY" desk dens)
      (setf (symbol-value (%wm-sym "*WM-SCALE*")) (* *kiln-wm-scale* dens))
      (let ((mx (%wm-sym "*SCREEN-MAX*"))) (when mx (setf (symbol-value mx) 8192))))
    ;; a window's copy box puts its text on the host's clipboard (the iPhone's pasteboard)
    (when (fboundp '%kiln-copy-text)
      (setf glass.desk:*desk-copy* (symbol-function '%kiln-copy-text)))
    (format t "~&kiln: ~Dx~D screen, desk ~Dx~D at ~Dx, media from ~A~%" sw sh dw dh k mdir)
    (%kiln-sys 1002 0 (+ sw (* sh 65536)) #x1E2530)
    ;; TOUCH-SIZED CHROME: a 34-point title bar to drag by, 44-point menu rows (iOS's
    ;; minimum touch target), 16-point labels
    (unless (%wm-desk-p desk)
      (setf glass.desk:*title-h* 34 glass.desk:*menu-item-h* 44 glass.desk:*menu-w* 220
            glass.desk:*font-size* 16))
    ;; the media and notes windows take the width of the phone
    ;; FIVE values, then NIL: warp's MAKE-MEDIA-WINDOW answers the WM surface contract, whose
    ;; sixth value is its CONSUMER -- and the desk reads an app's sixth value as TEXT-P, so the
    ;; player counted as a text window and raised the keyboard at launch.
    ;; MEDIA is glass's, as the served desktop's: tabs for Music (warp's player, over this library),
    ;; Stations (internet radio through spool, on this mixer), Pictures and Documents -- or warp's
    ;; player alone where the image has no glass Media.
    (when media
      (let ((glass-media (find-symbol "MEDIA-APP" "GLASS.DESK")))
        (if (and glass-media (fboundp glass-media))
            (progn
              (setf glass.desk::*media-library* lib
                    glass.desk::*media-mixer* mixer
                    glass.desk::*media-root* mdir)
              ;; THE + at the end of Media's tabs: the system's document picker, iCloud Drive and
              ;; every other provider, its picks copied into the folder Media is showing
              (let ((import (find-symbol "*MEDIA-IMPORT*" "GLASS.DESK")))
                (when (and import (%kiln-documents-dir))
                  (setf (symbol-value import)
                        (if *kiln-home-places*
                            #'%kiln-choose-folder
                        (lambda ()
                          (let ((lib glass.desk::*media-library*))
                            (%kiln-swift-text "files_pick"
                                              (namestring
                                               (if lib
                                                   (funcall (find-symbol "LIBRARY-FOLDER" "WARP-MEDIA") lib)
                                                   mdir)))))))))
              (%kiln-desk-register-app desk "Media"
                                       (lambda (fb)
                                         ;; EVERY value: its RESIZE-FN (the rack widens it when the phone
                                         ;; turns), DRAG-P (in THEATER a swipe is the rack's) and its tenth,
                                         ;; FULLSCREEN-P (in THEATER it is shown over the whole screen)
                                         (values-list (multiple-value-list (funcall glass-media fb))))
                                       :width dw :height (min dh 560) :format *kiln-media-format*))
            (%kiln-desk-register-app desk "Media"
                                     (lambda (fb)
                                       ;; warp's sixth value is its consumer: resizing is the
                                       ;; framebuffer, then RESYNC (it lays out from the framebuffer)
                                       (multiple-value-bind (on-key on-pointer dirty-p copy-p close-fn consumer)
                                           (funcall (find-symbol "MAKE-MEDIA-WINDOW" "WARP-MEDIA-GLASS") fb lib)
                                         (values on-key on-pointer dirty-p copy-p close-fn
                                                 (lambda (w h)
                                                   (glass:fb-resize fb w h #x0c0e12)
                                                   (let ((resync (find-symbol "RESYNC" "WARP")))
                                                     (when (and resync consumer) (funcall resync consumer)))))))
                                     :width dw :height 440 :format *kiln-media-format*))))
    (%kiln-desk-register-app desk "Clock" #'%kiln-clock-app :width 260 :height 110)
    (%kiln-desk-register-app desk "Activity" #'%kiln-activity-app :width (min dw 460) :height (min dh 500))
    ;; THE STATION CLOCK (glass desk-apps): its second hand sweeps every frame -- a stutter in this
    ;; loop shows in it
    (let ((app (find-symbol "STATION-CLOCK-APP" "GLASS.DESK")))
      (when (and app (fboundp app))
        (%kiln-desk-register-app desk "Station Clock"
                                 (lambda (fb)
                                   (funcall app fb :zone (and (boundp '*kiln-time-zone*)
                                                              (symbol-value '*kiln-time-zone*))))
                                 :width 300 :height 300 :density-aware t)))
    (%kiln-desk-register-app desk "Notes" #'%kiln-notes-app
                                  :width (if media dw (min dw 420)) :height 300)
    ;; PAINT, glass's own (desk-apps), as the served desktop has it: a finger draws
    (let ((app (find-symbol "PAINT-APP" "GLASS.DESK")))
      (when (and app (fboundp app))
        (%kiln-desk-register-app desk "Paint" (symbol-function app) :width dw :height (min dh 420))))
    ;; the terminal-emulating Terminal (zero-term.lisp: glass/term + quill) where the image has it
    (%kiln-desk-register-app desk "Terminal"
                                  (if (fboundp '%kiln-vt-terminal-app)
                                      (symbol-function '%kiln-vt-terminal-app)
                                      #'%kiln-terminal-app)
                                  :width (min dw 600) :height 320)
    ;; the board's serial console, dmesg style, with a line to type into (zero-console.lisp)
    (when (and (fboundp 'kiln-console-available-p) (funcall 'kiln-console-available-p))
      (%kiln-desk-register-app desk "Console" (symbol-function '%kiln-console-app)
                                    :width (min dw 600) :height 320))
    ;; THE ACTIONS window (actions.lisp, when it is loaded): a grid of buttons, each typing a form into a Terminal
    (when (fboundp '%kiln-actions-app)
      (%kiln-desk-register-app desk "Actions" (symbol-function '%kiln-actions-app)
                                    :width (min dw 300) :height 220))
;; SPEAK AND LISTEN (glass/voice-apps), where the image has them: the desk's voice and ear by hand, over
    ;; whatever voice and ear glass has -- the session's chord and stave, or the phone's own (speech.lisp)
    (let ((speak (find-symbol "SPEAK-APP" "GLASS.DESK")) (listen (find-symbol "LISTEN-APP" "GLASS.DESK")))
      (when (and speak (fboundp speak))
        (%kiln-desk-register-app desk "Speak" (symbol-function speak) :width (min dw 400) :height 300))
      (when (and listen (fboundp listen))
        (%kiln-desk-register-app desk "Listen" (symbol-function listen) :width (min dw 400) :height 320)))
    ;; THE MIXER (glass/mixer-desk), where the image has it: what is playing into the speaker, each thing's
    ;; level, mute and gain, and who reads the mix -- this loop's mixer, the one the speaker hears
    (let ((app (find-symbol "MIXER-APP" "GLASS.DESK")))
      (when (and app (fboundp app))
        (%kiln-desk-register-app desk "Mixer" (lambda (fb) (funcall app fb mixer))
                                      :width (min dw 420) :height 360)))
    ;; THE STORYBOOK of the native components (ios-storybook.lisp), where the image has it: not a window -- its
    ;; views are the platform's own, over the desk -- so a menu action
    (when (find-package "KILN-STORYBOOK")
      (%kiln-desk-register-action desk "Storybook"
                                       (lambda () (funcall (find-symbol "STORYBOOK" "KILN-STORYBOOK")))))
    ;; BITCHAT (chirp/app), where the image has it: a chat with phones nearby over Bluetooth, in native screens
    ;; over the desk -- like the storybook, a menu action
    (when (find-package "CHIRP-APP")
      (%kiln-desk-register-action desk "Bitchat"
                                       (lambda () (funcall (find-symbol "OPEN-CHAT" "CHIRP-APP")))))
    ;; WEB (browser.lisp), where the image has it: loom, the browser over weft
    (let ((app (and (find-package "KILN-BROWSER") (find-symbol "BROWSER-APP" "KILN-BROWSER"))))
      (when (and app (fboundp app))
        (%kiln-desk-register-app desk "Web" (symbol-function app) :width dw :height (min dh 680))))
    ;; PODCASTS (spool/desk), where the image has it: subscriptions, episodes and the player, in a
    ;; plain glass window; it plays into the desk's mixer where there is one
    (let ((app (and (find-package "SPOOL.DESK") (find-symbol "PODCASTS-APP" "SPOOL.DESK"))))
      (when (and app (fboundp app))
        (%kiln-desk-register-app desk "Podcasts" (symbol-function app) :width (min dw 640) :height (min dh 560))))
    ;; FILES (files.lisp), where the image has it: warren, the column file browser, over Documents/
    (let ((app (and (find-package "KILN-FILES") (find-symbol "FILES-APP" "KILN-FILES"))))
      (when (and app (fboundp app))
        (%kiln-desk-register-app desk "Files" (symbol-function app) :width dw :height (min dh 560))))
    ;; OPERANDI (operandi.lisp), where the image has it: the agent's chat in a window, the phone's own input
    (let ((app (and (find-package "KILN-OPERANDI") (find-symbol "OPERANDI-APP" "KILN-OPERANDI"))))
      (when (and app (fboundp app))
        (%kiln-desk-register-app desk "Operandi" (symbol-function app) :width dw :height (min dh 640))))
    ;; the platform's own windows
    (setq *kiln-desk-size* (cons dw dh))
    (dolist (f *kiln-desk-setup-hooks*)
      (handler-case (funcall f desk dw dh)
        (serious-condition (e) (format t "~&desk setup hook ~A: ~A~%" f e))))
    ;; THE KEYBOARD follows the focus: the desk raises the phone's keyboard (pseudo-syscall 1006)
    ;; when a window that takes text is opened or tapped into, and puts it away when you tap
    ;; elsewhere; what is typed arrives as key events below
    (%kiln-desk-keyboard desk (lambda (on) (%kiln-sys 1006 (if on 1 0) 0 0)))
    ;; THE FIRST WINDOWS: the platform's (*KILN-DESK-FIRST-WINDOWS*), else Actions, where the image has
    ;; it (a phone's first look is what it can do); else the media player, else the Clock.  An autoplay
    ;; opens the player too, below.
    (dolist (spec (or *kiln-desk-first-windows*
                      (list (cond ((fboundp '%kiln-actions-app) "Actions") (media "Media") (t "Clock")))))
      (%kiln-desk-open-at desk spec))
    (format t "~&kiln: ~:[no speaker~;speaker at ~D Hz~]~%" speaker +kiln-rate+)
    (when lib (setf *kiln-stats-player* (funcall (find-symbol "LIBRARY-PLAYER" "WARP-MEDIA") lib)))
    (when (%kiln-stats-on-p)
      ;; master's player has no worker stats (they were the modus-threads branch's): ask, don't assume
      (let ((s (find-symbol "*WORKER-STATS*" "WARP-MEDIA"))) (when s (setf (symbol-value s) t))))
    (%kiln-stats-init)
    (%kiln-tap-start)
    (%kiln-gen-gc-start)
    ;; KILN_AUTOPLAY=FILE: play one of the films at launch (devicectl / simctl pass it), as :AUTOPLAY does
    (let ((a (modus-int::%cli-getenv "KILN_AUTOPLAY")))
      (when (and a (> (length a) 0) (not autoplay)) (setq autoplay a)))
    ;; WHAT IS OPENED WITH THE APP (an OPENED event from the host), to Media -- unless the host's own desk already
    ;; listens for it, as the Mac's does
    (let ((on (find-symbol "ON-EVENT" "KILN-SWIFT")) (handlers (find-symbol "*HANDLERS*" "KILN-SWIFT")))
      (when (and media on handlers (boundp handlers)
                 (not (gethash (list :opened 0) (symbol-value handlers))))
        (funcall on :opened 0 (lambda (what h) (declare (ignore h)) (%kiln-open-with what desk)))))
    (when (and media autoplay)
      (let ((path (concatenate 'string dir "media/" autoplay)))
        (if (probe-file path)
            (progn (format t "~&kiln: autoplay ~A~%" autoplay)
                   (when (fboundp '%kiln-actions-app) (%kiln-desk-open desk "Media"))
                   (funcall (find-symbol "PLAY-PATH" "WARP-MEDIA")
                            (funcall (find-symbol "LIBRARY-PLAYER" "WARP-MEDIA") lib) path))
            (format t "~&kiln: autoplay ~A: no such file~%" autoplay))))
    (when media
      (format t "~&kiln: ~D track~:P~%"
              (length (funcall (find-symbol "FOLDER-TRACKS" "WARP-MEDIA") mdir))))
    ;; THE UI SYNC: what has changed is shown now.  A Return is handled only after this, so a line
    ;; is drawn before it is evaluated (a form may block for a long time), and pasted text, which
    ;; arrives as keys, shows before its newline runs.
    (setf *kiln-present-changes*
          (lambda ()
            (multiple-value-bind (changed x y w h) (%kiln-desk-tick desk)
              (when changed
                (if (eq (glass:fb-format (%kiln-desk-fb desk)) :xrgb)
                    (progn
                      (if (= mag 1)
                          (%kiln-blit-region (%kiln-desk-fb desk) 1 x0 y0 x y w h)
                          (progn
                            (glass:fb-blit-scaled-region big (%kiln-desk-fb desk) mag x y w h)
                            (%kiln-blit-region big mag x0 y0 x y w h)))
                      (%kiln-sys 1003 0 0 0))
                    (%kiln-show-i420 (%kiln-desk-fb desk) mag x0 y0 x y w h))))))
    ;; A tap or a repaint that signals is logged and dropped: one bad gesture
    ;; must not take the app down (an error out of here ends the process).
    (let ((vsync (and (not (fboundp '%kiln-frame-wait)) (>= (%kiln-sys 1008 34 0 0) 0)))
          (held nil)
          (buttons 0)                     ; what the last Mac pointer event delivered held
          ;; A frame before the next event: set after a pointer move (see the type 12 case)
          (frame-next nil)
          (full nil))                     ; the desk is over the whole screen, for a unit that asked
    (format t "~&kiln: frames paced by ~:[a sleep~;the display~]~%" vsync)
    ;; which decoder Media's films go to: the platform's (native-video.lisp, where it loaded), or reel alone
    (let ((s (find-symbol "*NATIVE-VIDEO-DECODER*" "CASSETTE")))
      (when (and media s (boundp s))
        (format t "~&kiln: video in ~:[reel~;the platform's decoder, reel where it declines~]~%" (symbol-value s))))
    (loop
     (handler-case
      (let ((e (if (shiftf frame-next nil) 0 (or (shiftf held nil) (%kiln-sys 1004 0 0 0)))))
        ;; MOVES COALESCE: of a run of finger moves waiting together only the last matters -- a
        ;; drag recomposited the window for every one, and a 120 Hz touch screen reports two or
        ;; more a frame.  The first event that is not a move is held for the next pass.
        ;; A Mac's pointer (type 12) coalesces the same way while its buttons stay as they are: a
        ;; press or release is delivered where it happened (it is not a move: its buttons differ
        ;; from the last event's), and a wheel step (its bits are each a step) is never merged away.
        (let ((kind (%kiln-move-kind e)))
          (when (and kind (or (= kind 2) (= kind (+ 1200 buttons))))
            (loop (let ((n (%kiln-sys 1004 0 0 0)))
                    (cond ((zerop n) (return))
                          ((eql (%kiln-move-kind n) kind) (setq e n))
                          (t (setq held n) (return)))))))
        (if (zerop e)
            (let ((t0 (get-internal-real-time))
                  (queued (and *kiln-stats* mixer (%kiln-sys 1012 0 0 0)))
                  (tp 0))
              ;; FULL SCREEN: a unit filling a turned screen asks for all of it (Media's theater):
              ;; the desk goes over the safe area's margins, and comes back inside them after
              (when (and (%wm-desk-p desk) (%wm-sym "WM-WANTS-FULLSCREEN"))
                (let ((want (and (%wm-call "WM-WANTS-FULLSCREEN" desk) t)))
                  (unless (eq want full)
                    (setq full want)
                    (let ((lay (%kiln-layout sw sh k top full bottom)))
                      (setq y0 (first lay) x0 (second lay) dw (third lay) dh (fourth lay)
                            big (%kiln-big dw dh k mag))
                      (%wm-call "WM-SET-FULLSCREEN" desk full)
                      (%kiln-apply-desk-size desk sw sh (* dw dens) (* dh dens))))))
              (setf *kiln-phase* :audio)
              (when mixer (%kiln-pump-audio mixer sink))
              (setf *kiln-phase* :tick)
              (setf tp (get-internal-real-time))
              ;; ONLY WHAT CHANGED is magnified and shown: a video window is a fifth of the
              ;; screen, and the whole of it 2x was most of a frame
              (multiple-value-bind (changed x y w h) (%kiln-timed (:tick) (%kiln-desk-tick desk))
                (when changed
                  (%kiln-stats-add :blits 1) (%kiln-stats-add :px (* w h))
                  (when (and *kiln-activity-drew* (<= (* w h) *kiln-activity-drew*))
                    (%kiln-stats-add :self 1))
                  (if (eq (glass:fb-format (%kiln-desk-fb desk)) :xrgb)
                      (progn
                        ;; at 1x the magnified copy IS the desk: show it straight from there
                        ;; (the copy was a tenth of a Pi Zero's drag frame)
                        (if (= mag 1)
                            (%kiln-timed (:blit) (%kiln-blit-region (%kiln-desk-fb desk) 1 x0 y0 x y w h))
                            (progn
                              (%kiln-timed (:scale) (glass:fb-blit-scaled-region big (%kiln-desk-fb desk) mag x y w h))
                              (%kiln-timed (:blit) (%kiln-blit-region big mag x0 y0 x y w h))))
                        (%kiln-timed (:blit) (%kiln-sys 1003 0 0 0)))
                      ;; A Y'CbCr desk (glass :I420): the platform's %KILN-SHOW-I420 -- the Zero
                      ;; scans the planes out (pseudo-syscall 1007, its HVS), a PC converts
                      ;; what changed (t420-desk.lisp)
                      (%kiln-timed (:blit) (%kiln-show-i420 (%kiln-desk-fb desk) mag x0 y0 x y w h)))))
              (setq *kiln-activity-drew* nil)
              (when *kiln-stats*
                (%kiln-stats-pass (floor (- (get-internal-real-time) t0) 1000)
                                  (floor (- (get-internal-real-time) tp) 1000) queued))
              (setf *kiln-phase* :hooks)
              (%kiln-run-queued-frame)
              (%kiln-timed (:hooks) (%kiln-run-frame-hooks))
              (setf *kiln-phase* :input)
              ;; a frame is 16 ms; sleep only what is left of it, not 16 ms on top of the work --
              ;; or spend it on the platform's own work (the Zero's sockets, when they share
              ;; this thread) if it has a way to wait that does that
              ;; THE PHONE'S FRAME CLOCK (pseudo-syscall 1008, a CADisplayLink): wait for the
              ;; screen's next refresh, so a frame is drawn once a refresh and in step with it.  A
              ;; 16 ms sleep overslept to ~22 (45 frames a second) and drifted against the display:
              ;; a drag stuttered.  Elsewhere the sleep stays.
              (if vsync
                  (%kiln-timed (:wait) (if *kiln-vsync-wait* (funcall *kiln-vsync-wait*) (%kiln-sys 1008 34 0 0)))
                  (let ((left (- 16 (floor (- (get-internal-real-time) t0) 1000))))
                    ;; A platform frame wait (the T420's) runs even with no time left: it is where
                    ;; that desk ticks its gateway, reads its command channel and lets its threads
                    ;; run, and a desk whose frames all ran long did none of it.
                    (cond ((fboundp '%kiln-frame-wait)
                           (%kiln-timed (:wait) (funcall '%kiln-frame-wait (max left 0))))
                          ((> left 1)
                           (%kiln-timed (:wait) (modus-int::%sleep-ms left)))))))
            (let ((type (logand (floor e 1099511627776) #xFF))
                  (y (logand (floor e 1048576) #xFFFFF))
                  (x (logand e #xFFFFF)))
              (cond
                ;; THE KEYBOARD (type 7): it covers X device pixels at the bottom of the screen.
                ;; What it hides of the desk, in desk pixels, goes to the window manager, which
                ;; lays the rack out in what is left (glass.wm WM-SET-OBSCURED).
                ((= type 7)
                 (let* ((desk-bottom (+ y0 (* dh k)))
                        (hidden (max 0 (ceiling (- desk-bottom (- sh x)) mag))))
                   (when (and (%wm-desk-p desk) (%wm-sym "WM-SET-OBSCURED"))
                     (%wm-call "WM-SET-OBSCURED" desk hidden))))
                ;; THE PHONE TURNED (type 6): the screen is now X by Y pixels.  Lay the desk out
                ;; again and let glass.wm fit the windows to it (WM-RESIZE-SCREEN, as a VNC
                ;; client's resize); it repaints the whole screen.
                ((= type 6)
                 (let ((lay (%kiln-layout x y k top nil bottom)))
                   (setq sw x sh y full nil
                         y0 (first lay) x0 (second lay) dw (third lay) dh (fourth lay)
                         big (%kiln-big dw dh k mag))
                   (format t "~&kiln: turned: ~Dx~D screen, desk ~Dx~D~%" sw sh dw dh)
                   (when (and (%wm-desk-p desk) (%wm-sym "WM-SET-FULLSCREEN"))
                     (%wm-call "WM-SET-FULLSCREEN" desk nil))
                   (%kiln-apply-desk-size desk sw sh (* dw dens) (* dh dens))))
                ;; WHAT THE DESK DOES NOT TAKE (types 13 and up): a held pointer's motion (13, a Mac game's
                ;; mouse-look), a finger's own touch (14, a phone game's sticks, sent beside the 1/2/3 the
                ;; desk reads)
                ((>= type 13) nil)
                ;; A POINTER WITH ITS BUTTONS (type 12, a Mac's): X11's mask in bits 48 up -- 1 left, 2
                ;; middle, 4 right, 8 and 16 the wheel up and down, 32 and 64 left and right
                ((= type 12)
                 ;; ONE MOVE, THEN A FRAME: a move (the buttons as they were, no wheel step) is
                 ;; followed by a frame before the next event is taken.  A mouse that reports
                 ;; every millisecond, one report a poll (the T420's USB mouse: 770 a second
                 ;; while dragging), never left the queue empty, so no frame was drawn between
                 ;; moves -- each recomposited the dragged window (~3 ms), and a drag ran at 3-6
                 ;; frames a second, falling behind the hand.  The device keeps the motion it has
                 ;; not reported, so nothing is lost: moves are applied as fast as frames allow.
                 (let ((m (logand (ash e -48) #xFF)))
                   (when (and (zerop (logand m #xF8)) (= (logand m 7) buttons))
                     (setq frame-next t)))
                 (setq buttons (logand (ash e -48) 7))
                 (%kiln-stats-add :events 1)
                 (%kiln-timed (:input)
                   (%kiln-desk-pointer desk (logand (ash e -48) #xFF)
                                       (floor (- x x0) mag) (floor (- y y0) mag))))
                (t
              (if (or (= type 4) (= type 8) (= type 9))
                  ;; a key: the keysym is the low 40 bits.  4 is a press and its release (the phone's
                  ;; keyboard, text typed in); 8 a press alone and 9 a release (a Mac's keys, the
                  ;; modifiers among them)
                  (let ((ks (logand e #xFFFFFFFFFF)))
                    ;; ~ or / with no text window focused opens a Terminal (typed into one,
                    ;; they are just characters)
                    (cond ((and (or (= ks #x7e) (= ks #x2f))
                                (/= type 9)
                                (not (%kiln-desk-focus-text-p desk)))
                           (%kiln-desk-open desk "Terminal"))
                          ((= type 9) (%kiln-desk-key desk nil ks))
                          (t (when (and (= ks #xff0d) *kiln-present-changes*)
                               (funcall *kiln-present-changes*))   ; the line is drawn before it runs
                             (%kiln-desk-key desk t ks)
                             (when (= type 4) (%kiln-desk-key desk nil ks)))))
                  (progn
                    (%kiln-stats-add :events 1)
                    (%kiln-timed (:input)
                      (%kiln-desk-pointer desk (if (or (= type 3) (= type 5)) 0 1)
                                          (floor (- x x0) mag) (floor (- y y0) mag))))))))))
       ;; SERIOUS-CONDITION, not ERROR: a condition that is not an ERROR (a STORAGE-CONDITION, say) escaped
       ;; this loop, KILN-APP-MAIN returned, and the app ended with exit code 0 and nothing said
       (serious-condition (c) (format t "~&kiln: [~A] ~A: ~A~%" *kiln-phase* (type-of c)
                                      (if (fboundp 'modus-int::%escape-describe) (modus-int::%escape-describe c) c))))))))
