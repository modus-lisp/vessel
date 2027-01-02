;;;; desk-desks.lisp -- the desks this one knows, with the hand: who they are (Settings' Other desks), how each of them
;;;; is and what can be done for it from here (the Desks window).
;;;;
;;;; Both stand on desk-emissary.lisp: a desk is asked in Lisp over nostr, and answers a desk it knows.  What the window
;;;; asks is DESK-REPORT, DESK-LOG and DESK-DO below, which every desk with this file has; one without them is said to
;;;; be too old, and its Terminal works all the same.
;;;;
;;;; A question costs a PowerBook about a second of its processor and a few relays a message each.  So nothing is asked
;;;; but while the window is open: the desk picked once a minute, the others each five.

(in-package :cl-user)

(defun %dd-var (name &optional default) (if (boundp name) (symbol-value name) default))
(defun %dd-call (name &rest args) (and (fboundp name) (ignore-errors (apply name args))))
(defun %dd-seconds (since) (floor (max 0 (- (get-internal-real-time) since)) internal-time-units-per-second))

;;; ---- what a desk says of itself ----------------------------------------------------------------------------------
(defun %dd-offer ()
  "What there is to do about this desk's updates now: (LABEL WHAT), WHAT for DESK-DO; or NIL."
  (let* ((doing (%dd-var '*lv-doing*)) (system (%dd-var '*lvs*)) (stage (getf system :stage)) (build (getf system :build)))
    (cond ((null (%dd-var '*lv-channel*)) nil)
          ((eq doing :ready) (list (format nil "Install build ~D" (getf (%dd-var '*lv-offer*) :build)) :apply))
          ((eq doing :restart) (list "Restart into it" :restart))
          ((not (eq doing :idle)) nil)
          ((eq stage :ready) (list (format nil "Restart into ~D" build) :restart))
          ((and (eq stage :found) (not (eql build (%dd-var '*lvs-wanted*)))) (list (format nil "Get build ~D" build) :system))
          ((null stage) (list "Look for updates" :look)))))

(defun desk-report ()
  "How this desk is, a plist another's Desks window reads."
  (let ((desk (%dd-var '*kiln-desk*)))
    (multiple-value-bind (old old-size) (%dd-call '%kiln-gen-figures)
      (list :desk 1 :machine (machine-type) :build (%dd-var '*lv-build* 0) :channel (%dd-var '*lv-channel*)
            :up (%dd-seconds 0) :idle (%dd-seconds (%dd-var '*kiln-input-at* 0))
            :used (+ (or (%dd-call '%kiln-r0-used-mb) 0) (or old 0)) :size (+ (or (%dd-call '%kiln-r0-size-mb) 0) (or old-size 0))
            :windows (if (and desk (%wm-desk-p desk)) (length (%wm-call "WM-SURFACES" desk)) 0)
            :errors (%dd-var '*kiln-loop-errors* 0)
            :updates (%dd-call '%lv-mode) :note (%dd-var '*lv-note*) :offer (%dd-offer)
            ;; what a restart would end
            :open (append (when (%dd-call '%lvs-programs-p) '("Linux or Windows programs"))
                          (when (%dd-call '%lv-unsaved-p) '("unsaved files in the editor")))))))

(defun %dd-plain (s max)
  "S, MAX characters of it at most, a dot for each run of what is not ASCII: a PC's log is bytes."
  (let ((out (make-string-output-stream)) (n 0) (was nil))
    (loop for c across s while (< n max)
          do (let ((ok (<= 32 (char-code c) 126)))
               (when (or ok (not was)) (write-char (if ok c #\.) out) (incf n))
               (setq was (not ok))))
    (get-output-stream-string out)))

(defun desk-log (&optional (lines 40))
  "The last LINES of this desk's log, a list of strings."
  (let* ((text (or (%dd-call '%t4h-log-text) "")) (end (length text)) (out '()))
    (loop while (and (plusp end) (< (length out) lines))
          do (let ((nl (position #\Newline text :end end :from-end t)))
               (when (< (if nl (1+ nl) 0) end)
                 (push (%dd-plain (subseq text (if nl (1+ nl) 0) end) 200) out))
               (setq end (or nl 0))))
    out))

(defvar *dd-restart-at* nil "When this desk restarts because another asked it to: once the answer is on its way.")
(defun desk-do (what)
  "WHAT another desk's window asks of this one: :RESTART, or a step of its updates (%DD-OFFER)."
  (ecase what
    (:restart (setq *dd-restart-at* (+ (get-internal-real-time) (* 3 internal-time-units-per-second))))
    ((:look :system :apply) (%lv-do what)))
  (desk-report))

(defun desk-desks-tick ()
  "An idle hook."
  (when (and *dd-restart-at* (> (get-internal-real-time) *dd-restart-at*))
    (setq *dd-restart-at* nil)
    (t4-log "restarting, as another desk asked")
    (when (%dd-call 'pc-session-p) (ignore-errors (pc-session-save)))
    (pc-restart)))

;;; ---- what is known of the others ---------------------------------------------------------------------------------
(defvar *dd* '() "(NAME . PLIST) each: :NPUB, :STATE (NIL, :HERE, :SILENT, :OLD), :REPORT, :AT its answer's time, :TOOK ms,
   :WAIT what is awaited (%DE-WANT), :SINCE when it was asked, :THEN, :AGAIN when to ask next, :SAID.")
(defvar *dd-read-at* nil "When the list of them was last read.")
(defvar *dd-version* 0 "Counts changes of what the window shows.")

(defun %dd-list (&optional now)
  "*DD*, as the settings have it: read each five seconds, or NOW."
  (when (or now (null *dd-read-at*) (> (%dd-seconds *dd-read-at*) 4))
    (setq *dd-read-at* (get-internal-real-time))
    (let ((new (mapcar (lambda (d)
                         (let ((old (assoc (first d) *dd* :test #'string-equal)))
                           (if (and old (equal (getf (cdr old) :npub) (second d))) old (list (first d) :npub (second d)))))
                       (%de-desks))))
      (unless (equal (mapcar #'car new) (mapcar #'car *dd*)) (incf *dd-version*))
      (setq *dd* new)))
  *dd*)

(defun %dd-again (d seconds) (setf (getf (cdr d) :again) (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))

(defun %dd-ask (d text then &optional (seconds 20))
  "Ask the desk D TEXT; THEN has the answer, a string, when one comes.  One thing at a time of each."
  (unless (getf (cdr d) :wait)
    (setf (getf (cdr d) :said) nil)
    (handler-case (progn (%de-must-run)
                         (setf (getf (cdr d) :wait) (%de-want (getf (cdr d) :npub) text seconds)
                               (getf (cdr d) :since) (get-internal-real-time) (getf (cdr d) :then) then))
      (error (e) (setf (getf (cdr d) :said) (princ-to-string e)) (%dd-again d 10)))
    (incf *dd-version*)))

(defun %dd-read (text)
  "A value another desk printed, read and never evaluated; :OLD for an error there, :BAD for what cannot be read."
  (if (and (> (length text) 6) (string= "error:" text :end2 6))
      :old
      (handler-case (let ((*read-eval* nil) (*package* (find-package :cl-user))) (values (read-from-string text))) (error () :bad))))

(defun %dd-report-p (v) (and (consp v) (eq (first v) :desk) (ignore-errors (evenp (length v)))))

(defun %dd-take-report (d text)
  "What TEXT says of D.  True if it is a report."
  (let ((v (%dd-read text)))
    (cond ((%dd-report-p v) (setf (getf (cdr d) :state) :here (getf (cdr d) :report) v))
          ;; it has no such function: a build from before this file
          ((and (eq v :old) (search "DESK-" (string-upcase text))) (setf (getf (cdr d) :state) :old (getf (cdr d) :report) nil))
          (t (setf (getf (cdr d) :state) :here (getf (cdr d) :said) (format nil "It answered: ~A" (substitute #\Space #\Newline text))) nil))
    (%dd-report-p v)))

(defun %dd-pass (d)
  "Has what was asked of D been answered, or is it time to give up?"
  (let ((w (getf (cdr d) :wait)))
    (when (and w (or (fourth w) (> (%dd-seconds (getf (cdr d) :since)) (+ 10 (third w)))))
      (setf (getf (cdr d) :wait) nil)
      (%dd-again d 60)
      (incf *dd-version*)
      (let ((text (fifth w)))
        (if (null text)
            (setf (getf (cdr d) :state) :silent)
            (progn (setf (getf (cdr d) :at) (get-internal-real-time)
                         (getf (cdr d) :took) (round (* 1000 (- (get-internal-real-time) (getf (cdr d) :since))) internal-time-units-per-second))
                   (funcall (getf (cdr d) :then) text)))))))

(defun %dd-ask-report (d) (%dd-ask d "(desk-report)" (lambda (text) (%dd-take-report d text))))

(defun %dd-do (d what)
  "Have D do WHAT (DESK-DO).  Nobody hears of a restart's end but by asking again: in a while."
  (%dd-ask d (format nil "(desk-do ~S)" what)
           (lambda (text)
             (cond ((%dd-take-report d text)
                    (when (eq what :restart) (setf (getf (cdr d) :said) "It restarts now. It is asked again in a minute."))
                    (%dd-again d (if (eq what :restart) 60 8)))
                   ((eq (getf (cdr d) :state) :old) (setf (getf (cdr d) :said) "Its build is too old for that: use its Terminal."))))
           60))

(defun %dd-turn (picked)
  "What is due, while the window is open; PICKED is the name of the desk it shows."
  (dolist (d (%dd-list))
    (%dd-pass d)
    (let ((again (getf (cdr d) :again)))
      (when (and (null (getf (cdr d) :wait))
                 (or (null again)
                     (> (%dd-seconds again) (if (or (equal (car d) picked) (null (getf (cdr d) :state))) 0 240))))
        (%dd-ask-report d)))))

;;; ---- in words ----------------------------------------------------------------------------------------------------
(defun %dd-int (report key) (let ((v (getf report key))) (if (integerp v) (max 0 v) 0)))
(defun %dd-str (report key) (let ((v (getf report key))) (and (stringp v) (plusp (length v)) v)))
(defun %dd-span (s)
  (cond ((< s 60) (format nil "~D s" s)) ((< s 3600) (format nil "~D min" (floor s 60)))
        ((< s 86400) (format nil "~D h ~D min" (floor s 3600) (mod (floor s 60) 60)))
        (t (format nil "~D day~:P ~D h" (floor s 86400) (mod (floor s 3600) 24)))))
(defun %dd-short (npub) (if (> (length npub) 24) (format nil "~A...~A" (subseq npub 0 12) (subseq npub (- (length npub) 8))) npub))
(defun %dd-fit (s size w &optional bold)
  "S, or as much of it as W pixels hold."
  (let* ((font (glass:default-font bold)) (fits (lambda (s) (<= (glass:text-width s :size size :font font) w))))
    (if (funcall fits s)
        s
        (let ((lo 0) (hi (length s)))           ; the longest that fits with its dots
          (loop while (< lo hi) do (let ((m (ceiling (+ lo hi) 2))) (if (funcall fits (concatenate 'string (subseq s 0 m) "...")) (setq lo m) (setq hi (1- m)))))
          (concatenate 'string (subseq s 0 lo) "...")))))

(defun %dd-state-line (d)
  "(values TEXT COLOUR)"
  (let ((p (cdr d)))
    (cond ((getf p :wait) (values "Asking..." (glass:look :busy)))
          ((eq (getf p :state) :silent) (values "No answer: it is off, or does not know this desk" (glass:look :bad)))
          ((getf p :at) (let ((s (%dd-seconds (getf p :at))))
                             (values (format nil "Answered ~:[~A ago~;just now~], in ~,1F s" (< s 3) (%dd-span s) (/ (getf p :took) 1000)) (glass:look :good))))
          (t (values "Not asked yet" (glass:look :dim))))))

(defun %dd-facts (report)
  "((LABEL . TEXT) ...)"
  (append (list (cons "Build" (format nil "~D~@[ of ~A~], ~A" (%dd-int report :build) (%dd-str report :channel) (or (%dd-str report :machine) "?")))
                (cons "Up" (%dd-span (%dd-int report :up)))
                (cons "Last used" (if (< (%dd-int report :idle) 60) "now" (format nil "~A ago" (%dd-span (%dd-int report :idle)))))
                (cons "Memory" (format nil "~D of ~D MB" (%dd-int report :used) (%dd-int report :size)))
                (cons "Windows" (format nil "~D" (%dd-int report :windows))))
          (when (plusp (%dd-int report :errors)) (list (cons "Errors" (format nil "~D since it started" (%dd-int report :errors)))))
          (when (%dd-str report :channel)
            (list (cons "Updates" (format nil "~A~@[: ~A~]" (case (getf report :updates) (:auto "by themselves") (:ask "it asks") (t "off")) (%dd-str report :note)))))))

(defun %dd-offer-of (report)
  (let ((o (getf report :offer)))
    (and (consp o) (stringp (first o)) (consp (rest o)) (member (second o) '(:look :system :apply :restart)) o)))

(defun %dd-open-of (report) (let ((l (getf report :open))) (and (listp l) (ignore-errors (every #'stringp l)) l)))

;;; ---- the Desks window --------------------------------------------------------------------------------------------
(defun %dd-terminal (d)
  "A Terminal that is D's."
  (setq *kiln-terminal-says* (format nil "(ask ~S)" (car d)))
  (unwind-protect (%kiln-desk-open *kiln-desk* "Terminal") (setq *kiln-terminal-says* nil)))

(defun %dd-settings ()
  (let ((*t4s-first-tab* :desks)) (%kiln-desk-open *kiln-desk* "Settings")))

(defun desks-app (fb)
  (let ((picked nil) (sure nil) (log nil) (shown -1) (drawn-at 0) (look nil) (dirty t) (hits '()) (was nil)
        (width (glass:fb-width fb)) (height (glass:fb-height fb)) (left 168))
    (labels ((text (x y s &key (size 12) (color (glass:look :ink)) bold (to width))
               (glass:fb-text fb x y (%dd-fit s size (- to x 12) bold) :size size :color color :font (glass:default-font bold)))
             (button (x y label does &key on default)
               (let ((w (+ 24 (ceiling (glass:text-width label :size 12)))))
                 (glass:fb-button fb x y w 24 label :on on :default default)
                 (push (list does x y w 24) hits)
                 (+ x w 8)))
             (pick (name) (lambda () (unless (equal name picked) (setf picked name sure nil log nil))))
             (show-log (d)
               (if log
                   (setf log nil)
                   (%dd-ask d "(desk-log 40)"
                            (lambda (text) (let ((v (%dd-read text)))
                                             (if (and (consp v) (ignore-errors (every #'stringp v)))
                                                 (setf log (cons (car d) v))
                                                 (setf (getf (cdr d) :said) "It gave no log.")))))))
             (the-list (desks)
               (glass:fb-rect fb 0 0 left height (glass:look :row))
               (glass:fb-rect fb left 0 1 height (glass:look :grid))
               (let ((y 8))
                 (dolist (d desks)
                   (when (> (+ y 40) (- height 40)) (return))
                   (when (equal (car d) picked) (glass:fb-rect fb 0 y left 40 (glass:look :sel)))
                   (glass:fb-round fb 12 (+ y 9) 8 8 4 (case (getf (cdr d) :state) ((:here :old) (glass:look :good)) (:silent (glass:look :bad)) (t (glass:look :dim))))
                   (text 28 (+ y 5) (car d) :size 13 :bold t :to left)
                   (text 28 (+ y 22) (let ((r (getf (cdr d) :report)))
                                       (cond ((getf (cdr d) :wait) "asking...") ((eq (getf (cdr d) :state) :silent) "no answer")
                                             (r (format nil "build ~D, up ~A" (%dd-int r :build) (%dd-span (%dd-int r :up)))) ((getf (cdr d) :at) "an older build") (t "")))
                         :size 11 :color (glass:look :dim) :to left)
                   (push (list (pick (car d)) 0 y left 40) hits)
                   (incf y 40)))
               (button 12 (- height 34) "Add or forget..." #'%dd-settings))
             (the-desk (d)
               (let* ((x (+ left 16)) (y 12) (p (cdr d)) (report (getf p :report)) (offer (%dd-offer-of report)))
                 (text x y (car d) :size 18 :bold t) (incf y 26)
                 (text x y (%dd-short (getf p :npub)) :size 11 :color (glass:look :dim)) (incf y 18)
                 (multiple-value-bind (line color) (%dd-state-line d) (text x y line :color color)) (incf y 26)
                 (if report
                     (dolist (f (%dd-facts report))
                       (text x y (car f) :color (glass:look :dim)) (text (+ x 76) y (cdr f)) (incf y 19))
                     (when (eq (getf p :state) :old)
                       (text x y "It answers, but its build is too old to say how it is." :color (glass:look :soft)) (incf y 19)
                       (text x y "Its Terminal works." :color (glass:look :soft)) (incf y 19)))
                 (incf y 8)
                 (cond
                   (sure
                    (text x y (format nil "Restart ~A?" (car d)) :size 13 :bold t) (incf y 20)
                    (let ((open (%dd-open-of report)))
                      (text x y (if open (format nil "That would end ~{~A~^, and ~}." open) "Its windows come back after it.")
                            :color (glass:look (if open :bad :soft))))
                    (incf y 22)
                    (button (button x y "Restart it" (lambda () (setf sure nil) (%dd-do d :restart))) y "Cancel" (lambda () (setf sure nil)))
                    (incf y 34))
                   (t
                    (let ((bx (button x y "Terminal" (lambda () (%dd-terminal d)) :default (and report t))))
                      (setf bx (button bx y "Ask again" (lambda () (%dd-ask-report d))))
                      (when report
                        (setf bx (button bx y "Log" (lambda () (show-log d)) :on (and log t)))
                        (button bx y "Restart..." (lambda () (setf sure t)))))
                    (incf y 32)
                    (when (and offer (not (eq (second offer) :restart)))
                      (button x y (first offer) (lambda () (%dd-do d (second offer)))) (incf y 32))
                    (when (and offer (eq (second offer) :restart))
                      (button x y (first offer) (lambda () (setf sure t))) (incf y 32))))
                 (when (getf p :said) (text x y (getf p :said) :color (glass:look :soft)) (incf y 20))
                 (when (and log (equal (car log) (car d)))
                   ;; the newest that there is room for, in the order they came
                   (let* ((rows (max 0 (floor (- height y 12) 15))) (lines (last (cdr log) rows)))
                     (when (plusp rows)
                       (glass:fb-pane fb x y (- width x 12) (- height y 10))
                       (let ((ly (+ y 2))) (dolist (l lines) (text (+ x 6) ly l :size 11 :to (- width 8)) (incf ly 15))))))))
             (draw ()
               (let* ((desks (%dd-list)) (d (or (find picked desks :key #'car :test #'equal) (first desks))))
                 (setf hits '() picked (car d))
                 (glass:fb-fill fb (glass:look :paper))
                 (if (null desks)
                     (progn (text 16 16 "This desk knows no other yet." :size 15)
                            (text 16 44 "One that is added can run anything here, as this one can there once it has" :color (glass:look :soft))
                            (text 16 62 "this one's key too." :color (glass:look :soft))
                            (button 16 92 "Add one..." #'%dd-settings :default t))
                     (progn (the-list desks) (the-desk d))))))
      (values (lambda (down ks) (declare (ignore down ks)) nil)
              (lambda (mask x y)
                (let ((now (logbitp 0 mask)))
                  (when (and now (not was))
                    (let ((h (find-if (lambda (h) (and (<= (second h) x (+ (second h) (fourth h))) (<= (third h) y (+ (third h) (fifth h))))) hits)))
                      (when h (funcall (first h)) (setf dirty t))))
                  (setf was now)))
              (lambda ()
                (%dd-turn picked)
                (when (or dirty (/= shown *dd-version*) (not (eq look glass:*look*)) (plusp (%dd-seconds drawn-at)))
                  (setf shown *dd-version* look glass:*look* dirty nil drawn-at (get-internal-real-time))
                  (draw)
                  t))
              nil nil
              (lambda (w h) (glass:fb-resize fb w h (glass:look :paper)) (setf width w height h dirty t))
              nil))))

;;; ---- Settings' Other desks ---------------------------------------------------------------------------------------
(defun %dd-typed () (make-array 0 :element-type 'character :adjustable t :fill-pointer 0))
(defvar *t4s-dd* (list :name (%dd-typed) :key (%dd-typed)) "What is typed there.")
(defvar *t4s-dd-at* :name "The line typed into.")
(defun %t4s-dd-text (k) (string-trim " " (coerce (getf *t4s-dd* k) 'simple-string)))
(defun %t4s-dd-type (k text)
  (let ((s (getf *t4s-dd* k)))
    (setf (fill-pointer s) 0)
    (loop for c across text repeat 80 do (vector-push-extend c s))))

(defun %t4s-dd-add ()
  (let ((name (%t4s-dd-text :name)) (asked (member (%t4s-dd-text :key) *de-strangers* :test #'string-equal)))
    (desk-add name (%t4s-dd-text :key))
    (%dd-list t)
    (%t4s-dd-type :name "") (%t4s-dd-type :key "") (setq *t4s-dd-at* :name)
    (format nil (if asked "~A is added, and has this desk already: see Desks." "~A is added. Now add this desk there: its page shows who asked.") name)))

(defun %t4s-dd-paste ()
  (let* ((cb (%t4s-call "GLASS" "SESSION-CLIPBOARD")) (text (and cb (%t4s-call "GLASS" "CLIPBOARD-TEXT" cb)))
         (key (and (stringp text) (string-trim '(#\Space #\Tab #\Newline #\Return) text))))
    (if (and key (<= 8 (length key) 80)) (progn (%t4s-dd-type :key key) nil) "! there is no key on the clipboard")))

(defun %t4s-desks-key (ks)
  (let ((s (getf *t4s-dd* *t4s-dd-at*)))
    (cond ((member ks '(#xff0d #xff09)) (setq *t4s-dd-at* (if (eq *t4s-dd-at* :name) :key :name)))
          ((= ks #xff08) (when (plusp (fill-pointer s)) (decf (fill-pointer s))))
          (t (let ((c (%t4s-keysym-char ks))) (when (and c (< (fill-pointer s) 80)) (vector-push-extend c s)))))))

(defun %t4s-desks-switch (on)
  (unless (t4-setting-keep :emissary (if on :yes :no)) (error "nothing here keeps settings"))
  (setq *de-again* t)
  nil)

(defun %t4s-desks-panel (y)
  (let* ((w *t4s-width*) (off (eq (t4-setting :emissary) :no)) (known (%dd-list)) (npub (and *de* (%de "EMISSARY-NPUB" *de*)))
         (why (and (null *de*) (handler-case (progn (%de-must-run) nil) (error (e) (let ((s (princ-to-string e))) (subseq s (+ 2 (or (position #\: s) -2)))))))))
    (flet ((later (x y w label f &rest r) (apply #'%t4s-button x y w 24 (if *t4s-busy* "..." label) (list :later f) r))
           (field (x y w k hint)
             (glass:fb-field *t4s-fb* x y w 24 (coerce (getf *t4s-dd* k) 'simple-string) :on (eq *t4s-dd-at* k) :hint hint)
             (push (list (list :do (lambda () (setq *t4s-dd-at* k))) x y w 24) *t4s-hits*)))
      (%t4s-text 12 (+ y 5) "Answer them" :bold t)
      (later 112 y 50 (if off "Off" "On") (lambda () (%t4s-desks-switch off)) :on (not off))
      (%t4s-text 172 (+ y 5) (%dd-fit (cond (*de* "yes: those below, and the owner") (off "no") (t (format nil "not now: ~A" why))) 12 (- w 184))
                 :size 12 :color (if *de* +t4s-accent+ +t4s-dim+))
      (incf y 32)
      (%t4s-text 12 (+ y 3) "This desk" :bold t)
      (cond (npub (%t4s-text 112 (+ y 4) (%dd-short npub) :size 12)
                  (when (%t4s-call "GLASS" "SESSION-CLIPBOARD")
                    (later 330 y 82 "Copy key" (lambda () (%t4s-call "GLASS" "CLIPBOARD-SET" (%t4s-call "GLASS" "SESSION-CLIPBOARD") npub) "This desk's key is on the clipboard.")))
                  (incf y 22)
                  (%t4s-text 112 y (%dd-fit npub 11 (- w 124)) :size 11 :color +t4s-dim+))
            (t (%t4s-text 112 (+ y 4) "its key shows here once it answers" :size 12 :color +t4s-dim+) (incf y 22)))
      (incf y 20)
      (glass:fb-rect *t4s-fb* 12 y (- w 24) 1 (glass:look :grid))
      (incf y 10)
      (unless known (%t4s-text 12 y "It knows no other desk yet." :size 12 :color +t4s-dim+) (incf y 24))
      (loop for d in known repeat 5
            do (let ((name (car d)))
                 (%t4s-text 12 (+ y 4) (%dd-fit name 13 96 t) :bold t)
                 (%t4s-text 112 (+ y 5) (%dd-short (getf (cdr d) :npub)) :size 12 :color +t4s-dim+)
                 (later (- w 82) y 70 "Forget" (lambda () (desk-forget name) (%dd-list t) (format nil "~A is forgotten: it can ask nothing here." name)))
                 (incf y 28)))
      (incf y 4)
      (%t4s-text 12 y "Add a desk: what to call it, and its key, which this page shows there." :size 12 :color +t4s-dim+) (incf y 18)
      (field 12 y 150 :name "name")
      (field 170 y 230 :key "its key: npub1...")
      (when (%t4s-call "GLASS" "SESSION-CLIPBOARD") (later 408 y 58 "Paste" #'%t4s-dd-paste))
      (later 474 y 50 "Add" #'%t4s-dd-add :default (and (plusp (length (%t4s-dd-text :name))) (plusp (length (%t4s-dd-text :key)))))
      (incf y 32)
      (when *de-strangers*
        (let ((npub (first *de-strangers*)))
          (%t4s-text 12 (+ y 5) "A desk not known asked:" :size 12)
          (%t4s-text 170 (+ y 5) (%dd-short npub) :size 12)
          (later 408 y 58 "Use" (lambda () (%t4s-dd-type :key npub) (setq *t4s-dd-at* :name) "Only if that is the key the other desk shows. Give it a name, then Add."))
          (incf y 30)))
      (if *t4s-said*
          (%t4s-text 12 y (%dd-fit *t4s-said* 12 (- w 24)) :size 12 :color (if (eql 0 (position #\! *t4s-said*)) (glass:look :bad) +t4s-accent+))
          (%t4s-text 12 y "A desk added here can do anything on this one, as somebody sitting at it can." :size 11 :color +t4s-dim+)))))

;;; ---- on the desk -------------------------------------------------------------------------------------------------
(defun %dd-on-desk (desk dw dh)
  (%kiln-desk-register-app desk "Desks" #'desks-app :width (min dw 600) :height (min (- dh 60) 400)))
(pushnew '%dd-on-desk *kiln-desk-setup-hooks*)
(pushnew 'desk-desks-tick *t4-idle-hooks*)
