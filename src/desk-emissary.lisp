;;;; desk-emissary.lisp -- desks that ask each other things, and answer their owner, in Lisp, over nostr.
;;;;
;;;; Each desk has a key of its own (emissary: github.com/modus-lisp/emissary), kept on its data volume, and a list of
;;;; the desks it knows.  One asks another by name, from a Terminal, over SSH or in a program:
;;;;     (ask "powerbook" '(room))            the form, read and evaluated on that desk; its answer as a string
;;;;     (ask "powerbook" "(room) (+ 1 2)")   the same, from text
;;;;     (ask "powerbook")                    this Terminal is that desk's from here on; exit, or Ctrl-D, ends it
;;;;     (desk-add "powerbook" "npub1...")    a desk to know, which may ask this one too; kept
;;;;     (desk-forget "powerbook")
;;;;     (desks)                              this one's npub, and those it knows
;;;; The same with the hand: Settings' Other desks, and the Desks window (desk-desks.lisp).
;;;; Both ends must know each other: a desk answers the desks it knows and its owner, and is silent to the rest.  The
;;;; owner asks from any nostr client, in a private message to the desk's npub.
;;;;
;;;; WHO IS LISTED HAS THE WHOLE DESK.  A form does whatever one typed at the Terminal does.  So nothing of this runs
;;;; until a desk is added (the setting :DESKS, ((NAME NPUB) ...)) or :EMISSARY is :YES; and nothing while that is :NO.
;;;;
;;;; HOW.  No connection of its own: the questions go over the relays of the gateway's message bot (glass
;;;; START-NOSTR-BOT), so it runs while remote access does, and DESK-EMISSARY-TICK is one of glass's owner hooks, which
;;;; the gateway's tick calls about twenty times a second on the thread those relays belong to.  A question is evaluated
;;;; on the desk's thread, in turn with what SSH has it do (desk-jobs.lisp), and the tick sends the answer.  What was
;;;; sent while a desk was off, or longer ago than *DE-MAX-AGE*, is not answered: a form is about its moment.

(in-package :cl-user)

(defparameter *de-dir* "/emissary/" "Where its key is, and allow.txt: others who may ask, an npub a line.")
(defparameter *de-max-age* 300 "Seconds.")
(defvar *de* nil "The emissary, while it runs.")
(defvar *de-pool* nil "The relays it runs on: the bot's, which another start of remote access makes anew.")
(defvar *de-why* "remote access is off" "Why it does not run, for whoever asks.")
(defvar *de-tried* nil "GET-INTERNAL-REAL-TIME of a start that failed: the next is a minute later.")
(defvar *de-again* nil "T: who may ask has changed, and it starts anew.")
(defvar *de-wants* '() "What is to be asked: (KEY TEXT SECONDS STATE ANSWER) each, newest first; STATE T once it is over.")
(defvar *de-answers* '() "(REQUEST . TEXT) each, for the tick to send.")
(defvar *de-strangers* '() "The npubs of desks that asked and are not known, the latest first, three at most: for whoever adds one.")

(defvar *de-fns* '() "((NAME . SYMBOL) ...): looked up once, for the tick calls them all day and finding one makes garbage.")
(defun %de (name &rest args)
  "The emissary's function NAME, of ARGS."
  (let ((hit (assoc name *de-fns* :test #'string=)))
    (unless hit
      (let ((s (and (find-package "EMISSARY") (find-symbol name "EMISSARY"))))
        (unless (and s (fboundp s)) (error "no emissary in this build"))
        (setq hit (cons name s))
        (push hit *de-fns*)))
    (apply (cdr hit) args)))
(defun %de-glass (name) (let ((s (and (find-package "GLASS") (find-symbol name "GLASS")))) (and s (boundp s) (symbol-value s))))
(defvar *de-bot* nil "Glass's variable of its bot, a symbol, once found.")
(defun %de-bot-pool ()
  (unless *de-bot* (setq *de-bot* (and (find-package "GLASS") (find-symbol "*SESSION-NOSTR-BOT*" "GLASS"))))
  (let ((bot (and *de-bot* (boundp *de-bot*) (symbol-value *de-bot*))))
    (and bot (%t4s-call "GLASS" "NOSTR-BOT-POOL" bot))))

(defun %de-desks () (remove-if-not (lambda (d) (and (consp d) (stringp (first d)) (stringp (second d)))) (t4-setting :desks)))
(defun %de-key (who)
  "The key of the desk called WHO, or WHO."
  (or (second (find who (%de-desks) :key #'first :test #'string-equal)) who))

;;; ---- answering ---------------------------------------------------------------------------------------------------
(defun %de-handle (request)
  "The emissary's handler: REQUEST's forms, on the desk's thread when it comes to them."
  (let ((text (%de "REQUEST-TEXT" request)))
    (sb-thread:with-mutex ((%t4h-lock))
      (push (list (lambda ()
                    (let ((answer (let ((*package* (find-package :cl-user)))
                                    (handler-case (%de "FORMAT-RESULT" (%de "LOCAL-EVALUATE" text))
                                      (error (e) (format nil "error: ~A" e))))))
                      (sb-thread:with-mutex ((%t4h-lock)) (push (cons request answer) *de-answers*))))
                  nil nil nil)
            *t4h-jobs*)))
  :later)

;;; ---- running -----------------------------------------------------------------------------------------------------
(defun %de-refused (request)
  "A desk not known asked something: who it was is all that is kept."
  (when (%de "REQUEST-FROM-EMISSARY-P" request)
    (let ((npub (%t4s-call "CL-NOSTR.BECH32" "NPUB-ENCODE" (%de "REQUEST-SENDER" request))))
      (when npub
        (let ((l (cons npub (remove npub *de-strangers* :test #'string=)))) (setq *de-strangers* (subseq l 0 (min 3 (length l)))))))))

(defun %de-start (pool)
  (cond ((eq (t4-setting :emissary) :no) "it is turned off")
        ((not (or (%de-desks) (eq (t4-setting :emissary) :yes))) "it knows no desk: (desk-add \"name\" \"npub1...\")")
        ((not (t4-data-kept-p)) "nothing here keeps a key")
        ((< (t4-entropy-ready) 100) "it waits for randomness")
        ((null (%t4s-call "CL-NOSTR.POOL" "POOL-RELAY-URLS" pool)) "no relay is connected")
        (t (unless (probe-file (concatenate 'string *de-dir* "emissary.key")) (t4-entropy-renew))
           (let ((e (%de "MAKE-EMISSARY" :dir *de-dir* :pool pool :handler '%de-handle :catch-up nil :max-age *de-max-age*
                                         :on-refused '%de-refused
                                         ;; the owner as the gateway knows them, a name looked up already
                                         :allow (append (%de-glass "*NOSTR-ALLOW*") (mapcar #'second (%de-desks)))
                                         :on-log (lambda (line) (t4-log "emissary: ~A" line)))))
             (%de "EMISSARY-START" e)
             (setq *de* e)
             nil))))

(defun %de-stop ()
  (let ((e *de*))
    (setq *de* nil *de-pool* nil *de-answers* '())
    (when e (ignore-errors (%de "EMISSARY-STOP" e)))))

(defun %de-pass ()
  (loop while *de-answers*
        do (let ((a (sb-thread:with-mutex ((%t4h-lock)) (pop *de-answers*))))
             (%de "EMISSARY-ANSWER" *de* (car a) (cdr a))))
  (loop while *de-wants*
        do (let* ((w (sb-thread:with-mutex ((%t4h-lock)) (pop *de-wants*)))
                  (over (lambda (text) (setf (fifth w) text (fourth w) t))))
             (handler-case (%de "EMISSARY-ASK" *de* (first w) (second w) :timeout (third w) :then over)
               (error (e) (funcall over (format nil "error: ~A" e))))))
  (%de "EMISSARY-STEP" *de* 0))

(defun desk-emissary-tick ()
  "Once a pass of the gateway's, on its thread."
  (let ((pool (%de-bot-pool)))
    (when (and *de* (or *de-again* (not (eq pool *de-pool*)))) (%de-stop))
    (when (and pool (null *de*) (find-package "EMISSARY")
               (or *de-again* (null *de-tried*)
                   (> (- (get-internal-real-time) *de-tried*) (* (if (stringp *de-why*) 5 60) internal-time-units-per-second))))
      (setq *de-again* nil *de-tried* (get-internal-real-time))
      (setq *de-why* (handler-case (%de-start pool)
                       (error (e) (t4-log "emissary: not started: ~A" e) (list (princ-to-string e)))))
      (when *de* (setq *de-pool* pool *de-tried* nil)))
    (when *de* (%de-pass))))

(%t4s-call "GLASS" "ADD-OWNER-HOOK" :desk-emissary 'desk-emissary-tick)

(defun %de-must-run ()
  (unless *de*
    (error "this desk's emissary does not run: ~A"
           (cond ((not (find-package "EMISSARY")) "not in this build")
                 ((not *t4-remote-on*) "remote access is off")
                 ((consp *de-why*) (first *de-why*))
                 (t (or *de-why* "it starts in a moment"))))))

;;; ---- asking ------------------------------------------------------------------------------------------------------
(defun %de-want (who text seconds)
  "Ask WHO, a desk this one knows or an npub, TEXT: the entry of *DE-WANTS* that will hold the answer."
  (let ((w (list (%de-key who) text seconds nil nil)))
    (sb-thread:with-mutex ((%t4h-lock)) (push w *de-wants*))
    w))
(defun %de-silent (who seconds) (format nil "~A did not answer in ~D s: it is off, or does not know this desk" who seconds))

(defun ask (who &optional (what nil given) &key (seconds 20))
  "WHO's answer to WHAT, a form or a text of forms: WHO is a desk this one knows, or an npub.  (ask \"powerbook\") alone,
   in a Terminal, makes that window the other desk's: each form typed there is asked of it, and this desk waits for
   none of them."
  (%de-must-run)
  (unless given
    (unless *kiln-terminal-elsewhere* (error "(ask ~S FORM): what is to be asked" who))
    (return-from ask
      (funcall *kiln-terminal-elsewhere* who
               (lambda (text)
                 (%de-must-run)
                 (let ((w (%de-want who text seconds)))
                   (lambda () (and (fourth w) (or (fifth w) (%de-silent who seconds)))))))))
  (let* ((text (if (stringp what) what
                   (let ((*package* (find-package :cl-user)) (*print-length* nil) (*print-level* nil)) (prin1-to-string what))))
         (w (%de-want who text seconds))
         (end (+ (get-internal-real-time) (* (+ seconds 5) internal-time-units-per-second))))
    ;; The desk's thread, where what it waits for is its own work, does that meanwhile: the relays' where they are its
    ;; own (not on a Mac), and what others ask of it -- the one asked may have to ask something here to answer.
    (loop with desk = (if *t4h-here-p* (funcall *t4h-here-p*) (sb-thread:main-thread-p))
          until (or (fourth w) (> (get-internal-real-time) end))
          do (when desk
               (unless *t4h-here-p* (desk-emissary-tick))
               (%t4h-serve))
             (modus-int::%sleep-ms 5))
    (or (fifth w) (error (%de-silent who seconds)))))

;;; ---- who is known ------------------------------------------------------------------------------------------------
(defun desks ()
  "This desk's npub (or why it has none), and the desks it knows."
  (list* (list :here (if *de* (%de "EMISSARY-NPUB" *de*) (handler-case (%de-must-run) (error (e) (princ-to-string e)))))
         (%de-desks)))

(defun desk-add (name npub)
  "Know the desk NAME by its key NPUB: it may be asked, and may ask anything of this one.  Kept."
  (unless (and (stringp name) (plusp (length name))) (error "a desk needs a name"))
  (unless (and (stringp npub) (not (find #\@ npub)) (%t4s-call "GLASS" "NORMALIZE-PUBKEY" npub)) (error "~A is not an npub" npub))
  (unless (t4-setting-keep :desks (append (remove name (%de-desks) :key #'first :test #'string-equal) (list (list name npub))))
    (error "nothing here keeps settings"))
  (setq *de-again* t *de-strangers* (remove (string-trim " " npub) *de-strangers* :test #'string-equal))
  (%de-desks))

(defun desk-forget (name)
  (t4-setting-keep :desks (remove name (%de-desks) :key #'first :test #'string-equal))
  (setq *de-again* t)
  (%de-desks))
