;;;; t420-llm.lisp -- a language model on the desk's own GPU: illatio's dense path (qwen2, qwen3, llama; Q8_0), its
;;;; kernels Lisp that pc-kepler-gpu.lisp runs.  In an image built --with=illatio.
;;;;
;;;;   (llm-load "/Volumes/models/qwen2.5-0.5b-instruct-q8_0.gguf")     its matrices into the card's memory
;;;;   (llm-ask "The capital of France is" :max-tokens 16)
;;;;
;;;; "Chat" on the root menu talks with one, a step of the work each time the desk looks at its window: nothing waits for
;;;; the card, or for more than a chunk of the file, so the desk goes on meanwhile.
;;;;
;;;; The file is read by parts (modus's :READ-PART), from a share or wherever one is mounted: it need not fit in memory.

(in-package :cl-user)

(defvar *llm* nil "The model loaded.")
(defvar *llm-log* nil "What loading and asking took, the last first: (what seconds more...).")

(defun %llm-seconds (since) (/ (round (* 100 (- (get-internal-real-time) since)) internal-time-units-per-second) 100.0))

(defun llm-loading (path)
  "The model in the file PATH onto the card, a chunk each call: how much of it is there, 0 to 1, then its name."
  (setq *llm* nil)
  (let ((t0 (get-internal-real-time)) (step nil))
    (lambda ()
      (let ((r (let ((illatio::*d3d-part-bytes* (* 2 1024 1024)))
                 (if step (funcall step) (progn (setq step (illatio::loading-model-d3d path)) 0.0)))))
        (cond ((realp r) r)
              (t (setq *llm* r)
                 (push (list :load (%llm-seconds t0)) *llm-log*)
                 (or (illatio::model-name r) "a model")))))))

(defun llm-load (path)
  "The model in the file PATH onto the card: its name."
  (loop with step = (llm-loading path) for r = (funcall step) unless (realp r) return r))

(defun llm-ask (prompt &key (max-tokens 64) (n-ctx 1024))
  "PROMPT continued, the likeliest token each time: the text, the tokens, and how many seconds it took."
  (let ((t0 (get-internal-real-time)))
    (multiple-value-bind (text ids) (illatio::complete *llm* prompt :max-tokens max-tokens :n-ctx n-ctx)
      (let ((s (%llm-seconds t0)))
        (push (list :ask s (length ids)) *llm-log*)
        (list text ids s)))))

;;; ---- how fast it is -------------------------------------------------------------------------------------------

(defun llm-bench (&key (prompt 512) (tokens 128) (runs 5))
  "What llama.cpp's llama-bench measures by default, for the model loaded: tokens a second of a PROMPT taken in, of any
   numbers, and of TOKENS taken in one after the other, the next one's likelihoods worked out for each; the averages of
   RUNS, after one that does not count."
  (let* ((ctx (illatio::make-context *llm* :n-ctx (max prompt tokens))) (vocab (illatio::model-n-vocab *llm*)) (seed 7))
    (labels ((any () (mod (setq seed (mod (+ (* seed 1103515245) 12345) 2147483648)) vocab))
             (rate (n work)
               (let ((all (loop repeat (+ runs 1)
                                collect (let ((ids (loop repeat n collect (any))))
                                          (setf (illatio::context-pos ctx) 0)
                                          (let ((t0 (get-internal-real-time)))
                                            (funcall work ids)
                                            (/ (* n internal-time-units-per-second) (float (- (get-internal-real-time) t0) 1.0)))))))
                 (/ (reduce #'+ (rest all)) runs))))
      (unwind-protect
           (list :prompt prompt (rate prompt (lambda (ids) (illatio::d3d-eval ctx ids)))
                 :one-by-one tokens (rate tokens (lambda (ids) (dolist (k ids) (illatio::d3d-pass ctx (list k) t)))))
        (illatio::free-d3d-state ctx)))))

;;; ---- a conversation, a step at a time ------------------------------------------------------------------------

(defstruct llm-talk
  model ctx (due nil) (later nil)        ; DUE: tokens the model has yet to take in; LATER: the numbers on their way back
  (sampler nil) (bytes nil) (answering nil) (made 0) (since 0)
  (news nil))                            ; made since the window last asked: true, or the error that ended it

(defun llm-talk (&key (n-ctx 2048) (temperature 0.7))
  "A conversation with the model loaded."
  (make-llm-talk :model *llm* :ctx (illatio::make-context *llm* :n-ctx (min n-ctx (illatio::model-context-length *llm*)))
                 :sampler (illatio::make-sampler :temperature temperature)))

(defun %llm-turn (talk text first)
  "The tokens of TEXT said to the model, and of its turn begun, as its chat template has them (Qwen's; ChatML)."
  (illatio::tokenize (llm-talk-model talk)
                     (format nil "~A<|im_start|>user~%~A<|im_end|>~%<|im_start|>assistant~%"
                             (if first (format nil "<|im_start|>system~%You are a helpful assistant.<|im_end|>~%") (string #\Newline))
                             text)))

(defun llm-say (talk text)
  "TEXT said: LLM-STEP then works at the answer.  A conversation too long for the model's window starts over."
  (let* ((ctx (llm-talk-ctx talk)) (turn (%llm-turn talk text (zerop (illatio::context-pos ctx)))))
    (when (> (+ (illatio::context-pos ctx) (length (llm-talk-due talk)) (length turn) 256) (illatio::context-n-ctx ctx))
      (setf (illatio::context-pos ctx) 0 (llm-talk-due talk) nil turn (%llm-turn talk text t)))
    (setf (llm-talk-due talk) (append (llm-talk-due talk) turn)
          (llm-talk-bytes talk) (make-array 256 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)
          (llm-talk-answering talk) t (llm-talk-made talk) 0 (llm-talk-since talk) (get-internal-real-time))))

(defun llm-text (talk &optional (start 0) end)
  "The answer so far, whole characters: its bytes from START to END."
  (let ((b (subseq (llm-talk-bytes talk) start end)))
    (illatio::utf8-decode (coerce (subseq b 0 (illatio::utf8-complete-length b)) '(simple-array (unsigned-byte 8) (*))))))

(defun %llm-took (talk token)
  "The model's next TOKEN: a piece of the answer, or its end."
  (let* ((ctx (llm-talk-ctx talk)) (m (llm-talk-model talk))
         (end (member token (illatio::stop-tokens m))))
    (setf (llm-talk-due talk) (list token))              ; the end too: the next turn follows it
    (cond (end (setf (llm-talk-answering talk) nil))
          (t (loop for b across (illatio::token-bytes (illatio::model-vocab m) token)
                   do (vector-push-extend b (llm-talk-bytes talk)))
             (when (= 1 (incf (llm-talk-made talk))) (setf (llm-talk-since talk) (get-internal-real-time)))
             (when (>= (+ 2 (illatio::context-pos ctx)) (illatio::context-n-ctx ctx)) (setf (llm-talk-answering talk) nil))))
    (unless (llm-talk-answering talk)
      (push (list :answer (%llm-seconds (llm-talk-since talk)) (llm-talk-made talk)) *llm-log*))))

(defun llm-step (talk)
  "What can be done now for the answer without waiting for the card.  True when there is more of the answer, or its end."
  (when (llm-talk-answering talk)
    (let* ((ctx (llm-talk-ctx talk)) (numbers (and (llm-talk-later talk) (funcall (llm-talk-later talk)))) (new nil))
      (when numbers
        (setf (llm-talk-later talk) nil new t)
        (%llm-took talk (illatio::sample (llm-talk-sampler talk) numbers)))
      (when (and (llm-talk-answering talk) (null (llm-talk-later talk)))
        (let* ((due (llm-talk-due talk)) (n (min illatio::*d3d-batch* (length due))) (last (= n (length due)))
               (out (illatio::d3d-start ctx (subseq due 0 n) last)))
          (setf (llm-talk-due talk) (nthcdr n due))
          (when last (setf (llm-talk-later talk) (kiln-gpu:gpu-read-later out (illatio::context-logits ctx))))))
      new)))

;;; The desk draws sixty times a second, and a token is often ready between two of its frames: the wait looks too.
(defvar *llm-shown* nil "The conversation a window shows, and when that last asked for news.")

(defun %llm-ahead ()
  "In the wait for the next frame: the answer goes on while its window is there."
  (let ((talk (car *llm-shown*)))
    (when (and talk (llm-talk-answering talk) (not (typep (llm-talk-news talk) 'error)))
      (if (> (%llm-seconds (cdr *llm-shown*)) 0.25)
          (setq *llm-shown* nil)
          (handler-case (when (llm-step talk) (setf (llm-talk-news talk) t))
            (error (c) (setf (llm-talk-news talk) c)))))))

(defun llm-news (talk)
  "For the window, each frame: true when there is more of the answer, or its end."
  (when (llm-talk-answering talk) (setq *llm-shown* (cons talk (get-internal-real-time))))
  (let ((news (shiftf (llm-talk-news talk) nil)))
    (when (typep news 'error) (error news))
    (or (llm-step talk) news)))

(defun llm-rate (talk)
  "Tokens a second, of the answer being made or the last one made."
  (let ((s (if (llm-talk-answering talk) (%llm-seconds (llm-talk-since talk)) (or (second (first *llm-log*)) 0))))
    (if (and (> s 0) (> (llm-talk-made talk) 1)) (/ (- (llm-talk-made talk) 1) s) 0)))

;;; ---- the window ----------------------------------------------------------------------------------------------

(defun llm-files ()
  "The model files at the top of what is mounted, and in its folder models."
  (let ((mounts (find-symbol "CAB-MOUNTS" "MODUS-INT")))
    (loop for at in (and mounts (fboundp mounts) (funcall mounts))
          append (loop for in in '("/*.gguf" "/models/*.gguf")
                       append (ignore-errors (mapcar #'namestring (directory (concatenate 'string (string-right-trim "/" at) in))))))))

(defun %llm-chat-app (fb)
  "A conversation with a model: first the choice of its file, when there is one to make."
  (let ((files (if *llm* nil (llm-files))) (loading nil) (part 0) (talk nil) (said nil) (input "") (trouble nil)
        (dirty t) (up 0)                                   ; UP: rows scrolled back from the end
        (kept nil)                                         ; the rows of what was said before the answer being made
        (painted nil) (painted-for nil)                    ; what each line shows, and in which size and state
        (wrapped nil) (wrapped-to 0)                       ; those of the answer's own paragraphs that are done, and where they end
        (body (glass:default-font)) (bold (glass:default-font t))
        (size 17) (lh 24) (margin 16) (bar 44))
    (symbol-macrolet ((ink (glass:look :ink)) (soft (glass:look :soft)) (paper (glass:look :well)) (mine (glass:look :warm)))
    (labels ((width () (- (glass:fb-width fb) (* 2 margin)))
             (name (path) (subseq path (1+ (or (position #\/ path :from-end t) -1))))
             (lines (text)
               (loop with start = 0 for nl = (position #\Newline text :start start)
                     append (or (%kiln-wrap (subseq text start nl) (width) size body) (list ""))
                     while nl do (setq start (1+ nl))))
             (rows (who text)
               (append (mapcar (lambda (r) (cons who r)) (lines text)) (list (cons who ""))))
             (answer-rows ()
               ;; its rows so far: only the paragraph being written is laid out anew
               (let* ((b (llm-talk-bytes talk)) (end (position 10 b :from-end t)))
                 (when (< (length b) wrapped-to) (setf wrapped nil wrapped-to 0))
                 (when (and end (>= end wrapped-to))
                   (setf wrapped (append wrapped (mapcar (lambda (r) (cons :model r)) (lines (llm-text talk wrapped-to end)))) wrapped-to (1+ end)))
                 (append wrapped (rows :model (llm-text talk wrapped-to)))))
             (answered () (setf kept (append kept (answer-rows)) wrapped nil wrapped-to 0))
             (all-rows () (if (and talk (llm-talk-answering talk)) (append kept (answer-rows)) kept))
             (choose (path) (setf files nil part 0 loading (llm-loading path) dirty t))
             (say ()
               (when (and talk (not (llm-talk-answering talk)) (not (llm-talk-news talk)) (plusp (length (string-trim " " input))))
                 (setf kept (append kept (rows :user input)) said t up 0)
                 (llm-say talk input)
                 (setf input "" dirty t)))
             (status ()
               (cond (trouble trouble)
                     (loading (format nil "Loading, ~D%" (floor (* 100 part))))
                     (talk (let ((r (llm-rate talk)))
                             (format nil "~A~A" (or (illatio::model-name (llm-talk-model talk)) "")
                                     (if (> r 0) (format nil ", ~,1F tokens a second" r) ""))))
                     (files "Which model?")
                     (t "No model: mount a share with a .gguf file (Q8_0)")))
             (paint (place what y height draw)
               ;; what PLACE shows, drawn when that is not what it showed already
               (unless (equal what (svref painted place))
                 (setf (svref painted place) what)
                 (glass:fb-rect fb 0 y (glass:fb-width fb) height paper)
                 (funcall draw)))
             (redraw ()
               (let* ((w (glass:fb-width fb)) (h (glass:fb-height fb)) (top 40) (room (max 1 (floor (- h top bar) lh)))
                      (now (list w h loading files glass:*look*)))
                 (unless (equal now painted-for)
                   (glass:fb-fill fb paper)
                   (setf painted-for now painted (make-array (+ room 2) :initial-element nil)))
                 (let ((s (status)))
                   (paint 0 (list s trouble part) 0 top
                          (lambda ()
                            (glass:fb-text fb margin 10 s :size 14 :color (if trouble (glass:look :bad) soft) :font body)
                            (when loading (glass:fb-rect fb margin 32 (round (* part (width))) 3 soft)))))
                 (if files
                     (loop for f in files for y from top by (* 2 lh)
                           do (glass:fb-text fb margin (+ y 8) (name f) :size size :color ink :font bold))
                     (let* ((rs (all-rows)) (n (length rs)))
                       (setf up (max 0 (min up (- n room))) rs (nthcdr (max 0 (- n room up)) rs))
                       (loop for i from 1 to room for y from top by lh for row = (pop rs)
                             do (paint i row y lh
                                       (lambda ()
                                         (when row
                                           (glass:fb-text fb margin y (cdr row) :size size :color (if (eq (car row) :user) mine ink) :font body)))))))
                 (when talk
                   (let ((shown input))
                     (loop while (and (plusp (length shown)) (> (glass:text-width shown :size size :font body) (- (width) 4)))
                           do (setq shown (subseq shown 1)))
                     (paint (+ room 1) (list shown said) (- h bar) bar
                            (lambda ()
                              (glass:fb-rect fb 0 (- h bar) w 1 (glass:look :line))
                              (if (or said (plusp (length input)))
                                  (glass:fb-text fb margin (- h 32) shown :size size :color ink :font body)
                                  (glass:fb-text fb (+ margin 6) (- h 32) "Say something, then Enter" :size size :color soft :font body))
                              (glass:fb-rect fb (+ margin 1 (glass:text-width shown :size size :font body)) (- h 34) 2 22 (glass:look :warm)))))))))
      (cond (*llm* (setq talk (llm-talk)))
            ((and files (null (rest files))) (choose (first files))))
      (values (lambda (down ks)
                (when (and down talk)
                  (let ((ch (%kiln-keysym-char ks)))
                    (cond ((or (= ks #xff0d) (= ks #xff8d)) (say))
                          ((= ks #xff08) (setf input (subseq input 0 (max 0 (1- (length input))))))
                          ((= ks #xff55) (incf up 10)) ((= ks #xff56) (decf up 10))     ; Page Up, Page Down
                          ((and ch (graphic-char-p ch)) (setf input (concatenate 'string input (string ch)))))
                    (setf dirty t))))
              (lambda (mask x y)
                (declare (ignore x))
                (cond ((logbitp 3 mask) (incf up 3) (setf dirty t))
                      ((logbitp 4 mask) (decf up 3) (setf dirty t))
                      ((and (logbitp 0 mask) files (>= y 40))
                       (let ((f (nth (floor (- y 40) (* 2 lh)) files))) (when f (choose f))))))
              (lambda ()
                (handler-case
                    (cond (trouble nil)
                          (loading
                           (let ((r (funcall loading)))
                             (if (realp r) (setf part r) (setf loading nil talk (llm-talk)))
                             (setf dirty t)))
                          ((and talk (llm-news talk))
                           (unless (llm-talk-answering talk) (answered))
                           (setf dirty t)))
                  (error (c)
                    (when (and talk (llm-talk-answering talk)) (setf (llm-talk-answering talk) nil) (answered))
                    (setf trouble (format nil "~A" c) loading nil dirty t)))
                (when dirty (setf dirty nil) (redraw) t))
              nil
              (lambda ()                                   ; closed: the conversation's memory on the card is free again
                (when talk
                  (setf (llm-talk-answering talk) nil *llm-shown* nil)
                  (illatio::free-context (llm-talk-ctx talk)) (setf talk nil)))
              (lambda (w h)
                ;; what was said is wrapped to the width it was said in; the next answer to the new one
                (glass:fb-resize fb w h) (setf painted-for nil dirty t))
              t)))))

(defun %t4-chat-on-desk (desk dw dh)
  (declare (ignore dw dh))
  (when (nvw-screen) (%kiln-desk-register-app desk "Chat" '%llm-chat-app :width 720 :height 760)))

(pushnew '%t4-chat-on-desk *kiln-desk-setup-hooks*)
(pushnew '%llm-ahead *t4-wait-hooks*)
