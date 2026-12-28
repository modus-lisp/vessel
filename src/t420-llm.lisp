;;;; t420-llm.lisp -- a language model on the desk's own GPU: illatio's dense path (qwen2, qwen3, llama; Q8_0), its
;;;; kernels Lisp that pc-kepler-gpu.lisp runs.  In an image built --with=illatio.
;;;;
;;;;   (llm-load "/Volumes/models/qwen2.5-0.5b-instruct-q8_0.gguf")     its matrices into the card's memory
;;;;   (llm-ask "The capital of France is" :max-tokens 16)
;;;;
;;;; The file is read by parts (modus's :READ-PART), from a share or wherever one is mounted: it need not fit in memory.

(in-package :cl-user)

(defvar *llm* nil "The model loaded.")
(defvar *llm-log* nil "What loading and asking took, the last first: (what seconds more...).")

(defun %llm-seconds (since) (/ (round (* 100 (- (get-internal-real-time) since)) internal-time-units-per-second) 100.0))

(defun llm-load (path &key (progress 'identity))
  "The model in the file PATH onto the card: its name."
  (let ((t0 (get-internal-real-time)) (illatio::*d3d-chunk-bytes* (* 16 1024 1024)))
    (setq *llm* nil)
    (setq *llm* (illatio::load-model-d3d path :progress progress))
    (push (list :load (%llm-seconds t0)) *llm-log*)
    (illatio::model-name *llm*)))

(defun llm-ask (prompt &key (max-tokens 64) (n-ctx 1024))
  "PROMPT continued, the likeliest token each time: the text, the tokens, and how many a second."
  (let ((t0 (get-internal-real-time)))
    (multiple-value-bind (text ids) (illatio::complete *llm* prompt :max-tokens max-tokens :n-ctx n-ctx)
      (let ((s (%llm-seconds t0)))
        (push (list :ask s (length ids)) *llm-log*)
        (list text ids s)))))
