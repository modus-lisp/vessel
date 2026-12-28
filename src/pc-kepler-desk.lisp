;;;; pc-kepler-desk.lisp -- the desk on a Kepler card at the monitor's own size.  The firmware's mode is
;;;; often 1024x768 whatever the monitor is, scaled up by the card, the wrong shape on a wide screen.
;;;; Here the head shows a surface of ours of the raster's full size, and the CPU reaches it through
;;;; BAR1 as it reached the firmware's: the desk draws as on any PC.

(in-package :cl-user)

(defconstant +nvk-screen-at+ #x1000000 "Where in BAR1 the screen is (USERD is at its start).")

(defun nvk-bar-map (offset pa bytes)
  "VRAM PA..PA+BYTES at OFFSET in BAR1, in big pages: the address the CPU sees it at."
  (let ((n (* #x20000 (ceiling bytes #x20000))))
    (when (> (+ offset n) (second (getf *nv* :bar1))) (error "nv: BAR1 has no room for a screen of ~D bytes" bytes))
    (nvk-map (getf *nvc* :bar1-vas) offset pa n nil)
    (nvk-flush (getf *nvc* :bar1-vas) t)
    (+ (first (getf *nv* :bar1)) offset)))

(defvar *nvk-screen* nil "The surface the desk is drawn on, or NIL.")

(defun nvk-screen ()
  "Take a Kepler card's display to the size its monitor is already sent: (address w h pitch), or NIL
   where there is no such card.  Where the firmware's mode is that size too, for the engines: they and
   the firmware's screen cannot both have BAR1.  From NVK-CE-UP on the firmware's
   screen is out of the CPU's reach (BAR1 is ours), so a failure after it gives BAR1 back."
  (let ((found (first (nv-find))))
    (when (and found (nv-take found) (nvk-kepler-p))
      (let* ((r (nvd-raster)) (w (getf r :w)) (h (getf r :h)) (bar1 (getf *nv* :bar1)) (was (nv-r #x1704)))
        (%nv-say "the monitor is sent ~Dx~D" w h)
        (when (and (getf r :or) (<= 640 w 4096) (<= 480 h 2400) (>= w *t4-w*) (>= h *t4-h*)
                   bar1 (< (+ (first bar1) (second bar1)) (ash 1 32)) (nv-dma-arena))
          (handler-case
              (progn
                (nvk-ce-up)
                (let ((s (nv-surface w h)))
                  (nv-fill-rect s 0 0 w h 0) (nv-ce-sync)
                  (let ((base (nvk-bar-map +nvk-screen-at+ (getf s :pa) (* h (getf s :pitch))))
                        (up (nvk-disp-up (getf s :pa) (getf s :pitch))))
                    (%nv-say "screen ~Dx~D at ~X, pitch ~D: ~S" w h base (getf s :pitch) up)
                    (setq *nvk-screen* s)
                    (list base w h (getf s :pitch)))))
            (error (c)
              (nv-w #x1704 was)
              (%nv-say "the firmware's screen stays: ~A" c)
              nil)))))))
