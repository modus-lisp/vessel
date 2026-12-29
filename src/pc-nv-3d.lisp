;;;; pc-nv-3d.lisp -- drawing with the 3D engine of a card GSP-RM runs (Ampere C797, Ada C997), for pc-kepler-3d.lisp
;;;; and pc-kepler-gpu.lisp, which do the rest: most of the engine's methods are the same since Fermi.  What differs is
;;;; here: a shader has an address of its own and a longer header, pictures in blocks lie in memory of one kind whatever
;;;; they hold, a texture's entry is laid out as Maxwell's, a buffer's end is given as its size, and the screen is the
;;;; window of pc-nv-disp.lisp.  After NVR-GR-UP.  (Mesa: nvk_cmd_draw.c, nvk_shader.c, nak/sph.rs, nil/descriptor.rs.)

(in-package :cl-user)

(defconstant +nvr-picture-kind+ 6 "The kind of memory pictures in blocks lie in (generic, not compressed).")

(defun nvr-picture (bytes)
  "Memory for a picture in blocks, as NVR-MEMORY's: shared out of pages of 2 MB, 64 KB at a time."
  (let ((n (* #x10000 (ceiling bytes #x10000))) (pool (getf *nvq* :pictures)))
    (when (or (null pool) (> n (third pool)))
      (let ((size (* #x200000 (ceiling n #x200000))))
        (setq pool (append (nvr-memory size :kind +nvr-picture-kind+) (list size)))))
    (destructuring-bind (pa va left) pool
      (setf (getf *nvq* :pictures) (list (+ pa n) (+ va n) (- left n)))
      (list pa va))))

(defun %nvr-shader-header (kind in out number memory)
  "The 32 words before a shader's first instruction (version 4 of them)."
  (let ((h (make-array 32 :initial-element 0)))
    (if (eq kind :vertex)
        (setf (svref h 0) #x20481 (svref h 4) #xFF000 (svref h 6) (- (ash 1 in) 1) (svref h 13) (logior #xF000 (logand #xFFFF0000 (ash (- (ash 1 out) 1) 16))))
        (progn (setf (svref h 0) #x21482 (svref h 5) #x80000000 (svref h 18) #xF)
               (dotimes (i in) (setf (svref h (+ 6 (floor i 16))) (logior (svref h (+ 6 (floor i 16))) (ash 2 (* 2 (mod i 16))))))))
    (when (and (eq kind :vertex) (> out 16)) (setf (svref h 14) (ash (- (ash 1 out) 1) -16)))
    (when number (setf (svref h 10) (ash 1 31)))
    (when memory (setf (svref h 0) (logior (svref h 0) (ash 1 26))))
    h))

(defun nvr-shader (kind code &key (in 4) (out 4) (gprs 16) number memory)
  "NV3-SHADER here: (its address, registers, blocks of 256 bytes)."
  (let* ((*nvt-handles* '(15 . 0)) (v (nvt-asm code)) (h (%nvr-shader-header kind in out number memory))
         (at (getf *nv3* :code-next)) (bytes (+ 128 (* 4 (length v)))) (pa (+ (first (getf *nv3* :code)) at)))
    (when (> (+ at bytes 256) #x80000) (error "nv: no room for more shaders"))
    (dotimes (i 32) (nv-vram-w32 (+ pa (* 4 i)) (svref h i)))
    (dotimes (i (length v)) (nv-vram-w32 (+ pa 128 (* 4 i)) (svref v i)))
    (nv-vram-r32 pa)
    (setf (getf *nv3* :code-next) (* 256 (ceiling (+ at bytes 128) 256)))                    ; nothing within what it fetches ahead
    (list (+ (second (getf *nv3* :code)) at) (max 4 (+ 2 gprs)) (min 127 (ceiling bytes 256)))))

(defun nvr-use-shaders (vs fs)
  (flet ((stage (at type group shader)
           (append (nv3-m at type) (nv3-m (+ at 12) (second shader) group (%nv3-hi (first shader)) (%nv3-lo (first shader)) (third shader)))))
    (append (stage #x2040 #x11 0 vs) (nv3-m #x114C 0)                                        ; a vertex shader, not a mesh's
            (stage #x2140 #x51 4 fs)
            (nv3-m #x0360 #x20164010 #x20) (nv3-m #x0210 0) (nv3-m #x0F1C 0) (nv3-m #x196C 0)
            (nv3-m #x021C #x1011))))

(defun nvr-3d-up ()
  "NV3-UP here: the 3D and 2D classes on the channel, the buffers and the state no drawing changes."
  (let ((client (getf *nvc* :client)) (channel (getf *nvq* :channel)) (class (first (getf *nvq* :classes))))
    (nv-rm-alloc client channel #x97000003 class (%nvc-octets 0))
    (nv-rm-alloc client channel #x2D000003 #x902D (%nvc-octets 0))
    (setf (getf *nvq* :drawing) t)
    (setq *nv3* (list :code-next 0))
    (let ((code (nvr-memory #x80000)) (tex (nvr-memory #x20000 :sysmem t)) (cb (nvr-memory #x10000 :sysmem t)))
      (setf (getf *nv3* :code) code (getf *nv3* :tex) tex (getf *nv3* :cb) cb)
      (nvr-gr-submit
       (append
        (nv3-m 0 class) (nv-mthd 3 0 #x902D)
        (nv3-m #x1558 1) (nv3-m #x0DE4 #x17) (nv3-m #x19CC 0) (nv3-m #x19E0 0 0 0 0 0 0 0 0) (nv3-m #x111C 0)
        (nv3-m #x121C 1) (nv3-m #x1534 0) (nv3-m #x15D0 0) (nv3-m #x153C 0) (nv3-m #x020C 1) (nv3-m #x0DE8 0) (nv3-m #x133C 1)
        (nv3-m #x135C 0) (nv3-m #x12D4 #x1D01) (nv3-m #x0D64 8) (nv3-m #x151C 1) (nv3-m #x0D94 (if (= class #xC997) 1 0))
        (nv3-m #x10CC #xFF) (nv3-m #x10E0 #xFF #xFF) (nv3-m #x10EC #xFF #xFF) (nv3-m #x16A8 #x30003) (nv3-m #x1794 #x20002)
        (nv3-m #x0218 #x10) (nv3-m #x10FC #x10) (nv3-m #x1290 #x10) (nv3-m #x12D8 #x10 #x10) (nv3-m #x1140 #x10) (nv3-m #x1610 #xE)
        (nv3-m #x164C #x1000) (nv3-m #x030C 0) (nv3-m #x0300 3) (nv3-m #x0FDC 1) (nv3-m #x19C0 1)
        (nv3-m #x0280 #xA23EB139 #xFB72EA61 #xD950C843 #x88FAC4E5 #x1AB3E1B6 #xA98FEDC2 #x2107654B #xE0539773 #x698BADCF #x71032547 #xDEF05397 #x56789ABC #x1234)
        (nv3-m #x1138 1) (nv3-m #x11F0 0)
        (nv3-m #x0F84 (%nv3-hi (second cb)) (%nv3-lo (+ (second cb) #xF000)))
        (nv3-m #x077C #xFF000000)
        (nv3-m #x1574 (%nv3-hi (second tex)) (%nv3-lo (second tex)) 2047) (nv3-m #x155C (%nv3-hi (second tex)) (%nv3-lo (+ (second tex) #x10000)) 2047)
        (nv3-m #x13AC 0) (nv3-m #x0DF8 0 0) (nv3-m #x1590 #x3F) (nv3-m #x194C 0) (nv3-m #x197C 0) (nv3-m #x10F8 0) (nv3-m #x192C 1)
        (nv3-m #x0C08 0 #x3F800000) (nv3-m #x193C 2)
        (loop for i below 16 append (nv3-m (+ #xE00 (* 16 i)) 1 #x40000000 #x40000000))
        (nv3-m #x037C 1) (nv3-m #x0FAC 1) (nv3-m #x2100 #x40) (nv3-m #x20C0 #x30) (nv3-m #x2080 #x20) (nv3-m #x2000 0) (nv3-m #x15CC 0) (nv3-m #x0DCC 3)
        (nv3-m #x1604 0) (nv3-m #x165C 0) (nv3-m #x15E4 1) (nv3-m #x1234 0)
        (loop for stage in '(0 4)
              append (append (nv3-m #x2380 #x1000 (%nv3-hi (second cb)) (%nv3-lo (+ (second cb) (* stage #x1000)))) (nv3-m (+ #x2410 (* #x20 stage)) #x01)
                             (nv3-m #x2380 #x100 (%nv3-hi (second cb)) (%nv3-lo (+ (second cb) #x8000))) (nv3-m (+ #x2410 (* #x20 stage)) #xF1)))
        (nv3-m #x1A00 #x1111) (nv3-m #x0F90 1) (nv3-m #x0FBC #xFFFF #xFFFF #xFFFF #xFFFF) (nv3-m #x1360 0 0 0 0 0 0 0 0) (nv3-m #x1380 0) (nv3-m #x12EC 0) (nv3-m #x19C4 0) (nv3-m #x0DC8 0)))
      (nvr-gr-sync))))

(defun nvr-texture-words (s &key (order '(2 3 4 7)) (levels 1))
  "A texture's entry: the surface S, in blocks or with its rows one after another.  ORDER: where the four components come
   from (2 to 5: the picture's bytes, 7: one)."
  (let ((va (getf s :va)) (w (getf s :w)) (h (getf s :h)) (blocks (or (getf s :blocks) (getf s :tile))) (e 0))
    (flet ((put (at v) (setq e (logior e (ash v at)))))
      (put 0 8) (dolist (at '(7 10 13 16)) (put at 2))                                       ; four bytes, each 0 to 1
      (loop for at in '(19 22 25 28) for x in order do (put at x))
      (put 32 (%nv3-lo va)) (put 64 (ldb (byte 17 32) va))
      (if blocks
          (progn (put 85 3) (put 99 (ash (or (getf s :tile) #x40) -4)) (put 124 (- levels 1)) (put 151 1))
          (progn (put 85 2) (put 96 (ash (getf s :pitch) -5)) (put 151 7)))
      (when blocks (put 112 1) (put 113 1) (put 114 1))
      (put 128 (- w 1)) (put 157 7) (put 160 (- h 1)) (put 191 1)
      (put 215 2) (put 217 1) (put 228 (- levels 1)))
    (loop for i below 8 collect (ldb (byte 32 (* 32 i)) e))))

;;; ------------------------------------------------------------------
;;; The screen.  The desk draws in system memory and NV-DESK-FRAME sends that to the window; a view of the whole
;;; screen has the window to itself meanwhile.

(defun nvr-desk-surface () "What the desk draws in." (getf *nv-desk* :src))

(defun nvr-window-take () (setf (getf *nv-desk* :held) t))

(defun nvr-window-show (s)
  "Show S from the next blank on, once what was shown before it is on the screen."
  (nvr-window-take)
  (nv-disp-flip s))

(defun nvr-window-give () "The desk's again, whole."
  (nv-disp-flip (getf *nv-desk* :front))
  (nv-desk-changed 0 0 (getf (nvr-desk-surface) :w) (getf (nvr-desk-surface) :h))
  (setf (getf *nv-desk* :held) nil))
