;;;; pc-kepler-3d.lisp -- drawing with the 3D engine of a GK104, GK106 or GK107 (class A097): surfaces, shaders,
;;;; textures, a list of triangles.  The state is set as Mesa's nvc0 driver sets it.  After NVG-UP.

(in-package :cl-user)

(defvar *nv3* nil "The 3D engine's buffers: a plist.")

(defun nv3-m (method &rest data) (apply #'nv-mthd 0 method data))
(defun %nv3-hi (x) (logand (ash x -32) #xFF))
(defun %nv3-lo (x) (logand x #xFFFFFFFF))

(defun nvg-big-map (off pa bytes kind)
  "VRAM PA at OFF from +NV-VA+ in big pages, laid out in memory as KIND says (0 pitch, #xFE blocks of colour, #x7B of 32-bit depth)."
  (let ((vas (getf *nvc* :vas)) (va (+ +nv-va+ off)))
    (loop for o from 0 below bytes by #x20000 for a = (+ va o)
          do (nv-vram-w64 (+ (%nvk-table vas a t) (* 8 (ldb (byte 10 17) a))) (logior (ash kind 36) (%nvk-pte (+ pa o) nil))))
    va))

(defun nv3-memory (bytes &key (kind 0) sysmem small)
  "Fresh memory the engine reaches: (address-in-memory address-for-the-engine).  What NV-VRAM-W32 writes and the engine
   reads must be SMALL: big pages lie across the memory's channels in an order the register window does not know."
  (cond
    (*nvq* (if (zerop kind) (nvr-memory bytes :sysmem sysmem) (nvr-picture bytes)))
    (sysmem (nv-vas-alloc bytes :sysmem t))
    (t (let* ((n (* #x20000 (ceiling bytes #x20000))) (pa (nv-vram-alloc n #x20000 nil)) (off (* #x20000 (ceiling (getf *nvc* :va-next) #x20000))))
        (setf (getf *nvc* :va-next) (+ off n))
        (prog1 (list pa (if small (nvk-map* (getf *nvc* :vas) (+ +nv-va+ off) pa n 0) (nvg-big-map off pa n kind))) (nvk-flush (getf *nvc* :vas)))))))

(defun nv3-target (w h &key depth)
  "A W x H picture for drawing on, in blocks of 16 rows of 64 x 8 bytes: colour as the desk's words, or 32-bit depth."
  (let* ((row (* 64 (ceiling (* 4 w) 64))) (rows (* 128 (ceiling h 128))) (m (nv3-memory (* row rows) :kind (if depth #x7B #xFE))))
    (list :pa (first m) :va (second m) :w w :h h :pitch row :size (* row rows) :blocks t)))

;;; Shaders: a header of 20 words says what one reads and writes, and its first instruction sits on 128 bytes
(defun nv3-shader (kind code &key (in 4) (out 4) (gprs 16) number memory)
  "The program CODE (pc-kepler-asm.lisp's) of KIND, :VERTEX or :FRAGMENT, put in the card: (start registers).
   IN counts the words it reads from address #x80 on, OUT those a vertex shader writes there besides the position;
   NUMBER: it reads the vertex's number, MEMORY: it reads memory by address."
  (when *nvq* (return-from nv3-shader (nvr-shader kind code :in in :out out :gprs gprs :number number :memory memory)))
  (let* ((v (nvk-asm code)) (at (+ (* 128 (ceiling (getf *nv3* :code-next) 128)) #x30)) (pa (+ (first (getf *nv3* :code)) at))
         (h (make-array 20 :initial-element 0)))
    (if (eq kind :vertex)
        (setf (svref h 0) #x20461 (svref h 4) #xFF000 (svref h 6) (- (ash 1 in) 1) (svref h 13) (logior #xF000 (logand #xFFFF0000 (ash (- (ash 1 out) 1) 16))))
        (progn (setf (svref h 0) #x21462 (svref h 5) #x80000000 (svref h 18) #xF)
               (dotimes (i in) (setf (svref h (+ 6 (floor i 16))) (logior (svref h (+ 6 (floor i 16))) (ash 2 (* 2 (mod i 16))))))))
    (when number (setf (svref h 10) (ash 1 31)))
    (when memory (setf (svref h 0) (logior (svref h 0) (ash 1 26))))
    (dotimes (i 20) (nv-vram-w32 (+ pa (* 4 i)) (svref h i)))
    (dotimes (i (length v)) (nv-vram-w32 (+ pa 80 (* 4 i)) (svref v i)))
    (setf (getf *nv3* :code-next) (+ at 80 (* 4 (length v)) 256))
    (nv-vram-r32 pa)
    (list at gprs)))

(defun nv3-program (vertex fragment)
  "A pair of shaders written in Lisp (shader.lisp): VERTEX, a function of the vertex's number, answers the position and
   what goes on to the fragment shader, a number after another; FRAGMENT, a function of those, a colour.  A list for NV3-USE."
  (kiln-shader:with-shader ()
    (let* ((out (funcall vertex (kiln-shader:vertex-number))) (n (- (length out) 4)) (color (funcall fragment (kiln-shader:varying 0 n))))
      (flet ((made (kind roots)
               (multiple-value-bind (code gprs number) (nvs-compile roots kind)
                 (nv3-shader kind code :in (if (eq kind :vertex) 0 n) :out n :gprs gprs :number number :memory (find :load code :key #'car)))))
        (list (made :vertex out) (made :fragment color))))))

(defun nv3-storage (stage buffer va)
  "The shader of STAGE (0 vertex, 4 fragment) finds the storage BUFFER of its FETCH at VA, in order with the drawing."
  (let ((cb (second (getf *nv3* :cb))))
    (append (nv3-m #x2380 #x1000 (%nv3-hi cb) (%nv3-lo (+ cb (* stage #x1000))))
            (list (logior (ash 5 29) (ash 3 16) (ash #x238C -2)) (+ +nvs-bases+ (* 8 buffer)) (%nv3-lo va) (%nv3-hi va)))))

(defun nv3-use-shaders (vs fs)
  (when *nvq* (return-from nv3-use-shaders (nvr-use-shaders vs fs)))
  (append (nv3-m #x2040 #x11 (first vs)) (nv3-m #x204C (second vs))
          (nv3-m #x2140 #x51 (first fs)) (nv3-m #x214C (second fs))
          (nv3-m #x0360 #x20164010 #x20) (nv3-m #x196C 0)
          (nv3-m #x021C #x1011)))                          ; the shaders' caches forget what they had

(defun nv3-up ()
  "The 3D class on the channel, its buffers and the state no drawing changes."
  (when *nvq* (return-from nv3-up (nvr-3d-up)))
  (setq *nv3* (list :code-next 0))
  (let ((code (nv3-memory #x80000 :small t)) (temp (nv3-memory #x100000)) (poly (nv3-memory #x100000)) (tex (nv3-memory #x20000 :sysmem t)) (cb (nv3-memory #x10000 :sysmem t)))
    (setf (getf *nv3* :code) code (getf *nv3* :tex) tex (getf *nv3* :cb) cb)
    (nvg-submit
     (append
      (nv3-m 0 #xA097) (nv-mthd 3 0 #x902D)
      (nv3-m #x1558 1) (nv3-m #x0DE4 #x17) (nv3-m #x19CC 0) (nv3-m #x19E0 0 0 0 0 0 0 0 0)
      (nv3-m #x121C 1) (nv3-m #x15B4 0) (nv3-m #x1534 0) (nv3-m #x15D0 0) (nv3-m #x153C 0) (nv3-m #x020C 1) (nv3-m #x0DE8 1) (nv3-m #x133C 1)
      (nv3-m #x135C 0) (nv3-m #x12D4 #x1D01) (nv3-m #x2608 15) (nv3-m #x0D64 8) (nv3-m #x151C 1) (nv3-m #x0308 3)
      ;; what Mesa sets without a name for it
      (nv3-m #x10CC #xFF) (nv3-m #x10E0 #xFF #xFF) (nv3-m #x10EC #xFF #xFF) (nv3-m #x074C #x3F) (nv3-m #x16A8 #x30003) (nv3-m #x1794 #x20002) (nv3-m #x12AC 0)
      (nv3-m #x0218 #x10) (nv3-m #x10FC #x10) (nv3-m #x1290 #x10) (nv3-m #x12D8 #x10 #x10) (nv3-m #x1140 #x10) (nv3-m #x1610 #xE)
      (nv3-m #x164C #x1000) (nv3-m #x030C 0) (nv3-m #x0300 3) (nv3-m #x02D0 #x3FFFFF) (nv3-m #x0FDC 1) (nv3-m #x19C0 1) (nv3-m #x075C 3) (nv3-m #x07FC 1)
      (nv3-m #x1608 (%nv3-hi (second code)) (%nv3-lo (second code)))
      (nv3-m #x0F84 (%nv3-hi (second cb)) (%nv3-lo (+ (second cb) #xF000)))
      (nv3-m #x0790 (%nv3-hi (second temp)) (%nv3-lo (second temp)) 0 #x100000) (nv3-m #x07A0 0) (nv3-m #x077C #xFF000000)
      (nv3-m #x17BC (%nv3-hi (second poly)) (%nv3-lo (second poly)) 3)
      (nv3-m #x1574 (%nv3-hi (second tex)) (%nv3-lo (second tex)) 2047) (nv3-m #x155C (%nv3-hi (second tex)) (%nv3-lo (+ (second tex) #x10000)) 2047)
      (nv3-m #x13AC 0) (nv3-m #x0DF8 0 0) (nv3-m #x1590 #x3F) (nv3-m #x194C 0) (nv3-m #x197C 0) (nv3-m #x10F8 0) (nv3-m #x192C 1)
      (nv3-m #x0C08 0 #x3F800000) (nv3-m #x193C 2)
      (loop for i below 16 append (nv3-m (+ #xE00 (* 16 i)) 1 #x40000000 #x40000000))
      (nv3-m #x037C 1) (nv3-m #x0FAC 1) (nv3-m #x2100 #x40) (nv3-m #x20C0 #x30) (nv3-m #x2080 #x20) (nv3-m #x2000 0) (nv3-m #x15CC 0) (nv3-m #x0DCC 3)
      (nv3-m #x1604 0) (nv3-m #x165C 0) (nv3-m #x15E4 1) (nv3-m #x1234 0)
      ;; the constants of each stage (0 the vertex shader's, 4 the fragment shader's): 0 the caller's, 15 the textures'
      (loop for stage in '(0 4)
            append (append (nv3-m #x2380 #x1000 (%nv3-hi (second cb)) (%nv3-lo (+ (second cb) (* stage #x1000)))) (nv3-m (+ #x2410 (* #x20 stage)) #x01)
                           (nv3-m #x2380 #x100 (%nv3-hi (second cb)) (%nv3-lo (+ (second cb) #x8000))) (nv3-m (+ #x2410 (* #x20 stage)) #xF1)))
      ;; one buffer of vertices, drawing without blending
      (nv3-m #x1A00 #x1111) (nv3-m #x0F90 1) (nv3-m #x0FBC #xFFFF #xFFFF #xFFFF #xFFFF) (nv3-m #x1360 0 0 0 0 0 0 0 0) (nv3-m #x1380 0) (nv3-m #x12EC 0) (nv3-m #x19C4 0) (nv3-m #x0DC8 0)))
    (nvg-sync)))

(defun nv3-constants (stage words)
  "WORDS (32-bit) into the start of STAGE's own constants, in order with the drawing."
  (let ((cb (second (getf *nv3* :cb))))
    (append (nv3-m #x2380 #x1000 (%nv3-hi cb) (%nv3-lo (+ cb (* stage #x1000))))
            (list (logior (ash 5 29) (ash (+ 1 (length words)) 16) (ash #x238C -2)) 0) words)))        ; one step, then data

(defun nv3-draw-on (color &optional depth)
  "Draw on COLOR with DEPTH, both NV3-TARGETs."
  (let ((w (getf color :w)) (h (getf color :h)))
    (append (nv3-m #x0FF4 (ash w 16) (ash h 16))
            (nv3-m #x0800 (%nv3-hi (getf color :va)) (%nv3-lo (getf color :va)) w h #xCF #x40 1 (ash (getf color :size) -2) 0)
            (if depth
                (append (nv3-m #x0FE0 (%nv3-hi (getf depth :va)) (%nv3-lo (getf depth :va)) #xA #x40 (ash (getf depth :size) -2))
                        (nv3-m #x1538 1) (nv3-m #x1228 (getf depth :w) (getf depth :h) #x10001) (nv3-m #x179C 0) (nv3-m #x12CC 1) (nv3-m #x12E8 1) (nv3-m #x130C #x201))
                (append (nv3-m #x1538 0) (nv3-m #x12CC 0) (nv3-m #x12E8 0)))
            (nv3-m #x121C (logior (ash #o76543210 4) 1)) (nv3-m #x15D0 0) (nv3-m #x0E00 1 (ash w 16) (ash h 16)) (nv3-m #x1360 0) (nv3-m #x1918 0)
            (nv3-m #x0C00 (ash w 16) (ash h 16))
            (let ((x (nvk-f32 (/ w 2.0))) (y (/ h 2.0)))
              (nv3-m #x0A00 x (nvk-f32 (- y)) (nvk-f32 1.0) x (nvk-f32 y) 0)))))

(defun nv3-clear (r g b &optional (z 1.0))
  (append (nv3-m #x0D80 (nvk-f32 r) (nvk-f32 g) (nvk-f32 b) (nvk-f32 1.0)) (nv3-m #x0D90 (nvk-f32 z)) (nv3-m #x19D0 #x3D)))

(defun nv3-vertices (va stride bytes &rest counts)
  "Vertices of STRIDE bytes at VA, BYTES in all: attributes of COUNTS floats each, one after another."
  (append (loop for n in counts for i from 0
                for o = 0 then (+ o (* 4 last)) for last = n
                append (nv3-m (+ #x1160 (* 4 i)) (logior (ash o 7) (ash 7 27) (ecase n (4 #x200000) (3 #x400000) (2 #x800000) (1 #x2400000)))))
          (nv3-m #x1C00 (logior #x1000 stride) (%nv3-hi va) (%nv3-lo va) 0)
          (if *nvq* (nv3-m #x0600 (%nv3-hi bytes) (%nv3-lo bytes)) (nv3-m #x1F00 (%nv3-hi (+ va bytes -1)) (%nv3-lo (+ va bytes -1))))))

(defun nv3-draw (first count &optional (primitive 4))
  (append (nv3-m #x1618 primitive) (nv3-m #x0D74 first count) (nv3-m #x1614 0)))

(defun nv3-resolve (color to &optional (x 0) (y 0) (cols (getf color :w)) (rows (getf color :h)))
  "Copy the picture COLOR, or its first COLS and ROWS, to X, Y of the surface TO, whose rows lie one after another: the 2D engine's work."
  (let ((w (getf color :w)) (h (getf color :h)))
    (append (nv3-m #x0110 0)
            (nv-mthd 3 #x230 #xCF 0 #x40 1) (nv-mthd 3 #x244 (getf color :pitch) w h (%nv3-hi (getf color :va)) (%nv3-lo (getf color :va)))
            (nv-mthd 3 #x200 #xCF 1) (nv-mthd 3 #x214 (getf to :pitch) (getf to :w) (getf to :h) (%nv3-hi (getf to :va)) (%nv3-lo (getf to :va)))
            (nv-mthd 3 #x290 0) (nv-mthd 3 #x2AC 3) (nv-mthd 3 #x884 #x3F) (nv-mthd 3 #x888 1) (nv-mthd 3 #x88C 0)
            (nv-mthd 3 #x8B0 x y cols rows 0 1 0 1 0 0 0 0))))

;;; A texture is an entry in one table (where the picture is), a sampler one in another (how it is read);
;;; a shader names both with one word, its unit's in constant buffer 15.
(defun nv3-texture (i s)
  "Entry I of the pictures' table: the surface S (an NV3-TARGET, or an NV-SURFACE, whose rows lie one after another)."
  (let ((at (+ (first (getf *nv3* :tex)) (* 32 i))) (va (getf s :va)) (w (getf s :w)) (h (getf s :h)))
    (loop for x in (if *nvq* (nvr-texture-words s :order '(4 3 2 7)) (list* (logior 8 (* #b1001001001 (ash 2 6)) (ash 4 18) (ash 3 21) (ash 2 24) (ash 7 27))    ; bytes B G R x
                          (%nv3-lo va)
                          (if (getf s :blocks)
                              (list (logior #xC0001000 #x4000 (ash 4 22) (%nv3-hi va)) #x00300000 (logior (ash 1 31) w) (logior (ash 1 16) h) #x03000000 0)
                              (list (logior #xC0001000 #x5C000 (%nv3-hi va)) (getf s :pitch) w (logior (ash 1 16) h) 0 0))))
          for a from at by 4 do (%nvg-w32 a x))
    i))

(defun nv3-sampler (i &key clamp nearest levels)
  "Entry I of the samplers' table; LEVELS: it reads a picture's smaller levels too, up to 8 places of them along a slope."
  (let ((at (+ (first (getf *nv3* :tex)) #x10000 (* 32 i))))
    (loop for x in (list (logior #x26000 (* (if clamp 2 0) #b1001001) (if (and levels (not nearest)) (ash 4 20) 0)) (logior (if nearest #x11 #x22) (cond ((not levels) #x40) (nearest #x80) (t #xC0)))
                        (if levels (ash #xFFF 12) 0) 0 0 0 0 0) for a from at by 4 do (%nvg-w32 a x))
    i))

(defun nv3-tables-changed () (append (nv3-m #x1330 0) (nv3-m #x1334 0)))
(defun nv3-pictures-changed () (nv3-m #x1338 0))

(defun nv3-unit (unit texture sampler)
  "The shaders' UNIT reads TEXTURE by SAMPLER, in order with the drawing."
  (let ((cb (+ (second (getf *nv3* :cb)) #x8000)))
    (append (nv3-m #x2380 #x100 (%nv3-hi cb) (%nv3-lo cb)) (nv3-m #x238C (* 4 unit) (logior texture (ash sampler 20))))))

(defun nv3-bring (from color)
  "The surface FROM, rows one after another, into the NV3-TARGET COLOR of its size: the 2D engine's work."
  (let ((w (getf color :w)) (h (getf color :h)))
    (append (nv3-m #x0110 0)
            (nv-mthd 3 #x230 #xCF 1) (nv-mthd 3 #x244 (getf from :pitch) w h (%nv3-hi (getf from :va)) (%nv3-lo (getf from :va)))
            (nv-mthd 3 #x200 #xCF 0 #x40 1 0) (nv-mthd 3 #x214 (getf color :pitch) w h (%nv3-hi (getf color :va)) (%nv3-lo (getf color :va)))
            (nv-mthd 3 #x290 0) (nv-mthd 3 #x2AC 3) (nv-mthd 3 #x884 #x3F) (nv-mthd 3 #x888 1) (nv-mthd 3 #x88C 0)
            (nv-mthd 3 #x8B0 0 0 w h 0 1 0 1 0 0 0 0))))
