;;;; gpu.lisp -- the GPU from Lisp, shaped like WebGPU: a device's buffers, shader modules and render pipelines,
;;;; and a frame recorded as a render pass -- set the pipeline, bind buffers, draw -- then submitted.  Nothing
;;;; draws until the pass ends; the GPU then runs it while Lisp goes on.
;;;;
;;;; One API, a backend per platform, under the same call names: Metal on the phone and the Mac (called from here,
;;;; darwin-c.lisp), WebGPU in a browser (the web build's bridge, answered in
;;;; JavaScript), Direct3D 11 on Windows (win-host.lisp), OpenGL ES 3.1 on Android (the launcher's C,
;;;; android-services.lisp).  Shaders are the one place they differ: Metal Shading Language, WGSL, HLSL, GLSL ES --
;;;; (gpu-language) says which this platform takes.
;;;;
;;;; GLSL ES: one module holds every stage, compiled once per stage with VERTEX, FRAGMENT or COMPUTE defined (#ifdef
;;;; them), VARYING meaning `out' in the vertex stage and `in' in the fragment's, and the stage's function made its
;;;; main (#version, precision and main are the host's).  A buffer at INDEX is a storage block at binding INDEX
;;;; (`layout(std430, binding = 0) readonly buffer V { float v[]; };'), constants too; a texture at INDEX is
;;;; `layout(binding = INDEX) uniform sampler2D'.  gl_VertexID counts from the draw's first vertex, as Metal's
;;;; vertex_id; depth is 0 near to 1 far, as Metal's (the host maps it).
;;;;
;;;;   (gpu-view x y w h)                       a view the GPU draws; a UI handle (UI-REMOVE removes it)
;;;;   (gpu-shader "msl source")                a shader module
;;;;   (gpu-pipeline shader "vertex_fn" "fragment_fn")
;;;;   (gpu-buffer data)                        DATA: a single-float vector, an (unsigned-byte 8) vector, or a size
;;;;   (gpu-write buffer data &optional offset)
;;;;   (with-gpu-pass (pass view :clear #x101820) (gpu-use pass pipeline) (gpu-bind pass buffer 0) (gpu-draw pass 3))
;;;;
;;;; A single-float vector's payload is IEEE singles already, so vertex data and uniforms go to the GPU as they are.
;;;;
;;;; For 3D: a view has a depth buffer, tested and written by default (GPU-DEPTH changes that); faces are kept both
;;;; ways round unless GPU-CULL says (counter-clockwise is the front).
;;;;   (gpu-view 0 0 0 0)                       a view filling the window, following it as it resizes
;;;;   (gpu-view-size view)                     (values width height) of its drawable, in pixels
;;;;   (gpu-depth pass :test-and-write)         or :none, or :test (see-through things)
;;;;   (gpu-cull pass :back)                    or :none, :front
;;;;   (gpu-constants pass floats index)        a few KB of constants for the next draws (a model matrix): copied
;;;;   (gpu-texture rgba width height)          an RGBA8 texture, mipmapped; RGBA an (unsigned-byte 8) vector
;;;;   (gpu-bind-texture pass texture index)    and a linear, repeating sampler at the same index
;;;;   (gpu-indices list-or-vector)             an index buffer: 16-bit indices, or 32-bit when one is past 65535
;;;;   (gpu-draw-indexed pass indices count)
;;;;
;;;; MORE THAN ONE PASS A FRAME, as WebGPU's loadOp 'load': a pass begun with :CLEAR NIL keeps what the frame's passes
;;;; before it drew, and only the last pass, ended with :PRESENT T (the default), shows the frame.  Every pass starts
;;;; with its depth cleared -- a second camera's pass draws over the first one's picture, not into its depth.
;;;;   (gpu-pass-end pass :present nil)         this pass submitted; the frame goes on in the next one
;;;;   (gpu-viewport pass x y w h)              draw into that rectangle of the view (pixels, from its top left),
;;;;                                            clipped to it: the viewport and the scissor rectangle both
;;;;   (gpu-scissor pass x y w h)               the scissor rectangle alone
;;;;   (gpu-pipeline shader "v" "f" :blend :add)  how its colour goes over what is there: :ALPHA (the default),
;;;;                                            :ADD (source times its alpha, added), :PREMULTIPLIED, or :NONE
;;;;   (gpu-bind-texture pass tex 0 :filter :nearest :wrap :clamp)   the sampler: :LINEAR / :NEAREST, :REPEAT / :CLAMP
;;;;
;;;; COMPUTE, as WebGPU's compute passes: a shader's kernel run over a grid of thread groups, reading and writing
;;;; storage buffers, then read back.  (Direct3D 11 and OpenGL ES so far -- Android's: GLSL compute shaders, buffers and
;;;; constants storage blocks at their indices.  Direct3D: HLSL's [numthreads] kernels, a storage buffer a
;;;; RWByteAddressBuffer at register(uN), a GPU-BUFFER a ByteAddressBuffer at register(tN), constants register(bN).)
;;;;   (gpu-compute shader "kernel")            a compute pipeline
;;;;   (gpu-storage data)                       a buffer kernels read and write: DATA a vector, a size, or
;;;;                                            (:address A N), N bytes of native memory at A (a mapped file's)
;;;;   (with-gpu-compute (pass) (gpu-use pass pipeline) (gpu-bind pass buffer 0) (gpu-constants pass data 0)
;;;;     (gpu-dispatch pass groups-x groups-y groups-z))    submitted when it ends; the GPU runs it while Lisp goes on
;;;;   (gpu-read buffer into &optional offset)  INTO (a single-float or byte vector) filled from BUFFER at OFFSET:
;;;;                                            waits for the GPU to finish what was submitted before

(defpackage #:kiln-gpu
  (:use #:cl)
  (:export #:gpu-view #:gpu-shader #:gpu-pipeline #:gpu-buffer #:gpu-write
           #:gpu-pass-begin #:gpu-pass-end #:with-gpu-pass #:gpu-use #:gpu-bind #:gpu-draw #:floats
           #:gpu-view-size #:gpu-depth #:gpu-cull #:gpu-constants #:gpu-texture #:gpu-bind-texture
           #:gpu-indices #:gpu-draw-indexed #:gpu-print #:gpu-free #:gpu-view-hdr #:gpu-headroom
           #:gpu-language #:gpu-viewport #:gpu-scissor #:gpu-index-bits
           #:gpu-compute #:gpu-storage #:gpu-compute-begin #:gpu-compute-end #:with-gpu-compute #:gpu-dispatch
           #:gpu-read))

(in-package #:kiln-gpu)

;;; ON APPLE'S SYSTEMS, Metal from here (darwin-c.lisp): the device, queues, libraries, pipelines, buffers, textures
;;; and passes by objc_msgSend, and a view that is a plain UIView or NSView with a CAMetalLayer for a sublayer, sized
;;; when a pass begins.  Nothing native.  Its handles are Lisp objects.  Elsewhere (Windows' Direct3D, the web's
;;; WebGPU) the host's gpu_* calls, by SWIFT-CALL, as before.

(defun %darwin-p ()
  "True where darwin-c.lisp was loaded first (it pushes :KILN-C)."
  #+kiln-c t #-kiln-c nil)

#+kiln-c
(progn
(defconstant +bgra8+ 80) (defconstant +rgba8+ 70) (defconstant +rgba16f+ 115) (defconstant +depth32f+ 252)

(defvar *metal* (make-array 9 :initial-element 0)
  "0 the device, 1 the queue, 2..4 the depth states (none, test and write, test only), 5..8 the samplers (+1
   nearest, +2 clamped: %SAMPLER)")

(defstruct (gview (:constructor %make-gview)) view layer (depth 0) (depth-w 0) (depth-h 0) (pixel 1) fill
  (fitted nil) (print nil)
  (frame 0 :documentation "The drawable a frame's earlier passes drew into (retained), until a pass presents it."))
(defstruct (gpipeline (:constructor %make-gpipeline)) descriptor (states '()))
(defstruct (gpass (:constructor %make-gpass)) pool drawable commands encoder view format (w 0) (h 0))
(defstruct (gbuffer (:constructor %make-gbuffer)) buffer length)

(defun %mac-p () (zerop (kiln-c:objc-class "UIApplication")))

(defun %device ()
  (when (zerop (svref *metal* 0))
    (kiln-c:c-library "/System/Library/Frameworks/Metal.framework/Metal")
    (kiln-c:c-library "/System/Library/Frameworks/QuartzCore.framework/QuartzCore")
    (let ((d (kiln-c:c-call "MTLCreateSystemDefaultDevice" :pointer)))
      (setf (svref *metal* 0) d
            (svref *metal* 1) (kiln-c:objc-send d "newCommandQueue" :pointer))
      (flet ((depth (compare write)
               (kiln-c:with-autorelease-pool ()
                 (let ((dd (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "MTLDepthStencilDescriptor") "alloc" :pointer)
                                             "init" :pointer)))
                   (kiln-c:objc-send dd "setDepthCompareFunction:" :void compare)
                   (kiln-c:objc-send dd "setDepthWriteEnabled:" :void (if write 1 0))
                   (prog1 (kiln-c:objc-send d "newDepthStencilStateWithDescriptor:" :pointer dd)
                     (kiln-c:objc-release dd))))))
        (setf (svref *metal* 2) (depth 7 nil)          ; always, no write
              (svref *metal* 3) (depth 3 t)            ; less-or-equal, written
              (svref *metal* 4) (depth 3 nil)))        ; less-or-equal, tested only
      ;; THE SAMPLERS: linear (mipmapped, anisotropic) or nearest (pixels kept square), repeating or clamped
      (dotimes (k 4)
        (let ((sd (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "MTLSamplerDescriptor") "alloc" :pointer) "init" :pointer))
              (nearest (logbitp 0 k)) (clamp (logbitp 1 k)))
          (kiln-c:objc-send sd "setMinFilter:" :void (if nearest 0 1))
          (kiln-c:objc-send sd "setMagFilter:" :void (if nearest 0 1))
          (kiln-c:objc-send sd "setMipFilter:" :void (if nearest 1 2))                ; nearest level / linear
          (kiln-c:objc-send sd "setSAddressMode:" :void (if clamp 0 2))               ; clamp to edge / repeat
          (kiln-c:objc-send sd "setTAddressMode:" :void (if clamp 0 2))
          (unless nearest (kiln-c:objc-send sd "setMaxAnisotropy:" :void 8))
          (setf (svref *metal* (+ 5 k)) (kiln-c:objc-send d "newSamplerStateWithDescriptor:" :pointer sd))
          (kiln-c:objc-release sd)))))
  (svref *metal* 0))

(defun %d-view (x y w h)
  (%device)
  (let* ((fill (and (zerop w) (zerop h)))
         (cls (kiln-c:objc-class (if (%mac-p) "NSView" "UIView")))
         (v (kiln-c:objc-send-main (kiln-c:objc-send-main cls "alloc" :pointer) "initWithFrame:" :pointer
                                   (float x 1d0) (float y 1d0) (float (max w 1) 1d0) (float (max h 1) 1d0)))
         (layer (kiln-c:objc-send-main (kiln-c:objc-class "CAMetalLayer") "layer" :retained))
         (root (kiln-c:ui-root-view)))
    (kiln-c:objc-send-main layer "setDevice:" :void (%device))
    (kiln-c:objc-send-main layer "setPixelFormat:" :void +bgra8+)
    (kiln-c:objc-send-main layer "setFramebufferOnly:" :void 0)           ; a frame can be copied out (printing)
    (if (%mac-p)
        (kiln-c:objc-send-main v "setWantsLayer:" :void 1)
        (kiln-c:objc-send-main v "setUserInteractionEnabled:" :void 0))
    (kiln-c:objc-send-main (kiln-c:objc-send-main v "layer" :pointer) "addSublayer:" :void layer)
    (unless (zerop root)
      (kiln-c:objc-send-main root "addSubview:" :void v)
      (when fill                                   ; the whole window, and following it
        (multiple-value-bind (bx by bw bh) (kiln-c:objc-send-main root "bounds" :doubles)
          (kiln-c:objc-send-main v "setFrame:" :void bx by bw bh))
        (kiln-c:objc-send-main v "setAutoresizingMask:" :void 18)))  ; flexible width and height, both kits
    (let ((g (%make-gview :view v :layer layer :fill fill)))
      (%fit g)
      g)))

(defun %fit (g)
  "G's layer fitted to its view, in pixels (its drawable), when the view's size or the screen's scale changed."
  (multiple-value-bind (bx by bw bh) (kiln-c:objc-send-main (gview-view g) "bounds" :doubles)
    (declare (ignore bx by))
    (let* ((scale (if (%mac-p)
                      (let ((w (kiln-c:objc-send-main (gview-view g) "window" :pointer)))
                        (if (zerop w) 2d0 (kiln-c:objc-send-main w "backingScaleFactor" :double)))
                      (kiln-c:objc-send-main (kiln-c:objc-send-main (kiln-c:objc-class "UIScreen") "mainScreen" :pointer)
                                             "scale" :double)))
           (key (list bw bh scale (gview-pixel g))))
      (unless (equal key (gview-fitted g))
        (setf (gview-fitted g) key)
        (let ((tx (kiln-c:objc-class "CATransaction")) (layer (gview-layer g)) (px (gview-pixel g)))
          (kiln-c:objc-send-main tx "begin" :void)
          (kiln-c:objc-send-main tx "setDisableActions:" :void 1)        ; no animation of the size
          (kiln-c:objc-send-main layer "setFrame:" :void 0d0 0d0 bw bh)
          (kiln-c:objc-send-main layer "setContentsScale:" :void scale)
          (kiln-c:objc-send-main layer "setMagnificationFilter:" :void
                                 (kiln-c:c-variable (if (> px 1) "kCAFilterNearest" "kCAFilterLinear")))
          (kiln-c:objc-send-main layer "setDrawableSize:" :void
                                 (float (max 1 (round (/ (* bw scale) px))) 1d0) (float (max 1 (round (/ (* bh scale) px))) 1d0))
          (kiln-c:objc-send-main tx "commit" :void)))
      (plusp bw))))

(defun %d-view-size (g)
  (unless (gview-view g) (return-from %d-view-size (values 0 0)))   ; removed
  (%fit g)                     ; a size is asked for before anything is drawn: the layer fitted first (as layout did)
  (multiple-value-bind (w h) (kiln-c:objc-send-main (gview-layer g) "drawableSize" :doubles)
    (values (max 0 (round w)) (max 0 (round h)))))

(defun %d-shader (source)
  (let ((err (kiln-c:c-alloc 8)))
    (unwind-protect
         (kiln-c:with-autorelease-pool ()
           (let ((lib (kiln-c:objc-send (%device) "newLibraryWithSource:options:error:" :pointer
                                        (kiln-c:objc-string source) 0 err)))
             (when (zerop lib)
               (let ((e (kiln-c:c-ref err)))
                 (format *error-output* "~&modus gpu: the shader does not compile: ~a~%"
                         (if (zerop e) "?" (kiln-c:c-string (kiln-c:objc-send (kiln-c:objc-send e "localizedDescription" :pointer)
                                                                               "UTF8String" :pointer))))))
             (and (plusp lib) lib)))
      (kiln-c:c-free err))))

(defun %pipeline-state (p format)
  (or (cdr (assoc format (gpipeline-states p)))
      (let ((d (gpipeline-descriptor p)) (err (kiln-c:c-alloc 8)))
        (unwind-protect
             (kiln-c:with-autorelease-pool ()
               (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-send d "colorAttachments" :pointer)
                                                   "objectAtIndexedSubscript:" :pointer 0)
                                 "setPixelFormat:" :void format)
               (let ((st (kiln-c:objc-send (%device) "newRenderPipelineStateWithDescriptor:error:" :pointer d err)))
                 (if (zerop st)
                     (progn (format *error-output* "~&modus gpu: the pipeline does not build~%") nil)
                     (progn (push (cons format st) (gpipeline-states p)) st))))
          (kiln-c:c-free err)))))

(defun %d-pipeline (shader vertex-fn fragment-fn blend)
  (kiln-c:with-autorelease-pool ()
    (let ((v (kiln-c:objc-send shader "newFunctionWithName:" :pointer (kiln-c:objc-string vertex-fn)))
          (f (kiln-c:objc-send shader "newFunctionWithName:" :pointer (kiln-c:objc-string fragment-fn))))
      (when (and (plusp v) (plusp f))
        (let* ((d (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "MTLRenderPipelineDescriptor") "alloc" :pointer)
                                    "init" :pointer))
               (colour (kiln-c:objc-send (kiln-c:objc-send d "colorAttachments" :pointer) "objectAtIndexedSubscript:" :pointer 0)))
          (kiln-c:objc-send d "setVertexFunction:" :void v)
          (kiln-c:objc-send d "setFragmentFunction:" :void f)
          (kiln-c:objc-release v) (kiln-c:objc-release f)
          ;; THE BLEND (%BLEND): MTLBlendFactor 0 zero, 1 one, 4 source alpha, 5 one minus source alpha
          (destructuring-bind (src dst src-a dst-a) (svref #((1 0 1 0) (4 5 1 5) (4 1 1 1) (1 5 1 5)) blend)
            (kiln-c:objc-send colour "setBlendingEnabled:" :void (if (zerop blend) 0 1))
            (kiln-c:objc-send colour "setSourceRGBBlendFactor:" :void src)
            (kiln-c:objc-send colour "setDestinationRGBBlendFactor:" :void dst)
            (kiln-c:objc-send colour "setSourceAlphaBlendFactor:" :void src-a)
            (kiln-c:objc-send colour "setDestinationAlphaBlendFactor:" :void dst-a))
          (kiln-c:objc-send d "setDepthAttachmentPixelFormat:" :void +depth32f+)  ; every view has one
          (let ((p (%make-gpipeline :descriptor d)))
            (and (%pipeline-state p +bgra8+) p)))))))          ; built now, so an error is said now

(defun %d-buffer (data)
  (let* ((n (if (integerp data) data (%bytes data)))
         (b (if (integerp data)
                (kiln-c:objc-send (%device) "newBufferWithLength:options:" :pointer (max n 1) 0)
                (kiln-c:objc-send (%device) "newBufferWithBytes:length:options:" :pointer data n 0))))
    (and (plusp b) (%make-gbuffer :buffer b :length n))))

(defun %d-write (buffer data offset)
  (let ((n (%bytes data)))
    (when (<= (+ offset n) (gbuffer-length buffer))
      (kiln-c:c-call "memcpy" :pointer (+ (kiln-c:objc-send (gbuffer-buffer buffer) "contents" :pointer) offset) data n)
      1)))

(defun %d-pass-begin (g clear)
  (%device)
  (when (and g (gview-view g) (%fit g))                    ; a view UI-REMOVE took: no pass
    (let* ((pool (kiln-c:c-call "objc_autoreleasePoolPush" :pointer))
           ;; a frame's later pass draws into the drawable its first pass took (kept, retained, by GVIEW-FRAME)
           (drawable (if (plusp (gview-frame g)) (gview-frame g) (kiln-c:objc-send (gview-layer g) "nextDrawable" :pointer)))
           (commands (if (zerop drawable) 0 (kiln-c:objc-send (svref *metal* 1) "commandBuffer" :pointer))))
      (if (zerop commands)
          (progn (kiln-c:c-call "objc_autoreleasePoolPop" :void pool) nil)
          (let* ((tex (kiln-c:objc-send drawable "texture" :pointer))
                 (w (kiln-c:objc-send tex "width" :u64)) (h (kiln-c:objc-send tex "height" :u64))
                 (d (kiln-c:objc-send (kiln-c:objc-class "MTLRenderPassDescriptor") "renderPassDescriptor" :pointer))
                 (colour (kiln-c:objc-send (kiln-c:objc-send d "colorAttachments" :pointer) "objectAtIndexedSubscript:" :pointer 0)))
            (kiln-c:objc-send colour "setTexture:" :void tex)
            (kiln-c:objc-send colour "setLoadAction:" :void (if clear 2 1))    ; clear, or load what is there
            (kiln-c:objc-send colour "setStoreAction:" :void 1)      ; store
            (when clear
              (kiln-c:objc-send colour "setClearColor:" :void (/ (ldb (byte 8 16) clear) 255d0) (/ (ldb (byte 8 8) clear) 255d0)
                                (/ (ldb (byte 8 0) clear) 255d0) 1d0))
            ;; THE DEPTH BUFFER, made again when the drawable's size changes (the window resized)
            (unless (and (plusp (gview-depth g)) (= w (gview-depth-w g)) (= h (gview-depth-h g)))
              (kiln-c:objc-release (gview-depth g))
              (let ((td (kiln-c:objc-send (kiln-c:objc-class "MTLTextureDescriptor")
                                          "texture2DDescriptorWithPixelFormat:width:height:mipmapped:" :pointer
                                          +depth32f+ w h 0)))
                (kiln-c:objc-send td "setUsage:" :void 4)            ; render target
                (kiln-c:objc-send td "setStorageMode:" :void 2)      ; private
                (setf (gview-depth g) (kiln-c:objc-send (%device) "newTextureWithDescriptor:" :pointer td)
                      (gview-depth-w g) w (gview-depth-h g) h)))
            (let ((da (kiln-c:objc-send d "depthAttachment" :pointer)))
              (kiln-c:objc-send da "setTexture:" :void (gview-depth g))
              (kiln-c:objc-send da "setLoadAction:" :void 2)
              (kiln-c:objc-send da "setClearDepth:" :void 1d0)
              (kiln-c:objc-send da "setStoreAction:" :void 0))       ; don't care
            (let ((enc (kiln-c:objc-send commands "renderCommandEncoderWithDescriptor:" :pointer d)))
              (kiln-c:objc-send enc "setDepthStencilState:" :void (svref *metal* 3))
              ;; COUNTER-CLOCKWISE IS THE FRONT, as Lisp's geometry is wound (OpenGL's way)
              (kiln-c:objc-send enc "setFrontFacingWinding:" :void 1)
              (kiln-c:objc-send enc "setCullMode:" :void 0)
              (%make-gpass :pool pool :drawable drawable :commands commands :encoder enc :view g :w w :h h
                           :format (kiln-c:objc-send tex "pixelFormat" :u64))))))))

(defun %d-use (pass p)
  (let ((st (%pipeline-state p (gpass-format pass))))
    (when st (kiln-c:objc-send (gpass-encoder pass) "setRenderPipelineState:" :void st) 1)))

(defun %d-bind (pass buffer index stage)
  (let ((e (gpass-encoder pass)) (b (gbuffer-buffer buffer)))
    (unless (= stage 1) (kiln-c:objc-send e "setVertexBuffer:offset:atIndex:" :void b 0 index))
    (unless (= stage 0) (kiln-c:objc-send e "setFragmentBuffer:offset:atIndex:" :void b 0 index))
    1))

(defun %primitive (n) (svref #(3 4 1 0) (min n 3)))          ; triangle, triangle strip, line, point

(defun %d-draw (pass primitive start count)
  (kiln-c:objc-send (gpass-encoder pass) "drawPrimitives:vertexStart:vertexCount:" :void (%primitive primitive) start count)
  1)

(defun %d-depth (pass mode)
  (kiln-c:objc-send (gpass-encoder pass) "setDepthStencilState:" :void (svref *metal* (+ 2 mode))) 1)

(defun %d-cull (pass mode)
  (kiln-c:objc-send (gpass-encoder pass) "setCullMode:" :void (svref #(0 2 1) (min mode 2))) 1)   ; none back front

(defun %d-constants (pass data index stage)
  (let ((n (%bytes data)) (e (gpass-encoder pass)))
    (when (<= n 4096)
      (unless (= stage 1) (kiln-c:objc-send e "setVertexBytes:length:atIndex:" :void data n index))
      (unless (= stage 0) (kiln-c:objc-send e "setFragmentBytes:length:atIndex:" :void data n index))
      1)))

(defun %d-texture (rgba w h)
  (when (and (plusp w) (plusp h))
    (kiln-c:with-autorelease-pool ()
      (let* ((td (kiln-c:objc-send (kiln-c:objc-class "MTLTextureDescriptor")
                                   "texture2DDescriptorWithPixelFormat:width:height:mipmapped:" :pointer +rgba8+ w h 1))
             (tex (progn (kiln-c:objc-send td "setUsage:" :void 1)       ; shader read
                         (kiln-c:objc-send (%device) "newTextureWithDescriptor:" :pointer td)))
             (region (kiln-c:c-alloc 48)))
        (unless (zerop tex)
          (kiln-c:c-set region 24 w) (kiln-c:c-set region 32 h) (kiln-c:c-set region 40 1)   ; origin 0 0 0, size w h 1
          ;; an MTLRegion, 48 bytes, goes by its address (AAPCS64: a struct over 16 bytes)
          (kiln-c:objc-send tex "replaceRegion:mipmapLevel:withBytes:bytesPerRow:" :void region 0 rgba (* 4 w))
          ;; the smaller levels, made by the GPU: a textured floor seen at a slant does not shimmer
          (let* ((cb (kiln-c:objc-send (svref *metal* 1) "commandBuffer" :pointer))
                 (blit (kiln-c:objc-send cb "blitCommandEncoder" :pointer)))
            (kiln-c:objc-send blit "generateMipmapsForTexture:" :void tex)
            (kiln-c:objc-send blit "endEncoding" :void)
            (kiln-c:objc-send cb "commit" :void)))
        (kiln-c:c-free region)
        (and (plusp tex) tex)))))

(defun %d-bind-texture (pass tex index stage sampler-index)
  (let ((e (gpass-encoder pass)) (sampler (svref *metal* (+ 5 sampler-index))))
    (unless (= stage 1)
      (kiln-c:objc-send e "setVertexTexture:atIndex:" :void tex index)
      (kiln-c:objc-send e "setVertexSamplerState:atIndex:" :void sampler index))
    (unless (= stage 0)
      (kiln-c:objc-send e "setFragmentTexture:atIndex:" :void tex index)
      (kiln-c:objc-send e "setFragmentSamplerState:atIndex:" :void sampler index))
    1))

(defun %d-draw-indexed (pass primitive indices count first bytes)
  (when (<= (* bytes (+ first count)) (gbuffer-length indices))
    (kiln-c:objc-send (gpass-encoder pass) "drawIndexedPrimitives:indexCount:indexType:indexBuffer:indexBufferOffset:" :void
                      (%primitive primitive) count (if (= bytes 4) 1 0)      ; MTLIndexTypeUInt16 0, UInt32 1
                      (gbuffer-buffer indices) (* bytes first))
    1))

(defun %clip-rect (pass x y w h)
  "X Y W H (pixels) cut to PASS's drawable: (values x y w h), W and H at least 0."
  (let* ((x0 (max 0 (min x (gpass-w pass)))) (y0 (max 0 (min y (gpass-h pass))))
         (x1 (max x0 (min (+ x w) (gpass-w pass)))) (y1 (max y0 (min (+ y h) (gpass-h pass)))))
    (values x0 y0 (- x1 x0) (- y1 y0))))

(defun %d-scissor (pass x y w h)
  ;; an MTLScissorRect, four NSUIntegers (32 bytes), goes by its address (AAPCS64: a struct over 16 bytes); Metal
  ;; refuses one outside the drawable, so it is cut to it first
  (multiple-value-bind (x y w h) (%clip-rect pass x y w h)
    (let ((r (kiln-c:c-alloc 32)))
      (kiln-c:c-set r 0 x) (kiln-c:c-set r 8 y) (kiln-c:c-set r 16 (max w 1)) (kiln-c:c-set r 24 (max h 1))
      (kiln-c:objc-send (gpass-encoder pass) "setScissorRect:" :void r)
      (kiln-c:c-free r)))
  1)

(defun %d-viewport (pass x y w h)
  ;; an MTLViewport, six doubles (48 bytes, not a homogeneous aggregate of four or fewer): by its address
  (let ((v (kiln-c:c-alloc 48)))
    (loop for value in (list x y w h 0 1) for off from 0 by 8
          do (kiln-c:c-set v off (kiln-c::%double-bits (float value 1d0))))
    (kiln-c:objc-send (gpass-encoder pass) "setViewport:" :void v)
    (kiln-c:c-free v))
  (%d-scissor pass x y w h))

(defun %d-pass-end (pass present)
  (let ((g (gpass-view pass)) (commands (gpass-commands pass)) (printing nil))
    (kiln-c:objc-send (gpass-encoder pass) "endEncoding" :void)
    ;; NOT THE FRAME'S LAST PASS: submitted, and its drawable kept (retained past this pass's pool) for the next
    (unless present
      (when (zerop (gview-frame g))
        (setf (gview-frame g) (kiln-c:objc-send (gpass-drawable pass) "retain" :pointer)))
      (kiln-c:objc-send commands "commit" :void)
      (kiln-c:c-call "objc_autoreleasePoolPop" :void (gpass-pool pass))
      (return-from %d-pass-end 1))
    ;; A FRAME TO PRINT, OR TO SNAPSHOT (VESSEL_SNAPSHOT): copied out of the drawable before it is presented, and
    ;; printed or written once the GPU has done
    (when (and (or (gview-print g) (%snapshot-due)) (= (gpass-format pass) +bgra8+))
      (let* ((tex (kiln-c:objc-send (gpass-drawable pass) "texture" :pointer))
             (w (kiln-c:objc-send tex "width" :u64)) (h (kiln-c:objc-send tex "height" :u64))
             (buffer (kiln-c:objc-send (%device) "newBufferWithLength:options:" :pointer (* w h 4) 0))
             (blit (kiln-c:objc-send commands "blitCommandEncoder" :pointer))
             (origin (kiln-c:c-alloc 24)) (size (kiln-c:c-alloc 24)))
        (kiln-c:c-set size 0 w) (kiln-c:c-set size 8 h) (kiln-c:c-set size 16 1)
        (kiln-c:objc-send blit "copyFromTexture:sourceSlice:sourceLevel:sourceOrigin:sourceSize:toBuffer:destinationOffset:destinationBytesPerRow:destinationBytesPerImage:"
                          :void tex 0 0 origin size buffer 0 (* w 4) (* w h 4))
        (kiln-c:objc-send blit "endEncoding" :void)
        (kiln-c:c-free origin) (kiln-c:c-free size)
        (setf printing (list buffer w h (if (gview-print g) :print :snapshot)) (gview-print g) nil)))
    (kiln-c:objc-send commands "presentDrawable:" :void (gpass-drawable pass))
    (kiln-c:objc-send commands "commit" :void)
    (when (plusp (gview-frame g))                        ; the command buffer holds it now
      (kiln-c:objc-release (gview-frame g))
      (setf (gview-frame g) 0))
    (when printing
      (kiln-c:objc-send commands "waitUntilCompleted" :void)
      (destructuring-bind (buffer w h kind) printing
        (if (eq kind :print) (%print-frame buffer w h) (%snapshot-frame buffer w h))))
    (kiln-c:c-call "objc_autoreleasePoolPop" :void (gpass-pool pass))
    1))

;;; SNAPSHOTS (VESSEL_SNAPSHOT=PATH, as on Windows, win-host.lisp): a view's frame read back from the GPU and written to
;;; PATH as a PPM -- what was drawn, whether or not anything may capture the screen (a terminal's screencapture is
;;; black without the Screen Recording permission).  The VESSEL_SNAPSHOT_FRAMEth frame presented (120), and then the
;;; next one each time PATH.next appears (`touch PATH.next'; it is deleted), looked for every 30 frames.
;;; VESSEL_SNAPSHOT_STEP keeps every how manyth pixel (1, the whole picture).  On the Simulator, pass the variables
;;; as SIMCTL_CHILD_VESSEL_SNAPSHOT and so on.  Read when the first frame is drawn, not when this file loads: a
;;; saved world runs in another process.

(defvar *snapshot* :unread "VESSEL_SNAPSHOT's path, NIL for none; :UNREAD until the first frame")
(defvar *snapshot-state* (make-array 3 :initial-element 0) "0 frames presented, 1 the frame to snapshot, 2 the step")

(defun %env-integer (name default)
  (let ((v (ignore-errors (parse-integer (modus-int::%cli-getenv name)))))
    (if (and v (plusp v)) v default)))

(defun %snapshot-due ()
  "T when the frame being presented is to be snapshotted (and counts it)."
  (when (eq *snapshot* :unread)
    (let ((p (modus-int::%cli-getenv "VESSEL_SNAPSHOT")))
      (setf *snapshot* (and p (plusp (length p)) p)
            (svref *snapshot-state* 1) (%env-integer "VESSEL_SNAPSHOT_FRAME" 120)
            (svref *snapshot-state* 2) (%env-integer "VESSEL_SNAPSHOT_STEP" 1))))
  (when *snapshot*
    (let ((n (incf (svref *snapshot-state* 0))))
      (or (= n (svref *snapshot-state* 1))
          (and (zerop (mod n 30))
               (let ((next (probe-file (concatenate 'string *snapshot* ".next"))))
                 (when next (delete-file next) t)))))))

(defun %snapshot-frame (buffer w h)
  "The frame in BUFFER (BGRA, W x H) written to *SNAPSHOT* as a PPM, every VESSEL_SNAPSHOT_STEPth pixel."
  (let* ((step (svref *snapshot-state* 2)) (sw (floor w step)) (sh (floor h step))
         (header (format nil "P6 ~D ~D 255~C" sw sh #\Newline))
         (n (length header))
         (base (kiln-c:objc-send buffer "contents" :pointer))
         (file (make-array (+ n (* 3 sw sh)) :element-type '(unsigned-byte 8))))
    (declare (type (simple-array (unsigned-byte 8) (*)) file))
    (loop for ch across header for i from 0 do (setf (aref file i) (char-code ch)))
    (dotimes (y sh)
      (let ((row (+ base (* step y w 4))) (o (+ n (* 3 sw y))))
        (dotimes (x sw)
          (let ((px (kiln-c:c-ref-u32 row (* 4 step x))))            ; B G R A, little-endian
            (setf (aref file o) (ldb (byte 8 16) px) (aref file (+ o 1)) (ldb (byte 8 8) px)
                  (aref file (+ o 2)) (ldb (byte 8 0) px))
            (incf o 3)))))
    ;; one WRITE-SEQUENCE, header and pixels together (as win-host.lisp's, for modus's buffered WRITE-BYTE)
    (with-open-file (f *snapshot* :direction :output :element-type '(unsigned-byte 8) :if-exists :supersede)
      (write-sequence file f))
    (kiln-c:objc-release buffer)
    (format t "~&vessel: frame ~D written to ~A (~Dx~D)~%" (svref *snapshot-state* 0) *snapshot* sw sh)))

(defun %print-frame (buffer w h)
  "The frame in BUFFER (BGRA, W x H) to the system's print panel, fitted to the page."
  (kiln-c:with-autorelease-pool ()
    (let* ((data (kiln-c:c-call "CFDataCreate" :pointer 0 (kiln-c:objc-send buffer "contents" :pointer) (* w h 4)))
           (provider (kiln-c:c-call "CGDataProviderCreateWithCFData" :pointer data))
           (space (kiln-c:c-call "CGColorSpaceCreateDeviceRGB" :pointer))
           ;; noneSkipFirst | byteOrder32Little; the last two (interpolate, intent) packed as C packs them on the stack
           (image (kiln-c:c-call "CGImageCreate" :pointer w h 8 32 (* w 4) space (logior 6 8192) provider 0 1)))
      (if (%mac-p)
          (let* ((ns (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSImage") "alloc" :pointer)
                                       "initWithCGImage:size:" :pointer image (float w 1d0) (float h 1d0)))
                 (iv (kiln-c:objc-send-main (kiln-c:objc-send-main (kiln-c:objc-class "NSImageView") "alloc" :pointer)
                                            "initWithFrame:" :pointer 0d0 0d0 (float w 1d0) (float h 1d0)))
                 (info (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "NSPrintInfo") "sharedPrintInfo" :pointer)
                                         "copy" :pointer)))
            (kiln-c:objc-send-main iv "setImage:" :void ns)
            (kiln-c:objc-send-main iv "setImageScaling:" :void 3)                ; proportionally up or down
            (kiln-c:objc-send info "setHorizontalPagination:" :void 1)          ; fit
            (kiln-c:objc-send info "setVerticalPagination:" :void 1)
            (kiln-c:objc-send info "setOrientation:" :void (if (> w h) 1 0))
            (kiln-c:objc-send info "setHorizontallyCentered:" :void 1)
            (kiln-c:objc-send info "setVerticallyCentered:" :void 1)
            (let ((op (kiln-c:objc-send-main (kiln-c:objc-class "NSPrintOperation") "printOperationWithView:printInfo:" :retained iv info))
                  (window (kiln-c:objc-send-main (kiln-c:ui-root-view) "window" :pointer)))
              (kiln-c:objc-send-main op "setJobTitle:" :void (kiln-c:objc-string "Picture"))
              (if (zerop window)
                  (kiln-c:objc-send-main op "runOperation" :bool)
                  (kiln-c:objc-send-main op "runOperationModalForWindow:delegate:didRunSelector:contextInfo:" :void window 0 0 0))))
          (unless (zerop (kiln-c:objc-class "UIPrintInteractionController"))   ; a TV does not print
            (let ((controller (kiln-c:objc-send-main (kiln-c:objc-class "UIPrintInteractionController") "sharedPrintController" :pointer))
                  (info (kiln-c:objc-send (kiln-c:objc-class "UIPrintInfo") "printInfo" :pointer)))
              (kiln-c:objc-send info "setJobName:" :void (kiln-c:objc-string "Picture"))
              (kiln-c:objc-send info "setOutputType:" :void 1)                   ; photo
              (kiln-c:objc-send-main controller "setPrintInfo:" :void info)
              (kiln-c:objc-send-main controller "setPrintingItem:" :void
                                     (kiln-c:objc-send (kiln-c:objc-class "UIImage") "imageWithCGImage:" :pointer image))
              (kiln-c:objc-send-main controller "presentAnimated:completionHandler:" :bool 1 0))))
      (kiln-c:c-call "CGImageRelease" :void image) (kiln-c:c-call "CGColorSpaceRelease" :void space)
      (kiln-c:c-call "CGDataProviderRelease" :void provider) (kiln-c:c-call "CFRelease" :void data)
      (kiln-c:objc-release buffer))))

(defun %tv-hdr-criteria ()
  "A TV's HDR mode as a video player asks for one: 4K HEVC HDR10 (PQ, BT.2020) at the screen's rate."
  (let* ((key (lambda (n) (kiln-c:c-variable n)))
         (keys (mapcar key '("kCMFormatDescriptionExtension_ColorPrimaries" "kCMFormatDescriptionExtension_TransferFunction"
                             "kCMFormatDescriptionExtension_YCbCrMatrix")))
         (vals (mapcar key '("kCMFormatDescriptionColorPrimaries_ITU_R_2020" "kCMFormatDescriptionTransferFunction_SMPTE_ST_2084_PQ"
                             "kCMFormatDescriptionYCbCrMatrix_ITU_R_2020")))
         (kp (kiln-c:c-alloc 24)) (vp (kiln-c:c-alloc 24)) (out (kiln-c:c-alloc 8)))
    (loop for k in keys for v in vals for i from 0 do (kiln-c:c-set kp (* 8 i) k) (kiln-c:c-set vp (* 8 i) v))
    (kiln-c:c-library "/System/Library/Frameworks/CoreMedia.framework/CoreMedia")
    (let ((ext (kiln-c:c-call "CFDictionaryCreate" :pointer 0 kp vp 3
                              (kiln-c:c-symbol "kCFTypeDictionaryKeyCallBacks") (kiln-c:c-symbol "kCFTypeDictionaryValueCallBacks"))))
      (prog1 (when (zerop (kiln-c:c-call "CMVideoFormatDescriptionCreate" :s32 0 #x68766331 3840 2160 ext out))
               (let ((fmt (kiln-c:c-ref out))
                     (rate (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "UIScreen") "mainScreen" :pointer)
                                             "maximumFramesPerSecond" :s64)))
                 (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "AVDisplayCriteria") "alloc" :pointer)
                                   "initWithRefreshRate:formatDescription:" :pointer (float rate 1.0) fmt)))
        (kiln-c:c-call "CFRelease" :void ext)
        (kiln-c:c-free kp) (kiln-c:c-free vp) (kiln-c:c-free out)))))

(defun %tv-p () (and (not (%mac-p)) (plusp (kiln-c:objc-class "AVDisplayManager"))
                     (= 2 (kiln-c:objc-send (kiln-c:objc-send (kiln-c:objc-class "UIDevice") "currentDevice" :pointer)
                                            "userInterfaceIdiom" :s64))))

(defun %d-hdr (g on)
  (let ((layer (gview-layer g)))
    (kiln-c:with-autorelease-pool ()
      (kiln-c:objc-send-main layer "setPixelFormat:" :void (if on +rgba16f+ +bgra8+))
      (let ((space (if on (kiln-c:c-call "CGColorSpaceCreateWithName" :pointer (kiln-c:c-variable "kCGColorSpaceExtendedSRGB")) 0)))
        (kiln-c:objc-send-main layer "setColorspace:" :void space)
        (unless (zerop space) (kiln-c:c-call "CGColorSpaceRelease" :void space)))
      ;; extended range, untone-mapped: preferredDynamicRange where there is one (the only way on a TV), else the
      ;; older switch
      (if (kiln-c:objc-send layer "respondsToSelector:" :bool (kiln-c:objc-sel "setPreferredDynamicRange:"))
          (kiln-c:objc-send-main layer "setPreferredDynamicRange:" :void
                                 (kiln-c:c-variable (if on "CADynamicRangeHigh" "CADynamicRangeStandard")))
          (unless (%tv-p) (kiln-c:objc-send-main layer "setWantsExtendedDynamicRangeContent:" :void (if on 1 0))))
      (when (%tv-p)
        (let* ((window (kiln-c:objc-send-main (gview-view g) "window" :pointer))
               (manager (if (zerop window) 0 (kiln-c:objc-send-main window "avDisplayManager" :pointer))))
          (unless (zerop manager)
            (kiln-c:objc-send-main manager "setPreferredDisplayCriteria:" :void (if on (or (%tv-hdr-criteria) 0) 0))))))
    (setf (gview-fitted g) nil)                                 ; a pipeline follows the format; the layer is refit
    (if on 1 0)))

(defun %d-headroom ()
  (let ((h (if (%mac-p)
               (kiln-c:objc-send-main (kiln-c:objc-send-main (kiln-c:objc-class "NSScreen") "mainScreen" :pointer)
                                      "maximumExtendedDynamicRangeColorComponentValue" :double)
               (kiln-c:objc-send-main (kiln-c:objc-send-main (kiln-c:objc-class "UIScreen") "mainScreen" :pointer)
                                      "currentEDRHeadroom" :double))))
    ;; A TV SAYS NEXT TO NOTHING (1.2 measured in an HDR10 mode while 4x white showed plainly brighter): where it can
    ;; show HDR at all, 4x
    (when (and (%tv-p) (kiln-c:c-library "/System/Library/Frameworks/AVFoundation.framework/AVFoundation")
               (kiln-c:objc-send (kiln-c:objc-class "AVPlayer") "eligibleForHDRPlayback" :bool))
      (setf h (max h 4d0)))
    (max 1d0 h)))

(defun %d-remove (g)
  "G off the screen (UI-REMOVE): its view out of its superview, its layer and depth texture let go."
  (when (gview-view g)
    (kiln-c:objc-send-main (gview-view g) "removeFromSuperview" :void)
    (kiln-c:objc-release (gview-depth g))
    (when (plusp (gview-frame g)) (kiln-c:objc-release (gview-frame g)) (setf (gview-frame g) 0))
    (kiln-c:objc-release (gview-layer g))
    (kiln-c:objc-release (gview-view g))
    ;; all of it forgotten: a frame hook still drawing into G finds no view and no pass begins (its WITH-GPU-PASS
    ;; answers NIL), where the layer's old address would be a freed object's
    (setf (gview-view g) nil (gview-layer g) 0 (gview-depth g) 0 (gview-fitted g) nil)))

(defun %d-free (buffer)
  (when (plusp (gbuffer-length buffer))
    (kiln-c:objc-release (gbuffer-buffer buffer))
    (setf (gbuffer-length buffer) 0)))
)   ; #+kiln-c

;; 32-bit indices: the buffer and its width together, so GPU-DRAW-INDEXED knows; a 16-bit index buffer is the plain
;; buffer, as it always was
(defstruct (%indices32 (:constructor %indices32 (buffer))) buffer)

(defun %bytes (data)
  "DATA's length in bytes: a single-float vector's lanes are 4 bytes, a byte vector's 1."
  (if (eq (array-element-type data) 'single-float) (* 4 (length data)) (length data)))

(defun %call (name &rest args) (apply #'kiln-swift:swift-call name args))

(defvar *direct* nil
  "Where this Lisp drives the host's GPU itself (Android's launcher, vessel's android-services.lisp): a function of
   (OP ARGS &optional DATA NBYTES) taking the per-draw calls that answer nothing, by a keyword (:PIPELINE :BUFFER
   :CONSTANTS :DRAW :DRAW-INDEXED :DEPTH :CULL :TEXTURE :VIEWPORT :SCISSOR :WRITE :PASS-END) and their integer
   arguments, so they skip the bridge.  NIL elsewhere: they go by %CALL.")

;; android-services.lisp is loaded before this file, where it is
(let ((s (and (find-package "VESSEL-ANDROID") (find-symbol "GPU-DIRECT" "VESSEL-ANDROID"))))
  (when (and s (fboundp s)) (setf *direct* (symbol-function s))))

(defmacro %direct-or (op args slow &optional (data nil data-p))
  "ARGS (a list form) to *DIRECT*'s OP, with DATA (a vector, not an (:ADDRESS A N)) when given; else SLOW."
  (let ((d (gensym "D")))
    (if data-p
        `(let ((,d *direct*))
           (if (and ,d (not (consp ,data))) (funcall ,d ,op ,args ,data (%bytes ,data)) ,slow))
        `(let ((,d *direct*)) (if ,d (funcall ,d ,op ,args) ,slow)))))

(defun %data (data)
  "DATA as (values address bytes): a single-float vector's lanes are 4 bytes, a byte vector's 1; (:address A N) is
   N bytes of native memory at A."
  (if (consp data)
      (destructuring-bind (tag a n) data (assert (eq tag :address)) (values a n))
      (values (kiln-swift::%addr data)
              (if (eq (array-element-type data) 'single-float) (* 4 (length data)) (length data)))))

(defun floats (&rest xs)
  "A single-float vector of XS: vertex data or uniforms."
  (let ((v (make-array (length xs) :element-type 'single-float)))
    (loop for x in xs for i from 0 do (setf (aref v i) (float x 1.0)))
    v))

(defun gpu-language ()
  "The shading language this platform's GPU takes: :MSL (Metal), :HLSL (Direct3D), :WGSL (WebGPU) or :GLSL (OpenGL
   ES 3.1, Android)."
  (if (%darwin-p) :msl (case (ignore-errors (%call "gpu_language")) (1 :hlsl) (2 :wgsl) (4 :glsl) (t :msl))))

(defun gpu-view (x y w h)
  (if (%darwin-p) (%d-view x y w h) (%call "gpu_view_new" x y w h)))

;;; HIGH DYNAMIC RANGE: WebGPU's configure({format: 'rgba16float', toneMapping: {mode: 'extended'}}).  The view
;;; draws half floats in extended sRGB: what a shader wrote before looks the same, and past 1.0 is brighter than
;;; white, up to GPU-HEADROOM.  On a TV it also asks for an HDR10 mode (taken when Match Content > Dynamic Range
;;; is on).  Pipelines follow their view's format by themselves.

(defun gpu-view-hdr (view &optional (on t))
  "VIEW in extended range (ON) or back to 8 bits; true if it is HDR now, NIL where the host has no HDR."
  (handler-case (plusp (if (%darwin-p) (%d-hdr view on) (%call "gpu_view_hdr" view (if on 1 0))))
    (error () nil)))

(defun gpu-headroom ()
  "How many times SDR white the screen can show now: 1.0 on an SDR screen, or a TV not yet in an HDR mode."
  (handler-case (if (%darwin-p) (float (%d-headroom) 1.0) (/ (%call "gpu_headroom") 1000.0))
    (error () 1.0)))

(defun gpu-shader (source)
  "A shader module compiled from SOURCE, or NIL (the log says why)."
  (if (%darwin-p)
      (%d-shader source)
      (let* ((b (kiln-swift::%octets source))
             (h (%call "gpu_shader_new" (kiln-swift::%addr b) (length b))))
        (and (plusp h) h))))

(defun %blend (blend) (ecase blend (:none 0) (:alpha 1) ((:add :additive) 2) (:premultiplied 3)))

(defun gpu-pipeline (shader vertex-fn fragment-fn &key (blend :alpha))
  "A render pipeline: SHADER's VERTEX-FN and FRAGMENT-FN, drawing over what is there as BLEND says: :ALPHA (straight
   alpha, over), :ADD (the colour times its alpha, added: light, fire), :PREMULTIPLIED (over, the colour already
   times its alpha) or :NONE (replacing)."
  (let ((b (%blend blend)))
    (if (%darwin-p)
        (and shader (%d-pipeline shader vertex-fn fragment-fn b))
        (let* ((v (kiln-swift::%octets vertex-fn))
               (f (kiln-swift::%octets fragment-fn))
               (h (%call "gpu_pipeline_new" shader (kiln-swift::%addr v) (length v) (kiln-swift::%addr f) (length f) (1+ b))))
          (and (plusp h) h)))))

(defun gpu-buffer (data)
  "A buffer holding a copy of DATA, or of SIZE zero bytes when DATA is an integer."
  (if (%darwin-p)
      (%d-buffer data)
      (let ((h (if (integerp data)
                   (%call "gpu_buffer_new" 0 data)
                   (multiple-value-bind (a n) (%data data) (%call "gpu_buffer_new" a n)))))
        (and (plusp h) h))))

(defun gpu-free (buffer)
  "BUFFER (GPU-BUFFER's or GPU-INDICES's) given back: drawn from no more.  A frame still drawing from it keeps it
   until it is done.  NIL is let be."
  (when (%indices32-p buffer) (setf buffer (%indices32-buffer buffer)))
  (when buffer
    (if (%darwin-p)
        (%d-free buffer)
        (ignore-errors (%call "gpu_buffer_free" buffer))))   ; (a host from before it: kept, as before)
  nil)

(defun gpu-write (buffer data &optional (offset 0))
  (if (%darwin-p)
      (%d-write buffer data offset)
      (%direct-or :write (list buffer offset)
                  (multiple-value-bind (a n) (%data data) (%call "gpu_buffer_write" buffer offset a n))
                  data)))

(defun gpu-pass-begin (view &key (clear 0))
  "A render pass on VIEW, cleared to the colour CLEAR (#xRRGGBB), or keeping what this frame's passes before it drew
   when CLEAR is NIL; its depth cleared either way.  NIL when the view is gone."
  (if (%darwin-p)
      (%d-pass-begin view clear)
      (let ((h (%call "gpu_pass_begin" view (or clear -1))))
        (and (plusp h) h))))

(defun gpu-pass-end (pass &key (present t))
  "Submit PASS: the GPU draws it, and with PRESENT (the frame's last pass) the view shows the frame."
  (if (%darwin-p)
      (%d-pass-end pass present)
      (let ((p (if present 1 2))) (%direct-or :pass-end (list pass p) (%call "gpu_pass_end" pass p)))))

(defmacro with-gpu-pass ((pass view &key (clear 0) (present t)) &body body)
  "Record BODY into a render pass on VIEW and submit it (showing the frame, unless PRESENT is NIL).  NIL, doing
   nothing, when the view is gone."
  `(let ((,pass (gpu-pass-begin ,view :clear ,clear)))
     (when ,pass
       (unwind-protect (progn ,@body) (gpu-pass-end ,pass :present ,present))
       t)))

(defun gpu-viewport (pass x y width height)
  "The draws that follow land in the rectangle X Y WIDTH HEIGHT of the view (pixels, from its top left): mapped to it
   and clipped to it (the scissor rectangle too)."
  (if (%darwin-p)
      (%d-viewport pass x y width height)
      (%direct-or :viewport (list x y width height) (%call "gpu_set_viewport" pass x y width height))))

(defun gpu-scissor (pass x y width height)
  "The draws that follow are clipped to the rectangle X Y WIDTH HEIGHT (pixels, from the view's top left)."
  (if (%darwin-p)
      (%d-scissor pass x y width height)
      (%direct-or :scissor (list x y width height) (%call "gpu_set_scissor" pass x y width height))))

(defstruct (%cpass (:constructor %cpass (host))) host)

(defun %no-compute () (error "kiln-gpu: compute runs on Direct3D so far, not on this platform's GPU"))

(defun gpu-use (pass pipeline)
  (cond ((%cpass-p pass) (%call "gpu_compute_pipeline" (%cpass-host pass) pipeline))
        ((%darwin-p) (%d-use pass pipeline))
        (t (%direct-or :pipeline (list pipeline) (%call "gpu_set_pipeline" pass pipeline)))))

(defun gpu-bind (pass buffer index &key (stage :vertex))
  "BUFFER at INDEX for the vertex function, the fragment function, or :BOTH; in a compute pass, for the kernel."
  (if (%cpass-p pass)
      (%call "gpu_compute_buffer" (%cpass-host pass) buffer index)
      (let ((st (ecase stage (:vertex 0) (:fragment 1) (:both 2))))
        (if (%darwin-p)
            (%d-bind pass buffer index st)
            (%direct-or :buffer (list buffer index) (%call "gpu_set_buffer" pass buffer index st))))))

;;; ---- compute -------------------------------------------------------------------------------------------------

(defun gpu-compute (shader kernel)
  "A compute pipeline: SHADER's KERNEL; NIL if it does not compile (the log says why)."
  (when (%darwin-p) (%no-compute))
  (and shader
       (let* ((k (kiln-swift::%octets kernel))
              (h (%call "gpu_compute_new" shader (kiln-swift::%addr k) (length k))))
         (and (plusp h) h))))

(defun gpu-storage (data)
  "A storage buffer holding DATA (a vector, (:address A N)), or SIZE zero bytes when DATA is an integer."
  (when (%darwin-p) (%no-compute))
  (let ((h (if (integerp data)
               (%call "gpu_storage_new" 0 data)
               (multiple-value-bind (a n) (%data data) (%call "gpu_storage_new" a n)))))
    (and (plusp h) h)))

(defun gpu-compute-begin ()
  (when (%darwin-p) (%no-compute))
  (%cpass (%call "gpu_compute_begin")))

(defun gpu-compute-end (pass)
  "Submit PASS: the GPU runs its dispatches, in order."
  (%call "gpu_compute_end" (%cpass-host pass)))

(defmacro with-gpu-compute ((pass) &body body)
  "Record BODY into a compute pass and submit it."
  `(let ((,pass (gpu-compute-begin)))
     (unwind-protect (progn ,@body) (gpu-compute-end ,pass))))

(defun gpu-dispatch (pass x &optional (y 1) (z 1))
  "The pipeline in use run over X x Y x Z thread groups."
  (%call "gpu_dispatch" (%cpass-host pass) x y z))

(defun gpu-read (buffer into &optional (offset 0))
  "INTO filled from BUFFER at byte OFFSET (as many bytes as INTO holds); INTO.  Waits for the GPU."
  (when (%darwin-p) (%no-compute))
  (multiple-value-bind (a n) (%data into)
    (%call "gpu_buffer_read" buffer offset a n))
  into)

(defun gpu-draw (pass count &key (start 0) (primitive :triangles))
  (let ((p (ecase primitive (:triangles 0) (:triangle-strip 1) (:lines 2) (:points 3))))
    (if (%darwin-p)
        (%d-draw pass p start count)
        (%direct-or :draw (list p start count) (%call "gpu_draw" pass p start count)))))

;;; ---- 3D ------------------------------------------------------------------------------------------------------

(defun %stage (stage) (ecase stage (:vertex 0) (:fragment 1) (:both 2)))

(defun gpu-view-size (view)
  "VIEW's drawable size in pixels: (values width height), 0 0 before it is on the screen."
  (if (%darwin-p)
      (%d-view-size view)
      (let ((s (%call "gpu_view_size" view)))
        (values (floor s 65536) (mod s 65536)))))

(defun gpu-depth (pass mode)
  (let ((m (ecase mode (:none 0) (:test-and-write 1) (:test 2))))
    (if (%darwin-p) (%d-depth pass m) (%direct-or :depth (list m) (%call "gpu_set_depth" pass m)))))

(defun gpu-cull (pass mode)
  (let ((m (ecase mode (:none 0) (:back 1) (:front 2))))
    (if (%darwin-p) (%d-cull pass m) (%direct-or :cull (list m) (%call "gpu_set_cull" pass m)))))

(defun gpu-constants (pass data index &key (stage :both))
  "DATA (a single-float vector, at most 4 KB) as constants at INDEX for the draws that follow: copied now, so the
   next draw's may differ (a model matrix each)."
  (cond ((%cpass-p pass)
         (multiple-value-bind (a n) (%data data)
           (%call "gpu_compute_bytes" (%cpass-host pass) a n index)))
        ((%darwin-p) (%d-constants pass data index (%stage stage)))
        (t (%direct-or :constants (list index)
                       (multiple-value-bind (a n) (%data data) (%call "gpu_set_bytes" pass a n index (%stage stage)))
                       data))))

(defun gpu-texture (rgba width height)
  "An RGBA8 texture of WIDTH x HEIGHT pixels from RGBA (an (unsigned-byte 8) vector, 4 bytes a pixel), with its
   smaller levels made; NIL if it cannot be."
  (assert (>= (length rgba) (* 4 width height)))
  (if (%darwin-p)
      (%d-texture (coerce rgba '(simple-array (unsigned-byte 8) (*))) width height)
      (let ((h (%call "gpu_texture_new" (kiln-swift::%addr rgba) width height)))
        (and (plusp h) h))))

(defun %sampler (filter wrap)
  (+ (ecase filter (:linear 0) (:nearest 1)) (ecase wrap (:repeat 0) ((:clamp :clamp-to-edge) 2))))

(defun gpu-bind-texture (pass texture index &key (stage :fragment) (filter :linear) (wrap :repeat))
  "TEXTURE at INDEX, and a sampler at the same index: FILTER :LINEAR (mipmapped) or :NEAREST (square pixels), WRAP
   :REPEAT or :CLAMP (to the edge)."
  (let ((s (%sampler filter wrap)))
    (if (%darwin-p)
        (%d-bind-texture pass texture index (%stage stage) s)
        (%direct-or :texture (list texture index s)
                    (%call "gpu_set_texture" pass texture index (%stage stage) s)))))


(defun gpu-index-bits (indices) "16 or 32: how wide INDICES' (GPU-INDICES's) entries are." (if (%indices32-p indices) 32 16))

(defun gpu-indices (indices &key bits)
  "An index buffer of INDICES (a list or vector of integers): 16-bit indices, or 32-bit when one is 65536 or more
   (or BITS says 32)."
  (let* ((n (length indices))
         (bytes (if (or (eql bits 32) (and (null bits) (plusp n) (>= (reduce #'max indices) 65536))) 4 2))
         (b (make-array (* bytes n) :element-type '(unsigned-byte 8))))
    (let ((i 0))
      (map nil (lambda (x) (dotimes (k bytes) (setf (aref b (+ i k)) (ldb (byte 8 (* 8 k)) x))) (incf i bytes))
           indices))
    (let ((buffer (gpu-buffer b)))
      (if (and buffer (= bytes 4)) (%indices32 buffer) buffer))))

(defun gpu-draw-indexed (pass indices count &key (first 0) (primitive :triangles))
  "Draw COUNT of INDICES (a GPU-INDICES buffer) from FIRST."
  (let ((p (ecase primitive (:triangles 0) (:triangle-strip 1) (:lines 2) (:points 3)))
        (bits (gpu-index-bits indices))
        (buffer (if (%indices32-p indices) (%indices32-buffer indices) indices)))
    (if (%darwin-p)
        (%d-draw-indexed pass p buffer count first (floor bits 8))
        (%direct-or :draw-indexed (list p buffer count first bits)
                    (%call "gpu_draw_indexed" pass p buffer count first 0 bits)))))

(defun gpu-print (view)
  "VIEW's next frame, copied out of the GPU, to the system's print panel."
  (if (%darwin-p) (progn (setf (gview-print view) t) 1) (%call "gpu_view_print" view)))
