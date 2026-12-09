;;;; win-xr.lisp -- OpenXR on Windows, for kiln-xr (xr.lisp): a headset's two eyes drawn by Direct3D 11, its
;;;; controllers read.  Loaded after win-host.lisp, in its package; it answers the xr_* calls.
;;;;
;;;; One API reaches every PC headset: SteamVR (Index, Vive, and a Quest over Steam Link), Meta's runtime (a Quest
;;;; over Link or Air Link, a Rift), Virtual Desktop (its own runtime, VDXR, or SteamVR's), Windows Mixed Reality --
;;;; each installs an OpenXR runtime, and the Khronos loader (openxr_loader.dll, beside the program) finds the one
;;;; the user made active.  vessel/host/xrsim is a runtime with no headset, for testing.
;;;;
;;;; The session's life, as the spec has it: READY -> xrBeginSession; then each frame xrWaitFrame (the runtime paces
;;;; the app: 72 to 144 Hz, not the desktop's refresh), xrBeginFrame, the eyes drawn into images acquired from the
;;;; runtime's swapchains, xrEndFrame with a projection layer; STOPPING -> xrEndSession; EXITING or LOSS_PENDING ->
;;;; the session and instance destroyed.  Each eye is a kiln-gpu view (gpu_pass_begin draws into its image of the
;;;; moment), so the same drawing code draws a window and an eye.
;;;;
;;;; The poses are in the STAGE space when the runtime has one (its origin on the floor at the play area's centre),
;;;; else LOCAL (where the head started, the floor 1.6 m below: kiln-xr says which).
;;;;
;;;; Bare hands: where the runtime offers XR_EXT_hand_tracking and the headset can track hands (SteamVR with an
;;;; Index's finger tracking, Meta's runtime with a Quest's), a hand tracker each, its 26 joints read each frame.
;;;;
;;;; Struct layouts here were taken from openxr.h 1.1 (offsetof, x64); they are the ABI, fixed since 1.0.

(in-package #:vessel-windows)

(defvar *xm* 0 "OpenXR's scratch memory: structs passed to the runtime.")
(defun xm (i) (+ *xm* (* 1024 i)))        ; 0..15 areas of 1 KB; then +#x4000 the event buffer, +#x6000 frame data

(defvar *xr* nil "The running OpenXR state (an XRS), or NIL.")

(defstruct xrs
  (instance 0) (system 0) (session 0) (space 0) (space-kind :stage) (runtime "")
  (state 0) (running nil) (exit nil) (recenters 0)
  (fns (make-hash-table :test 'equal))
  (eyes nil) (eye-handles nil)                ; per eye: an XEYE; its kiln-gpu view handle
  (frame-state nil) (display-time 0) (should-render nil) (frame-begun nil)
  (action-set 0) (actions nil) (hand-paths nil) (hand-spaces nil)
  (hands (make-array 2 :initial-element nil))
  (trackers nil) (joints (make-array 2 :initial-element nil)))   ; XR_EXT_hand_tracking's, when there; each hand's 208

(defstruct xeye
  (swapchain 0) (w 0) (h 0) (images #()) (rtvs #()) (index 0) (acquired nil)
  (depth 0) (dsv 0) (view nil)
  (pose (make-array 7 :initial-element 0.0)) (fov (make-array 4 :initial-element 0.0)))

;;; ---- calling the loader and the runtime --------------------------------------------------------------------------

(defvar *xr-loader* nil "The loader's xrGetInstanceProcAddr, once loaded: 0 when there is no loader.")

(defun xr-loader ()
  (or *xr-loader*
      (setf *xr-loader*
            (let ((file (let ((e (modus-int::%cli-getenv "KILN_OPENXR_LOADER"))) (if (and e (plusp (length e))) e "openxr_loader.dll"))))
              (multiple-value-bind (f why) (modus-int::w32-proc file "xrGetInstanceProcAddr")
                (when (zerop f) (format t "~&vessel-windows: no OpenXR loader (~A): ~A~%" file why))
                f)))))

(defun xr-fn (name)
  "The runtime's function NAME (xrGetInstanceProcAddr, with the instance once there is one)."
  (let ((xs *xr*))
    (or (and xs (gethash name (xrs-fns xs)))
        (let ((cell (xm 15)))
          (poke64 cell 0)
          (xr-check (s32 (c (xr-loader) (if xs (xrs-instance xs) 0) (ascii-at (+ cell 16) name) cell)) name)
          (let ((f (peek64 cell)))
            (when xs (setf (gethash name (xrs-fns xs)) f))
            f)))))

(defun xr (name &rest args)
  "Call the OpenXR function NAME with ARGS; its XrResult (signed)."
  (s32 (apply #'c (xr-fn name) args)))

(defun xr-check (r what)
  (when (minusp r) (error "vessel-windows: ~A failed: XrResult ~D" what r))
  r)

(defun put-xr-string (a s max)
  (let ((s (if (> (length s) (1- max)) (subseq s 0 (1- max)) s)))
    (ascii-at a s)))

(defun peek-string (a max)
  (let ((out (make-string-output-stream)))
    (loop for i below max for b = (peek8 (+ a i)) until (zerop b) do (write-char (code-char b) out))
    (get-output-stream-string out)))

(defun peekf (a) (modus-int::%bits->single (peek32 a)))
(defun pokef (a x) (poke32 a (fbits x)))

(defun poke-identity-pose (a)
  "An XrPosef at A: no rotation (x y z w = 0 0 0 1), at the origin."
  (zero a 28) (pokef (+ a 12) 1.0))

(defun xr-path (s)
  "The XrPath of the string S."
  (let ((cell (xm 14)))
    (xr-check (xr "xrStringToPath" (xrs-instance *xr*) (ascii-at (+ cell 8) s) cell) s)
    (peek64 cell)))

;;; ---- starting ------------------------------------------------------------------------------------------------------

(defun xr-start (name space-pref)
  "Make an instance, find the headset, start a session on Direct3D's device.  1 when there is a headset; 0 when
   there is no runtime or no headset (or it is not on); negative on an error."
  (when *xr* (return-from xr-start 1))
  (gpu-init)
  (when (zerop *xm*) (setf *xm* (modus-int::w32-alloc #x8000)))
  (when (zerop (xr-loader)) (return-from xr-start 0))
  (handler-case (xr-start-1 name space-pref)
    (error (e)
      (format t "~&vessel-windows: OpenXR: ~A~%" e)
      (ignore-errors (xr-teardown))
      -1)))

(defun instance-extension-p (name)
  "Whether the runtime offers the instance extension NAME (asked before there is an instance)."
  (let ((cell (xm 2)))
    (poke32 cell 0)
    (and (>= (xr "xrEnumerateInstanceExtensionProperties" 0 0 cell 0) 0)
         (let* ((n (peek32 cell)) (props (modus-int::w32-alloc (max 1 (* 152 n)))))   ; once a session: not freed
           (dotimes (i n) (zero (+ props (* 152 i)) 152) (poke32 (+ props (* 152 i)) 2))  ; XR_TYPE_EXTENSION_PROPERTIES
           (and (>= (xr "xrEnumerateInstanceExtensionProperties" 0 n cell props) 0)
                (loop for i below (min n (peek32 cell))
                      thereis (string= name (peek-string (+ props (* 152 i) 16) 128))))))))

(defun xr-start-1 (name space-pref)
  (let ((xs (make-xrs)) (hands (let ((*xr* nil)) (instance-extension-p "XR_EXT_hand_tracking"))))
    (setf *xr* nil)
    ;; THE INSTANCE, with Direct3D 11 the extension enabled
    (let ((ci (xm 0)) (exts (xm 1)))
      (zero ci 328)
      (poke32 ci 3)                                                ; XR_TYPE_INSTANCE_CREATE_INFO
      (put-xr-string (+ ci 24) name 128)                           ; applicationName
      (poke32 (+ ci 152) 1)                                        ; applicationVersion
      (put-xr-string (+ ci 156) "kiln" 128)                        ; engineName
      (poke32 (+ ci 284) 1)
      (poke64 (+ ci 288) #x0001000000000000)                       ; apiVersion 1.0: every runtime takes it
      (ascii-at (+ exts 64) "XR_KHR_D3D11_enable")
      (poke64 exts (+ exts 64))
      (when hands (ascii-at (+ exts 256) "XR_EXT_hand_tracking") (poke64 (+ exts 8) (+ exts 256)))
      (poke32 (+ ci 312) (if hands 2 1)) (poke64 (+ ci 320) exts)
      (let ((cell (xm 2)))
        (poke64 cell 0)
        (let ((r (s32 (c (let ((*xr* nil)) (xr-fn "xrCreateInstance")) ci cell))))
          (when (minusp r)
            (format t "~&vessel-windows: OpenXR: no runtime (xrCreateInstance ~D)~%" r)
            (return-from xr-start-1 0))
          (setf (xrs-instance xs) (peek64 cell)))))
    (setf *xr* xs)
    (let ((p (xm 0)))
      (zero p 160) (poke32 p 32)                                   ; XR_TYPE_INSTANCE_PROPERTIES
      (when (>= (xr "xrGetInstanceProperties" (xrs-instance xs) p) 0)
        (setf (xrs-runtime xs) (peek-string (+ p 24) 128))))
    ;; THE HEADSET: none (switched off, not plugged in) is no error -- 0
    (let ((gi (xm 0)) (cell (xm 2)))
      (zero gi 24) (poke32 gi 4) (poke32 (+ gi 16) 1)              ; XR_TYPE_SYSTEM_GET_INFO, HEAD_MOUNTED_DISPLAY
      (let ((r (xr "xrGetSystem" (xrs-instance xs) gi cell)))
        (when (minusp r)
          (format t "~&vessel-windows: OpenXR (~A): no headset (xrGetSystem ~D)~%" (xrs-runtime xs) r)
          (xr-teardown)
          (return-from xr-start-1 0))
        (setf (xrs-system xs) (peek64 cell))))
    ;; HANDS: the extension, and a headset that can track them
    (when hands
      (let ((sp (xm 0)) (hp (xm 1)))
        (zero sp 304) (poke32 sp 5) (poke64 (+ sp 8) hp)             ; XR_TYPE_SYSTEM_PROPERTIES, next: hand tracking's
        (zero hp 24) (poke32 hp 1000051000)                          ; XR_TYPE_SYSTEM_HAND_TRACKING_PROPERTIES_EXT
        (setf hands (and (>= (xr "xrGetSystemProperties" (xrs-instance xs) (xrs-system xs) sp) 0)
                         (/= 0 (peek32 (+ hp 16)))))))
    ;; THE ADAPTER the runtime wants: Direct3D's device must be on it (a laptop with two GPUs)
    (let ((req (xm 0)))
      (zero req 32) (poke32 req 1000027002)                        ; XR_TYPE_GRAPHICS_REQUIREMENTS_D3D11_KHR
      (xr-check (xr "xrGetD3D11GraphicsRequirementsKHR" (xrs-instance xs) (xrs-system xs) req) "xrGetD3D11GraphicsRequirementsKHR")
      (let ((want (peek64 (+ req 16))) (have (device-luid)))
        (unless (or (zerop want) (= want have))
          (format t "~&vessel-windows: OpenXR: the headset is on another GPU than Direct3D's device (LUID ~X, not ~X)~%"
                  want have))))
    ;; THE SESSION
    (let ((bind (xm 1)) (ci (xm 0)) (cell (xm 2)))
      (zero bind 24) (poke32 bind 1000027000) (poke64 (+ bind 16) *dev*)   ; XrGraphicsBindingD3D11KHR
      (zero ci 32) (poke32 ci 8) (poke64 (+ ci 8) bind) (poke64 (+ ci 24) (xrs-system xs))
      (xr-check (xr "xrCreateSession" (xrs-instance xs) ci cell) "xrCreateSession")
      (setf (xrs-session xs) (peek64 cell)))
    (make-space xs space-pref)
    (make-eyes xs)
    (make-actions xs)
    (when hands (make-hand-trackers xs))
    (format t "~&vessel-windows: OpenXR: ~A, ~A space, eyes ~Dx~D~:[~;, hand tracking~]~%" (xrs-runtime xs)
            (xrs-space-kind xs) (xeye-w (first (xrs-eyes xs))) (xeye-h (first (xrs-eyes xs))) (xrs-trackers xs))
    1))

(defun make-hand-trackers (xs)
  "A tracker for each hand (left, right), or none when the runtime will not make them."
  (let ((ci (xm 0)) (cell (xm 2)) (made '()))
    (dolist (hand '(1 2))                                              ; XR_HAND_LEFT_EXT, XR_HAND_RIGHT_EXT
      (zero ci 24) (poke32 ci 1000051001) (poke32 (+ ci 16) hand)    ; XR_TYPE_HAND_TRACKER_CREATE_INFO_EXT, DEFAULT set
      (poke64 cell 0)
      (if (>= (xr "xrCreateHandTrackerEXT" (xrs-session xs) ci cell) 0)
          (push (peek64 cell) made)
          (progn (dolist (h made) (xr "xrDestroyHandTrackerEXT" h)) (return-from make-hand-trackers nil))))
    (setf (xrs-trackers xs) (nreverse made))))

(defun locate-joints (xs tracker)
  "TRACKER's hand's 26 joints now, in the app's space: 208 floats (each position, orientation x y z w, radius), or
   NIL when it is not tracked as a hand."
  (let ((li (xm 9)) (locs (+ (xm 9) 64)) (arr (xm 10)))               ; ARR: 26 x 40 bytes, into (xm 11)
    (zero li 32) (poke32 li 1000051002) (poke64 (+ li 16) (xrs-space xs)) (poke64 (+ li 24) (xrs-display-time xs))
    (zero locs 32) (poke32 locs 1000051003) (poke32 (+ locs 20) 26) (poke64 (+ locs 24) arr)
    (zero arr 1040)
    (when (and (>= (xr "xrLocateHandJointsEXT" tracker li locs) 0)
               (/= 0 (peek32 (+ locs 16)))                             ; isActive
               (= 3 (logand (peek64 arr) 3)))                          ; the palm's place and turn known
      (loop for k below 26
            for j = (+ arr (* 40 k))                                   ; flags 8, orientation x y z w, position, radius
            nconc (list (peekf (+ j 24)) (peekf (+ j 28)) (peekf (+ j 32))
                        (peekf (+ j 8)) (peekf (+ j 12)) (peekf (+ j 16)) (peekf (+ j 20))
                        (peekf (+ j 36)))))))

(defun device-luid ()
  "The LUID of the adapter Direct3D's device is on (DXGI_ADAPTER_DESC's AdapterLuid, at +296), as one integer."
  (let ((dxgi (created (m *dev* 0 (guid-at (area 1) "54ec77fa-1377-44e6-8c32-88fd5f44c84c") (out0)) "IDXGIDevice")))
    (unwind-protect
         (let ((adapter (created (m dxgi 7 (out0)) "GetAdapter")) (d (area 2)))
           (unwind-protect (progn (zero d 312) (m adapter 8 d) (peek64 (+ d 296)))      ; IDXGIAdapter::GetDesc
             (release adapter)))
      (release dxgi))))

(defun make-space (xs pref)
  "The space the poses are in: STAGE (the floor's centre) if the runtime has it and PREF is not :LOCAL, else LOCAL."
  (let* ((cap 8) (arr (xm 3)) (cell (xm 2)))
    (xr-check (xr "xrEnumerateReferenceSpaces" (xrs-session xs) cap cell arr) "xrEnumerateReferenceSpaces")
    (let* ((kinds (loop for i below (peek32 cell) collect (peek32 (+ arr (* 4 i)))))
           (stage (and (not (eq pref :local)) (member 3 kinds)))
           (ci (xm 0)))
      (zero ci 48) (poke32 ci 37) (poke32 (+ ci 16) (if stage 3 2))     ; STAGE 3, LOCAL 2
      (poke-identity-pose (+ ci 20))
      (xr-check (xr "xrCreateReferenceSpace" (xrs-session xs) ci cell) "xrCreateReferenceSpace")
      (setf (xrs-space xs) (peek64 cell) (xrs-space-kind xs) (if stage :stage :local)))))

;;; ---- the eyes: a swapchain each, its images' render targets, a depth buffer ------------------------------------

(defun pick-format (xs)
  "The colour format: 8-bit sRGB (RGBA, else BGRA), else 8-bit linear.  (values format view-format): the images
   are made typeless where the runtime can, so the render targets see them as UNORM and the shaders' sRGB-encoded
   colours go in as they are -- what the window's back buffer gets."
  (let* ((arr (xm 4)) (cell (xm 2)))
    (xr-check (xr "xrEnumerateSwapchainFormats" (xrs-session xs) 0 cell 0) "xrEnumerateSwapchainFormats")
    (when (> (peek32 cell) 120) (error "vessel-windows: OpenXR: ~D swapchain formats" (peek32 cell)))
    (xr-check (xr "xrEnumerateSwapchainFormats" (xrs-session xs) (peek32 cell) cell arr) "xrEnumerateSwapchainFormats")
    (let ((have (loop for i below (peek32 cell) collect (peek64 (+ arr (* 8 i))))))
      (loop for (f view) in '((29 28) (91 87) (28 28) (87 87))      ; R8G8B8A8_UNORM_SRGB, B8G8R8A8_UNORM_SRGB, the UNORMs
            when (member f have) do (return-from pick-format (values f view)))
      (error "vessel-windows: OpenXR offers no 8-bit colour format (~S)" have))))

(defun make-eyes (xs)
  (let ((cfg (xm 5)) (cell (xm 2)))
    (dotimes (i 2) (zero (+ cfg (* 40 i)) 40) (poke32 (+ cfg (* 40 i)) 41))   ; XR_TYPE_VIEW_CONFIGURATION_VIEW
    (xr-check (xr "xrEnumerateViewConfigurationViews" (xrs-instance xs) (xrs-system xs) 2 2 cell cfg)   ; PRIMARY_STEREO
              "xrEnumerateViewConfigurationViews")
    (multiple-value-bind (format view-format) (pick-format xs)
      (setf (xrs-eyes xs)
            (loop for i below 2
                  collect (let ((w (peek32 (+ cfg (* 40 i) 16))) (h (peek32 (+ cfg (* 40 i) 24))))
                            (make-eye xs w h format view-format)))))
    (setf (xrs-eye-handles xs)
          (loop for e in (xrs-eyes xs) collect (gpu-handle :view (xeye-view e))))))

(defun make-eye (xs w h format view-format)
  (let ((e (make-xeye :w w :h h)) (ci (xm 0)) (cell (xm 2)))
    (zero ci 64) (poke32 ci 9)                                         ; XR_TYPE_SWAPCHAIN_CREATE_INFO
    (poke64 (+ ci 24) (logior 1 32))                                   ; COLOR_ATTACHMENT | SAMPLED
    (poke64 (+ ci 32) format) (poke32 (+ ci 40) 1) (poke32 (+ ci 44) w) (poke32 (+ ci 48) h)
    (poke32 (+ ci 52) 1) (poke32 (+ ci 56) 1) (poke32 (+ ci 60) 1)    ; faces, array, mips
    (xr-check (xr "xrCreateSwapchain" (xrs-session xs) ci cell) "xrCreateSwapchain")
    (setf (xeye-swapchain e) (peek64 cell))
    ;; ITS IMAGES: Direct3D textures, a render target each
    (xr-check (xr "xrEnumerateSwapchainImages" (xeye-swapchain e) 0 cell 0) "xrEnumerateSwapchainImages")
    (let* ((n (peek32 cell)) (arr (xm 6)))
      (when (> n 32) (error "vessel-windows: OpenXR: ~D swapchain images" n))
      (dotimes (k n) (zero (+ arr (* 24 k)) 24) (poke32 (+ arr (* 24 k)) 1000027001))   ; XrSwapchainImageD3D11KHR
      (xr-check (xr "xrEnumerateSwapchainImages" (xeye-swapchain e) n cell arr) "xrEnumerateSwapchainImages")
      (setf (xeye-images e) (coerce (loop for k below n collect (peek64 (+ arr (* 24 k) 16))) 'vector)
            (xeye-rtvs e) (map 'vector (lambda (tex) (image-rtv tex view-format)) (xeye-images e))))
    ;; ITS DEPTH: our own, the image's size
    (let ((d (area 0)))
      (zero d 44)
      (poke32 d w) (poke32 (+ d 4) h) (poke32 (+ d 8) 1) (poke32 (+ d 12) 1)
      (poke32 (+ d 16) 45) (poke32 (+ d 20) 1) (poke32 (+ d 32) #x40)                ; D24S8, DEPTH_STENCIL
      (setf (xeye-depth e) (created (m *dev* 5 d 0 (out0)) "CreateTexture2D (eye depth)"))
      (setf (xeye-dsv e) (created (m *dev* 10 (xeye-depth e) 0 (out0)) "CreateDepthStencilView (eye)")))
    (setf (xeye-view e) (make-view :w w :h h :dsv (xeye-dsv e) :xr e))
    e))

(defun image-rtv (tex view-format)
  "A render target on the swapchain image TEX: as VIEW-FORMAT (UNORM) when the image is typeless, else as it is."
  (let ((d (area 3)))
    (zero d 20)
    (poke32 d view-format) (poke32 (+ d 4) 4)                             ; D3D11_RTV_DIMENSION_TEXTURE2D
    (let ((hr (m *dev* 9 tex d (out0))))
      (if (failed-p hr)
          (created (m *dev* 9 tex 0 (out0)) "CreateRenderTargetView (eye image)")     ; typed: its own format
          (peek64 (cell 0))))))

;;; ---- controllers: one action set, bound for every common controller ---------------------------------------------

(defparameter *xr-actions*
  ;; name type (1 boolean, 2 float, 3 vector2f, 4 pose, 100 vibration)
  '(("grip" 4) ("aim" 4) ("trigger" 2) ("squeeze" 2) ("stick" 3) ("primary" 1) ("secondary" 1)
    ("stick_click" 1) ("menu" 1) ("haptic" 100)))

(defparameter *xr-bindings*
  ;; profile: (action component-path), each for both hands unless the path starts with left/ or right/
  '(("/interaction_profiles/oculus/touch_controller"
     ("grip" "input/grip/pose") ("aim" "input/aim/pose") ("trigger" "input/trigger/value") ("squeeze" "input/squeeze/value")
     ("stick" "input/thumbstick") ("stick_click" "input/thumbstick/click") ("haptic" "output/haptic")
     ("primary" "left/input/x/click") ("secondary" "left/input/y/click") ("menu" "left/input/menu/click")
     ("primary" "right/input/a/click") ("secondary" "right/input/b/click"))
    ("/interaction_profiles/valve/index_controller"
     ("grip" "input/grip/pose") ("aim" "input/aim/pose") ("trigger" "input/trigger/value") ("squeeze" "input/squeeze/value")
     ("stick" "input/thumbstick") ("stick_click" "input/thumbstick/click") ("haptic" "output/haptic")
     ("primary" "input/a/click") ("secondary" "input/b/click"))
    ("/interaction_profiles/htc/vive_controller"
     ("grip" "input/grip/pose") ("aim" "input/aim/pose") ("trigger" "input/trigger/value") ("squeeze" "input/squeeze/click")
     ("stick" "input/trackpad") ("primary" "input/trackpad/click") ("menu" "input/menu/click") ("haptic" "output/haptic"))
    ("/interaction_profiles/microsoft/motion_controller"
     ("grip" "input/grip/pose") ("aim" "input/aim/pose") ("trigger" "input/trigger/value") ("squeeze" "input/squeeze/click")
     ("stick" "input/thumbstick") ("stick_click" "input/thumbstick/click") ("primary" "input/trackpad/click")
     ("menu" "input/menu/click") ("haptic" "output/haptic"))
    ("/interaction_profiles/khr/simple_controller"
     ("grip" "input/grip/pose") ("aim" "input/aim/pose") ("trigger" "input/select/click") ("menu" "input/menu/click")
     ("haptic" "output/haptic"))))

(defun make-actions (xs)
  (let ((inst (xrs-instance xs)) (cell (xm 2)))
    (setf (xrs-hand-paths xs) (list (xr-path "/user/hand/left") (xr-path "/user/hand/right")))
    (let ((ci (xm 0)))
      (zero ci 216) (poke32 ci 28)                                       ; XR_TYPE_ACTION_SET_CREATE_INFO
      (ascii-at (+ ci 16) "kiln") (ascii-at (+ ci 80) "kiln")
      (xr-check (xr "xrCreateActionSet" inst ci cell) "xrCreateActionSet")
      (setf (xrs-action-set xs) (peek64 cell)))
    (let ((subs (xm 1)))
      (poke64 subs (first (xrs-hand-paths xs))) (poke64 (+ subs 8) (second (xrs-hand-paths xs)))
      (dolist (a *xr-actions*)
        (destructuring-bind (name type) a
          (let ((ci (xm 0)))
            (zero ci 224) (poke32 ci 29)                                   ; XR_TYPE_ACTION_CREATE_INFO
            (ascii-at (+ ci 16) name) (poke32 (+ ci 80) type)
            (poke32 (+ ci 84) 2) (poke64 (+ ci 88) subs)
            (ascii-at (+ ci 96) (substitute #\Space #\_ name))
            (xr-check (xr "xrCreateAction" (xrs-action-set xs) ci cell) name)
            (push (cons name (peek64 cell)) (xrs-actions xs))))))
    ;; SUGGESTED BINDINGS: a runtime takes those of the profiles it has (and may map them onto others: SteamVR, VD)
    (dolist (prof *xr-bindings*)
      (let ((pairs '()))
        (dolist (b (rest prof))
          (destructuring-bind (action comp) b
            (let ((sides (cond ((eql 0 (search "left/" comp)) (list (cons "left" (subseq comp 5))))
                               ((eql 0 (search "right/" comp)) (list (cons "right" (subseq comp 6))))
                               (t (list (cons "left" comp) (cons "right" comp))))))
              (dolist (s sides)
                (push (cons (action-handle action) (xr-path (format nil "/user/hand/~A/~A" (car s) (cdr s)))) pairs)))))
        (let ((arr (xm 8)) (sb (xm 0)))
          (loop for (a . p) in pairs for i from 0
                do (poke64 (+ arr (* 16 i)) a) (poke64 (+ arr (* 16 i) 8) p))
          (zero sb 40) (poke32 sb 51)                                       ; ..._SUGGESTED_BINDING
          (poke64 (+ sb 16) (xr-path (first prof))) (poke32 (+ sb 24) (length pairs)) (poke64 (+ sb 32) arr)
          (let ((r (xr "xrSuggestInteractionProfileBindings" inst sb)))
            (when (minusp r) (format t "~&vessel-windows: OpenXR: bindings for ~A refused (~D)~%" (first prof) r))))))
    (let ((ai (xm 0)) (arr (xm 1)))
      (poke64 arr (xrs-action-set xs))
      (zero ai 32) (poke32 ai 60) (poke32 (+ ai 16) 1) (poke64 (+ ai 24) arr)
      (xr-check (xr "xrAttachSessionActionSets" (xrs-session xs) ai) "xrAttachSessionActionSets"))
    ;; A SPACE FOR EACH HAND'S GRIP AND AIM
    (setf (xrs-hand-spaces xs)
          (loop for hand in (xrs-hand-paths xs)
                collect (loop for pose in '("grip" "aim")
                              collect (let ((ci (xm 0)))
                                        (zero ci 64) (poke32 ci 38)
                                        (poke64 (+ ci 16) (action-handle pose)) (poke64 (+ ci 24) hand)
                                        (poke-identity-pose (+ ci 32))
                                        (xr-check (xr "xrCreateActionSpace" (xrs-session xs) ci cell) "xrCreateActionSpace")
                                        (peek64 cell)))))))

(defun action-handle (name) (cdr (assoc name (xrs-actions *xr*) :test #'string=)))

;;; ---- the session's states ----------------------------------------------------------------------------------------

(defun xr-poll-events (xs)
  (let ((buf (+ *xm* #x4000)))
    (loop
      (zero buf 32) (poke32 buf 16)                                          ; XR_TYPE_EVENT_DATA_BUFFER
      (unless (= (xr "xrPollEvent" (xrs-instance xs) buf) 0) (return))      ; XR_EVENT_UNAVAILABLE 4
      (case (peek32 buf)
        (18 (let ((state (peek32 (+ buf 24))))                              ; SESSION_STATE_CHANGED
              (setf (xrs-state xs) state)
              (case state
                (2 (let ((bi (xm 0)))                                       ; READY: begin, stereo
                     (zero bi 24) (poke32 bi 10) (poke32 (+ bi 16) 2)
                     (xr-check (xr "xrBeginSession" (xrs-session xs) bi) "xrBeginSession")
                     (setf (xrs-running xs) t *xr-pacing* t)))
                (6 (xr "xrEndSession" (xrs-session xs))                     ; STOPPING
                   (setf (xrs-running xs) nil *xr-pacing* nil))
                ((7 8) (setf (xrs-exit xs) t)))))                           ; LOSS_PENDING, EXITING
        (40 (when (= (peek32 (+ buf 24)) (if (eq (xrs-space-kind xs) :stage) 3 2)) ; REFERENCE_SPACE_CHANGE_PENDING:
              (incf (xrs-recenters xs))))                                    ;   ours moved (a recentre)
        (17 (setf (xrs-exit xs) t))))))                                     ; INSTANCE_LOSS_PENDING

;;; ---- a frame -------------------------------------------------------------------------------------------------------

(defun xr-frame-begin ()
  "2: draw the eyes (then xr_frame_end); 1: a frame not shown (nothing to draw: xr_frame_end submits none);
   0: no session running (draw the window as usual); -1: the session is over (xr_stop)."
  (let ((xs *xr*))
    (unless xs (return-from xr-frame-begin -1))
    (xr-poll-events xs)
    (when (xrs-exit xs) (return-from xr-frame-begin -1))
    (unless (xrs-running xs) (return-from xr-frame-begin 0))
    (let ((fs (+ *xm* #x6000)))
      (zero fs 40) (poke32 fs 44)                                            ; XR_TYPE_FRAME_STATE
      (xr-check (gc-safe-xr "xrWaitFrame" (xrs-session xs) 0 fs) "xrWaitFrame")
      (setf (xrs-display-time xs) (peek64 (+ fs 16)) (xrs-should-render xs) (/= 0 (peek32 (+ fs 32)))))
    (let ((bi (xm 0)))
      (zero bi 16) (poke32 bi 46)
      (xr-check (xr "xrBeginFrame" (xrs-session xs) bi) "xrBeginFrame")
      (setf (xrs-frame-begun xs) t))
    (sync-hands xs)
    (unless (xrs-should-render xs) (return-from xr-frame-begin 1))
    (locate-eyes xs)
    ;; each eye's image for this frame: acquired, waited for, its render target the eye view's
    (dolist (e (xrs-eyes xs))
      (let ((cell (xm 2)) (wi (xm 0)))
        (xr-check (xr "xrAcquireSwapchainImage" (xeye-swapchain e) 0 cell) "xrAcquireSwapchainImage")
        (setf (xeye-index e) (peek32 cell) (xeye-acquired e) t)
        (zero wi 24) (poke32 wi 56) (poke64 (+ wi 16) #x7FFFFFFFFFFFFFFF)       ; XR_INFINITE_DURATION
        (xr-check (gc-safe-xr "xrWaitSwapchainImage" (xeye-swapchain e) wi) "xrWaitSwapchainImage")
        (setf (view-rtv (xeye-view e)) (aref (xeye-rtvs e) (xeye-index e)))))
    2))

(defun gc-safe-xr (name &rest args)
  "A call that may block (xrWaitFrame paces the app): made so a collection on another thread need not wait for it."
  (s32 (apply #'gc-safe (xr-fn name) args)))

(defun locate-eyes (xs)
  (let ((li (xm 0)) (vs (xm 1)) (views (xm 2)) (cell (xm 3)))
    (zero li 40) (poke32 li 6) (poke32 (+ li 16) 2) (poke64 (+ li 24) (xrs-display-time xs)) (poke64 (+ li 32) (xrs-space xs))
    (zero vs 24) (poke32 vs 11)
    (dotimes (i 2) (zero (+ views (* 64 i)) 64) (poke32 (+ views (* 64 i)) 7))
    (when (>= (xr "xrLocateViews" (xrs-session xs) li vs 2 cell views) 0)
      (loop for e in (xrs-eyes xs) for i from 0
            do (let ((v (+ views (* 64 i))))
                 ;; pose: orientation x y z w at +16, position at +32; kept as px py pz qx qy qz qw
                 (dotimes (k 3) (setf (aref (xeye-pose e) k) (peekf (+ v 32 (* 4 k)))))
                 (dotimes (k 4) (setf (aref (xeye-pose e) (+ 3 k)) (peekf (+ v 16 (* 4 k)))))
                 (dotimes (k 4) (setf (aref (xeye-fov e) k) (peekf (+ v 44 (* 4 k))))))))))

(defun sync-hands (xs)
  (let ((si (xm 0)) (active (xm 1)))
    (poke64 active (xrs-action-set xs)) (poke64 (+ active 8) 0)
    (zero si 32) (poke32 si 61) (poke32 (+ si 16) 1) (poke64 (+ si 24) active)
    (xr "xrSyncActions" (xrs-session xs) si))                                 ; NOT_FOCUSED: the hands read idle
  (loop for hand in (xrs-hand-paths xs) for spaces in (xrs-hand-spaces xs) for i from 0
        do (setf (aref (xrs-hands xs) i) (read-hand xs hand spaces)))
  (loop for tracker in (xrs-trackers xs) for i from 0
        do (setf (aref (xrs-joints xs) i) (locate-joints xs tracker))))

(defun action-value (xs name hand type)
  "The action NAME's state for HAND: (values value active); a vector2f's value is (x . y)."
  (let ((gi (xm 4)) (st (xm 5)))
    (zero gi 32) (poke32 gi 58) (poke64 (+ gi 16) (action-handle name)) (poke64 (+ gi 24) hand)
    (zero st 48)
    (ecase type
      (:boolean (poke32 st 23) (xr "xrGetActionStateBoolean" (xrs-session xs) gi st)
       (values (/= 0 (peek32 (+ st 16))) (/= 0 (peek32 (+ st 32)))))
      (:float (poke32 st 24) (xr "xrGetActionStateFloat" (xrs-session xs) gi st)
       (values (peekf (+ st 16)) (/= 0 (peek32 (+ st 32)))))
      (:vector2f (poke32 st 25) (xr "xrGetActionStateVector2f" (xrs-session xs) gi st)
       (values (cons (peekf (+ st 16)) (peekf (+ st 20))) (/= 0 (peek32 (+ st 40))))))))

(defun locate (xs space)
  "SPACE's pose in the app's space, now: (px py pz qx qy qz qw) and whether it is valid, or NIL."
  (let ((loc (xm 6)))
    (zero loc 56) (poke32 loc 42)
    (when (>= (xr "xrLocateSpace" space (xrs-space xs) (xrs-display-time xs) loc) 0)
      (let ((flags (peek64 (+ loc 16))))
        (when (= 3 (logand flags 3))                                            ; orientation and position valid
          (append (loop for k below 3 collect (peekf (+ loc 40 (* 4 k))))
                  (loop for k below 4 collect (peekf (+ loc 24 (* 4 k))))))))))

(defun read-hand (xs hand spaces)
  "A hand's 20 floats: grip pose (7), aim pose (7), trigger, squeeze, stick x y, buttons (bits: primary,
   secondary, stick click, menu), tracked (bit 0 grip, bit 1 aim)."
  (let* ((grip (locate xs (first spaces))) (aim (locate xs (second spaces)))
         (stick (action-value xs "stick" hand :vector2f))
         (buttons (loop for b in '("primary" "secondary" "stick_click" "menu") for bit from 0
                        sum (if (action-value xs b hand :boolean) (ash 1 bit) 0))))
    (append (or grip '(0 0 0 0 0 0 1)) (or aim grip '(0 0 0 0 0 0 1))
            (list (action-value xs "trigger" hand :float) (action-value xs "squeeze" hand :float)
                  (car stick) (cdr stick) buttons (+ (if grip 1 0) (if aim 2 0))))))

(defun xr-frame-end ()
  (let ((xs *xr*))
    (unless (and xs (xrs-frame-begun xs)) (return-from xr-frame-end 0))
    (setf (xrs-frame-begun xs) nil)
    (let ((shown (and (xrs-should-render xs) (every #'xeye-acquired (xrs-eyes xs)))))
      (dolist (e (xrs-eyes xs))
        (when (xeye-acquired e)
          (setf (xeye-acquired e) nil (view-rtv (xeye-view e)) 0)
          (xr "xrReleaseSwapchainImage" (xeye-swapchain e) 0)))
      (let* ((pv (+ *xm* #x6100)) (layer (+ *xm* #x6200)) (layers (+ *xm* #x6240)) (ei (xm 0)))
        (when shown
          (loop for e in (xrs-eyes xs) for i from 0
                do (let ((v (+ pv (* 96 i))))
                     (zero v 96) (poke32 v 48)                                  ; ..._PROJECTION_VIEW
                     (dotimes (k 4) (pokef (+ v 16 (* 4 k)) (aref (xeye-pose e) (+ 3 k))))
                     (dotimes (k 3) (pokef (+ v 32 (* 4 k)) (aref (xeye-pose e) k)))
                     (dotimes (k 4) (pokef (+ v 44 (* 4 k)) (aref (xeye-fov e) k)))
                     (poke64 (+ v 64) (xeye-swapchain e))
                     (poke32 (+ v 72) 0) (poke32 (+ v 76) 0) (poke32 (+ v 80) (xeye-w e)) (poke32 (+ v 84) (xeye-h e))
                     (poke32 (+ v 88) 0)))
          (zero layer 48) (poke32 layer 35) (poke64 (+ layer 24) (xrs-space xs))
          (poke32 (+ layer 32) 2) (poke64 (+ layer 40) pv)
          (poke64 layers layer))
        (zero ei 40) (poke32 ei 12) (poke64 (+ ei 16) (xrs-display-time xs))
        (poke32 (+ ei 24) 1)                                                    ; OPAQUE
        (poke32 (+ ei 28) (if shown 1 0)) (poke64 (+ ei 32) layers)
        (xr-check (xr "xrEndFrame" (xrs-session xs) ei) "xrEndFrame")))
    0))

;;; ---- stopping ------------------------------------------------------------------------------------------------------

(defun xr-teardown ()
  (let ((xs *xr*))
    (when xs
      (dolist (e (xrs-eyes xs))
        (loop for r across (xeye-rtvs e) do (release r))
        (release (xeye-dsv e)) (release (xeye-depth e))
        (unless (zerop (xeye-swapchain e)) (xr "xrDestroySwapchain" (xeye-swapchain e))))
      (dolist (h (xrs-eye-handles xs)) (remhash h *ctls*))
      (dolist (pair (xrs-hand-spaces xs)) (dolist (s pair) (xr "xrDestroySpace" s)))
      (dolist (h (xrs-trackers xs)) (xr "xrDestroyHandTrackerEXT" h))
      (unless (zerop (xrs-space xs)) (xr "xrDestroySpace" (xrs-space xs)))
      (unless (zerop (xrs-action-set xs)) (xr "xrDestroyActionSet" (xrs-action-set xs)))
      (unless (zerop (xrs-session xs)) (xr "xrDestroySession" (xrs-session xs)))
      (unless (zerop (xrs-instance xs)) (xr "xrDestroyInstance" (xrs-instance xs)))
      (setf *xr* nil *xr-pacing* nil)))
  0)

(defun xr-stop ()
  "Ask the runtime to end the session (it goes STOPPING, then EXITING), and tear down once it has, or at once when
   it is not running."
  (let ((xs *xr*))
    (when xs
      (if (and (xrs-running xs) (not (xrs-exit xs)))
          (progn (xr "xrRequestExitSession" (xrs-session xs))
                 (loop repeat 200 until (or (xrs-exit xs) (not (xrs-running xs)))
                       do (xr-poll-events xs) (gc-safe *sleep* 5))
                 (xr-poll-events xs))
          nil)
      (xr-teardown)))
  0)

;;; ---- the calls -------------------------------------------------------------------------------------------------------

(defswift "xr_start" (a n space) (xr-start (if (plusp n) (utf8-text a n) "kiln") (if (eql space 2) :local :stage)))
(defswift "xr_stop" () (xr-stop))
(defswift "xr_frame_begin" () (xr-frame-begin))
(defswift "xr_frame_end" () (xr-frame-end))
(defswift "xr_eye_view" (i) (or (and *xr* (nth i (xrs-eye-handles *xr*))) 0))
(defswift "xr_space" () (if (and *xr* (eq (xrs-space-kind *xr*) :local)) 2 1))
(defswift "xr_session" ()                                  ; as modus-xr.c's: state, recentres; no perf or foveation
  (if *xr* (logior (logand (xrs-state *xr*) 255) (ash (logand (xrs-recenters *xr*) #xFFFF) 8)) 0))
(defswift "xr_eye" (i a)
  ;; 13 floats: position (3), orientation x y z w (4), field of view: left right up down (4, radians), width height
  (let ((e (and *xr* (nth i (xrs-eyes *xr*)))))
    (if e
        (progn (put-floats a (append (coerce (xeye-pose e) 'list) (coerce (xeye-fov e) 'list) (list (xeye-w e) (xeye-h e))))
               1)
        0)))
(defswift "xr_hand" (i a)
  (let ((h (and *xr* (aref (xrs-hands *xr*) (min 1 (max 0 i))))))
    (if h (progn (put-floats a h) 1) 0)))
(defswift "xr_hand_joints" (i a)
  ;; 208 floats: the 26 joints' position, orientation x y z w, radius -- when the hand is tracked as one
  (let ((j (and *xr* (aref (xrs-joints *xr*) (min 1 (max 0 i))))))
    (if j (progn (put-floats a j) 1) 0)))
(defswift "xr_haptic" (i amplitude ms hz)
  ;; AMPLITUDE in thousandths, MS milliseconds (0: the shortest the controller does), HZ (0: its own)
  (let ((xs *xr*))
    (if (and xs (xrs-running xs))
        (let ((hi (xm 0)) (v (xm 1)))
          (zero hi 32) (poke32 hi 59) (poke64 (+ hi 16) (action-handle "haptic"))
          (poke64 (+ hi 24) (nth (min 1 (max 0 i)) (xrs-hand-paths xs)))
          (zero v 32) (poke32 v 13) (poke64 (+ v 16) (if (plusp ms) (* ms 1000000) -1))   ; XR_MIN_HAPTIC_DURATION
          (pokef (+ v 24) (float hz)) (pokef (+ v 28) (/ (max 0 (min 1000 amplitude)) 1000.0))
          (if (>= (xr "xrApplyHapticFeedback" (xrs-session xs) hi v) 0) 1 0))
        0)))
(defswift "xr_runtime" (a n)
  (let ((name (if *xr* (xrs-runtime *xr*) "")))
    (put-bytes a (map 'vector #'char-code (subseq name 0 (min (length name) (max 0 n)))))
    (length name)))
