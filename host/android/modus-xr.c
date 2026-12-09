// modus-xr.c -- a VR headset through OpenXR on OpenGL ES: the GPU's subs 40-49 (1017), on the GPU's thread, which
// holds the one context.  Included by modus-launcher.c when built with MODUS_XR (build-apk.sh's MODUS_ANDROID_VR=1,
// host/openxr/fetch.sh's headers and loader).  What vessel's win-xr.lisp does on Direct3D, for a Quest's own runtime
// (or any Android OpenXR runtime): an instance made through the Khronos loader (libopenxr_loader.so, in the APK), the
// headset, a session on this context, a swapchain each eye with a framebuffer an image and our depth, the frame loop
// (xrWaitFrame paces it), the controllers bound for every common profile, haptics.
//
//   40 start   space (1 STAGE, 2 LOCAL), eye view ids x2, the app's name: 1 a session, 0 no headset, < 0 failed
//   41 frame   2 draw the eyes, 1 a frame not shown (end it, none drawn), 0 no session running, -1 it is over
//   42 end     the eyes' images back, the frame's projection layer submitted (none after 1)
//   43 stop    the session ended (asked, then waited for), everything let go
//   44 eye i   52 then 13 floats: position, orientation x y z w, the fov's angles l r u d, width, height
//   45 hand i  80 then 20 floats: grip pose 7, aim pose 7, trigger, squeeze, stick x y, buttons, tracked
//   46 haptic  hand, amplitude (thousandths), milliseconds (0: shortest), Hz (0: its own): 1 done
//   47 name    the runtime's name: its length, then its bytes
//   48 space   1 STAGE, 2 LOCAL
//   49 joints i  832 then 208 floats: hand i's 26 joints (XR_EXT_hand_tracking's order), each position, orientation
//              x y z w, radius -- when it is tracked as a hand; 0 when not (a controller in it, or no hand tracking)
// An eye view (gobj kind G_VIEW, xr 1 or 2) is a pass's target as a window's is: subs 2, 11 and 12 see it.
//
// TESTING with no headset: a libxrsim.so in the APK (vessel's host/xrsim, built for Android) is used in place of the
// loader, its settings (XRSIM_SCRIPT=..., one a line) from the data dir's xrsim.env.

#define XR_USE_PLATFORM_ANDROID
#define XR_USE_GRAPHICS_API_OPENGL_ES
#include <jni.h>
#include <stdlib.h>
#include <openxr/openxr.h>
#include <openxr/openxr_platform.h>
#include <openxr/openxr_loader_negotiation.h>

#define GL_FRAMEBUFFER_SRGB_EXT 0x8DB9

static struct {
    PFN_xrGetInstanceProcAddr gipa;
    XrInstance inst; XrSystemId sys; XrSession sess; XrSpace space; int stage;
    int running, exit, begun, should_render; XrTime display_time;
    char runtime[XR_MAX_RUNTIME_NAME_SIZE];
    struct { XrSwapchain sc; uint32_t n, index, w, h, view_id; GLuint fbo[8], depth; int acquired;
             float pose[7], fov[4]; } eye[2];
    int srgb, srgb_ctl;
    int has_rate; float hz;                    // XR_FB_display_refresh_rate offered; the rate asked for (0: the default)
    int has_perf, has_fov;                     // XR_EXT_performance_settings; XR_FB_foveation (with its configuration and
    XrFoveationProfileFB fov_profile;          //   swapchain update state) and the profile both eyes use
    XrSessionState state; uint32_t recenters;  // the session's state; reference space changes seen (a recenter)
    int has_hands; XrHandTrackerEXT tracker[2];  // XR_EXT_hand_tracking offered (and the headset has it); each hand's
    float joints[2][208]; int joints_ok[2];       // this frame's joints, and whether the hand is tracked as one
    XrActionSet set; XrPath hand[2]; XrSpace hand_space[2][2];
    XrAction act[10];
    float hands[2][20];
} X;

enum { A_GRIP, A_AIM, A_TRIGGER, A_SQUEEZE, A_STICK, A_PRIMARY, A_SECONDARY, A_STICK_CLICK, A_MENU, A_HAPTIC };
static const struct { const char *name; XrActionType type; } xr_actions[10] = {
    { "grip", XR_ACTION_TYPE_POSE_INPUT }, { "aim", XR_ACTION_TYPE_POSE_INPUT },
    { "trigger", XR_ACTION_TYPE_FLOAT_INPUT }, { "squeeze", XR_ACTION_TYPE_FLOAT_INPUT },
    { "stick", XR_ACTION_TYPE_VECTOR2F_INPUT }, { "primary", XR_ACTION_TYPE_BOOLEAN_INPUT },
    { "secondary", XR_ACTION_TYPE_BOOLEAN_INPUT }, { "stick_click", XR_ACTION_TYPE_BOOLEAN_INPUT },
    { "menu", XR_ACTION_TYPE_BOOLEAN_INPUT }, { "haptic", XR_ACTION_TYPE_VIBRATION_OUTPUT } };

// profile, then (action, component) pairs; a component for both hands unless it starts left/ or right/
static const char *xr_bindings[][32] = {
    { "/interaction_profiles/oculus/touch_controller",
      "grip", "input/grip/pose", "aim", "input/aim/pose", "trigger", "input/trigger/value", "squeeze", "input/squeeze/value",
      "stick", "input/thumbstick", "stick_click", "input/thumbstick/click", "haptic", "output/haptic",
      "primary", "left/input/x/click", "secondary", "left/input/y/click", "menu", "left/input/menu/click",
      "primary", "right/input/a/click", "secondary", "right/input/b/click", NULL },
    { "/interaction_profiles/valve/index_controller",
      "grip", "input/grip/pose", "aim", "input/aim/pose", "trigger", "input/trigger/value", "squeeze", "input/squeeze/value",
      "stick", "input/thumbstick", "stick_click", "input/thumbstick/click", "haptic", "output/haptic",
      "primary", "input/a/click", "secondary", "input/b/click", NULL },
    { "/interaction_profiles/khr/simple_controller",
      "grip", "input/grip/pose", "aim", "input/aim/pose", "trigger", "input/select/click", "menu", "input/menu/click",
      "haptic", "output/haptic", NULL },
};

static PFN_xrVoidFunction xr_fn(const char *name) {
    PFN_xrVoidFunction f = NULL;
    if (X.gipa) X.gipa(X.inst, name, &f);
    if (!f) LOGE("xr: no %s", name);
    return f;
}
#define XR(name, ...) (((PFN_##name)xr_fn(#name))(__VA_ARGS__))

static int xr_ok(XrResult r, const char *what) {
    if (XR_SUCCEEDED(r)) return 1;
    LOGE("xr: %s: %d", what, (int)r);
    return 0;
}

static XrPath xr_path(const char *s) { XrPath p = XR_NULL_PATH; XR(xrStringToPath, X.inst, s, &p); return p; }

// the data dir's xrsim.env, a KEY=VALUE a line, into the environment (xrsim reads it there)
static void xr_sim_env(void) {
    char p[512]; snprintf(p, sizeof p, "%s/xrsim.env", the_act->internalDataPath);
    FILE *f = fopen(p, "r");
    if (!f) return;
    char line[512];
    while (fgets(line, sizeof line, f)) {
        line[strcspn(line, "\r\n")] = 0;
        char *eq = strchr(line, '=');
        if (!eq || line[0] == '#') continue;
        *eq = 0;
        char v[512];
        if (eq[1] == '@') snprintf(v, sizeof v, "%s/%s", the_act->internalDataPath, eq + 2); else snprintf(v, sizeof v, "%s", eq + 1);
        setenv(line, v, 1);
    }
    fclose(f);
}

// the loader's xrGetInstanceProcAddr (initialized with the app's VM and activity), or xrsim's; 0 when there is neither
static int xr_find_runtime(void) {
    if (X.gipa) return 1;
    void *sim = dlopen("libxrsim.so", RTLD_NOW | RTLD_LOCAL);
    if (sim) {
        xr_sim_env();
        PFN_xrNegotiateLoaderRuntimeInterface neg = (PFN_xrNegotiateLoaderRuntimeInterface)dlsym(sim, "xrNegotiateLoaderRuntimeInterface");
        XrNegotiateLoaderInfo li = { XR_LOADER_INTERFACE_STRUCT_LOADER_INFO, XR_LOADER_INFO_STRUCT_VERSION, sizeof li,
                                     1, XR_CURRENT_LOADER_RUNTIME_VERSION, XR_MAKE_VERSION(1, 0, 0), XR_MAKE_VERSION(1, 1, 0xFFFF) };
        XrNegotiateRuntimeRequest rq = { XR_LOADER_INTERFACE_STRUCT_RUNTIME_REQUEST, XR_RUNTIME_INFO_STRUCT_VERSION, sizeof rq };
        if (neg && XR_SUCCEEDED(neg(&li, &rq)) && rq.getInstanceProcAddr) {
            X.gipa = rq.getInstanceProcAddr;
            LOGI("xr: xrsim, not the loader (libxrsim.so in the APK)");
            return 1;
        }
        LOGE("xr: libxrsim.so would not negotiate");
        return 0;
    }
    void *ld = dlopen("libopenxr_loader.so", RTLD_NOW | RTLD_LOCAL);
    if (!ld) { LOGI("xr: no OpenXR loader in this app"); return 0; }
    X.gipa = (PFN_xrGetInstanceProcAddr)dlsym(ld, "xrGetInstanceProcAddr");
    if (!X.gipa) return 0;
    PFN_xrInitializeLoaderKHR init = NULL;
    X.gipa(XR_NULL_HANDLE, "xrInitializeLoaderKHR", (PFN_xrVoidFunction *)&init);
    XrLoaderInitInfoAndroidKHR ii = { XR_TYPE_LOADER_INIT_INFO_ANDROID_KHR, NULL, the_act->vm, the_act->clazz };
    if (!init || !xr_ok(init((XrLoaderInitInfoBaseHeaderKHR *)&ii), "xrInitializeLoaderKHR")) { X.gipa = NULL; return 0; }
    return 1;
}

static void xr_teardown(void) {
    if (X.fov_profile) { XR(xrDestroyFoveationProfileFB, X.fov_profile); X.fov_profile = XR_NULL_HANDLE; }
    for (int i = 0; i < 2; i++) {
        if (X.eye[i].n) glDeleteFramebuffers(X.eye[i].n, X.eye[i].fbo);
        if (X.eye[i].depth) glDeleteRenderbuffers(1, &X.eye[i].depth);
        if (X.eye[i].sc) XR(xrDestroySwapchain, X.eye[i].sc);
        struct gobj *v = gobj(X.eye[i].view_id, G_VIEW);
        if (v) v->id = 0;
    }
    for (int h = 0; h < 2; h++) for (int k = 0; k < 2; k++) if (X.hand_space[h][k]) XR(xrDestroySpace, X.hand_space[h][k]);
    for (int h = 0; h < 2; h++) if (X.tracker[h]) XR(xrDestroyHandTrackerEXT, X.tracker[h]);
    if (X.space) XR(xrDestroySpace, X.space);
    if (X.set) XR(xrDestroyActionSet, X.set);
    if (X.sess) XR(xrDestroySession, X.sess);
    if (X.inst) XR(xrDestroyInstance, X.inst);
    PFN_xrGetInstanceProcAddr g = X.gipa;
    memset(&X, 0, sizeof X);
    X.gipa = g;
}

static int xr_make_eyes(void) {
    XrViewConfigurationView cv[2] = { { XR_TYPE_VIEW_CONFIGURATION_VIEW }, { XR_TYPE_VIEW_CONFIGURATION_VIEW } };
    uint32_t n = 0;
    if (!xr_ok(XR(xrEnumerateViewConfigurationViews, X.inst, X.sys, XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO, 2, &n, cv),
               "xrEnumerateViewConfigurationViews")) return 0;
    // asked for the count first: a Quest 2's runtime lists more than 64 (XR_ERROR_SIZE_INSUFFICIENT with a fixed array)
    uint32_t nf = 0;
    if (!xr_ok(XR(xrEnumerateSwapchainFormats, X.sess, 0, &nf, NULL), "xrEnumerateSwapchainFormats")) return 0;
    int64_t *fmts = calloc(nf ? nf : 1, sizeof *fmts);
    if (!fmts) return 0;
    if (!xr_ok(XR(xrEnumerateSwapchainFormats, X.sess, nf, &nf, fmts), "xrEnumerateSwapchainFormats")) { free(fmts); return 0; }
    // sRGB, written as it is (the shaders' colours are sRGB-encoded already) where the GPU lets us turn its encoding
    // off; else 8-bit linear, which a runtime shows as it is
    const char *ext = (const char *)glGetString(GL_EXTENSIONS);
    X.srgb_ctl = ext && strstr(ext, "GL_EXT_sRGB_write_control");
    int64_t want[2] = { X.srgb_ctl ? GL_SRGB8_ALPHA8 : GL_RGBA8, GL_SRGB8_ALPHA8 }, fmt = 0;
    for (int w = 0; w < 2 && !fmt; w++) for (uint32_t k = 0; k < nf; k++) if (fmts[k] == want[w]) { fmt = want[w]; break; }
    free(fmts);
    if (!fmt) { LOGE("xr: no 8-bit colour format among %u", nf); return 0; }
    X.srgb = fmt == GL_SRGB8_ALPHA8;
    for (int i = 0; i < 2; i++) {
        uint32_t w = cv[i].recommendedImageRectWidth, h = cv[i].recommendedImageRectHeight;
        XrSwapchainCreateInfo ci = { XR_TYPE_SWAPCHAIN_CREATE_INFO };
        ci.usageFlags = XR_SWAPCHAIN_USAGE_COLOR_ATTACHMENT_BIT | XR_SWAPCHAIN_USAGE_SAMPLED_BIT;
        ci.format = fmt; ci.sampleCount = 1; ci.width = w; ci.height = h; ci.faceCount = 1; ci.arraySize = 1; ci.mipCount = 1;
        if (!xr_ok(XR(xrCreateSwapchain, X.sess, &ci, &X.eye[i].sc), "xrCreateSwapchain")) return 0;
        XrSwapchainImageOpenGLESKHR img[8];
        for (int k = 0; k < 8; k++) { memset(&img[k], 0, sizeof img[k]); img[k].type = XR_TYPE_SWAPCHAIN_IMAGE_OPENGL_ES_KHR; }
        uint32_t ni = 0;
        if (!xr_ok(XR(xrEnumerateSwapchainImages, X.eye[i].sc, 8, &ni, (XrSwapchainImageBaseHeader *)img), "xrEnumerateSwapchainImages"))
            return 0;
        glGenRenderbuffers(1, &X.eye[i].depth);
        glBindRenderbuffer(GL_RENDERBUFFER, X.eye[i].depth);
        glRenderbufferStorage(GL_RENDERBUFFER, GL_DEPTH24_STENCIL8, w, h);
        glGenFramebuffers(ni, X.eye[i].fbo);
        for (uint32_t k = 0; k < ni; k++) {
            glBindFramebuffer(GL_FRAMEBUFFER, X.eye[i].fbo[k]);
            glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, img[k].image, 0);
            glFramebufferRenderbuffer(GL_FRAMEBUFFER, GL_DEPTH_STENCIL_ATTACHMENT, GL_RENDERBUFFER, X.eye[i].depth);
            GLenum st = glCheckFramebufferStatus(GL_FRAMEBUFFER);
            if (st != GL_FRAMEBUFFER_COMPLETE) { LOGE("xr: eye %d image %u: framebuffer %x", i, k, st); return 0; }
        }
        glBindFramebuffer(GL_FRAMEBUFFER, 0);
        X.eye[i].n = ni; X.eye[i].w = w; X.eye[i].h = h;
    }
    return 1;
}

static int xr_make_actions(void) {
    X.hand[0] = xr_path("/user/hand/left"); X.hand[1] = xr_path("/user/hand/right");
    XrActionSetCreateInfo sci = { XR_TYPE_ACTION_SET_CREATE_INFO };
    strcpy(sci.actionSetName, "kiln"); strcpy(sci.localizedActionSetName, "kiln");
    if (!xr_ok(XR(xrCreateActionSet, X.inst, &sci, &X.set), "xrCreateActionSet")) return 0;
    for (int a = 0; a < 10; a++) {
        XrActionCreateInfo ci = { XR_TYPE_ACTION_CREATE_INFO };
        strcpy(ci.actionName, xr_actions[a].name); ci.actionType = xr_actions[a].type;
        ci.countSubactionPaths = 2; ci.subactionPaths = X.hand;
        snprintf(ci.localizedActionName, sizeof ci.localizedActionName, "%s", xr_actions[a].name);
        for (char *c = ci.localizedActionName; *c; c++) if (*c == '_') *c = ' ';
        if (!xr_ok(XR(xrCreateAction, X.set, &ci, &X.act[a]), xr_actions[a].name)) return 0;
    }
    for (size_t p = 0; p < sizeof xr_bindings / sizeof xr_bindings[0]; p++) {
        XrActionSuggestedBinding sb[48]; uint32_t ns = 0;
        for (int k = 1; xr_bindings[p][k]; k += 2) {
            const char *action = xr_bindings[p][k], *comp = xr_bindings[p][k + 1];
            int a = 0; while (a < 10 && strcmp(xr_actions[a].name, action)) a++;
            for (int side = 0; side < 2; side++) {
                const char *hand = side ? "right" : "left", *c = comp;
                if (!strncmp(comp, "left/", 5)) { if (side) continue; c = comp + 5; }
                else if (!strncmp(comp, "right/", 6)) { if (!side) continue; c = comp + 6; }
                char path[256]; snprintf(path, sizeof path, "/user/hand/%s/%s", hand, c);
                sb[ns].action = X.act[a]; sb[ns].binding = xr_path(path); ns++;
            }
        }
        XrInteractionProfileSuggestedBinding is = { XR_TYPE_INTERACTION_PROFILE_SUGGESTED_BINDING };
        is.interactionProfile = xr_path(xr_bindings[p][0]); is.countSuggestedBindings = ns; is.suggestedBindings = sb;
        XrResult r = XR(xrSuggestInteractionProfileBindings, X.inst, &is);
        if (XR_FAILED(r)) LOGI("xr: bindings for %s refused (%d)", xr_bindings[p][0], (int)r);
    }
    XrSessionActionSetsAttachInfo ai = { XR_TYPE_SESSION_ACTION_SETS_ATTACH_INFO };
    ai.countActionSets = 1; ai.actionSets = &X.set;
    if (!xr_ok(XR(xrAttachSessionActionSets, X.sess, &ai), "xrAttachSessionActionSets")) return 0;
    for (int h = 0; h < 2; h++)
        for (int k = 0; k < 2; k++) {
            XrActionSpaceCreateInfo ci = { XR_TYPE_ACTION_SPACE_CREATE_INFO };
            ci.action = X.act[k ? A_AIM : A_GRIP]; ci.subactionPath = X.hand[h]; ci.poseInActionSpace.orientation.w = 1;
            if (!xr_ok(XR(xrCreateActionSpace, X.sess, &ci, &X.hand_space[h][k]), "xrCreateActionSpace")) return 0;
        }
    return 1;
}

// whether the runtime offers instance extension NAME (asked before there is an instance)
static int xr_has_extension(const char *name) {
    PFN_xrEnumerateInstanceExtensionProperties en = NULL;
    if (!X.gipa || XR_FAILED(X.gipa(XR_NULL_HANDLE, "xrEnumerateInstanceExtensionProperties", (PFN_xrVoidFunction *)&en)) || !en)
        return 0;                                                   // a runtime that cannot say offers nothing
    uint32_t n = 0;
    if (XR_FAILED(en(NULL, 0, &n, NULL)) || n == 0) return 0;
    XrExtensionProperties *p = calloc(n, sizeof *p);
    if (!p) return 0;
    for (uint32_t i = 0; i < n; i++) p[i].type = XR_TYPE_EXTENSION_PROPERTIES;
    int found = 0;
    if (XR_SUCCEEDED(en(NULL, n, &n, p)))
        for (uint32_t i = 0; i < n; i++) if (!strcmp(p[i].extensionName, name)) found = 1;
    free(p);
    return found;
}

// A Quest runs an app at 72 Hz until it asks for more (XR_FB_display_refresh_rate): ask for the highest rate the
// headset offers at or under MODUS_XR_HZ (90 by default -- a Quest 2 offers 72 80 90 120, 120 only when its
// experimental setting is on).
static void xr_pick_refresh_rate(void) {
    if (!X.has_rate) return;
    float want = 90.0f;
    const char *e = getenv("MODUS_XR_HZ");
    if (e && atof(e) > 0) want = (float)atof(e);
    uint32_t n = 0;
    if (XR_FAILED(XR(xrEnumerateDisplayRefreshRatesFB, X.sess, 0, &n, NULL)) || n == 0) return;
    float rates[16]; if (n > 16) n = 16;
    if (XR_FAILED(XR(xrEnumerateDisplayRefreshRatesFB, X.sess, n, &n, rates))) return;
    float best = 0; char list[128] = ""; size_t at = 0;
    for (uint32_t i = 0; i < n; i++) {
        at += snprintf(list + at, at < sizeof list ? sizeof list - at : 0, "%s%.0f", i ? " " : "", rates[i]);
        if (rates[i] <= want + 0.5f && rates[i] > best) best = rates[i];
    }
    if (best <= 0) { LOGI("xr: refresh rates %s, none at or under %.0f Hz: the default kept", list, want); return; }
    if (xr_ok(XR(xrRequestDisplayRefreshRateFB, X.sess, best), "xrRequestDisplayRefreshRateFB")) X.hz = best;
    LOGI("xr: refresh rates %s Hz, asked for %.0f", list, best);
}

// Ask the headset to keep its CPU and GPU clocks up (XR_EXT_performance_settings): MODUS_XR_PERF low, high (the
// default), boost, or none.  A Quest otherwise picks its own levels, often lower than a game wants.
static void xr_set_performance(void) {
    if (!X.has_perf) return;
    const char *e = getenv("MODUS_XR_PERF");
    XrPerfSettingsLevelEXT level = XR_PERF_SETTINGS_LEVEL_SUSTAINED_HIGH_EXT;
    if (e && !strcmp(e, "none")) return;
    if (e && !strcmp(e, "low")) level = XR_PERF_SETTINGS_LEVEL_SUSTAINED_LOW_EXT;
    if (e && !strcmp(e, "boost")) level = XR_PERF_SETTINGS_LEVEL_BOOST_EXT;
    int cpu = xr_ok(XR(xrPerfSettingsSetPerformanceLevelEXT, X.sess, XR_PERF_SETTINGS_DOMAIN_CPU_EXT, level), "perf cpu");
    int gpu = xr_ok(XR(xrPerfSettingsSetPerformanceLevelEXT, X.sess, XR_PERF_SETTINGS_DOMAIN_GPU_EXT, level), "perf gpu");
    LOGI("xr: performance level %d asked for (cpu %s, gpu %s)", (int)level, cpu ? "ok" : "refused", gpu ? "ok" : "refused");
}

// Fixed foveated rendering (XR_FB_foveation): the edges of each eye's image drawn at a lower resolution, which the
// lenses blur anyway.  MODUS_XR_FOVEATION 0 (off) to 3 (high), 2 by default; dynamic -- the runtime lowers it when the
// GPU has time to spare.
static void xr_set_foveation(void) {
    if (!X.has_fov) return;
    const char *e = getenv("MODUS_XR_FOVEATION");
    int level = e && *e ? atoi(e) : 2;
    if (level < 0) level = 0;
    if (level > 3) level = 3;
    XrFoveationLevelProfileCreateInfoFB lp = { XR_TYPE_FOVEATION_LEVEL_PROFILE_CREATE_INFO_FB, NULL,
                                              (XrFoveationLevelFB)level, 0.0f, XR_FOVEATION_DYNAMIC_LEVEL_ENABLED_FB };
    XrFoveationProfileCreateInfoFB pc = { XR_TYPE_FOVEATION_PROFILE_CREATE_INFO_FB, &lp };
    if (!xr_ok(XR(xrCreateFoveationProfileFB, X.sess, &pc, &X.fov_profile), "xrCreateFoveationProfileFB")) return;
    int ok = 1;
    for (int i = 0; i < 2; i++) {
        XrSwapchainStateFoveationFB st = { XR_TYPE_SWAPCHAIN_STATE_FOVEATION_FB, NULL, 0, X.fov_profile };
        ok &= xr_ok(XR(xrUpdateSwapchainFB, X.eye[i].sc, (XrSwapchainStateBaseHeaderFB *)&st), "xrUpdateSwapchainFB");
    }
    LOGI("xr: foveation level %d, dynamic%s", level, ok ? "" : " (refused)");
}

static int xr_start(int space, uint32_t view0, uint32_t view1, const char *name) {
    if (X.sess) return 1;
    if (!xr_find_runtime()) return 0;
    const char *exts[10] = { XR_KHR_OPENGL_ES_ENABLE_EXTENSION_NAME, XR_KHR_ANDROID_CREATE_INSTANCE_EXTENSION_NAME };
    uint32_t next = 2;
    if ((X.has_perf = xr_has_extension(XR_EXT_PERFORMANCE_SETTINGS_EXTENSION_NAME))) exts[next++] = XR_EXT_PERFORMANCE_SETTINGS_EXTENSION_NAME;
    if ((X.has_fov = xr_has_extension(XR_FB_FOVEATION_EXTENSION_NAME) && xr_has_extension(XR_FB_FOVEATION_CONFIGURATION_EXTENSION_NAME)
                     && xr_has_extension(XR_FB_SWAPCHAIN_UPDATE_STATE_EXTENSION_NAME))) {
        exts[next++] = XR_FB_FOVEATION_EXTENSION_NAME; exts[next++] = XR_FB_FOVEATION_CONFIGURATION_EXTENSION_NAME;
        exts[next++] = XR_FB_SWAPCHAIN_UPDATE_STATE_EXTENSION_NAME;
    }
    if ((X.has_rate = xr_has_extension(XR_FB_DISPLAY_REFRESH_RATE_EXTENSION_NAME))) exts[next++] = XR_FB_DISPLAY_REFRESH_RATE_EXTENSION_NAME;
    if ((X.has_hands = xr_has_extension(XR_EXT_HAND_TRACKING_EXTENSION_NAME))) exts[next++] = XR_EXT_HAND_TRACKING_EXTENSION_NAME;
    XrInstanceCreateInfoAndroidKHR ai = { XR_TYPE_INSTANCE_CREATE_INFO_ANDROID_KHR, NULL, the_act->vm, the_act->clazz };
    XrInstanceCreateInfo ci = { XR_TYPE_INSTANCE_CREATE_INFO, &ai };
    snprintf(ci.applicationInfo.applicationName, sizeof ci.applicationInfo.applicationName, "%s", name);
    ci.applicationInfo.applicationVersion = 1;
    strcpy(ci.applicationInfo.engineName, "kiln");
    ci.applicationInfo.engineVersion = 1;
    ci.applicationInfo.apiVersion = XR_MAKE_VERSION(1, 0, 0);
    ci.enabledExtensionCount = next; ci.enabledExtensionNames = exts;
    XrResult r = XR(xrCreateInstance, &ci, &X.inst);
    if (XR_FAILED(r)) { LOGI("xr: no runtime (xrCreateInstance %d)", (int)r); X.inst = XR_NULL_HANDLE; return 0; }
    XrInstanceProperties ip = { XR_TYPE_INSTANCE_PROPERTIES };
    if (XR_SUCCEEDED(XR(xrGetInstanceProperties, X.inst, &ip))) snprintf(X.runtime, sizeof X.runtime, "%s", ip.runtimeName);
    XrSystemGetInfo gi = { XR_TYPE_SYSTEM_GET_INFO, NULL, XR_FORM_FACTOR_HEAD_MOUNTED_DISPLAY };
    r = XR(xrGetSystem, X.inst, &gi, &X.sys);
    if (XR_FAILED(r)) { LOGI("xr: %s: no headset (xrGetSystem %d)", X.runtime, (int)r); xr_teardown(); return 0; }
    if (X.has_hands) {                                               // the extension, and this headset can track hands
        XrSystemHandTrackingPropertiesEXT hp = { XR_TYPE_SYSTEM_HAND_TRACKING_PROPERTIES_EXT };
        XrSystemProperties sp = { XR_TYPE_SYSTEM_PROPERTIES, &hp };
        X.has_hands = XR_SUCCEEDED(XR(xrGetSystemProperties, X.inst, X.sys, &sp)) && hp.supportsHandTracking;
    }
    XrGraphicsRequirementsOpenGLESKHR req = { XR_TYPE_GRAPHICS_REQUIREMENTS_OPENGL_ES_KHR };
    if (!xr_ok(XR(xrGetOpenGLESGraphicsRequirementsKHR, X.inst, X.sys, &req), "xrGetOpenGLESGraphicsRequirementsKHR")) goto bad;
    if (req.minApiVersionSupported > XR_MAKE_VERSION(3, 2, 0))
        LOGE("xr: the runtime wants OpenGL ES %d.%d", (int)XR_VERSION_MAJOR(req.minApiVersionSupported),
             (int)XR_VERSION_MINOR(req.minApiVersionSupported));
    XrGraphicsBindingOpenGLESAndroidKHR gb = { XR_TYPE_GRAPHICS_BINDING_OPENGL_ES_ANDROID_KHR, NULL, g_dpy, g_cfg, g_ctx };
    XrSessionCreateInfo sci = { XR_TYPE_SESSION_CREATE_INFO, &gb, 0, X.sys };
    if (!xr_ok(XR(xrCreateSession, X.inst, &sci, &X.sess), "xrCreateSession")) goto bad;
    xr_pick_refresh_rate();
    xr_set_performance();
    X.state = XR_SESSION_STATE_IDLE; X.recenters = 0;
    XrReferenceSpaceType kinds[8]; uint32_t nk = 0;
    if (!xr_ok(XR(xrEnumerateReferenceSpaces, X.sess, 8, &nk, kinds), "xrEnumerateReferenceSpaces")) goto bad;
    X.stage = 0;
    if (space != 2) for (uint32_t k = 0; k < nk; k++) if (kinds[k] == XR_REFERENCE_SPACE_TYPE_STAGE) X.stage = 1;
    XrReferenceSpaceCreateInfo rs = { XR_TYPE_REFERENCE_SPACE_CREATE_INFO, NULL,
                                      X.stage ? XR_REFERENCE_SPACE_TYPE_STAGE : XR_REFERENCE_SPACE_TYPE_LOCAL };
    rs.poseInReferenceSpace.orientation.w = 1;
    if (!xr_ok(XR(xrCreateReferenceSpace, X.sess, &rs, &X.space), "xrCreateReferenceSpace")) goto bad;
    if (!xr_make_eyes() || !xr_make_actions()) goto bad;
    xr_set_foveation();
    for (int h = 0; X.has_hands && h < 2; h++) {
        XrHandTrackerCreateInfoEXT hc = { XR_TYPE_HAND_TRACKER_CREATE_INFO_EXT, NULL, h ? XR_HAND_RIGHT_EXT : XR_HAND_LEFT_EXT,
                                          XR_HAND_JOINT_SET_DEFAULT_EXT };
        if (!xr_ok(XR(xrCreateHandTrackerEXT, X.sess, &hc, &X.tracker[h]), "xrCreateHandTrackerEXT")) X.has_hands = 0;
    }
    uint32_t ids[2] = { view0, view1 };
    for (int i = 0; i < 2; i++) {
        struct gobj *v = gobj_new(ids[i], G_VIEW);
        if (!v) goto bad;
        v->xr = i + 1; X.eye[i].view_id = ids[i];
    }
    LOGI("xr: %s, %s space, eyes %ux%u, %s%s", X.runtime, X.stage ? "STAGE" : "LOCAL", X.eye[0].w, X.eye[0].h,
         X.srgb ? "sRGB written as it is" : "8-bit linear", X.has_hands ? ", hand tracking" : "");
    return 1;
bad:
    xr_teardown();
    return -1;
}

static void xr_poll(void) {
    XrEventDataBuffer e;
    for (;;) {
        memset(&e, 0, sizeof e); e.type = XR_TYPE_EVENT_DATA_BUFFER;
        if (XR(xrPollEvent, X.inst, &e) != XR_SUCCESS) return;
        if (e.type == XR_TYPE_EVENT_DATA_SESSION_STATE_CHANGED) {
            XrSessionState st = ((XrEventDataSessionStateChanged *)&e)->state;
            LOGI("xr: session state %d", (int)st);
            X.state = st;
            if (st == XR_SESSION_STATE_READY) {
                XrSessionBeginInfo bi = { XR_TYPE_SESSION_BEGIN_INFO, NULL, XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO };
                if (xr_ok(XR(xrBeginSession, X.sess, &bi), "xrBeginSession")) X.running = 1;
            } else if (st == XR_SESSION_STATE_STOPPING) {
                XR(xrEndSession, X.sess); X.running = 0;
            } else if (st == XR_SESSION_STATE_LOSS_PENDING || st == XR_SESSION_STATE_EXITING) X.exit = 1;
        } else if (e.type == XR_TYPE_EVENT_DATA_REFERENCE_SPACE_CHANGE_PENDING) {
            // the user recentred (held the Oculus button) or the play area changed: the space moves under us
            XrEventDataReferenceSpaceChangePending *c = (XrEventDataReferenceSpaceChangePending *)&e;
            if (c->referenceSpaceType == (X.stage ? XR_REFERENCE_SPACE_TYPE_STAGE : XR_REFERENCE_SPACE_TYPE_LOCAL)) {
                X.recenters++;
                LOGI("xr: the reference space moved (%u)", X.recenters);
            }
        } else if (e.type == XR_TYPE_EVENT_DATA_INSTANCE_LOSS_PENDING) X.exit = 1;
    }
}

static int xr_locate(XrSpace s, float *out7) {
    XrSpaceLocation loc = { XR_TYPE_SPACE_LOCATION };
    if (XR_FAILED(XR(xrLocateSpace, s, X.space, X.display_time, &loc))) return 0;
    if ((loc.locationFlags & 3) != 3) return 0;
    out7[0] = loc.pose.position.x; out7[1] = loc.pose.position.y; out7[2] = loc.pose.position.z;
    out7[3] = loc.pose.orientation.x; out7[4] = loc.pose.orientation.y; out7[5] = loc.pose.orientation.z;
    out7[6] = loc.pose.orientation.w;
    return 1;
}

static void xr_read_hands(void) {
    XrActiveActionSet as = { X.set, XR_NULL_PATH };
    XrActionsSyncInfo si = { XR_TYPE_ACTIONS_SYNC_INFO, NULL, 1, &as };
    XR(xrSyncActions, X.sess, &si);                                  // not focused: the hands read idle
    for (int h = 0; h < 2; h++) {
        float *o = X.hands[h];
        static const float idle[7] = { 0, 0, 0, 0, 0, 0, 1 };
        int grip = xr_locate(X.hand_space[h][0], o), aim = xr_locate(X.hand_space[h][1], o + 7);
        if (!grip) memcpy(o, idle, sizeof idle);
        if (!aim) memcpy(o + 7, o, 7 * sizeof(float));
        XrActionStateGetInfo gi = { XR_TYPE_ACTION_STATE_GET_INFO, NULL, 0, X.hand[h] };
        XrActionStateFloat f = { XR_TYPE_ACTION_STATE_FLOAT };
        gi.action = X.act[A_TRIGGER]; o[14] = XR_SUCCEEDED(XR(xrGetActionStateFloat, X.sess, &gi, &f)) ? f.currentState : 0;
        f.currentState = 0;
        gi.action = X.act[A_SQUEEZE]; o[15] = XR_SUCCEEDED(XR(xrGetActionStateFloat, X.sess, &gi, &f)) ? f.currentState : 0;
        XrActionStateVector2f v = { XR_TYPE_ACTION_STATE_VECTOR2F };
        gi.action = X.act[A_STICK];
        if (XR_SUCCEEDED(XR(xrGetActionStateVector2f, X.sess, &gi, &v))) { o[16] = v.currentState.x; o[17] = v.currentState.y; }
        else o[16] = o[17] = 0;
        int bits = 0;
        static const int bact[4] = { A_PRIMARY, A_SECONDARY, A_STICK_CLICK, A_MENU };
        for (int b = 0; b < 4; b++) {
            XrActionStateBoolean s = { XR_TYPE_ACTION_STATE_BOOLEAN };
            gi.action = X.act[bact[b]];
            if (XR_SUCCEEDED(XR(xrGetActionStateBoolean, X.sess, &gi, &s)) && s.currentState) bits |= 1 << b;
        }
        o[18] = bits; o[19] = (grip ? 1 : 0) + (aim ? 2 : 0);
        X.joints_ok[h] = 0;
        if (X.has_hands && X.tracker[h]) {
            XrHandJointLocationEXT jl[XR_HAND_JOINT_COUNT_EXT];
            XrHandJointLocationsEXT locs = { XR_TYPE_HAND_JOINT_LOCATIONS_EXT, NULL, XR_FALSE, XR_HAND_JOINT_COUNT_EXT, jl };
            XrHandJointsLocateInfoEXT li = { XR_TYPE_HAND_JOINTS_LOCATE_INFO_EXT, NULL, X.space, X.display_time };
            if (XR_SUCCEEDED(XR(xrLocateHandJointsEXT, X.tracker[h], &li, &locs)) && locs.isActive
                && (jl[0].locationFlags & 3) == 3) {                   // the palm's place and turn known
                float *j = X.joints[h];
                for (int k = 0; k < XR_HAND_JOINT_COUNT_EXT; k++, j += 8) {
                    XrPosef p = jl[k].pose;
                    j[0] = p.position.x; j[1] = p.position.y; j[2] = p.position.z;
                    j[3] = p.orientation.x; j[4] = p.orientation.y; j[5] = p.orientation.z; j[6] = p.orientation.w;
                    j[7] = jl[k].radius;
                }
                X.joints_ok[h] = 1;
            }
        }
    }
}

static int xr_frame(void) {
    if (!X.sess) return -1;
    xr_poll();
    if (X.exit) return -1;
    if (!X.running) return 0;
    XrFrameState fs = { XR_TYPE_FRAME_STATE };
    if (!xr_ok(XR(xrWaitFrame, X.sess, NULL, &fs), "xrWaitFrame")) return -1;
    X.display_time = fs.predictedDisplayTime; X.should_render = fs.shouldRender;
    if (!xr_ok(XR(xrBeginFrame, X.sess, NULL), "xrBeginFrame")) return -1;
    X.begun = 1;
    xr_read_hands();
    if (!X.should_render) return 1;
    XrViewLocateInfo li = { XR_TYPE_VIEW_LOCATE_INFO, NULL, XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO, X.display_time, X.space };
    XrViewState vs = { XR_TYPE_VIEW_STATE };
    XrView views[2] = { { XR_TYPE_VIEW }, { XR_TYPE_VIEW } };
    uint32_t n = 0;
    if (XR_SUCCEEDED(XR(xrLocateViews, X.sess, &li, &vs, 2, &n, views)))
        for (int i = 0; i < 2; i++) {
            XrPosef p = views[i].pose;
            float pose[7] = { p.position.x, p.position.y, p.position.z, p.orientation.x, p.orientation.y, p.orientation.z, p.orientation.w };
            memcpy(X.eye[i].pose, pose, sizeof pose);
            X.eye[i].fov[0] = views[i].fov.angleLeft; X.eye[i].fov[1] = views[i].fov.angleRight;
            X.eye[i].fov[2] = views[i].fov.angleUp; X.eye[i].fov[3] = views[i].fov.angleDown;
        }
    for (int i = 0; i < 2; i++) {
        if (!xr_ok(XR(xrAcquireSwapchainImage, X.eye[i].sc, NULL, &X.eye[i].index), "xrAcquireSwapchainImage")) return -1;
        X.eye[i].acquired = 1;
        XrSwapchainImageWaitInfo wi = { XR_TYPE_SWAPCHAIN_IMAGE_WAIT_INFO, NULL, XR_INFINITE_DURATION };
        if (!xr_ok(XR(xrWaitSwapchainImage, X.eye[i].sc, &wi), "xrWaitSwapchainImage")) return -1;
    }
    return 2;
}

static void xr_frame_end(void) {
    if (!X.begun) return;
    X.begun = 0;
    int shown = X.should_render && X.eye[0].acquired && X.eye[1].acquired;
    for (int i = 0; i < 2; i++)
        if (X.eye[i].acquired) { X.eye[i].acquired = 0; XR(xrReleaseSwapchainImage, X.eye[i].sc, NULL); }
    XrCompositionLayerProjectionView pv[2];
    XrCompositionLayerProjection layer = { XR_TYPE_COMPOSITION_LAYER_PROJECTION };
    const XrCompositionLayerBaseHeader *layers[1] = { (XrCompositionLayerBaseHeader *)&layer };
    if (shown) {
        for (int i = 0; i < 2; i++) {
            memset(&pv[i], 0, sizeof pv[i]); pv[i].type = XR_TYPE_COMPOSITION_LAYER_PROJECTION_VIEW;
            pv[i].pose.position.x = X.eye[i].pose[0]; pv[i].pose.position.y = X.eye[i].pose[1]; pv[i].pose.position.z = X.eye[i].pose[2];
            pv[i].pose.orientation.x = X.eye[i].pose[3]; pv[i].pose.orientation.y = X.eye[i].pose[4];
            pv[i].pose.orientation.z = X.eye[i].pose[5]; pv[i].pose.orientation.w = X.eye[i].pose[6];
            pv[i].fov.angleLeft = X.eye[i].fov[0]; pv[i].fov.angleRight = X.eye[i].fov[1];
            pv[i].fov.angleUp = X.eye[i].fov[2]; pv[i].fov.angleDown = X.eye[i].fov[3];
            pv[i].subImage.swapchain = X.eye[i].sc;
            pv[i].subImage.imageRect.extent.width = X.eye[i].w; pv[i].subImage.imageRect.extent.height = X.eye[i].h;
        }
        layer.space = X.space; layer.viewCount = 2; layer.views = pv;
    }
    XrFrameEndInfo ei = { XR_TYPE_FRAME_END_INFO, NULL, X.display_time, XR_ENVIRONMENT_BLEND_MODE_OPAQUE,
                          shown ? 1u : 0u, shown ? layers : NULL };
    xr_ok(XR(xrEndFrame, X.sess, &ei), "xrEndFrame");
}

static void xr_stop(void) {
    if (!X.sess) return;
    if (X.running && !X.exit) {
        XR(xrRequestExitSession, X.sess);
        for (int k = 0; k < 200 && !X.exit && X.running; k++) { xr_poll(); usleep(5000); }
        xr_poll();
    }
    xr_teardown();
}

// an eye view's pass: its image's framebuffer this frame (sub 11); 0 when there is none (not between 41 and 42)
static int xr_pass_begin(struct gobj *v, uint32_t clear) {
    int i = v->xr - 1;
    if (!X.sess || !X.eye[i].acquired) return -1;
    eglMakeCurrent(g_dpy, g_pbuf, g_pbuf, g_ctx);
    glBindFramebuffer(GL_FRAMEBUFFER, X.eye[i].fbo[X.eye[i].index]);
    if (X.srgb && X.srgb_ctl) glDisable(GL_FRAMEBUFFER_SRGB_EXT);
    g_pass_h = X.eye[i].h;
    glViewport(0, 0, X.eye[i].w, X.eye[i].h);
    glDisable(GL_SCISSOR_TEST);
    glBindVertexArray(g_vao);
    glDisable(GL_CULL_FACE); glFrontFace(GL_CCW);
    gpu_blend(2);
    gpu_depth(1);
    glClearColor(((clear >> 16) & 255) / 255.0f, ((clear >> 8) & 255) / 255.0f, (clear & 255) / 255.0f, 1.0f);
    glClearDepthf(1.0f);
    glClear(clear == 0xFFFFFFFFu ? GL_DEPTH_BUFFER_BIT : GL_COLOR_BUFFER_BIT | GL_DEPTH_BUFFER_BIT);
    g_nconsts = 0;
    return 0;
}

static void xr_pass_end(void) {
    if (X.srgb && X.srgb_ctl) glEnable(GL_FRAMEBUFFER_SRGB_EXT);
    glBindFramebuffer(GL_FRAMEBUFFER, 0);
    glFlush();
}

static int64_t xr_view_size(struct gobj *v) {
    int i = v->xr - 1;
    return X.sess ? (int64_t)X.eye[i].w * 65536 + X.eye[i].h : 0;
}

// subs 40-49; nonzero when the socket failed.  IN: the arguments then data, N bytes of them
static int xr_request(uint32_t sub, const uint8_t *in, uint32_t n) {
    const uint32_t *a = (const uint32_t *)in;
    int64_t reply = 0;
    float out[208]; int nout = 0;
    switch (sub) {
    case 40: {
        if (n < 12) { reply = -22; break; }
        char name[128]; uint32_t k = n - 12 < 127 ? n - 12 : 127;
        memcpy(name, in + 12, k); name[k] = 0;
        reply = xr_start(a[0], a[1], a[2], k ? name : "kiln");
        break;
    }
    case 41: reply = xr_frame(); break;
    case 42: xr_frame_end(); break;
    case 43: xr_stop(); break;
    case 44: case 45: {
        if (n < 4 || !X.sess) { reply = -1; break; }
        int i = a[0] ? 1 : 0;
        if (sub == 44) {
            memcpy(out, X.eye[i].pose, 7 * sizeof(float)); memcpy(out + 7, X.eye[i].fov, 4 * sizeof(float));
            out[11] = X.eye[i].w; out[12] = X.eye[i].h; nout = 13;
        } else { memcpy(out, X.hands[i], 20 * sizeof(float)); nout = 20; }
        reply = nout * 4;
        break;
    }
    case 46: {
        if (n < 16 || !X.sess || !X.running) { reply = 0; break; }
        XrHapticActionInfo hi = { XR_TYPE_HAPTIC_ACTION_INFO, NULL, X.act[A_HAPTIC], X.hand[a[0] ? 1 : 0] };
        XrHapticVibration v = { XR_TYPE_HAPTIC_VIBRATION };
        v.duration = a[2] ? (XrDuration)a[2] * 1000000 : XR_MIN_HAPTIC_DURATION;
        v.frequency = (float)a[3]; v.amplitude = (a[1] > 1000 ? 1000 : a[1]) / 1000.0f;
        reply = XR_SUCCEEDED(XR(xrApplyHapticFeedback, X.sess, &hi, (XrHapticBaseHeader *)&v)) ? 1 : 0;
        break;
    }
    case 47: {
        int64_t k = strlen(X.runtime);
        return write_full(sock, &k, 8) || (k && write_full(sock, X.runtime, k));
    }
    case 48:                                    // the space; with an argument 1, the session: its state (bits 0-7),
        if (n >= 4 && a[0] == 1)                //   reference space changes (8-23), performance and foveation (24, 25)
            reply = X.sess ? (int64_t)(X.state & 255) | (int64_t)(X.recenters & 0xFFFF) << 8
                             | (int64_t)(X.has_perf ? 1 : 0) << 24 | (int64_t)(X.fov_profile ? 1 : 0) << 25 : 0;
        else reply = X.stage ? 1 : 2;
        break;
    case 49: {
        int i = n >= 4 && a[0] ? 1 : 0;
        if (!X.sess || !X.joints_ok[i]) { reply = 0; break; }
        memcpy(out, X.joints[i], 208 * sizeof(float)); nout = 208; reply = nout * 4;
        break;
    }
    default: reply = -38;
    }
    if (write_full(sock, &reply, 8)) return 1;
    return nout ? write_full(sock, out, nout * 4) : 0;
}
