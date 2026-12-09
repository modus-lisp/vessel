/* xrsim.c -- an OpenXR runtime with no headset: a scripted head and two Touch controllers, for testing what kiln-xr
 * draws and reads without VR hardware (a Windows VM, an Android emulator, CI).  Direct3D 11 apps (XR_KHR_D3D11_enable)
 * on Windows; built with XRSIM_GLES, OpenGL ES apps on Android (XR_KHR_opengl_es_enable).
 *
 *   build:   host/xrsim/build.sh                      (zig cc: xrsim.dll beside xrsim.json)
 *   use:     set XR_RUNTIME_JSON=C:\path\xrsim.json    (the Khronos loader then loads this instead of the system's)
 *   android: host/xrsim/build.sh android               (libxrsim.so; build-apk.sh MODUS_ANDROID_XRSIM packs it, and the
 *                                                      launcher loads it in place of the loader; settings: xrsim.env)
 *
 * What it does, as a headset would:
 *   - the session's states in order: IDLE, READY (when created), SYNCHRONIZED, VISIBLE, FOCUSED (after frames are
 *     submitted), and STOPPING, IDLE, EXITING when the script says `exit' or xrRequestExitSession is called;
 *   - two views of a stereo pair, 1440 x 1584 recommended (XRSIM_SIZE=WxH), asymmetric fields of view as a Quest 2's,
 *     the eyes 64 mm apart;
 *   - swapchains of Direct3D 11 textures (typeless where the format has one, as the extension asks), or of GL ES
 *     textures (glTexStorage2D), three images;
 *   - xrWaitFrame paced at 90 Hz (XRSIM_FAST=1: not paced);
 *   - actions bound through the suggested bindings of the first profile suggested of oculus/touch_controller,
 *     valve/index_controller, khr/simple_controller; inputs read from the script by their path.
 * And it is strict where a runtime may be: calls out of order (xrBeginFrame without xrWaitFrame, a frame ended with
 * an image still acquired, an image released before waited) fail with the spec's error, and the log says why.
 *
 * Environment:
 *   XRSIM_SCRIPT=file   lines `FRAME PATH VALUE...', each in force from frame FRAME on (frames count from 0, each
 *                       xrEndFrame one):
 *                         5 /user/head 0 1.6 0 30          the head: x y z, yaw in degrees (pitch too: a 5th value)
 *                         5 /user/hand/right 0.2 1.2 -0.4 0 -30   a hand's grip and aim: x y z yaw pitch
 *                         9 /user/hand/right/input/trigger/value 1
 *                         9 /user/hand/left/input/thumbstick 0 1    a vector: x y
 *                         9 /user/hand/right/input/a/click 1
 *                         9 /user/hand/left/bare 1             the controller put down, the hand tracked as a hand
 *                                                         (XR_EXT_hand_tracking): its palm at the hand's pose
 *                         9 /user/hand/left/pinch 1            ... thumb to forefinger (0..1)
 *                         9 /user/hand/left/fist 1             ... the other fingers curled in (0..1)
 *                         20 /session/focus 0              the system's menu is up: FOCUSED -> VISIBLE (1: back)
 *                         30 /session/recenter             the user recentred: LOCAL and STAGE change (an event each)
 *                         40 exit                          the runtime asks the app to stop (STOPPING)
 *   XRSIM_DUMP=prefix   write the frames in XRSIM_DUMP_FRAMES (`60,120'; default 60) as PREFIX-NNN.ppm: both eyes'
 *                       projection images side by side, as submitted
 *   XRSIM_LOG=file      what happened: the states, each frame's layers, haptics, every error and its reason
 *   XRSIM_SIZE=WxH      the recommended image size
 *   XRSIM_FAST=1        do not pace xrWaitFrame
 */

#ifdef XRSIM_GLES
/* the Android build: OpenGL ES apps (XR_KHR_opengl_es_enable), in the app's process and on its GL thread */
#include <EGL/egl.h>
#include <GLES3/gl31.h>
#include <jni.h>
#include <android/log.h>
#include <time.h>
#include <unistd.h>
#define XR_USE_PLATFORM_ANDROID
#define XR_USE_GRAPHICS_API_OPENGL_ES
#define EXPORT __attribute__((visibility("default")))
#else
#define COBJMACROS
#include <windows.h>
#include <d3d11.h>
#include <dxgi.h>
#define XR_USE_PLATFORM_WIN32
#define XR_USE_GRAPHICS_API_D3D11
#define EXPORT __declspec(dllexport)
#endif
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>
#include <openxr/openxr.h>
#include <openxr/openxr_platform.h>
#include <openxr/openxr_loader_negotiation.h>

/* ---- the log ---------------------------------------------------------------------------------------------------- */

static FILE *g_log;

static void say(const char *fmt, ...) {
    va_list ap;
#ifdef XRSIM_GLES
    va_start(ap, fmt); __android_log_vprint(ANDROID_LOG_INFO, "xrsim", fmt, ap); va_end(ap);
#endif
    if (!g_log) return;
    va_start(ap, fmt); vfprintf(g_log, fmt, ap); va_end(ap);
    fputc('\n', g_log); fflush(g_log);
}

static XrResult fail(XrResult r, const char *fn, const char *why) {
    say("ERROR %s: %s (%d)", fn, why, (int)r);
    return r;
}

/* ---- objects ---------------------------------------------------------------------------------------------------- */

enum { K_INSTANCE = 0x58494e53, K_SESSION, K_SPACE, K_SWAPCHAIN, K_ACTIONSET, K_ACTION, K_HANDTRACKER, K_FOVEATION };

typedef struct instance { int kind; int ended; } instance;

typedef struct swapchain {
    int kind;
    struct session *s;
#ifdef XRSIM_GLES
    GLuint tex[3];
#else
    ID3D11Texture2D *tex[3];
#endif
    uint32_t w, h, array, format, count;
    int acquired[3], waited[3];       /* in the order acquired: a FIFO of indices */
    uint32_t next, fifo[3], nfifo;
    uint32_t last;                    /* the image last released: what a layer shows */
} swapchain;

typedef struct action {
    int kind;
    struct actionset *set;
    char name[XR_MAX_ACTION_NAME_SIZE];
    XrActionType type;
    XrPath sub[8]; uint32_t nsub;
} action;

typedef struct actionset { int kind; char name[XR_MAX_ACTION_SET_NAME_SIZE]; int attached; } actionset;

typedef struct handtracker { int kind; struct session *s; int right; } handtracker;

typedef struct space {
    int kind;
    int ref;                          /* XrReferenceSpaceType, or 0 for an action's space */
    action *act; XrPath sub;
    XrPosef offset;
} space;

typedef struct session {
    int kind;
#ifndef XRSIM_GLES
    ID3D11Device *dev; ID3D11DeviceContext *ctx;
#endif
    XrSessionState state;
    int running, exit_asked, frames_since_begin;
    int waited, begun;                /* xrWaitFrame calls not yet begun; a frame begun and not ended */
    XrTime display_time;
} session;

static instance g_instance;
static session *g_session;
static int g_frame;                    /* frames ended */

/* ---- paths: an XrPath is 1 + its index here ----------------------------------------------------------------------- */

static char *g_paths[1024]; static int g_npaths;

static XrPath path_of(const char *s) {
    for (int i = 0; i < g_npaths; i++) if (!strcmp(g_paths[i], s)) return i + 1;
    if (g_npaths == 1024) return XR_NULL_PATH;
    g_paths[g_npaths] = strdup(s);
    return ++g_npaths;
}

static const char *path_text(XrPath p) { return (p >= 1 && p <= (XrPath)g_npaths) ? g_paths[p - 1] : ""; }

static int path_valid(const char *s) {
    if (s[0] != '/' || !s[1]) return 0;
    for (const char *c = s; *c; c++) {
        if (*c == '/' && (c[1] == '/' || c[1] == 0)) return 0;
        if (!(*c == '/' || *c == '_' || *c == '-' || *c == '.' || (*c >= 'a' && *c <= 'z') || (*c >= '0' && *c <= '9'))) return 0;
    }
    return 1;
}

/* ---- the script: input values, poses and events by frame -------------------------------------------------------- */

typedef struct cue { int frame; char path[128]; float v[5]; int n; } cue;
static cue *g_cues; static int g_ncues;

typedef struct value { char path[128]; float v[5]; int n; } value;
static value g_values[256]; static int g_nvalues;

static value *value_at(const char *p, int make) {
    for (int i = 0; i < g_nvalues; i++) if (!strcmp(g_values[i].path, p)) return &g_values[i];
    if (!make || g_nvalues == 256) return NULL;
    value *v = &g_values[g_nvalues++];
    memset(v, 0, sizeof *v); strncpy(v->path, p, sizeof v->path - 1);
    return v;
}

static void set_value(const char *p, const float *f, int n) {
    value *v = value_at(p, 1);
    if (!v) return;
    v->n = n; memcpy(v->v, f, sizeof(float) * n);
}

static void load_script(void) {
    const char *f = getenv("XRSIM_SCRIPT");
    FILE *in = f ? fopen(f, "r") : NULL;
    if (f && !in) say("XRSIM_SCRIPT %s: cannot read it", f);
    if (!in) return;
    char line[512];
    while (fgets(line, sizeof line, in)) {
        cue c; memset(&c, 0, sizeof c);
        char *s = line; while (*s == ' ' || *s == '\t') s++;
        if (*s == '#' || *s == '\n' || !*s) continue;
        int used = 0;
        if (sscanf(s, "%d %127s%n", &c.frame, c.path, &used) < 2) continue;
        s += used;
        while (c.n < 5) {
            float x; int u = 0;
            if (sscanf(s, "%f%n", &x, &u) != 1) break;
            c.v[c.n++] = x; s += u;
        }
        g_cues = realloc(g_cues, sizeof(cue) * (g_ncues + 1));
        g_cues[g_ncues++] = c;
    }
    fclose(in);
    say("script %s: %d cues", f, g_ncues);
}

static void request_exit(session *s);
static void push_recenter(session *s);

/* the cues for frame F, in force from now */
static void play_cues(int f) {
    for (int i = 0; i < g_ncues; i++)
        if (g_cues[i].frame == f) {
            if (!strcmp(g_cues[i].path, "exit")) { if (g_session) request_exit(g_session); }
            else if (!strcmp(g_cues[i].path, "/session/recenter")) { if (g_session) push_recenter(g_session); }
            else set_value(g_cues[i].path, g_cues[i].v, g_cues[i].n);
        }
}

/* ---- poses ---------------------------------------------------------------------------------------------------------- */

static XrQuaternionf quat_yaw_pitch(float yaw_deg, float pitch_deg) {
    float y = yaw_deg * 3.14159265f / 360.0f, p = pitch_deg * 3.14159265f / 360.0f;
    /* yaw about +Y, then pitch about +X: q = qy * qx */
    XrQuaternionf q;
    q.w = cosf(y) * cosf(p); q.x = cosf(y) * sinf(p); q.y = sinf(y) * cosf(p); q.z = -sinf(y) * sinf(p);
    return q;
}

static XrQuaternionf quat_mul(XrQuaternionf a, XrQuaternionf b) {
    XrQuaternionf q;
    q.w = a.w * b.w - a.x * b.x - a.y * b.y - a.z * b.z;
    q.x = a.w * b.x + a.x * b.w + a.y * b.z - a.z * b.y;
    q.y = a.w * b.y - a.x * b.z + a.y * b.w + a.z * b.x;
    q.z = a.w * b.z + a.x * b.y - a.y * b.x + a.z * b.w;
    return q;
}

static XrVector3f quat_rotate(XrQuaternionf q, XrVector3f v) {
    XrQuaternionf p = { v.x, v.y, v.z, 0 }, c = { -q.x, -q.y, -q.z, q.w };
    XrQuaternionf r = quat_mul(quat_mul(q, p), c);
    XrVector3f o = { r.x, r.y, r.z };
    return o;
}

static XrPosef pose_mul(XrPosef a, XrPosef b) {       /* b in a's frame, into a's parent's */
    XrPosef o;
    o.orientation = quat_mul(a.orientation, b.orientation);
    XrVector3f t = quat_rotate(a.orientation, b.position);
    o.position.x = a.position.x + t.x; o.position.y = a.position.y + t.y; o.position.z = a.position.z + t.z;
    return o;
}

static XrPosef pose_inverse(XrPosef a) {
    XrPosef o;
    o.orientation.x = -a.orientation.x; o.orientation.y = -a.orientation.y; o.orientation.z = -a.orientation.z;
    o.orientation.w = a.orientation.w;
    XrVector3f t = quat_rotate(o.orientation, a.position);
    o.position.x = -t.x; o.position.y = -t.y; o.position.z = -t.z;
    return o;
}

static XrPosef identity_pose(void) { XrPosef p; memset(&p, 0, sizeof p); p.orientation.w = 1; return p; }

/* a tracked thing's pose in the STAGE space (the floor's centre): the script's, or where it starts */
static XrPosef tracked(const char *who) {
    XrPosef p = identity_pose();
    float d[5] = { 0, 1.6f, 0, 0, 0 };
    if (!strcmp(who, "/user/hand/left")) { d[0] = -0.2f; d[1] = 1.2f; d[2] = -0.35f; }
    if (!strcmp(who, "/user/hand/right")) { d[0] = 0.2f; d[1] = 1.2f; d[2] = -0.35f; }
    value *v = value_at(who, 0);
    if (v) for (int i = 0; i < v->n; i++) d[i] = v->v[i];
    p.position.x = d[0]; p.position.y = d[1]; p.position.z = d[2];
    p.orientation = quat_yaw_pitch(d[3], d[4]);
    return p;
}

/* a script's value for HAND's PART ("/user/hand/left", "pinch"): its first number, or 0 */
static float hand_value(const char *hand, const char *part) {
    char p[160]; snprintf(p, sizeof p, "%s/%s", hand, part);
    value *v = value_at(p, 0);
    return v && v->n ? v->v[0] : 0.0f;
}

/* whether HAND's controller is put down and the hand tracked as one */
static int bare(const char *hand) { return hand_value(hand, "bare") > 0.5f; }

/* the LOCAL space's origin in STAGE: the head's first place, at the floor's height plus the head's */
static XrPosef local_origin(void) { XrPosef p = identity_pose(); p.position.y = 1.6f; return p; }

static XrPosef space_in_stage(space *sp, int *valid) {
    *valid = 1;
    XrPosef base = identity_pose();
    if (sp->ref == XR_REFERENCE_SPACE_TYPE_VIEW) base = tracked("/user/head");
    else if (sp->ref == XR_REFERENCE_SPACE_TYPE_LOCAL) base = local_origin();
    else if (sp->ref == XR_REFERENCE_SPACE_TYPE_STAGE) base = identity_pose();
    else if (sp->act) {
        /* an action's space: the hand its binding names (its subaction path, or its first) */
        const char *hand = sp->sub ? path_text(sp->sub) : (sp->act->nsub ? path_text(sp->act->sub[0]) : "/user/hand/right");
        base = tracked(hand);
        if (!sp->act->set->attached || bare(hand)) *valid = 0;      /* put down: the hand tracked as a hand */
    }
    return pose_mul(base, sp->offset);
}

/* ---- the system --------------------------------------------------------------------------------------------------- */

#define SYSTEM_ID 0x5153
static uint32_t g_w = 1440, g_h = 1584;
static const float g_ipd = 0.064f;

/* a Quest 2's eyes: wider outward than inward */
static XrFovf eye_fov(int eye) {
    XrFovf f;
    f.angleLeft = eye == 0 ? -0.9076f : -0.7330f;
    f.angleRight = eye == 0 ? 0.7330f : 0.9076f;
    f.angleUp = 0.8203f; f.angleDown = -0.8901f;
    return f;
}

/* ---- functions ---------------------------------------------------------------------------------------------------- */

#define CHECK_TYPE(p, t, fn) if (!(p) || (p)->type != (t)) return fail(XR_ERROR_VALIDATION_FAILURE, fn, "wrong structure type")

static XrResult XRAPI_CALL sim_EnumerateInstanceExtensionProperties(const char *layer, uint32_t cap, uint32_t *n,
                                                                       XrExtensionProperties *props) {
#ifdef XRSIM_GLES
    static const char *exts[] = { XR_KHR_OPENGL_ES_ENABLE_EXTENSION_NAME, XR_KHR_ANDROID_CREATE_INSTANCE_EXTENSION_NAME };
#define GRAPHICS_EXT XR_KHR_OPENGL_ES_ENABLE_EXTENSION_NAME
#define OTHER_EXT XR_KHR_ANDROID_CREATE_INSTANCE_EXTENSION_NAME
#else
    static const char *exts[] = { XR_KHR_D3D11_ENABLE_EXTENSION_NAME, XR_KHR_WIN32_CONVERT_PERFORMANCE_COUNTER_TIME_EXTENSION_NAME };
#define GRAPHICS_EXT XR_KHR_D3D11_ENABLE_EXTENSION_NAME
#define OTHER_EXT XR_KHR_WIN32_CONVERT_PERFORMANCE_COUNTER_TIME_EXTENSION_NAME
#endif
    if (layer) return XR_ERROR_API_LAYER_NOT_PRESENT;
    static const char *more[] = { XR_FB_DISPLAY_REFRESH_RATE_EXTENSION_NAME, XR_EXT_HAND_TRACKING_EXTENSION_NAME,
                                  XR_EXT_PERFORMANCE_SETTINGS_EXTENSION_NAME, XR_FB_FOVEATION_EXTENSION_NAME,
                                  XR_FB_FOVEATION_CONFIGURATION_EXTENSION_NAME, XR_FB_SWAPCHAIN_UPDATE_STATE_EXTENSION_NAME };
    *n = 8;
    if (cap == 0) return XR_SUCCESS;
    if (cap < 8) return XR_ERROR_SIZE_INSUFFICIENT;
    for (int i = 0; i < 8; i++) {
        strcpy(props[i].extensionName, i < 2 ? exts[i] : more[i - 2]);
        props[i].extensionVersion = 1;
    }
    return XR_SUCCESS;
}

/* XR_FB_display_refresh_rate: a Quest 2's rates.  The display runs at g_hz (XRSIM_HZ, else 90) until the app asks
   for another; xrWaitFrame paces frames at it. */
static const float g_rates[] = { 72.0f, 80.0f, 90.0f, 120.0f };
static float g_hz = 90.0f;
static int g_rate_ext, g_hand_ext, g_perf_ext, g_fov_ext;
#define PERIOD_NS ((XrTime)(1e9 / g_hz))

static void read_env(void) {
    const char *hz = getenv("XRSIM_HZ");
    if (hz && atof(hz) > 0) g_hz = (float)atof(hz);
    const char *l = getenv("XRSIM_LOG");
    if (l && !g_log) g_log = fopen(l, "w");
    const char *sz = getenv("XRSIM_SIZE");
    if (sz) sscanf(sz, "%ux%u", &g_w, &g_h);
}

static XrResult XRAPI_CALL sim_CreateInstance(const XrInstanceCreateInfo *ci, XrInstance *out) {
    read_env();
    CHECK_TYPE(ci, XR_TYPE_INSTANCE_CREATE_INFO, "xrCreateInstance");
    if (g_instance.kind) return fail(XR_ERROR_LIMIT_REACHED, "xrCreateInstance", "one instance at a time");
    int d3d = 0;
    for (uint32_t i = 0; i < ci->enabledExtensionCount; i++) {
        const char *e = ci->enabledExtensionNames[i];
        if (!strcmp(e, GRAPHICS_EXT)) d3d = 1;
        else if (!strcmp(e, XR_FB_DISPLAY_REFRESH_RATE_EXTENSION_NAME)) g_rate_ext = 1;
        else if (!strcmp(e, XR_EXT_HAND_TRACKING_EXTENSION_NAME)) g_hand_ext = 1;
        else if (!strcmp(e, XR_EXT_PERFORMANCE_SETTINGS_EXTENSION_NAME)) g_perf_ext = 1;
        else if (!strcmp(e, XR_FB_FOVEATION_EXTENSION_NAME) || !strcmp(e, XR_FB_FOVEATION_CONFIGURATION_EXTENSION_NAME)
                 || !strcmp(e, XR_FB_SWAPCHAIN_UPDATE_STATE_EXTENSION_NAME)) g_fov_ext++;
        else if (strcmp(e, OTHER_EXT))
            return fail(XR_ERROR_EXTENSION_NOT_PRESENT, "xrCreateInstance", e);
    }
    if (!d3d) say("note: %s not enabled: no session can be made", GRAPHICS_EXT);
    g_instance.kind = K_INSTANCE;
    load_script();
    play_cues(0);
    say("instance: %s %u.%u.%u", ci->applicationInfo.applicationName,
        XR_VERSION_MAJOR(ci->applicationInfo.apiVersion), XR_VERSION_MINOR(ci->applicationInfo.apiVersion),
        XR_VERSION_PATCH(ci->applicationInfo.apiVersion));
    *out = (XrInstance)&g_instance;
    return XR_SUCCESS;
}

#define INSTANCE_OK(i, fn) if ((instance *)(i) != &g_instance || !g_instance.kind) return fail(XR_ERROR_HANDLE_INVALID, fn, "not the instance")

static XrResult XRAPI_CALL sim_DestroyInstance(XrInstance i) {
    INSTANCE_OK(i, "xrDestroyInstance");
    g_instance.kind = 0;
    say("instance destroyed after %d frames", g_frame);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetInstanceProperties(XrInstance i, XrInstanceProperties *p) {
    INSTANCE_OK(i, "xrGetInstanceProperties");
    CHECK_TYPE(p, XR_TYPE_INSTANCE_PROPERTIES, "xrGetInstanceProperties");
    p->runtimeVersion = XR_MAKE_VERSION(0, 1, 0);
    strcpy(p->runtimeName, "xrsim (kiln-xr's test headset)");
    return XR_SUCCESS;
}

/* events: a small queue */
static XrEventDataBuffer g_events[16]; static int g_nevents;

static void push_state(session *s, XrSessionState st) {
    s->state = st;
    if (g_nevents == 16) return;
    XrEventDataSessionStateChanged *e = (XrEventDataSessionStateChanged *)&g_events[g_nevents++];
    memset(e, 0, sizeof(XrEventDataBuffer));
    e->type = XR_TYPE_EVENT_DATA_SESSION_STATE_CHANGED;
    e->session = (XrSession)s; e->state = st; e->time = s->display_time;
    static const char *names[] = { "UNKNOWN", "IDLE", "READY", "SYNCHRONIZED", "VISIBLE", "FOCUSED", "STOPPING", "LOSS_PENDING", "EXITING" };
    say("frame %d: state %s", g_frame, st <= 8 ? names[st] : "?");
}

/* the user held the Oculus button: LOCAL and STAGE both move (XrEventDataReferenceSpaceChangePending, one each) */
static void push_recenter(session *s) {
    for (int k = 0; k < 2 && g_nevents < 16; k++) {
        XrEventDataReferenceSpaceChangePending *e = (XrEventDataReferenceSpaceChangePending *)&g_events[g_nevents++];
        memset(e, 0, sizeof(XrEventDataBuffer));
        e->type = XR_TYPE_EVENT_DATA_REFERENCE_SPACE_CHANGE_PENDING; e->session = (XrSession)s;
        e->referenceSpaceType = k ? XR_REFERENCE_SPACE_TYPE_STAGE : XR_REFERENCE_SPACE_TYPE_LOCAL;
        e->changeTime = s->display_time; e->poseValid = XR_TRUE; e->poseInPreviousSpace.orientation.w = 1;
    }
    say("frame %d: recentred", g_frame);
}

static void request_exit(session *s) {
    if (s->exit_asked) return;
    s->exit_asked = 1;
    if (s->state == XR_SESSION_STATE_FOCUSED) push_state(s, XR_SESSION_STATE_VISIBLE);
    if (s->state == XR_SESSION_STATE_VISIBLE) push_state(s, XR_SESSION_STATE_SYNCHRONIZED);
    if (s->state == XR_SESSION_STATE_SYNCHRONIZED || s->state == XR_SESSION_STATE_READY) push_state(s, XR_SESSION_STATE_STOPPING);
}

static XrResult XRAPI_CALL sim_PollEvent(XrInstance i, XrEventDataBuffer *b) {
    INSTANCE_OK(i, "xrPollEvent");
    CHECK_TYPE(b, XR_TYPE_EVENT_DATA_BUFFER, "xrPollEvent");
    if (!g_nevents) return XR_EVENT_UNAVAILABLE;
    *b = g_events[0];
    memmove(g_events, g_events + 1, sizeof(XrEventDataBuffer) * --g_nevents);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_ResultToString(XrInstance i, XrResult r, char *buf) {
    snprintf(buf, XR_MAX_RESULT_STRING_SIZE, "XR_RESULT_%d", (int)r);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_StructureTypeToString(XrInstance i, XrStructureType t, char *buf) {
    snprintf(buf, XR_MAX_STRUCTURE_NAME_SIZE, "XR_STRUCTURE_TYPE_%d", (int)t);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetSystem(XrInstance i, const XrSystemGetInfo *gi, XrSystemId *id) {
    INSTANCE_OK(i, "xrGetSystem");
    CHECK_TYPE(gi, XR_TYPE_SYSTEM_GET_INFO, "xrGetSystem");
    if (gi->formFactor != XR_FORM_FACTOR_HEAD_MOUNTED_DISPLAY) return XR_ERROR_FORM_FACTOR_UNSUPPORTED;
    *id = SYSTEM_ID;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetSystemProperties(XrInstance i, XrSystemId id, XrSystemProperties *p) {
    INSTANCE_OK(i, "xrGetSystemProperties");
    if (id != SYSTEM_ID) return XR_ERROR_SYSTEM_INVALID;
    CHECK_TYPE(p, XR_TYPE_SYSTEM_PROPERTIES, "xrGetSystemProperties");
    p->systemId = id; p->vendorId = 0x5153;
    strcpy(p->systemName, "xrsim headset");
    p->graphicsProperties.maxSwapchainImageWidth = 4096;
    p->graphicsProperties.maxSwapchainImageHeight = 4096;
    p->graphicsProperties.maxLayerCount = 16;
    p->trackingProperties.orientationTracking = XR_TRUE;
    p->trackingProperties.positionTracking = XR_TRUE;
    for (XrBaseOutStructure *x = (XrBaseOutStructure *)p->next; x; x = x->next)
        if (x->type == XR_TYPE_SYSTEM_HAND_TRACKING_PROPERTIES_EXT)
            ((XrSystemHandTrackingPropertiesEXT *)x)->supportsHandTracking = g_hand_ext ? XR_TRUE : XR_FALSE;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_EnumerateEnvironmentBlendModes(XrInstance i, XrSystemId id, XrViewConfigurationType v,
                                                               uint32_t cap, uint32_t *n, XrEnvironmentBlendMode *m) {
    INSTANCE_OK(i, "xrEnumerateEnvironmentBlendModes");
    if (id != SYSTEM_ID) return XR_ERROR_SYSTEM_INVALID;
    if (v != XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO) return XR_ERROR_VIEW_CONFIGURATION_TYPE_UNSUPPORTED;
    *n = 1;
    if (cap) m[0] = XR_ENVIRONMENT_BLEND_MODE_OPAQUE;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_EnumerateViewConfigurations(XrInstance i, XrSystemId id, uint32_t cap, uint32_t *n,
                                                            XrViewConfigurationType *t) {
    INSTANCE_OK(i, "xrEnumerateViewConfigurations");
    if (id != SYSTEM_ID) return XR_ERROR_SYSTEM_INVALID;
    *n = 1;
    if (cap) t[0] = XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetViewConfigurationProperties(XrInstance i, XrSystemId id, XrViewConfigurationType t,
                                                               XrViewConfigurationProperties *p) {
    INSTANCE_OK(i, "xrGetViewConfigurationProperties");
    if (t != XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO) return XR_ERROR_VIEW_CONFIGURATION_TYPE_UNSUPPORTED;
    CHECK_TYPE(p, XR_TYPE_VIEW_CONFIGURATION_PROPERTIES, "xrGetViewConfigurationProperties");
    p->viewConfigurationType = t; p->fovMutable = XR_FALSE;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_EnumerateViewConfigurationViews(XrInstance i, XrSystemId id, XrViewConfigurationType t,
                                                                uint32_t cap, uint32_t *n, XrViewConfigurationView *v) {
    INSTANCE_OK(i, "xrEnumerateViewConfigurationViews");
    if (t != XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO) return XR_ERROR_VIEW_CONFIGURATION_TYPE_UNSUPPORTED;
    *n = 2;
    if (!cap) return XR_SUCCESS;
    if (cap < 2) return XR_ERROR_SIZE_INSUFFICIENT;
    for (int k = 0; k < 2; k++) {
        CHECK_TYPE(&v[k], XR_TYPE_VIEW_CONFIGURATION_VIEW, "xrEnumerateViewConfigurationViews");
        v[k].recommendedImageRectWidth = g_w; v[k].recommendedImageRectHeight = g_h;
        v[k].maxImageRectWidth = 4096; v[k].maxImageRectHeight = 4096;
        v[k].recommendedSwapchainSampleCount = 1; v[k].maxSwapchainSampleCount = 4;
    }
    return XR_SUCCESS;
}

#ifdef XRSIM_GLES
static XrResult XRAPI_CALL sim_GetOpenGLESGraphicsRequirementsKHR(XrInstance i, XrSystemId id, XrGraphicsRequirementsOpenGLESKHR *r) {
    INSTANCE_OK(i, "xrGetOpenGLESGraphicsRequirementsKHR");
    CHECK_TYPE(r, XR_TYPE_GRAPHICS_REQUIREMENTS_OPENGL_ES_KHR, "xrGetOpenGLESGraphicsRequirementsKHR");
    r->minApiVersionSupported = XR_MAKE_VERSION(3, 0, 0);
    r->maxApiVersionSupported = XR_MAKE_VERSION(3, 2, 0);
    g_instance.ended = 1;                                        /* reused as: the requirements were asked */
    return XR_SUCCESS;
}

static XrTime now_ns(void) {
    struct timespec t; clock_gettime(CLOCK_MONOTONIC, &t);
    return (XrTime)t.tv_sec * 1000000000 + t.tv_nsec;
}
#else
static XrResult XRAPI_CALL sim_GetD3D11GraphicsRequirementsKHR(XrInstance i, XrSystemId id, XrGraphicsRequirementsD3D11KHR *r) {
    INSTANCE_OK(i, "xrGetD3D11GraphicsRequirementsKHR");
    CHECK_TYPE(r, XR_TYPE_GRAPHICS_REQUIREMENTS_D3D11_KHR, "xrGetD3D11GraphicsRequirementsKHR");
    /* the headset's adapter: the first one, as on a PC with one GPU (an app must make its device there) */
    memset(&r->adapterLuid, 0, sizeof r->adapterLuid);
    IDXGIFactory1 *f = NULL; IDXGIAdapter1 *ad = NULL;
    if (SUCCEEDED(CreateDXGIFactory1(&IID_IDXGIFactory1, (void **)&f))) {
        if (SUCCEEDED(IDXGIFactory1_EnumAdapters1(f, 0, &ad))) {
            DXGI_ADAPTER_DESC1 d; IDXGIAdapter1_GetDesc1(ad, &d);
            r->adapterLuid = d.AdapterLuid;
            say("adapter: %ls", d.Description);
            IDXGIAdapter1_Release(ad);
        }
        IDXGIFactory1_Release(f);
    }
    r->minFeatureLevel = D3D_FEATURE_LEVEL_11_0;
    g_instance.ended = 1;                                        /* reused as: the requirements were asked */
    return XR_SUCCESS;
}

static LARGE_INTEGER g_freq;

static XrTime now_ns(void) {
    LARGE_INTEGER t; QueryPerformanceCounter(&t);
    if (!g_freq.QuadPart) QueryPerformanceFrequency(&g_freq);
    return (XrTime)((double)t.QuadPart * 1e9 / (double)g_freq.QuadPart);
}
#endif

static XrResult XRAPI_CALL sim_CreateSession(XrInstance i, const XrSessionCreateInfo *ci, XrSession *out) {
    INSTANCE_OK(i, "xrCreateSession");
    CHECK_TYPE(ci, XR_TYPE_SESSION_CREATE_INFO, "xrCreateSession");
    if (ci->systemId != SYSTEM_ID) return XR_ERROR_SYSTEM_INVALID;
    if (!g_instance.ended) return fail(XR_ERROR_GRAPHICS_REQUIREMENTS_CALL_MISSING, "xrCreateSession", "the graphics requirements first");
#ifdef XRSIM_GLES
    const XrGraphicsBindingOpenGLESAndroidKHR *b = ci->next;
    if (!b || b->type != XR_TYPE_GRAPHICS_BINDING_OPENGL_ES_ANDROID_KHR || !b->display || !b->context)
        return fail(XR_ERROR_GRAPHICS_DEVICE_INVALID, "xrCreateSession", "no XrGraphicsBindingOpenGLESAndroidKHR with a display and context");
    if (g_session) return fail(XR_ERROR_LIMIT_REACHED, "xrCreateSession", "one session at a time");
    if (eglGetCurrentContext() != b->context) say("note: the binding's context is not current on this thread");
    session *s = calloc(1, sizeof *s);
    s->kind = K_SESSION;
#else
    const XrGraphicsBindingD3D11KHR *b = ci->next;
    if (!b || b->type != XR_TYPE_GRAPHICS_BINDING_D3D11_KHR || !b->device)
        return fail(XR_ERROR_GRAPHICS_DEVICE_INVALID, "xrCreateSession", "no XrGraphicsBindingD3D11KHR with a device");
    if (g_session) return fail(XR_ERROR_LIMIT_REACHED, "xrCreateSession", "one session at a time");
    {
        IDXGIDevice *dd = NULL; IDXGIAdapter *ad = NULL; XrGraphicsRequirementsD3D11KHR want = { XR_TYPE_GRAPHICS_REQUIREMENTS_D3D11_KHR };
        sim_GetD3D11GraphicsRequirementsKHR(i, SYSTEM_ID, &want);
        if (SUCCEEDED(ID3D11Device_QueryInterface(b->device, &IID_IDXGIDevice, (void **)&dd)) &&
            SUCCEEDED(IDXGIDevice_GetAdapter(dd, &ad))) {
            DXGI_ADAPTER_DESC d; IDXGIAdapter_GetDesc(ad, &d);
            if (memcmp(&d.AdapterLuid, &want.adapterLuid, sizeof d.AdapterLuid))
                say("note: the app's device is on %ls, not the headset's adapter (a real runtime may refuse it)", d.Description);
        }
        if (ad) IDXGIAdapter_Release(ad);
        if (dd) IDXGIDevice_Release(dd);
    }
    if (ID3D11Device_GetFeatureLevel(b->device) < D3D_FEATURE_LEVEL_11_0)
        return fail(XR_ERROR_GRAPHICS_DEVICE_INVALID, "xrCreateSession", "feature level below 11_0");
    session *s = calloc(1, sizeof *s);
    s->kind = K_SESSION;
    s->dev = b->device; ID3D11Device_AddRef(s->dev);
    ID3D11Device_GetImmediateContext(s->dev, &s->ctx);
#endif
    s->display_time = now_ns();
    g_session = s;
    push_state(s, XR_SESSION_STATE_IDLE);
    push_state(s, XR_SESSION_STATE_READY);
    *out = (XrSession)s;
    return XR_SUCCESS;
}

#define SESSION_OK(x, fn) session *s = (session *)(x); if (!s || s != g_session || s->kind != K_SESSION) return fail(XR_ERROR_HANDLE_INVALID, fn, "not the session")

static XrResult XRAPI_CALL sim_DestroySession(XrSession x) {
    SESSION_OK(x, "xrDestroySession");
#ifndef XRSIM_GLES
    ID3D11DeviceContext_Release(s->ctx); ID3D11Device_Release(s->dev);
#endif
    s->kind = 0; free(s); g_session = NULL;
    say("session destroyed");
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_BeginSession(XrSession x, const XrSessionBeginInfo *bi) {
    SESSION_OK(x, "xrBeginSession");
    CHECK_TYPE(bi, XR_TYPE_SESSION_BEGIN_INFO, "xrBeginSession");
    if (s->running) return fail(XR_ERROR_SESSION_RUNNING, "xrBeginSession", "already running");
    if (s->state != XR_SESSION_STATE_READY) return fail(XR_ERROR_SESSION_NOT_READY, "xrBeginSession", "not READY");
    if (bi->primaryViewConfigurationType != XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO)
        return XR_ERROR_VIEW_CONFIGURATION_TYPE_UNSUPPORTED;
    s->running = 1; s->frames_since_begin = 0;
    say("frame %d: session begun", g_frame);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_EndSession(XrSession x) {
    SESSION_OK(x, "xrEndSession");
    if (!s->running) return fail(XR_ERROR_SESSION_NOT_RUNNING, "xrEndSession", "not running");
    if (s->state != XR_SESSION_STATE_STOPPING) return fail(XR_ERROR_SESSION_NOT_STOPPING, "xrEndSession", "not STOPPING");
    s->running = 0;
    push_state(s, XR_SESSION_STATE_IDLE);
    if (s->exit_asked) push_state(s, XR_SESSION_STATE_EXITING);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_RequestExitSession(XrSession x) {
    SESSION_OK(x, "xrRequestExitSession");
    if (!s->running) return fail(XR_ERROR_SESSION_NOT_RUNNING, "xrRequestExitSession", "not running");
    request_exit(s);
    return XR_SUCCESS;
}

/* ---- spaces -------------------------------------------------------------------------------------------------------- */

static XrResult XRAPI_CALL sim_EnumerateReferenceSpaces(XrSession x, uint32_t cap, uint32_t *n, XrReferenceSpaceType *t) {
    SESSION_OK(x, "xrEnumerateReferenceSpaces");
    static const XrReferenceSpaceType all[] = { XR_REFERENCE_SPACE_TYPE_VIEW, XR_REFERENCE_SPACE_TYPE_LOCAL, XR_REFERENCE_SPACE_TYPE_STAGE };
    *n = 3;
    if (!cap) return XR_SUCCESS;
    if (cap < 3) return XR_ERROR_SIZE_INSUFFICIENT;
    memcpy(t, all, sizeof all);
    return XR_SUCCESS;
}

static int pose_valid(const XrPosef *p) {
    const XrQuaternionf *q = &p->orientation;
    float l = q->x * q->x + q->y * q->y + q->z * q->z + q->w * q->w;
    return fabsf(l - 1.0f) < 0.01f;
}

static XrResult XRAPI_CALL sim_CreateReferenceSpace(XrSession x, const XrReferenceSpaceCreateInfo *ci, XrSpace *out) {
    SESSION_OK(x, "xrCreateReferenceSpace");
    CHECK_TYPE(ci, XR_TYPE_REFERENCE_SPACE_CREATE_INFO, "xrCreateReferenceSpace");
    if (ci->referenceSpaceType < 1 || ci->referenceSpaceType > 3) return XR_ERROR_REFERENCE_SPACE_UNSUPPORTED;
    if (!pose_valid(&ci->poseInReferenceSpace)) return fail(XR_ERROR_POSE_INVALID, "xrCreateReferenceSpace", "orientation not a unit quaternion");
    space *sp = calloc(1, sizeof *sp);
    sp->kind = K_SPACE; sp->ref = ci->referenceSpaceType; sp->offset = ci->poseInReferenceSpace;
    *out = (XrSpace)sp;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetReferenceSpaceBoundsRect(XrSession x, XrReferenceSpaceType t, XrExtent2Df *b) {
    SESSION_OK(x, "xrGetReferenceSpaceBoundsRect");
    if (t == XR_REFERENCE_SPACE_TYPE_STAGE) { b->width = 3; b->height = 3; return XR_SUCCESS; }
    b->width = b->height = 0;
    return XR_SPACE_BOUNDS_UNAVAILABLE;
}

static XrResult XRAPI_CALL sim_CreateActionSpace(XrSession x, const XrActionSpaceCreateInfo *ci, XrSpace *out) {
    SESSION_OK(x, "xrCreateActionSpace");
    CHECK_TYPE(ci, XR_TYPE_ACTION_SPACE_CREATE_INFO, "xrCreateActionSpace");
    action *a = (action *)ci->action;
    if (!a || a->kind != K_ACTION) return XR_ERROR_HANDLE_INVALID;
    if (a->type != XR_ACTION_TYPE_POSE_INPUT) return fail(XR_ERROR_ACTION_TYPE_MISMATCH, "xrCreateActionSpace", "not a pose action");
    if (!pose_valid(&ci->poseInActionSpace)) return XR_ERROR_POSE_INVALID;
    space *sp = calloc(1, sizeof *sp);
    sp->kind = K_SPACE; sp->act = a; sp->sub = ci->subactionPath; sp->offset = ci->poseInActionSpace;
    *out = (XrSpace)sp;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_DestroySpace(XrSpace x) {
    space *sp = (space *)x;
    if (!sp || sp->kind != K_SPACE) return XR_ERROR_HANDLE_INVALID;
    sp->kind = 0; free(sp);
    return XR_SUCCESS;
}

/* an action space's pose: the aim pose is the grip's, pitched down 40 degrees less (as a Touch controller's aim is
   along the hand, the grip across it) -- here simply the same; the binding's path picks which */
static XrResult XRAPI_CALL sim_LocateSpace(XrSpace x, XrSpace base, XrTime t, XrSpaceLocation *loc) {
    space *a = (space *)x, *b = (space *)base;
    if (!a || a->kind != K_SPACE || !b || b->kind != K_SPACE) return fail(XR_ERROR_HANDLE_INVALID, "xrLocateSpace", "not a space");
    CHECK_TYPE(loc, XR_TYPE_SPACE_LOCATION, "xrLocateSpace");
    if (t <= 0) return XR_ERROR_TIME_INVALID;
    int va, vb;
    XrPosef pa = space_in_stage(a, &va), pb = space_in_stage(b, &vb);
    loc->pose = pose_mul(pose_inverse(pb), pa);
    loc->locationFlags = (va && vb) ? (XR_SPACE_LOCATION_ORIENTATION_VALID_BIT | XR_SPACE_LOCATION_POSITION_VALID_BIT |
                                       XR_SPACE_LOCATION_ORIENTATION_TRACKED_BIT | XR_SPACE_LOCATION_POSITION_TRACKED_BIT) : 0;
    XrSpaceVelocity *v = (XrSpaceVelocity *)loc->next;
    if (v && v->type == XR_TYPE_SPACE_VELOCITY) { memset(&v->linearVelocity, 0, sizeof(XrVector3f) * 2); v->velocityFlags = 0; }
    return XR_SUCCESS;
}

/* ---- swapchains ---------------------------------------------------------------------------------------------------- */

#ifdef XRSIM_GLES
/* the formats offered, and (unused here) what each is made as */
static const int64_t g_formats[][2] = {
    { GL_SRGB8_ALPHA8, GL_SRGB8_ALPHA8 }, { GL_RGBA8, GL_RGBA8 }, { GL_RGBA16F, GL_RGBA16F },
    { GL_DEPTH_COMPONENT32F, 0 }, { GL_DEPTH24_STENCIL8, 0 }, { GL_DEPTH_COMPONENT16, 0 },
};
#define IS_DEPTH(f) ((f) == GL_DEPTH_COMPONENT32F || (f) == GL_DEPTH24_STENCIL8 || (f) == GL_DEPTH_COMPONENT16)
#else
/* the formats offered, and the typeless format each is made as */
static const int64_t g_formats[][2] = {
    { DXGI_FORMAT_R8G8B8A8_UNORM_SRGB, DXGI_FORMAT_R8G8B8A8_TYPELESS },
    { DXGI_FORMAT_B8G8R8A8_UNORM_SRGB, DXGI_FORMAT_B8G8R8A8_TYPELESS },
    { DXGI_FORMAT_R8G8B8A8_UNORM, DXGI_FORMAT_R8G8B8A8_TYPELESS },
    { DXGI_FORMAT_B8G8R8A8_UNORM, DXGI_FORMAT_B8G8R8A8_TYPELESS },
    { DXGI_FORMAT_R16G16B16A16_FLOAT, DXGI_FORMAT_R16G16B16A16_TYPELESS },
    { DXGI_FORMAT_D32_FLOAT, DXGI_FORMAT_R32_TYPELESS },
    { DXGI_FORMAT_D24_UNORM_S8_UINT, DXGI_FORMAT_R24G8_TYPELESS },
    { DXGI_FORMAT_D16_UNORM, DXGI_FORMAT_R16_TYPELESS },
};
#define IS_DEPTH(f) ((f) == DXGI_FORMAT_D32_FLOAT || (f) == DXGI_FORMAT_D24_UNORM_S8_UINT || (f) == DXGI_FORMAT_D16_UNORM)
#endif
#define NFORMATS (sizeof g_formats / sizeof g_formats[0])

static XrResult XRAPI_CALL sim_EnumerateSwapchainFormats(XrSession x, uint32_t cap, uint32_t *n, int64_t *f) {
    SESSION_OK(x, "xrEnumerateSwapchainFormats");
    *n = NFORMATS;
    if (!cap) return XR_SUCCESS;
    if (cap < NFORMATS) return XR_ERROR_SIZE_INSUFFICIENT;
    for (uint32_t k = 0; k < NFORMATS; k++) f[k] = g_formats[k][0];
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_CreateSwapchain(XrSession x, const XrSwapchainCreateInfo *ci, XrSwapchain *out) {
    SESSION_OK(x, "xrCreateSwapchain");
    CHECK_TYPE(ci, XR_TYPE_SWAPCHAIN_CREATE_INFO, "xrCreateSwapchain");
    int typeless = -1;
    for (uint32_t k = 0; k < NFORMATS; k++) if (g_formats[k][0] == ci->format) typeless = (int)g_formats[k][1];
#ifdef XRSIM_GLES
    if (IS_DEPTH(ci->format)) typeless = 0;
#endif
    if (typeless < 0) return fail(XR_ERROR_SWAPCHAIN_FORMAT_UNSUPPORTED, "xrCreateSwapchain", "a format not enumerated");
    if (!ci->width || !ci->height || ci->width > 4096 || ci->height > 4096) return XR_ERROR_VALIDATION_FAILURE;
    if (ci->faceCount != 1 || ci->mipCount < 1 || ci->arraySize < 1 || ci->sampleCount < 1)
        return fail(XR_ERROR_VALIDATION_FAILURE, "xrCreateSwapchain", "faces 1, mips, array and samples at least 1");
    int depth = IS_DEPTH(ci->format);
    swapchain *sc = calloc(1, sizeof *sc);
    sc->kind = K_SWAPCHAIN; sc->s = s; sc->w = ci->width; sc->h = ci->height; sc->array = ci->arraySize;
    sc->format = (uint32_t)ci->format; sc->count = 3;
#ifdef XRSIM_GLES
    (void)depth; (void)typeless;
    if (ci->arraySize != 1 || ci->sampleCount != 1)
        return fail(XR_ERROR_FEATURE_UNSUPPORTED, "xrCreateSwapchain", "this build makes 2D, single-sampled images only");
    glGenTextures(3, sc->tex);
    for (int k = 0; k < 3; k++) {
        glBindTexture(GL_TEXTURE_2D, sc->tex[k]);
        glTexStorage2D(GL_TEXTURE_2D, ci->mipCount, (GLenum)ci->format, ci->width, ci->height);
    }
    glBindTexture(GL_TEXTURE_2D, 0);
    GLenum e = glGetError();
    if (e != GL_NO_ERROR) { say("ERROR xrCreateSwapchain: GL %x", e); glDeleteTextures(3, sc->tex); free(sc); return XR_ERROR_RUNTIME_FAILURE; }
#else
    D3D11_TEXTURE2D_DESC d; memset(&d, 0, sizeof d);
    d.Width = ci->width; d.Height = ci->height; d.MipLevels = ci->mipCount; d.ArraySize = ci->arraySize;
    d.Format = typeless; d.SampleDesc.Count = ci->sampleCount; d.Usage = D3D11_USAGE_DEFAULT;
    if (depth) d.BindFlags = D3D11_BIND_DEPTH_STENCIL | ((ci->usageFlags & XR_SWAPCHAIN_USAGE_SAMPLED_BIT) ? D3D11_BIND_SHADER_RESOURCE : 0);
    else d.BindFlags = D3D11_BIND_RENDER_TARGET | D3D11_BIND_SHADER_RESOURCE |
                       ((ci->usageFlags & XR_SWAPCHAIN_USAGE_UNORDERED_ACCESS_BIT) ? D3D11_BIND_UNORDERED_ACCESS : 0);
    for (int k = 0; k < 3; k++) {
        HRESULT hr = ID3D11Device_CreateTexture2D(s->dev, &d, NULL, &sc->tex[k]);
        if (FAILED(hr)) {
            say("ERROR xrCreateSwapchain: CreateTexture2D %08lx", hr);
            for (int j = 0; j < k; j++) ID3D11Texture2D_Release(sc->tex[j]);
            free(sc);
            return XR_ERROR_RUNTIME_FAILURE;
        }
    }
#endif
    say("swapchain %ux%u format %lld array %u", sc->w, sc->h, (long long)ci->format, sc->array);
    *out = (XrSwapchain)sc;
    return XR_SUCCESS;
}

#define SWAPCHAIN_OK(x, fn) swapchain *sc = (swapchain *)(x); if (!sc || sc->kind != K_SWAPCHAIN) return fail(XR_ERROR_HANDLE_INVALID, fn, "not a swapchain")

static XrResult XRAPI_CALL sim_DestroySwapchain(XrSwapchain x) {
    SWAPCHAIN_OK(x, "xrDestroySwapchain");
#ifdef XRSIM_GLES
    glDeleteTextures(3, sc->tex);
#else
    for (int k = 0; k < 3; k++) ID3D11Texture2D_Release(sc->tex[k]);
#endif
    sc->kind = 0; free(sc);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_EnumerateSwapchainImages(XrSwapchain x, uint32_t cap, uint32_t *n, XrSwapchainImageBaseHeader *im) {
    SWAPCHAIN_OK(x, "xrEnumerateSwapchainImages");
    *n = sc->count;
    if (!cap) return XR_SUCCESS;
    if (cap < sc->count) return XR_ERROR_SIZE_INSUFFICIENT;
#ifdef XRSIM_GLES
    XrSwapchainImageOpenGLESKHR *d = (XrSwapchainImageOpenGLESKHR *)im;
    for (uint32_t k = 0; k < sc->count; k++) {
        if (d[k].type != XR_TYPE_SWAPCHAIN_IMAGE_OPENGL_ES_KHR) return fail(XR_ERROR_VALIDATION_FAILURE, "xrEnumerateSwapchainImages", "not XrSwapchainImageOpenGLESKHR");
        d[k].image = sc->tex[k];
    }
#else
    XrSwapchainImageD3D11KHR *d = (XrSwapchainImageD3D11KHR *)im;
    for (uint32_t k = 0; k < sc->count; k++) {
        if (d[k].type != XR_TYPE_SWAPCHAIN_IMAGE_D3D11_KHR) return fail(XR_ERROR_VALIDATION_FAILURE, "xrEnumerateSwapchainImages", "not XrSwapchainImageD3D11KHR");
        d[k].texture = sc->tex[k];
    }
#endif
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_AcquireSwapchainImage(XrSwapchain x, const XrSwapchainImageAcquireInfo *ai, uint32_t *index) {
    SWAPCHAIN_OK(x, "xrAcquireSwapchainImage");
    if (ai) CHECK_TYPE(ai, XR_TYPE_SWAPCHAIN_IMAGE_ACQUIRE_INFO, "xrAcquireSwapchainImage");
    if (sc->nfifo == sc->count) return fail(XR_ERROR_CALL_ORDER_INVALID, "xrAcquireSwapchainImage", "every image is acquired");
    uint32_t k = sc->next; sc->next = (sc->next + 1) % sc->count;
    sc->fifo[sc->nfifo++] = k; sc->acquired[k] = 1; sc->waited[k] = 0;
    *index = k;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_WaitSwapchainImage(XrSwapchain x, const XrSwapchainImageWaitInfo *wi) {
    SWAPCHAIN_OK(x, "xrWaitSwapchainImage");
    CHECK_TYPE(wi, XR_TYPE_SWAPCHAIN_IMAGE_WAIT_INFO, "xrWaitSwapchainImage");
    for (uint32_t i = 0; i < sc->nfifo; i++) {
        uint32_t k = sc->fifo[i];
        if (!sc->waited[k]) { sc->waited[k] = 1; return XR_SUCCESS; }
    }
    return fail(XR_ERROR_CALL_ORDER_INVALID, "xrWaitSwapchainImage", "no image acquired and not yet waited");
}

static XrResult XRAPI_CALL sim_ReleaseSwapchainImage(XrSwapchain x, const XrSwapchainImageReleaseInfo *ri) {
    SWAPCHAIN_OK(x, "xrReleaseSwapchainImage");
    if (ri) CHECK_TYPE(ri, XR_TYPE_SWAPCHAIN_IMAGE_RELEASE_INFO, "xrReleaseSwapchainImage");
    if (!sc->nfifo) return fail(XR_ERROR_CALL_ORDER_INVALID, "xrReleaseSwapchainImage", "no image acquired");
    uint32_t k = sc->fifo[0];
    if (!sc->waited[k]) return fail(XR_ERROR_CALL_ORDER_INVALID, "xrReleaseSwapchainImage", "the oldest image was not waited");
    memmove(sc->fifo, sc->fifo + 1, sizeof(uint32_t) * --sc->nfifo);
    sc->acquired[k] = 0; sc->waited[k] = 0;
    sc->last = k;
    return XR_SUCCESS;
}

/* ---- frames -------------------------------------------------------------------------------------------------------- */


static XrResult XRAPI_CALL sim_WaitFrame(XrSession x, const XrFrameWaitInfo *wi, XrFrameState *fs) {
    SESSION_OK(x, "xrWaitFrame");
    if (wi) CHECK_TYPE(wi, XR_TYPE_FRAME_WAIT_INFO, "xrWaitFrame");
    CHECK_TYPE(fs, XR_TYPE_FRAME_STATE, "xrWaitFrame");
    if (!s->running) return fail(XR_ERROR_SESSION_NOT_RUNNING, "xrWaitFrame", "not running");
    if (!getenv("XRSIM_FAST")) {
        XrTime now = now_ns(), due = s->display_time - PERIOD_NS;
#ifdef XRSIM_GLES
        if (due > now) usleep((useconds_t)((due - now) / 1000));
#else
        if (due > now) Sleep((DWORD)((due - now) / 1000000));
#endif
    }
    s->display_time += PERIOD_NS;
    if (s->display_time < now_ns()) s->display_time = now_ns() + PERIOD_NS;
    s->waited++;
    fs->predictedDisplayTime = s->display_time;
    fs->predictedDisplayPeriod = PERIOD_NS;
    fs->shouldRender = (s->state == XR_SESSION_STATE_VISIBLE || s->state == XR_SESSION_STATE_FOCUSED);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_BeginFrame(XrSession x, const XrFrameBeginInfo *bi) {
    SESSION_OK(x, "xrBeginFrame");
    if (bi) CHECK_TYPE(bi, XR_TYPE_FRAME_BEGIN_INFO, "xrBeginFrame");
    if (!s->running) return XR_ERROR_SESSION_NOT_RUNNING;
    if (!s->waited) return fail(XR_ERROR_CALL_ORDER_INVALID, "xrBeginFrame", "no xrWaitFrame before it");
    s->waited--;
    XrResult r = XR_SUCCESS;
    if (s->begun) { say("note: xrBeginFrame with a frame begun: that frame discarded"); r = XR_FRAME_DISCARDED; }
    s->begun = 1;
    return r;
}

static int g_dump_frames[64], g_ndump;

static void parse_dumps(void) {
    static int done;
    if (done) return;
    done = 1;
    const char *d = getenv("XRSIM_DUMP_FRAMES");
    if (!d) { g_dump_frames[g_ndump++] = 60; return; }
    while (*d && g_ndump < 64) {
        g_dump_frames[g_ndump++] = atoi(d);
        while (*d && *d != ',') d++;
        if (*d == ',') d++;
    }
}

/* copy a subimage out (8 bits a channel, RGBA or BGRA) into OUT (RGB, stride OW) at column X0 */
static void read_subimage(session *s, const XrSwapchainSubImage *si, unsigned char *out, int ow, int x0) {
    swapchain *sc = (swapchain *)si->swapchain;
    uint32_t k = sc->last;
    int w = si->imageRect.extent.width, h = si->imageRect.extent.height;
#ifdef XRSIM_GLES
    /* through a framebuffer of our own, on the app's context (current: this is its GL thread); GL's rows bottom first */
    (void)s;
    GLint old = 0; glGetIntegerv(GL_FRAMEBUFFER_BINDING, &old);
    GLuint fb = 0; glGenFramebuffers(1, &fb);
    glBindFramebuffer(GL_FRAMEBUFFER, fb);
    glFramebufferTexture2D(GL_FRAMEBUFFER, GL_COLOR_ATTACHMENT0, GL_TEXTURE_2D, sc->tex[k], 0);
    unsigned char *px = malloc((size_t)w * h * 4);
    glPixelStorei(GL_PACK_ALIGNMENT, 1);
    glReadPixels(si->imageRect.offset.x, si->imageRect.offset.y, w, h, GL_RGBA, GL_UNSIGNED_BYTE, px);
    GLenum e = glGetError();
    if (e != GL_NO_ERROR) say("dump: glReadPixels %x", e);
    for (int y = 0; y < h; y++)
        for (int x = 0; x < w; x++) {
            unsigned char *p = px + ((size_t)(h - 1 - y) * w + x) * 4, *o = out + ((size_t)y * ow + x0 + x) * 3;
            o[0] = p[0]; o[1] = p[1]; o[2] = p[2];
        }
    free(px);
    glBindFramebuffer(GL_FRAMEBUFFER, old);
    glDeleteFramebuffers(1, &fb);
#else
    D3D11_TEXTURE2D_DESC d; ID3D11Texture2D_GetDesc(sc->tex[k], &d);
    UINT mips = d.MipLevels;
    d.Usage = D3D11_USAGE_STAGING; d.BindFlags = 0; d.CPUAccessFlags = D3D11_CPU_ACCESS_READ; d.MiscFlags = 0;
    d.MipLevels = 1; d.ArraySize = 1; d.SampleDesc.Count = 1;
    ID3D11Texture2D *st = NULL;
    if (FAILED(ID3D11Device_CreateTexture2D(s->dev, &d, NULL, &st))) { say("dump: no staging texture"); return; }
    UINT sub = si->imageArrayIndex * mips;   /* mip 0 of the slice; D3D11CalcSubresource is C++ only */
    ID3D11DeviceContext_CopySubresourceRegion(s->ctx, (ID3D11Resource *)st, 0, 0, 0, 0, (ID3D11Resource *)sc->tex[k], sub, NULL);
    D3D11_MAPPED_SUBRESOURCE m;
    if (SUCCEEDED(ID3D11DeviceContext_Map(s->ctx, (ID3D11Resource *)st, 0, D3D11_MAP_READ, 0, &m))) {
        int bgra = d.Format == DXGI_FORMAT_B8G8R8A8_TYPELESS;
        for (int y = 0; y < h; y++)
            for (int x = 0; x < w; x++) {
                unsigned char *p = (unsigned char *)m.pData + (size_t)(y + si->imageRect.offset.y) * m.RowPitch + (size_t)(x + si->imageRect.offset.x) * 4;
                unsigned char *o = out + ((size_t)y * ow + x0 + x) * 3;
                o[0] = p[bgra ? 2 : 0]; o[1] = p[1]; o[2] = p[bgra ? 0 : 2];
            }
        ID3D11DeviceContext_Unmap(s->ctx, (ID3D11Resource *)st, 0);
    }
    ID3D11Texture2D_Release(st);
#endif
}

static void dump(session *s, const XrCompositionLayerProjection *p) {
    const char *prefix = getenv("XRSIM_DUMP");
    if (!prefix) return;
    parse_dumps();
    int want = 0;
    for (int i = 0; i < g_ndump; i++) if (g_dump_frames[i] == g_frame) want = 1;
    if (!want) return;
    int w0 = p->views[0].subImage.imageRect.extent.width, w1 = p->views[1].subImage.imageRect.extent.width;
    int h = p->views[0].subImage.imageRect.extent.height;
    if (p->views[1].subImage.imageRect.extent.height > h) h = p->views[1].subImage.imageRect.extent.height;
    int ow = w0 + w1;
    unsigned char *out = calloc((size_t)ow * h, 3);
    read_subimage(s, &p->views[0].subImage, out, ow, 0);
    read_subimage(s, &p->views[1].subImage, out, ow, w0);
    char name[600]; snprintf(name, sizeof name, "%s-%03d.ppm", prefix, g_frame);
    FILE *f = fopen(name, "wb");
    if (f) { fprintf(f, "P6\n%d %d\n255\n", ow, h); fwrite(out, 3, (size_t)ow * h, f); fclose(f); say("frame %d written to %s", g_frame, name); }
    free(out);
}

static XrResult check_layer(const XrCompositionLayerProjection *p) {
    if (p->viewCount != 2) return fail(XR_ERROR_VALIDATION_FAILURE, "xrEndFrame", "a projection layer of other than 2 views");
    if (!p->space || ((space *)p->space)->kind != K_SPACE) return fail(XR_ERROR_HANDLE_INVALID, "xrEndFrame", "the layer's space");
    for (int v = 0; v < 2; v++) {
        const XrCompositionLayerProjectionView *pv = &p->views[v];
        if (pv->type != XR_TYPE_COMPOSITION_LAYER_PROJECTION_VIEW) return fail(XR_ERROR_VALIDATION_FAILURE, "xrEndFrame", "a view's type");
        swapchain *sc = (swapchain *)pv->subImage.swapchain;
        if (!sc || sc->kind != K_SWAPCHAIN) return fail(XR_ERROR_HANDLE_INVALID, "xrEndFrame", "a view's swapchain");
        if (sc->nfifo) return fail(XR_ERROR_LAYER_INVALID, "xrEndFrame", "a swapchain's image is still acquired");
        const XrRect2Di *r = &pv->subImage.imageRect;
        if (r->offset.x < 0 || r->offset.y < 0 || r->extent.width <= 0 || r->extent.height <= 0 ||
            (uint32_t)(r->offset.x + r->extent.width) > sc->w || (uint32_t)(r->offset.y + r->extent.height) > sc->h)
            return fail(XR_ERROR_SWAPCHAIN_RECT_INVALID, "xrEndFrame", "a view's image rectangle is outside its swapchain");
        if (pv->subImage.imageArrayIndex >= sc->array) return fail(XR_ERROR_VALIDATION_FAILURE, "xrEndFrame", "imageArrayIndex");
        if (!pose_valid(&pv->pose)) return fail(XR_ERROR_POSE_INVALID, "xrEndFrame", "a view's pose");
        if (pv->fov.angleLeft >= pv->fov.angleRight || pv->fov.angleDown >= pv->fov.angleUp)
            return fail(XR_ERROR_VALIDATION_FAILURE, "xrEndFrame", "a view's field of view");
    }
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_EndFrame(XrSession x, const XrFrameEndInfo *ei) {
    SESSION_OK(x, "xrEndFrame");
    CHECK_TYPE(ei, XR_TYPE_FRAME_END_INFO, "xrEndFrame");
    if (!s->running) return XR_ERROR_SESSION_NOT_RUNNING;
    if (!s->begun) return fail(XR_ERROR_CALL_ORDER_INVALID, "xrEndFrame", "no frame begun");
    if (ei->environmentBlendMode != XR_ENVIRONMENT_BLEND_MODE_OPAQUE) return XR_ERROR_ENVIRONMENT_BLEND_MODE_UNSUPPORTED;
    if (ei->displayTime <= 0) return fail(XR_ERROR_TIME_INVALID, "xrEndFrame", "displayTime");
    if (ei->layerCount > 16) return XR_ERROR_LAYER_LIMIT_EXCEEDED;
    int projections = 0;
    for (uint32_t l = 0; l < ei->layerCount; l++) {
        const XrCompositionLayerBaseHeader *h = ei->layers[l];
        if (!h) return fail(XR_ERROR_LAYER_INVALID, "xrEndFrame", "a NULL layer");
        if (h->type == XR_TYPE_COMPOSITION_LAYER_PROJECTION) {
            XrResult r = check_layer((const XrCompositionLayerProjection *)h);
            if (r != XR_SUCCESS) return r;
            if (!projections++) dump(s, (const XrCompositionLayerProjection *)h);
        }
    }
    s->begun = 0;
    if (g_frame % 30 == 0 || ei->layerCount == 0) say("frame %d: %u layers", g_frame, ei->layerCount);
    g_frame++; s->frames_since_begin++;
    /* the headset comes up as frames arrive */
    if (!s->exit_asked) {
        if (s->state == XR_SESSION_STATE_READY && s->frames_since_begin >= 1) push_state(s, XR_SESSION_STATE_SYNCHRONIZED);
        if (s->state == XR_SESSION_STATE_SYNCHRONIZED && s->frames_since_begin >= 2) push_state(s, XR_SESSION_STATE_VISIBLE);
        value *fv = value_at("/session/focus", 0);
        int focus = !fv || fv->n == 0 || fv->v[0] > 0.5f;      /* /session/focus 0: the system's menu is up */
        if (s->state == XR_SESSION_STATE_VISIBLE && s->frames_since_begin >= 3 && focus) push_state(s, XR_SESSION_STATE_FOCUSED);
        else if (s->state == XR_SESSION_STATE_FOCUSED && !focus) push_state(s, XR_SESSION_STATE_VISIBLE);
    }
    play_cues(g_frame);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_LocateViews(XrSession x, const XrViewLocateInfo *li, XrViewState *vs, uint32_t cap, uint32_t *n, XrView *views) {
    SESSION_OK(x, "xrLocateViews");
    CHECK_TYPE(li, XR_TYPE_VIEW_LOCATE_INFO, "xrLocateViews");
    CHECK_TYPE(vs, XR_TYPE_VIEW_STATE, "xrLocateViews");
    if (li->viewConfigurationType != XR_VIEW_CONFIGURATION_TYPE_PRIMARY_STEREO) return XR_ERROR_VIEW_CONFIGURATION_TYPE_UNSUPPORTED;
    space *base = (space *)li->space;
    if (!base || base->kind != K_SPACE) return XR_ERROR_HANDLE_INVALID;
    if (li->displayTime <= 0) return XR_ERROR_TIME_INVALID;
    *n = 2;
    if (!cap) return XR_SUCCESS;
    if (cap < 2) return XR_ERROR_SIZE_INSUFFICIENT;
    int vb;
    XrPosef head = tracked("/user/head"), pb = space_in_stage(base, &vb);
    for (int k = 0; k < 2; k++) {
        CHECK_TYPE(&views[k], XR_TYPE_VIEW, "xrLocateViews");
        XrPosef eye = identity_pose(); eye.position.x = (k == 0 ? -0.5f : 0.5f) * g_ipd;
        views[k].pose = pose_mul(pose_inverse(pb), pose_mul(head, eye));
        views[k].fov = eye_fov(k);
    }
    vs->viewStateFlags = XR_VIEW_STATE_ORIENTATION_VALID_BIT | XR_VIEW_STATE_POSITION_VALID_BIT |
                         XR_VIEW_STATE_ORIENTATION_TRACKED_BIT | XR_VIEW_STATE_POSITION_TRACKED_BIT;
    return XR_SUCCESS;
}

/* ---- paths and actions --------------------------------------------------------------------------------------------- */

static XrResult XRAPI_CALL sim_StringToPath(XrInstance i, const char *s, XrPath *p) {
    INSTANCE_OK(i, "xrStringToPath");
    if (!path_valid(s)) return fail(XR_ERROR_PATH_FORMAT_INVALID, "xrStringToPath", s);
    *p = path_of(s);
    return *p ? XR_SUCCESS : XR_ERROR_PATH_COUNT_EXCEEDED;
}

static XrResult XRAPI_CALL sim_PathToString(XrInstance i, XrPath p, uint32_t cap, uint32_t *n, char *buf) {
    INSTANCE_OK(i, "xrPathToString");
    if (p < 1 || p > (XrPath)g_npaths) return XR_ERROR_PATH_INVALID;
    const char *s = g_paths[p - 1];
    *n = (uint32_t)strlen(s) + 1;
    if (!cap) return XR_SUCCESS;
    if (cap < *n) return XR_ERROR_SIZE_INSUFFICIENT;
    memcpy(buf, s, *n);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_CreateActionSet(XrInstance i, const XrActionSetCreateInfo *ci, XrActionSet *out) {
    INSTANCE_OK(i, "xrCreateActionSet");
    CHECK_TYPE(ci, XR_TYPE_ACTION_SET_CREATE_INFO, "xrCreateActionSet");
    if (!ci->actionSetName[0] || !ci->localizedActionSetName[0]) return XR_ERROR_NAME_INVALID;
    actionset *a = calloc(1, sizeof *a);
    a->kind = K_ACTIONSET; strcpy(a->name, ci->actionSetName);
    *out = (XrActionSet)a;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_DestroyActionSet(XrActionSet x) {
    actionset *a = (actionset *)x;
    if (!a || a->kind != K_ACTIONSET) return XR_ERROR_HANDLE_INVALID;
    a->kind = 0; free(a);
    return XR_SUCCESS;
}

static action *g_actions[256]; static int g_nactions;

static XrResult XRAPI_CALL sim_CreateAction(XrActionSet x, const XrActionCreateInfo *ci, XrAction *out) {
    actionset *set = (actionset *)x;
    if (!set || set->kind != K_ACTIONSET) return XR_ERROR_HANDLE_INVALID;
    CHECK_TYPE(ci, XR_TYPE_ACTION_CREATE_INFO, "xrCreateAction");
    if (set->attached) return fail(XR_ERROR_ACTIONSETS_ALREADY_ATTACHED, "xrCreateAction", set->name);
    if (!ci->actionName[0]) return XR_ERROR_NAME_INVALID;
    if (ci->countSubactionPaths > 8 || g_nactions == 256) return XR_ERROR_LIMIT_REACHED;
    action *a = calloc(1, sizeof *a);
    a->kind = K_ACTION; a->set = set; strcpy(a->name, ci->actionName); a->type = ci->actionType;
    a->nsub = ci->countSubactionPaths;
    for (uint32_t k = 0; k < a->nsub; k++) {
        const char *p = path_text(ci->subactionPaths[k]);
        if (strcmp(p, "/user/hand/left") && strcmp(p, "/user/hand/right") && strcmp(p, "/user/head") && strcmp(p, "/user/gamepad")) {
            free(a);
            return fail(XR_ERROR_PATH_UNSUPPORTED, "xrCreateAction", p);
        }
        a->sub[k] = ci->subactionPaths[k];
    }
    g_actions[g_nactions++] = a;
    *out = (XrAction)a;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_DestroyAction(XrAction x) {
    action *a = (action *)x;
    if (!a || a->kind != K_ACTION) return XR_ERROR_HANDLE_INVALID;
    for (int i = 0; i < g_nactions; i++) if (g_actions[i] == a) { g_actions[i] = g_actions[--g_nactions]; break; }
    a->kind = 0; free(a);
    return XR_SUCCESS;
}

/* suggested bindings, by profile */
typedef struct binding { XrPath profile; action *a; XrPath path; } binding;
static binding g_bindings[512]; static int g_nbindings;
static XrPath g_profile;             /* the profile in use, once the action sets are attached */

static const char *g_profiles[] = { "/interaction_profiles/oculus/touch_controller", "/interaction_profiles/valve/index_controller",
                                    "/interaction_profiles/khr/simple_controller" };

static XrResult XRAPI_CALL sim_SuggestInteractionProfileBindings(XrInstance i, const XrInteractionProfileSuggestedBinding *sb) {
    INSTANCE_OK(i, "xrSuggestInteractionProfileBindings");
    CHECK_TYPE(sb, XR_TYPE_INTERACTION_PROFILE_SUGGESTED_BINDING, "xrSuggestInteractionProfileBindings");
    if (g_profile) return fail(XR_ERROR_ACTIONSETS_ALREADY_ATTACHED, "xrSuggestInteractionProfileBindings", "attached already");
    const char *prof = path_text(sb->interactionProfile);
    if (strncmp(prof, "/interaction_profiles/", 22)) return fail(XR_ERROR_PATH_UNSUPPORTED, "xrSuggestInteractionProfileBindings", prof);
    /* a new suggestion for a profile replaces the last */
    int w = 0;
    for (int k = 0; k < g_nbindings; k++) if (g_bindings[k].profile != sb->interactionProfile) g_bindings[w++] = g_bindings[k];
    g_nbindings = w;
    for (uint32_t k = 0; k < sb->countSuggestedBindings; k++) {
        const char *p = path_text(sb->suggestedBindings[k].binding);
        action *a = (action *)sb->suggestedBindings[k].action;
        if (!a || a->kind != K_ACTION) return XR_ERROR_HANDLE_INVALID;
        if (strncmp(p, "/user/", 6)) return fail(XR_ERROR_PATH_UNSUPPORTED, "xrSuggestInteractionProfileBindings", p);
        if (g_nbindings < 512) { g_bindings[g_nbindings].profile = sb->interactionProfile; g_bindings[g_nbindings].a = a; g_bindings[g_nbindings].path = sb->suggestedBindings[k].binding; g_nbindings++; }
    }
    say("bindings for %s: %u", prof, sb->countSuggestedBindings);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_AttachSessionActionSets(XrSession x, const XrSessionActionSetsAttachInfo *ai) {
    SESSION_OK(x, "xrAttachSessionActionSets");
    CHECK_TYPE(ai, XR_TYPE_SESSION_ACTION_SETS_ATTACH_INFO, "xrAttachSessionActionSets");
    if (g_profile) return fail(XR_ERROR_ACTIONSETS_ALREADY_ATTACHED, "xrAttachSessionActionSets", "twice");
    for (uint32_t k = 0; k < ai->countActionSets; k++) {
        actionset *a = (actionset *)ai->actionSets[k];
        if (!a || a->kind != K_ACTIONSET) return XR_ERROR_HANDLE_INVALID;
        a->attached = 1;
    }
    for (int p = 0; p < 3 && !g_profile; p++) {
        XrPath pp = path_of(g_profiles[p]);
        for (int k = 0; k < g_nbindings; k++) if (g_bindings[k].profile == pp) { g_profile = pp; break; }
    }
    say("attached; profile %s", g_profile ? path_text(g_profile) : "(none suggested that this headset has)");
    if (g_profile && g_nevents < 16) {
        XrEventDataInteractionProfileChanged *e = (XrEventDataInteractionProfileChanged *)&g_events[g_nevents++];
        memset(e, 0, sizeof(XrEventDataBuffer));
        e->type = XR_TYPE_EVENT_DATA_INTERACTION_PROFILE_CHANGED; e->session = x;
    }
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetCurrentInteractionProfile(XrSession x, XrPath top, XrInteractionProfileState *st) {
    SESSION_OK(x, "xrGetCurrentInteractionProfile");
    CHECK_TYPE(st, XR_TYPE_INTERACTION_PROFILE_STATE, "xrGetCurrentInteractionProfile");
    const char *t = path_text(top);
    st->interactionProfile = (!strcmp(t, "/user/hand/left") || !strcmp(t, "/user/hand/right")) ? g_profile : XR_NULL_PATH;
    return XR_SUCCESS;
}

static int g_synced;

static XrResult XRAPI_CALL sim_SyncActions(XrSession x, const XrActionsSyncInfo *si) {
    SESSION_OK(x, "xrSyncActions");
    CHECK_TYPE(si, XR_TYPE_ACTIONS_SYNC_INFO, "xrSyncActions");
    for (uint32_t k = 0; k < si->countActiveActionSets; k++) {
        actionset *a = (actionset *)si->activeActionSets[k].actionSet;
        if (!a || a->kind != K_ACTIONSET) return XR_ERROR_HANDLE_INVALID;
        if (!a->attached) return fail(XR_ERROR_ACTIONSET_NOT_ATTACHED, "xrSyncActions", a->name);
    }
    g_synced = 1;
    return s->state == XR_SESSION_STATE_FOCUSED ? XR_SUCCESS : XR_SESSION_NOT_FOCUSED;
}

/* an action's value (up to 2 floats) for SUB (or any): the largest of its bindings' in the profile in use */
typedef struct { float v[2]; int active; } reading;

static reading read_action(session *s, action *a, XrPath sub) {
    reading r; memset(&r, 0, sizeof r);
    if (s->state != XR_SESSION_STATE_FOCUSED || !a->set->attached) return r;
    const char *subtext = sub ? path_text(sub) : NULL;
    for (int k = 0; k < g_nbindings; k++) {
        binding *b = &g_bindings[k];
        if (b->a != a || b->profile != g_profile) continue;
        const char *p = path_text(b->path);
        if (subtext && strncmp(p, subtext, strlen(subtext))) continue;
        r.active = 1;
        /* the script names a component's path (.../trigger/value, .../a/click, .../thumbstick); a binding may name the
           component (`.../trigger') and the runtime pick its value */
        value *v = value_at(p, 0);
        if (!v) { char q[160]; snprintf(q, sizeof q, "%s/value", p); v = value_at(q, 0); }
        if (!v) { char q[160]; snprintf(q, sizeof q, "%s/click", p); v = value_at(q, 0); }
        if (!v) continue;
        if (fabsf(v->v[0]) + fabsf(v->n > 1 ? v->v[1] : 0) > fabsf(r.v[0]) + fabsf(r.v[1])) { r.v[0] = v->v[0]; r.v[1] = v->n > 1 ? v->v[1] : 0; }
    }
    return r;
}

#define ACTION_OK(gi, want, fn) \
    action *a = gi ? (action *)gi->action : NULL; \
    if (!a || a->kind != K_ACTION) return fail(XR_ERROR_HANDLE_INVALID, fn, "not an action"); \
    if (a->type != (want)) return fail(XR_ERROR_ACTION_TYPE_MISMATCH, fn, a->name); \
    if (!a->set->attached) return fail(XR_ERROR_ACTIONSET_NOT_ATTACHED, fn, a->name)

static XrResult XRAPI_CALL sim_GetActionStateBoolean(XrSession x, const XrActionStateGetInfo *gi, XrActionStateBoolean *st) {
    SESSION_OK(x, "xrGetActionStateBoolean");
    ACTION_OK(gi, XR_ACTION_TYPE_BOOLEAN_INPUT, "xrGetActionStateBoolean");
    CHECK_TYPE(st, XR_TYPE_ACTION_STATE_BOOLEAN, "xrGetActionStateBoolean");
    reading r = read_action(s, a, gi->subactionPath);
    static XrBool32 last[256][3];
    int slot = (int)(((uintptr_t)a >> 4) % 256), h = gi->subactionPath ? (strstr(path_text(gi->subactionPath), "left") ? 1 : 2) : 0;
    XrBool32 now = r.v[0] > 0.5f;
    st->currentState = now; st->changedSinceLastSync = now != last[slot][h]; st->isActive = r.active;
    st->lastChangeTime = s->display_time;
    last[slot][h] = now;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetActionStateFloat(XrSession x, const XrActionStateGetInfo *gi, XrActionStateFloat *st) {
    SESSION_OK(x, "xrGetActionStateFloat");
    ACTION_OK(gi, XR_ACTION_TYPE_FLOAT_INPUT, "xrGetActionStateFloat");
    CHECK_TYPE(st, XR_TYPE_ACTION_STATE_FLOAT, "xrGetActionStateFloat");
    reading r = read_action(s, a, gi->subactionPath);
    st->currentState = r.v[0]; st->changedSinceLastSync = XR_FALSE; st->isActive = r.active; st->lastChangeTime = s->display_time;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetActionStateVector2f(XrSession x, const XrActionStateGetInfo *gi, XrActionStateVector2f *st) {
    SESSION_OK(x, "xrGetActionStateVector2f");
    ACTION_OK(gi, XR_ACTION_TYPE_VECTOR2F_INPUT, "xrGetActionStateVector2f");
    CHECK_TYPE(st, XR_TYPE_ACTION_STATE_VECTOR2F, "xrGetActionStateVector2f");
    reading r = read_action(s, a, gi->subactionPath);
    st->currentState.x = r.v[0]; st->currentState.y = r.v[1];
    st->changedSinceLastSync = XR_FALSE; st->isActive = r.active; st->lastChangeTime = s->display_time;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetActionStatePose(XrSession x, const XrActionStateGetInfo *gi, XrActionStatePose *st) {
    SESSION_OK(x, "xrGetActionStatePose");
    ACTION_OK(gi, XR_ACTION_TYPE_POSE_INPUT, "xrGetActionStatePose");
    CHECK_TYPE(st, XR_TYPE_ACTION_STATE_POSE, "xrGetActionStatePose");
    st->isActive = read_action(s, a, gi->subactionPath).active;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_EnumerateBoundSourcesForAction(XrSession x, const XrBoundSourcesForActionEnumerateInfo *ei,
                                                               uint32_t cap, uint32_t *n, XrPath *out) {
    SESSION_OK(x, "xrEnumerateBoundSourcesForAction");
    action *a = (action *)ei->action;
    if (!a || a->kind != K_ACTION) return XR_ERROR_HANDLE_INVALID;
    uint32_t c = 0;
    for (int k = 0; k < g_nbindings; k++)
        if (g_bindings[k].a == a && g_bindings[k].profile == g_profile) { if (cap && c < cap) out[c] = g_bindings[k].path; c++; }
    *n = c;
    return (cap && cap < c) ? XR_ERROR_SIZE_INSUFFICIENT : XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetInputSourceLocalizedName(XrSession x, const XrInputSourceLocalizedNameGetInfo *gi,
                                                            uint32_t cap, uint32_t *n, char *buf) {
    SESSION_OK(x, "xrGetInputSourceLocalizedName");
    const char *s2 = path_text(gi->sourcePath);
    *n = (uint32_t)strlen(s2) + 1;
    if (!cap) return XR_SUCCESS;
    if (cap < *n) return XR_ERROR_SIZE_INSUFFICIENT;
    memcpy(buf, s2, *n);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_ApplyHapticFeedback(XrSession x, const XrHapticActionInfo *hi, const XrHapticBaseHeader *h) {
    SESSION_OK(x, "xrApplyHapticFeedback");
    action *a = (action *)hi->action;
    if (!a || a->kind != K_ACTION) return XR_ERROR_HANDLE_INVALID;
    if (a->type != XR_ACTION_TYPE_VIBRATION_OUTPUT) return fail(XR_ERROR_ACTION_TYPE_MISMATCH, "xrApplyHapticFeedback", a->name);
    const XrHapticVibration *v = (const XrHapticVibration *)h;
    if (!v || v->type != XR_TYPE_HAPTIC_VIBRATION) return XR_ERROR_VALIDATION_FAILURE;
    say("frame %d: haptic %s %s amplitude %.2f duration %lldns", g_frame, a->name,
        hi->subactionPath ? path_text(hi->subactionPath) : "(both)", v->amplitude, (long long)v->duration);
    return s->state == XR_SESSION_STATE_FOCUSED ? XR_SUCCESS : XR_SESSION_NOT_FOCUSED;
}

static XrResult XRAPI_CALL sim_StopHapticFeedback(XrSession x, const XrHapticActionInfo *hi) {
    SESSION_OK(x, "xrStopHapticFeedback");
    return XR_SUCCESS;
}

#ifndef XRSIM_GLES
static XrResult XRAPI_CALL sim_ConvertWin32PerformanceCounterToTimeKHR(XrInstance i, const LARGE_INTEGER *c, XrTime *t) {
    if (!g_freq.QuadPart) QueryPerformanceFrequency(&g_freq);
    *t = (XrTime)((double)c->QuadPart * 1e9 / (double)g_freq.QuadPart);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_ConvertTimeToWin32PerformanceCounterKHR(XrInstance i, XrTime t, LARGE_INTEGER *c) {
    if (!g_freq.QuadPart) QueryPerformanceFrequency(&g_freq);
    c->QuadPart = (LONGLONG)((double)t * (double)g_freq.QuadPart / 1e9);
    return XR_SUCCESS;
}
#endif

/* ---- XR_EXT_hand_tracking: a hand's 26 joints, from the script's pose, pinch and fist ------------------------------- */

/* a right hand's joints in its own space (metres): the palm at the origin, the fingers along -Z, the back +Y, the thumb
   toward -X; a left hand's mirror it in X.  stage's simulated headset (src/xr.lisp) has the same. */
static const float g_skeleton[26][3] = {
    { 0, 0, 0 }, { 0, 0, 0.07f },
    { -0.02f, -0.01f, 0.045f }, { -0.04f, -0.015f, 0.015f }, { -0.055f, -0.02f, -0.015f }, { -0.065f, -0.022f, -0.04f },
    { -0.018f, 0, 0.05f }, { -0.022f, 0, -0.035f }, { -0.024f, 0, -0.075f }, { -0.025f, 0, -0.1f }, { -0.026f, 0, -0.12f },
    { 0, 0, 0.05f }, { -0.002f, 0, -0.04f }, { -0.003f, 0, -0.085f }, { -0.003f, 0, -0.112f }, { -0.003f, 0, -0.135f },
    { 0.017f, 0, 0.05f }, { 0.018f, 0, -0.035f }, { 0.02f, 0, -0.075f }, { 0.021f, 0, -0.1f }, { 0.022f, 0, -0.12f },
    { 0.032f, 0, 0.045f }, { 0.035f, -0.003f, -0.025f }, { 0.038f, -0.004f, -0.055f }, { 0.04f, -0.005f, -0.075f },
    { 0.041f, -0.005f, -0.092f } };

static float lerpf(float a, float b, float u) { return a + (b - a) * u; }

/* joint K of a right hand, PINCH bringing the thumb's and forefinger's ends together, FIST curling the other three */
static XrVector3f joint_offset(int k, float pinch, float fist) {
    XrVector3f o = { g_skeleton[k][0], g_skeleton[k][1], g_skeleton[k][2] };
    static const XrVector3f meet = { -0.05f, -0.035f, -0.07f };
    XrVector3f to = o; float u = 0;
    if (k == 5 || k == 10) { to = meet; u = pinch; }
    else if (k == 4 || k == 9) { to.x = (o.x + meet.x) / 2; to.y = (o.y + meet.y) / 2; to.z = (o.z + meet.z) / 2; u = pinch; }
    else if (k >= 13) {
        int f = (k - 11) % 5; u = fist;
        if (f == 2) { to.y = -0.02f; to.z = -0.05f; }
        else if (f == 3) { to.y = -0.035f; to.z = -0.03f; }
        else if (f == 4) { to.y = -0.04f; to.z = 0.0f; }
        else u = 0;
    }
    o.x = lerpf(o.x, to.x, u); o.y = lerpf(o.y, to.y, u); o.z = lerpf(o.z, to.z, u);
    return o;
}

#define TRACKER_OK(x, fn) handtracker *t = (handtracker *)(x); \
    if (!t || t->kind != K_HANDTRACKER || t->s != g_session) return fail(XR_ERROR_HANDLE_INVALID, fn, "not a hand tracker")

static XrResult XRAPI_CALL sim_CreateHandTrackerEXT(XrSession x, const XrHandTrackerCreateInfoEXT *ci, XrHandTrackerEXT *out) {
    SESSION_OK(x, "xrCreateHandTrackerEXT");
    if (!g_hand_ext) return fail(XR_ERROR_FUNCTION_UNSUPPORTED, "xrCreateHandTrackerEXT", "extension not enabled");
    CHECK_TYPE(ci, XR_TYPE_HAND_TRACKER_CREATE_INFO_EXT, "xrCreateHandTrackerEXT");
    if (ci->hand != XR_HAND_LEFT_EXT && ci->hand != XR_HAND_RIGHT_EXT) return fail(XR_ERROR_VALIDATION_FAILURE, "xrCreateHandTrackerEXT", "no such hand");
    if (ci->handJointSet != XR_HAND_JOINT_SET_DEFAULT_EXT) return fail(XR_ERROR_VALIDATION_FAILURE, "xrCreateHandTrackerEXT", "not the default joint set");
    handtracker *t = calloc(1, sizeof *t);
    t->kind = K_HANDTRACKER; t->s = s; t->right = ci->hand == XR_HAND_RIGHT_EXT;
    *out = (XrHandTrackerEXT)t;
    say("hand tracker: %s", t->right ? "right" : "left");
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_DestroyHandTrackerEXT(XrHandTrackerEXT x) {
    handtracker *t = (handtracker *)x;
    if (!t || t->kind != K_HANDTRACKER) return fail(XR_ERROR_HANDLE_INVALID, "xrDestroyHandTrackerEXT", "not a hand tracker");
    t->kind = 0; free(t);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_LocateHandJointsEXT(XrHandTrackerEXT x, const XrHandJointsLocateInfoEXT *li,
                                                    XrHandJointLocationsEXT *out) {
    TRACKER_OK(x, "xrLocateHandJointsEXT");
    CHECK_TYPE(li, XR_TYPE_HAND_JOINTS_LOCATE_INFO_EXT, "xrLocateHandJointsEXT");
    CHECK_TYPE(out, XR_TYPE_HAND_JOINT_LOCATIONS_EXT, "xrLocateHandJointsEXT");
    space *base = (space *)li->baseSpace;
    if (!base || base->kind != K_SPACE) return fail(XR_ERROR_HANDLE_INVALID, "xrLocateHandJointsEXT", "not a space");
    if (out->jointCount != XR_HAND_JOINT_COUNT_EXT) return fail(XR_ERROR_VALIDATION_FAILURE, "xrLocateHandJointsEXT", "not 26 joints");
    const char *hand = t->right ? "/user/hand/right" : "/user/hand/left";
    out->isActive = bare(hand) ? XR_TRUE : XR_FALSE;
    int valid;
    XrPosef to_base = pose_inverse(space_in_stage(base, &valid)), palm = tracked(hand);
    float pinch = hand_value(hand, "pinch"), fist = hand_value(hand, "fist");
    for (int k = 0; k < XR_HAND_JOINT_COUNT_EXT; k++) {
        XrHandJointLocationEXT *j = &out->jointLocations[k];
        if (!out->isActive) { memset(j, 0, sizeof *j); j->pose.orientation.w = 1; continue; }
        XrPosef local = identity_pose();
        local.position = joint_offset(k, pinch, fist);
        if (!t->right) local.position.x = -local.position.x;
        j->pose = pose_mul(to_base, pose_mul(palm, local));
        j->radius = (k == 5 || k == 10 || k == 15 || k == 20 || k == 25) ? 0.008f : 0.01f;
        j->locationFlags = XR_SPACE_LOCATION_ORIENTATION_VALID_BIT | XR_SPACE_LOCATION_POSITION_VALID_BIT
                         | XR_SPACE_LOCATION_ORIENTATION_TRACKED_BIT | XR_SPACE_LOCATION_POSITION_TRACKED_BIT;
    }
    return XR_SUCCESS;
}

/* ---- XR_FB_display_refresh_rate --------------------------------------------------------------------------------- */

static XrResult XRAPI_CALL sim_EnumerateDisplayRefreshRatesFB(XrSession x, uint32_t cap, uint32_t *n, float *rates) {
    SESSION_OK(x, "xrEnumerateDisplayRefreshRatesFB");
    if (!g_rate_ext) return fail(XR_ERROR_FUNCTION_UNSUPPORTED, "xrEnumerateDisplayRefreshRatesFB", "extension not enabled");
    uint32_t k = sizeof g_rates / sizeof g_rates[0];
    *n = k;
    if (cap == 0) return XR_SUCCESS;
    if (cap < k) return XR_ERROR_SIZE_INSUFFICIENT;
    memcpy(rates, g_rates, sizeof g_rates);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetDisplayRefreshRateFB(XrSession x, float *hz) {
    SESSION_OK(x, "xrGetDisplayRefreshRateFB");
    if (!g_rate_ext) return fail(XR_ERROR_FUNCTION_UNSUPPORTED, "xrGetDisplayRefreshRateFB", "extension not enabled");
    *hz = g_hz;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_RequestDisplayRefreshRateFB(XrSession x, float hz) {
    SESSION_OK(x, "xrRequestDisplayRefreshRateFB");
    if (!g_rate_ext) return fail(XR_ERROR_FUNCTION_UNSUPPORTED, "xrRequestDisplayRefreshRateFB", "extension not enabled");
    if (hz == 0.0f) hz = 90.0f;                                     /* 0: the runtime's choice */
    for (size_t k = 0; k < sizeof g_rates / sizeof g_rates[0]; k++)
        if (g_rates[k] == hz) { g_hz = hz; say("refresh rate %.0f Hz", hz); return XR_SUCCESS; }
    return fail(XR_ERROR_DISPLAY_REFRESH_RATE_UNSUPPORTED_FB, "xrRequestDisplayRefreshRateFB", "not one of the rates");
}

/* ---- the table, and the loader's way in --------------------------------------------------------------------------- */

/* XR_EXT_performance_settings: noted, granted */
static XrResult XRAPI_CALL sim_PerfSettingsSetPerformanceLevelEXT(XrSession x, XrPerfSettingsDomainEXT d, XrPerfSettingsLevelEXT l) {
    SESSION_OK(x, "xrPerfSettingsSetPerformanceLevelEXT");
    if (!g_perf_ext) return fail(XR_ERROR_FUNCTION_UNSUPPORTED, "xrPerfSettingsSetPerformanceLevelEXT", "extension not enabled");
    if (d != XR_PERF_SETTINGS_DOMAIN_CPU_EXT && d != XR_PERF_SETTINGS_DOMAIN_GPU_EXT)
        return fail(XR_ERROR_VALIDATION_FAILURE, "xrPerfSettingsSetPerformanceLevelEXT", "no such domain");
    say("performance: %s level %d", d == XR_PERF_SETTINGS_DOMAIN_CPU_EXT ? "cpu" : "gpu", (int)l);
    return XR_SUCCESS;
}

/* XR_FB_foveation (+ configuration, + swapchain update state): profiles checked and applied to nothing */
typedef struct foveation { int kind; int level, dynamic; } foveation;

static XrResult XRAPI_CALL sim_CreateFoveationProfileFB(XrSession x, const XrFoveationProfileCreateInfoFB *ci, XrFoveationProfileFB *out) {
    SESSION_OK(x, "xrCreateFoveationProfileFB");
    if (g_fov_ext < 3) return fail(XR_ERROR_FUNCTION_UNSUPPORTED, "xrCreateFoveationProfileFB", "the three FB foveation extensions not all enabled");
    CHECK_TYPE(ci, XR_TYPE_FOVEATION_PROFILE_CREATE_INFO_FB, "xrCreateFoveationProfileFB");
    foveation *f = calloc(1, sizeof *f);
    f->kind = K_FOVEATION;
    const XrFoveationLevelProfileCreateInfoFB *lp = ci->next;
    if (lp && lp->type == XR_TYPE_FOVEATION_LEVEL_PROFILE_CREATE_INFO_FB) {
        if ((int)lp->level < 0 || lp->level > XR_FOVEATION_LEVEL_HIGH_FB) { free(f); return fail(XR_ERROR_VALIDATION_FAILURE, "xrCreateFoveationProfileFB", "no such level"); }
        f->level = lp->level; f->dynamic = lp->dynamic == XR_FOVEATION_DYNAMIC_LEVEL_ENABLED_FB;
    }
    say("foveation profile: level %d%s", f->level, f->dynamic ? ", dynamic" : "");
    *out = (XrFoveationProfileFB)f;
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_DestroyFoveationProfileFB(XrFoveationProfileFB p) {
    foveation *f = (foveation *)p;
    if (!f || f->kind != K_FOVEATION) return fail(XR_ERROR_HANDLE_INVALID, "xrDestroyFoveationProfileFB", "not a profile");
    f->kind = 0; free(f);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_UpdateSwapchainFB(XrSwapchain x, const XrSwapchainStateBaseHeaderFB *st) {
    SWAPCHAIN_OK(x, "xrUpdateSwapchainFB");
    if (!st || st->type != XR_TYPE_SWAPCHAIN_STATE_FOVEATION_FB) return fail(XR_ERROR_VALIDATION_FAILURE, "xrUpdateSwapchainFB", "not a foveation state");
    foveation *f = (foveation *)((const XrSwapchainStateFoveationFB *)st)->profile;
    if (!f || f->kind != K_FOVEATION) return fail(XR_ERROR_HANDLE_INVALID, "xrUpdateSwapchainFB", "not a profile");
    say("swapchain %ux%u: foveation level %d", sc->w, sc->h, f->level);
    return XR_SUCCESS;
}

static XrResult XRAPI_CALL sim_GetInstanceProcAddr(XrInstance i, const char *name, PFN_xrVoidFunction *f);

#define FN(n) { #n, (PFN_xrVoidFunction)sim_##n }
static const struct { const char *name; PFN_xrVoidFunction f; } g_fns[] = {
    { "xrGetInstanceProcAddr", (PFN_xrVoidFunction)sim_GetInstanceProcAddr },
    { "xrEnumerateInstanceExtensionProperties", (PFN_xrVoidFunction)sim_EnumerateInstanceExtensionProperties },
    { "xrCreateInstance", (PFN_xrVoidFunction)sim_CreateInstance }, { "xrDestroyInstance", (PFN_xrVoidFunction)sim_DestroyInstance },
    { "xrGetInstanceProperties", (PFN_xrVoidFunction)sim_GetInstanceProperties }, { "xrPollEvent", (PFN_xrVoidFunction)sim_PollEvent },
    { "xrResultToString", (PFN_xrVoidFunction)sim_ResultToString }, { "xrStructureTypeToString", (PFN_xrVoidFunction)sim_StructureTypeToString },
    { "xrGetSystem", (PFN_xrVoidFunction)sim_GetSystem }, { "xrGetSystemProperties", (PFN_xrVoidFunction)sim_GetSystemProperties },
    { "xrEnumerateEnvironmentBlendModes", (PFN_xrVoidFunction)sim_EnumerateEnvironmentBlendModes },
    { "xrEnumerateViewConfigurations", (PFN_xrVoidFunction)sim_EnumerateViewConfigurations },
    { "xrGetViewConfigurationProperties", (PFN_xrVoidFunction)sim_GetViewConfigurationProperties },
    { "xrEnumerateViewConfigurationViews", (PFN_xrVoidFunction)sim_EnumerateViewConfigurationViews },
#ifdef XRSIM_GLES
    { "xrGetOpenGLESGraphicsRequirementsKHR", (PFN_xrVoidFunction)sim_GetOpenGLESGraphicsRequirementsKHR },
#else
    { "xrGetD3D11GraphicsRequirementsKHR", (PFN_xrVoidFunction)sim_GetD3D11GraphicsRequirementsKHR },
#endif
    { "xrCreateSession", (PFN_xrVoidFunction)sim_CreateSession }, { "xrDestroySession", (PFN_xrVoidFunction)sim_DestroySession },
    { "xrBeginSession", (PFN_xrVoidFunction)sim_BeginSession }, { "xrEndSession", (PFN_xrVoidFunction)sim_EndSession },
    { "xrRequestExitSession", (PFN_xrVoidFunction)sim_RequestExitSession },
    { "xrEnumerateReferenceSpaces", (PFN_xrVoidFunction)sim_EnumerateReferenceSpaces },
    { "xrCreateReferenceSpace", (PFN_xrVoidFunction)sim_CreateReferenceSpace },
    { "xrGetReferenceSpaceBoundsRect", (PFN_xrVoidFunction)sim_GetReferenceSpaceBoundsRect },
    { "xrCreateActionSpace", (PFN_xrVoidFunction)sim_CreateActionSpace }, { "xrLocateSpace", (PFN_xrVoidFunction)sim_LocateSpace },
    { "xrDestroySpace", (PFN_xrVoidFunction)sim_DestroySpace },
    { "xrEnumerateSwapchainFormats", (PFN_xrVoidFunction)sim_EnumerateSwapchainFormats },
    { "xrCreateSwapchain", (PFN_xrVoidFunction)sim_CreateSwapchain }, { "xrDestroySwapchain", (PFN_xrVoidFunction)sim_DestroySwapchain },
    { "xrEnumerateSwapchainImages", (PFN_xrVoidFunction)sim_EnumerateSwapchainImages },
    { "xrAcquireSwapchainImage", (PFN_xrVoidFunction)sim_AcquireSwapchainImage },
    { "xrWaitSwapchainImage", (PFN_xrVoidFunction)sim_WaitSwapchainImage },
    { "xrReleaseSwapchainImage", (PFN_xrVoidFunction)sim_ReleaseSwapchainImage },
    { "xrWaitFrame", (PFN_xrVoidFunction)sim_WaitFrame }, { "xrBeginFrame", (PFN_xrVoidFunction)sim_BeginFrame },
    { "xrEndFrame", (PFN_xrVoidFunction)sim_EndFrame }, { "xrLocateViews", (PFN_xrVoidFunction)sim_LocateViews },
    { "xrStringToPath", (PFN_xrVoidFunction)sim_StringToPath }, { "xrPathToString", (PFN_xrVoidFunction)sim_PathToString },
    { "xrCreateActionSet", (PFN_xrVoidFunction)sim_CreateActionSet }, { "xrDestroyActionSet", (PFN_xrVoidFunction)sim_DestroyActionSet },
    { "xrCreateAction", (PFN_xrVoidFunction)sim_CreateAction }, { "xrDestroyAction", (PFN_xrVoidFunction)sim_DestroyAction },
    { "xrSuggestInteractionProfileBindings", (PFN_xrVoidFunction)sim_SuggestInteractionProfileBindings },
    { "xrAttachSessionActionSets", (PFN_xrVoidFunction)sim_AttachSessionActionSets },
    { "xrGetCurrentInteractionProfile", (PFN_xrVoidFunction)sim_GetCurrentInteractionProfile },
    { "xrGetActionStateBoolean", (PFN_xrVoidFunction)sim_GetActionStateBoolean },
    { "xrGetActionStateFloat", (PFN_xrVoidFunction)sim_GetActionStateFloat },
    { "xrGetActionStateVector2f", (PFN_xrVoidFunction)sim_GetActionStateVector2f },
    { "xrGetActionStatePose", (PFN_xrVoidFunction)sim_GetActionStatePose },
    { "xrSyncActions", (PFN_xrVoidFunction)sim_SyncActions },
    { "xrEnumerateBoundSourcesForAction", (PFN_xrVoidFunction)sim_EnumerateBoundSourcesForAction },
    { "xrGetInputSourceLocalizedName", (PFN_xrVoidFunction)sim_GetInputSourceLocalizedName },
    { "xrApplyHapticFeedback", (PFN_xrVoidFunction)sim_ApplyHapticFeedback },
    { "xrStopHapticFeedback", (PFN_xrVoidFunction)sim_StopHapticFeedback },
    { "xrEnumerateDisplayRefreshRatesFB", (PFN_xrVoidFunction)sim_EnumerateDisplayRefreshRatesFB },
    { "xrCreateHandTrackerEXT", (PFN_xrVoidFunction)sim_CreateHandTrackerEXT },
    { "xrDestroyHandTrackerEXT", (PFN_xrVoidFunction)sim_DestroyHandTrackerEXT },
    { "xrLocateHandJointsEXT", (PFN_xrVoidFunction)sim_LocateHandJointsEXT },
    { "xrGetDisplayRefreshRateFB", (PFN_xrVoidFunction)sim_GetDisplayRefreshRateFB },
    { "xrRequestDisplayRefreshRateFB", (PFN_xrVoidFunction)sim_RequestDisplayRefreshRateFB },
    { "xrPerfSettingsSetPerformanceLevelEXT", (PFN_xrVoidFunction)sim_PerfSettingsSetPerformanceLevelEXT },
    { "xrCreateFoveationProfileFB", (PFN_xrVoidFunction)sim_CreateFoveationProfileFB },
    { "xrDestroyFoveationProfileFB", (PFN_xrVoidFunction)sim_DestroyFoveationProfileFB },
    { "xrUpdateSwapchainFB", (PFN_xrVoidFunction)sim_UpdateSwapchainFB },
#ifndef XRSIM_GLES
    { "xrConvertWin32PerformanceCounterToTimeKHR", (PFN_xrVoidFunction)sim_ConvertWin32PerformanceCounterToTimeKHR },
    { "xrConvertTimeToWin32PerformanceCounterKHR", (PFN_xrVoidFunction)sim_ConvertTimeToWin32PerformanceCounterKHR },
#endif
};

static XrResult XRAPI_CALL sim_GetInstanceProcAddr(XrInstance i, const char *name, PFN_xrVoidFunction *f) {
    *f = NULL;
    if (!name) return XR_ERROR_VALIDATION_FAILURE;
    for (size_t k = 0; k < sizeof g_fns / sizeof g_fns[0]; k++)
        if (!strcmp(name, g_fns[k].name)) {
            /* without an instance only these three */
            if (!i && strcmp(name, "xrEnumerateInstanceExtensionProperties") && strcmp(name, "xrCreateInstance") &&
                strcmp(name, "xrEnumerateApiLayerProperties") && strcmp(name, "xrGetInstanceProcAddr"))
                return XR_ERROR_HANDLE_INVALID;
            *f = g_fns[k].f;
            return XR_SUCCESS;
        }
    return XR_ERROR_FUNCTION_UNSUPPORTED;
}

EXPORT XrResult XRAPI_CALL xrNegotiateLoaderRuntimeInterface(const XrNegotiateLoaderInfo *li, XrNegotiateRuntimeRequest *rr) {
    read_env();
    if (!li || li->structType != XR_LOADER_INTERFACE_STRUCT_LOADER_INFO || !rr ||
        rr->structType != XR_LOADER_INTERFACE_STRUCT_RUNTIME_REQUEST)
        return XR_ERROR_INITIALIZATION_FAILED;
    if (li->minInterfaceVersion > XR_CURRENT_LOADER_RUNTIME_VERSION || li->maxInterfaceVersion < XR_CURRENT_LOADER_RUNTIME_VERSION)
        return XR_ERROR_INITIALIZATION_FAILED;
    rr->runtimeInterfaceVersion = XR_CURRENT_LOADER_RUNTIME_VERSION;
    rr->runtimeApiVersion = XR_CURRENT_API_VERSION > li->maxApiVersion ? li->maxApiVersion : XR_CURRENT_API_VERSION;
    rr->getInstanceProcAddr = sim_GetInstanceProcAddr;
    say("negotiated with the loader");
    return XR_SUCCESS;
}
