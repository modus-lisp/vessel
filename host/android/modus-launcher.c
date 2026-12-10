// modus-launcher.c — the Android app around a modus image (design A).
//
// The app is a NativeActivity (no Java).  This library is its native half: it
// starts the modus image as a CHILD PROCESS and is that process's screen and
// touch input.  The image ships as lib/arm64-v8a/libmodus.so — a static ELF,
// not a library; that name is how an Android app gets an executable it may
// exec (extractNativeLibs puts it in the native-library dir, which an app may
// execute from; its own data dir it may not).
//
// The child gets one end of a socketpair as fd 3 and speaks the iOS shim's
// four calls (ios/modus-ui.m) as 16-byte records <op a b c>, u32 each:
//   1001 UI-INFO k          reply u64: k=0 width, 1 height (pixels), 2 scale
//   1002 FILL  xy wh rgb    fill [x,x+w)×[y,y+h) with 0xRRGGBB, clipped;
//                           xy = x | y<<16, wh = w | h<<16.  No reply.
//   1003 PRESENT            show the buffer.  No reply.
//   1004 NEXT-EVENT         reply u64: the oldest touch, type<<40 | y<<20 | x,
//                           type 1 down / 2 move / 3 up; 0 when there is none;
//                           type 4 is a key: 4<<40 | its X11 keysym
// and the three more kiln's app uses (kiln boot/ios.lisp), whose data follows
// the record on the socket — modus sends it with one write(2) straight from
// the Lisp vector, since this process cannot read the child's memory:
//   1005 BLIT  wh xy nbytes      a glass framebuffer's pixels, w*h of them,
//                                drawn at (x, y), clipped
//   1006 KEYBOARD on             show (1) or hide (0) the soft keyboard
//   1010 AUDIO-OPEN rate         reply 0 when a speaker is open (mono s16)
//   1011 AUDIO-WRITE n           n samples follow; queued for the speaker
// Both payloads are the Lisp vector's storage as it is: one TAGGED 64-bit word
// per element (value << 1), even for an (unsigned-byte 32) or (signed-byte 16)
// vector, so a pixel is word >> 1 (0xRRGGBB) and a sample is (int64)word >> 1 -- or, 4 bytes a pixel sent, a
// packed (unsigned-byte 32) vector's raw word.
//   1012 AUDIO-QUEUED            reply: samples queued and not yet played
//   1013 MOTION op               how the device is held (its game rotation vector): op 1 follow, reply 1
//                                where there is such a sensor; 0 stop; 2 read, reply the latest rotation
//                                as four s16 (x y z w, *32767), x lowest -- 0 before the first report
//   1014 MIC op b               the microphone (mono s16, kept 4 s; the oldest give way): op 1 start at
//                                b Hz, reply 0, or < 0 where it cannot (the image asks RECORD_AUDIO first);
//                                0 stop; 2 read, at most b samples: reply the count, then that many s16 follow;
//                                3 waiting, 4 dropped since the start, 5 the level (RMS of full scale * 1e6)
//   1015 PAD op b               game controllers, as their events say: op 1 the state of input device b: reply 9,
//                                then nine s16 -- left x y, right x y, left and right trigger, d-pad x y (*32767,
//                                up and right positive), and the buttons (bit 0 A, B, X, Y, L1, R1, left stick,
//                                right stick, start, select, 10 mode)
//   1016 CAM op b [c]            the camera (one open at a time; the image has asked for CAMERA): op 9 its names,
//                                reply a byte count, then the names, a line each; 1 open camera b, reply 0 or < 0;
//                                0 close; 2 the latest frame's size, reply w | h << 16 when one has come since the
//                                last read, else 0; 3 that frame: reply a byte count (0: none new), then its BGRA
//                                rows; 4 preview into the Surface that is JNI handle b (0: none), reply 0; 5 a photo,
//                                its path's c bytes following the record: reply 0 when it is being taken; 6 the photo:
//                                reply 0 taking, 1 written, -1 failed; 7 record from the Surface that is handle b (a
//                                MediaRecorder's; 0: stop), reply 0 once the camera feeds it
//   1017 GPU sub n               the GPU (OpenGL ES 3.1): N bytes follow, SUB's u32 arguments then its data (see
//                                gpu_request); the reply 0, a value, or < 0; a buffer read is followed by its bytes
//   1030 JNI nbytes              Java by name, on the main thread: the request follows,
//                                a u64 length and the reply come back (the JNI bridge, below);
//                                1004's type 5 says a listener was called (its request q)
// A socket rather than a shared-memory ring: every record is a syscall, which
// orders memory on a weakly-ordered CPU without a barrier primitive in Lisp.
//
// IN THIS PROCESS (built with MODUS_INPROC, build-apk.sh's MODUS_ANDROID_INPROC=1): the image is no child but
// runs inside the app (modus-inproc.c; the image built with MODUS_HOST_SHIM=1), and the same records and
// payloads are its reads and writes of fd 3, which the shim hands to inproc_io: a request is served as soon as
// it is whole, on the image's own thread, and its reply waits for the image's next read.  No Lisp changes; no
// process switch per request.  The image can also call C here directly (C-CALL, pseudo-syscall 1041).
// Filling is native, so the (interpreted) Lisp only decides WHAT to draw.
//
// WHAT RUNS.  An asset modus.args (one argument per line; "@NAME" is NAME in
// the app's data dir), else the script embedded at build time (MODUS_SCRIPT).
// Every other asset is extracted into the data dir on the first start of each
// build (asset build.id), so a --core snapshot and a media folder are files; an
// asset the build before had and this one does not is removed.
// The child's stdout and stderr go to logcat (tag "modus").

#define _GNU_SOURCE
#include <EGL/egl.h>
#include <GLES3/gl31.h>
#include <aaudio/AAudio.h>
#include <android/native_window_jni.h>
#include <camera/NdkCameraCaptureSession.h>
#include <camera/NdkCameraDevice.h>
#include <camera/NdkCameraManager.h>
#include <camera/NdkCameraMetadata.h>
#include <camera/NdkCaptureRequest.h>
#include <media/NdkImage.h>
#include <media/NdkImageReader.h>
#include <android/asset_manager.h>
#include <android/configuration.h>
#include <android/log.h>
#include <android/looper.h>
#include <android/native_activity.h>
#include <android/native_window.h>
#include <android/sensor.h>
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <signal.h>
#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/wait.h>
#include <unistd.h>

#include "modus-script.h"   // generated: modus_script[], modus_script_len
#ifdef MODUS_INPROC
#include "modus-inproc.h"
#endif

#define TAG "modus"
#define LOGI(...) __android_log_print(ANDROID_LOG_INFO, TAG, __VA_ARGS__)
#define LOGE(...) __android_log_print(ANDROID_LOG_ERROR, TAG, __VA_ARGS__)

static pthread_mutex_t lk = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t  ready_cv = PTHREAD_COND_INITIALIZER;
static ANativeWindow *win;          // the current window, or NULL
static uint32_t *fb;                // w*h pixels in the window's byte order
static int fb_w, fb_h;
static int dirty;                   // a PRESENT is pending

#define NEV 1024
static uint64_t events[NEV];
static unsigned ev_head, ev_tail;   // ev_tail - ev_head = queued

static int ui_scale = 1;            // density / 160

// THE SPEAKER: a ring of s16 samples the AAudio callback drains.
#define ARING (48000 * 4)
static int16_t aring[ARING];
static uint64_t a_in, a_out;        // a_in - a_out = queued
static AAudioStream *astream;

static ANativeActivity *the_act;    // for the soft keyboard (1006)
static int ime_pipe[2] = {-1, -1};  // serve thread -> main thread: '1' show, '0' hide
static pid_t child = -1;
static int sock = -1;               // our end of the socketpair

// 0xRRGGBB -> RGBX_8888 as stored: bytes R,G,B,X = little-endian 0xXXBBGGRR.
static uint32_t to_px(uint32_t rgb) {
    return 0xFF000000u | ((rgb & 0xFF) << 16) | (rgb & 0xFF00) | ((rgb >> 16) & 0xFF);
}

static void fill(uint32_t xy, uint32_t wh, uint32_t rgb) {
    int x = xy & 0xFFFF, y = xy >> 16, w = wh & 0xFFFF, h = wh >> 16;
    uint32_t px = to_px(rgb);
    pthread_mutex_lock(&lk);
    if (fb) {
        int x1 = x + w > fb_w ? fb_w : x + w, y1 = y + h > fb_h ? fb_h : y + h;
        for (int r = y; r < y1; r++)
            for (int c = x; c < x1; c++) fb[r * fb_w + c] = px;
    }
    pthread_mutex_unlock(&lk);
}

static void present_locked(void) {
    ANativeWindow_Buffer b;
    if (!win || !fb || ANativeWindow_lock(win, &b, NULL) != 0) return;
    int h = b.height < fb_h ? b.height : fb_h, w = b.width < fb_w ? b.width : fb_w;
    for (int r = 0; r < h; r++)
        memcpy((uint32_t *)b.bits + (size_t)r * b.stride, fb + (size_t)r * fb_w, (size_t)w * 4);
    ANativeWindow_unlockAndPost(win);
}

// PACKED: the image's (unsigned-byte 32) vectors pack, so a pixel is a raw 0x00RRGGBB word, not a tagged one
static void blit(uint32_t wh, uint32_t xy, const void *src, int packed) {
    int w = wh & 0xFFFF, h = wh >> 16, x = xy & 0xFFFF, y = xy >> 16;
    const uint64_t *tagged = src;
    const uint32_t *raw = src;
    pthread_mutex_lock(&lk);
    if (fb)
        for (int r = 0; r < h && y + r < fb_h; r++)
            for (int c = 0; c < w && x + c < fb_w; c++)
                fb[(y + r) * fb_w + x + c] = to_px(packed ? raw[r * w + c] : (uint32_t)(tagged[r * w + c] >> 1));
    pthread_mutex_unlock(&lk);
}

static aaudio_data_callback_result_t audio_cb(AAudioStream *st, void *u, void *data, int32_t n) {
    (void)st; (void)u;
    int16_t *out = data;
    pthread_mutex_lock(&lk);
    for (int32_t i = 0; i < n; i++)
        out[i] = a_out < a_in ? aring[a_out++ % ARING] : 0;   // late: silence
    pthread_mutex_unlock(&lk);
    return AAUDIO_CALLBACK_RESULT_CONTINUE;
}

static int audio_open(int rate) {
    if (astream) return 0;
    AAudioStreamBuilder *b;
    if (AAudio_createStreamBuilder(&b) != AAUDIO_OK) return -1;
    AAudioStreamBuilder_setFormat(b, AAUDIO_FORMAT_PCM_I16);
    AAudioStreamBuilder_setChannelCount(b, 1);
    AAudioStreamBuilder_setSampleRate(b, rate);
    AAudioStreamBuilder_setDataCallback(b, audio_cb, NULL);
    aaudio_result_t r = AAudioStreamBuilder_openStream(b, &astream);
    AAudioStreamBuilder_delete(b);
    if (r != AAUDIO_OK) { LOGE("AAudio open: %s", AAudio_convertResultToText(r)); astream = NULL; return -1; }
    AAudioStream_requestStart(astream);
    LOGI("speaker at %d Hz", AAudioStream_getSampleRate(astream));
    return 0;
}

// THE MICROPHONE: an AAudio input stream whose callback keeps its samples in a ring the image drains (1014).
#define MRING (48000 * 4)
static int16_t mring[MRING];
static uint64_t m_in, m_out, m_dropped;   // m_in - m_out = waiting
static double m_level;
static AAudioStream *mstream;

static aaudio_data_callback_result_t mic_cb(AAudioStream *st, void *u, void *data, int32_t n) {
    (void)st; (void)u;
    const int16_t *in = data;
    double sum = 0;
    pthread_mutex_lock(&lk);
    for (int32_t i = 0; i < n; i++) {
        if (m_in - m_out == MRING) { m_out++; m_dropped++; }          // full: the oldest gives way
        mring[m_in++ % MRING] = in[i];
        sum += (double)in[i] * in[i];
    }
    if (n > 0) { double r = sum / n; m_level = r > 0 ? __builtin_sqrt(r) / 32768.0 : 0; }
    pthread_mutex_unlock(&lk);
    return AAUDIO_CALLBACK_RESULT_CONTINUE;
}

static int mic_open(int rate) {
    if (mstream) return 0;
    AAudioStreamBuilder *b;
    if (AAudio_createStreamBuilder(&b) != AAUDIO_OK) return -1;
    AAudioStreamBuilder_setDirection(b, AAUDIO_DIRECTION_INPUT);
    AAudioStreamBuilder_setFormat(b, AAUDIO_FORMAT_PCM_I16);
    AAudioStreamBuilder_setChannelCount(b, 1);
    AAudioStreamBuilder_setSampleRate(b, rate);
    AAudioStreamBuilder_setDataCallback(b, mic_cb, NULL);
    aaudio_result_t r = AAudioStreamBuilder_openStream(b, &mstream);
    AAudioStreamBuilder_delete(b);
    if (r != AAUDIO_OK) { LOGE("AAudio input: %s", AAudio_convertResultToText(r)); mstream = NULL; return -2; }
    if (AAudioStream_requestStart(mstream) != AAUDIO_OK) { AAudioStream_close(mstream); mstream = NULL; return -3; }
    pthread_mutex_lock(&lk); m_in = m_out = m_dropped = 0; m_level = 0; pthread_mutex_unlock(&lk);
    LOGI("microphone at %d Hz", AAudioStream_getSampleRate(mstream));
    return 0;
}

static void mic_close(void) {
    if (!mstream) return;
    AAudioStream_requestStop(mstream);
    AAudioStream_close(mstream);
    mstream = NULL;
    pthread_mutex_lock(&lk); m_level = 0; pthread_mutex_unlock(&lk);
}

// THE GAME CONTROLLERS: each one's state as its events left it, by input device (1015).  Events come to the activity's
// input queue (on_input), or to the views' panel when it is up (its root's key and generic-motion listeners, -2 -3).
#define NPAD 8
struct pad { int32_t dev; uint32_t buttons; float ax[8]; };
static struct pad pads[NPAD];
static int n_pads;

static struct pad *pad_of(int32_t dev) {         // under lk
    for (int i = 0; i < n_pads; i++) if (pads[i].dev == dev) return &pads[i];
    struct pad *p = &pads[n_pads < NPAD ? n_pads++ : NPAD - 1];
    memset(p, 0, sizeof *p); p->dev = dev;
    LOGI("game controller: input device %d", dev);
    return p;
}

static int pad_source(int32_t source) {
    return (source & AINPUT_SOURCE_GAMEPAD) == AINPUT_SOURCE_GAMEPAD
        || (source & AINPUT_SOURCE_JOYSTICK) == AINPUT_SOURCE_JOYSTICK;
}

// A controller's button (a key code), down or up: handled?
static int pad_key(int32_t dev, int32_t source, int code, int down) {
    if (!pad_source(source)) return 0;
    static const int codes[] = { AKEYCODE_BUTTON_A, AKEYCODE_BUTTON_B, AKEYCODE_BUTTON_X, AKEYCODE_BUTTON_Y,
        AKEYCODE_BUTTON_L1, AKEYCODE_BUTTON_R1, AKEYCODE_BUTTON_THUMBL, AKEYCODE_BUTTON_THUMBR,
        AKEYCODE_BUTTON_START, AKEYCODE_BUTTON_SELECT, AKEYCODE_BUTTON_MODE };
    int handled = 0;
    pthread_mutex_lock(&lk);
    struct pad *p = pad_of(dev);
    for (int i = 0; i < 11; i++)
        if (code == codes[i]) { p->buttons = down ? p->buttons | 1u << i : p->buttons & ~(1u << i); handled = 1; }
    switch (code) {                               // a d-pad that sends keys
    case AKEYCODE_DPAD_UP: p->ax[7] = down ? 1 : 0; handled = 1; break;
    case AKEYCODE_DPAD_DOWN: p->ax[7] = down ? -1 : 0; handled = 1; break;
    case AKEYCODE_DPAD_LEFT: p->ax[6] = down ? -1 : 0; handled = 1; break;
    case AKEYCODE_DPAD_RIGHT: p->ax[6] = down ? 1 : 0; handled = 1; break;
    }
    pthread_mutex_unlock(&lk);
    return handled;
}

static float larger(float a, float b) { return a > b ? a : b; }

// A controller's axes, from AXIS(axis) -- AMotionEvent_getAxisValue's, or MotionEvent.getAxisValue's
static void pad_axes(int32_t dev, float (*axis)(void *, int), void *ev) {
    float v[8] = { axis(ev, AMOTION_EVENT_AXIS_X), -axis(ev, AMOTION_EVENT_AXIS_Y),
                   axis(ev, AMOTION_EVENT_AXIS_Z), -axis(ev, AMOTION_EVENT_AXIS_RZ),
                   larger(axis(ev, AMOTION_EVENT_AXIS_LTRIGGER), axis(ev, AMOTION_EVENT_AXIS_BRAKE)),
                   larger(axis(ev, AMOTION_EVENT_AXIS_RTRIGGER), axis(ev, AMOTION_EVENT_AXIS_GAS)),
                   axis(ev, AMOTION_EVENT_AXIS_HAT_X), -axis(ev, AMOTION_EVENT_AXIS_HAT_Y) };
    pthread_mutex_lock(&lk);
    memcpy(pad_of(dev)->ax, v, sizeof v);
    pthread_mutex_unlock(&lk);
}

static float queue_axis(void *ev, int a) { return AMotionEvent_getAxisValue(ev, a, 0); }

#ifdef MODUS_INPROC
// IN-PROCESS (MODUS_INPROC): the image runs in this process (modus-inproc.c) and its fd 3 is no socket.  Its writes
// to fd 3 land in CH_RQ; each request, once whole, is served at once ON THE IMAGE'S THREAD, by the same handlers,
// which "write" their replies into CH_RP for the image's next reads.  SOCK is INPROC_SOCK then, and read_full and
// write_full below take that for the channel.
#define INPROC_SOCK (-100)
struct chbuf { uint8_t *p; size_t n, cap, off; };
static struct chbuf ch_rq, ch_rp;
static void ch_put(struct chbuf *b, const void *p, size_t n) {
    if (b->n + n > b->cap) {
        size_t cap = b->cap ? b->cap : 65536;
        while (cap < b->n + n) cap *= 2;
        b->p = realloc(b->p, cap); b->cap = cap;
    }
    memcpy(b->p + b->n, p, n); b->n += n;
}
#endif

static int write_full(int fd, const void *p, size_t n) {
#ifdef MODUS_INPROC
    if (fd == INPROC_SOCK) { ch_put(&ch_rp, p, n); return 0; }
#endif
    for (size_t off = 0; off < n;) {
        ssize_t k = write(fd, (const char *)p + off, n - off);
        if (k <= 0) { if (k < 0 && errno == EINTR) continue; return -1; }
        off += k;
    }
    return 0;
}

static int read_full(int fd, void *p, size_t n) {
#ifdef MODUS_INPROC
    if (fd == INPROC_SOCK) {           // a request's payload: whole, or the request was not served yet
        if (ch_rq.n - ch_rq.off < n) return -1;
        memcpy(p, ch_rq.p + ch_rq.off, n); ch_rq.off += n;
        return 0;
    }
#endif
    for (size_t got = 0; got < n;) {
        ssize_t k = read(fd, (char *)p + got, n - got);
        if (k == 0) return -1;
        if (k < 0) { if (errno == EINTR) continue; return -1; }
        got += k;
    }
    return 0;
}

// ---- the JNI bridge (1030), on the MAIN thread -----------------------------------
// Java by name, as the Mac's bridge is AppKit by name: modus asks for a class, a
// method and its JNI signature, with arguments, and this runs the call on the main
// thread (whose looper the job pipe is on) -- where Android's views must be made and
// driven.  A request is one record <1030 nbytes 0 0> and nbytes of request; the reply
// is a u64 length and that many bytes.  Both are built of VALUES, a tag byte each:
//   N        null (or 0)              Z u8      a boolean
//   I i64    any integer type         D f64     float or double
//   S u32 n  n bytes of UTF-8: a String (a CharSequence in, a String out)
//   H u32    an object: a handle, an index into this file's table of global
//            references (0 is null; 1 is the activity).  modus frees its own (F).
//   A u32 n  n values: a Java array of the parameter's element type
//   M u8 action f64 x f64 y f64 rawx f64 rawy   a MotionEvent (callbacks only)
//   K u32 action u32 keycode u32 meta u32 char  a KeyEvent (callbacks only)
// and the requests, each a tag byte and values:
//   c TARGET S-name S-sig ARGS...   call: TARGET an H (an instance method) or
//                                   an S class name (a static one), "a.b.C" or "a/b/C"
//   n S-class S-sig ARGS...         a new object: SIG the constructor's, "(...)V"
//   g TARGET S-name S-sig           a field's value     s TARGET S-name S-sig VALUE
//   F H...                          free the handles
//   p S-interfaces I-id I-ret       a java.lang.reflect.Proxy implementing the
//                                   interfaces (comma-separated) whose every call is
//                                   queued for modus as callback ID (see q); a call
//                                   returning boolean returns RET != 0, others 0/null.
//                                   ID -1: a touch listener that sends the touches
//                                   to the desk (as 1004's); -2: a key listener, the same
//   q                               the oldest queued callback: I id, S method, I n
//                                   and n values (the arguments), or nothing
// A reply is the result's value, or X and an S: the Java exception's toString.  A
// queued callback also queues a 1004 event, type 5, so modus knows to ask (q).
#include "modus-handler-dex.h"   // generated (handler-dex.py): org.modus_lisp.Handler

static int job_pipe[2] = {-1, -1};
static pthread_mutex_t job_lk = PTHREAD_MUTEX_INITIALIZER;
static pthread_cond_t job_cv = PTHREAD_COND_INITIALIZER;
static const unsigned char *job_req;
static size_t job_req_n;
static int job_done;

struct buf { unsigned char *p; size_t n, cap; };
static struct buf job_rep;

static void put(struct buf *b, const void *p, size_t n) {
    if (b->n + n > b->cap) {
        size_t c = b->cap ? b->cap : 256;
        while (c < b->n + n) c *= 2;
        b->p = realloc(b->p, c); b->cap = c;
    }
    memcpy(b->p + b->n, p, n); b->n += n;
}
static void put_u8(struct buf *b, int v) { unsigned char c = v; put(b, &c, 1); }
static void put_u32(struct buf *b, uint32_t v) { put(b, &v, 4); }
static void put_i64(struct buf *b, int64_t v) { put_u8(b, 'I'); put(b, &v, 8); }
static void put_f64(struct buf *b, double v) { put_u8(b, 'D'); put(b, &v, 8); }
static void put_raw_f64(struct buf *b, double v) { put(b, &v, 8); }

struct rd { const unsigned char *p, *end; int bad; };
static int rd_u8(struct rd *r) { if (r->p >= r->end) { r->bad = 1; return 0; } return *r->p++; }
static uint32_t rd_u32(struct rd *r) {
    uint32_t v = 0;
    if (r->end - r->p < 4) { r->bad = 1; r->p = r->end; return 0; }
    memcpy(&v, r->p, 4); r->p += 4; return v;
}
static uint64_t rd_u64(struct rd *r) {
    uint64_t v = 0;
    if (r->end - r->p < 8) { r->bad = 1; r->p = r->end; return 0; }
    memcpy(&v, r->p, 8); r->p += 8; return v;
}

// the handle table: global references; 0 is null, 1 the activity
static jobject *handles;
static uint32_t n_handles, cap_handles, free_hint = 2;

static uint32_t new_handle(JNIEnv *env, jobject o) {
    if (!o) return 0;
    uint32_t i;
    for (i = free_hint; i < n_handles && handles[i]; i++) ;
    if (i == n_handles) {
        if (n_handles == cap_handles) {
            cap_handles = cap_handles ? cap_handles * 2 : 256;
            handles = realloc(handles, cap_handles * sizeof *handles);
        }
        n_handles++;
    }
    handles[i] = (*env)->NewGlobalRef(env, o);
    free_hint = i + 1;
    return i;
}
static jobject handle_obj(uint32_t h) { return h < n_handles ? handles[h] : NULL; }
static void free_handle(JNIEnv *env, uint32_t h) {
    if (h < 2 || h >= n_handles || !handles[h]) return;
    (*env)->DeleteGlobalRef(env, handles[h]); handles[h] = NULL;
    if (h < free_hint) free_hint = h;
}

// UTF-8 <-> Java's UTF-16 (not JNI's "modified UTF-8", which mangles emoji)
static jstring new_string(JNIEnv *env, const unsigned char *s, size_t n) {
    jchar *u = malloc((n + 1) * sizeof *u);
    size_t k = 0;
    for (size_t i = 0; i < n;) {
        uint32_t c = s[i++];
        int more = c >= 0xF0 ? 3 : c >= 0xE0 ? 2 : c >= 0xC0 ? 1 : 0;
        if (more) c &= 0x3F >> more;
        while (more-- && i < n) c = (c << 6) | (s[i++] & 0x3F);
        if (c >= 0x10000) { c -= 0x10000; u[k++] = 0xD800 | (c >> 10); u[k++] = 0xDC00 | (c & 0x3FF); }
        else u[k++] = c;
    }
    jstring j = (*env)->NewString(env, u, k);
    free(u);
    return j;
}
static void put_string(JNIEnv *env, struct buf *b, jstring j) {
    jsize n = (*env)->GetStringLength(env, j);
    const jchar *u = (*env)->GetStringChars(env, j, NULL);
    struct buf t = {0};
    for (jsize i = 0; i < n; i++) {
        uint32_t c = u[i];
        if (c >= 0xD800 && c < 0xDC00 && i + 1 < n && u[i + 1] >= 0xDC00 && u[i + 1] < 0xE000)
            c = 0x10000 + ((c - 0xD800) << 10) + (u[++i] - 0xDC00);
        unsigned char e[4]; int k;
        if (c < 0x80) { e[0] = c; k = 1; }
        else if (c < 0x800) { e[0] = 0xC0 | c >> 6; e[1] = 0x80 | (c & 0x3F); k = 2; }
        else if (c < 0x10000) { e[0] = 0xE0 | c >> 12; e[1] = 0x80 | ((c >> 6) & 0x3F); e[2] = 0x80 | (c & 0x3F); k = 3; }
        else { e[0] = 0xF0 | c >> 18; e[1] = 0x80 | ((c >> 12) & 0x3F); e[2] = 0x80 | ((c >> 6) & 0x3F); e[3] = 0x80 | (c & 0x3F); k = 4; }
        put(&t, e, k);
    }
    (*env)->ReleaseStringChars(env, j, u);
    put_u8(b, 'S'); put_u32(b, t.n); if (t.n) put(b, t.p, t.n);
    free(t.p);
}

static jobject class_loader;          // the activity's, for the app's own classes
static jmethodID m_load_class;        // ClassLoader.loadClass

// classes by name, kept
static struct { char *name; jclass cls; } classes[256];
static int n_classes;

static jclass find_class(JNIEnv *env, const char *name) {
    char n[256];
    snprintf(n, sizeof n, "%s", name);
    for (char *p = n; *p; p++) if (*p == '.') *p = '/';
    for (int i = 0; i < n_classes; i++) if (!strcmp(classes[i].name, n)) return classes[i].cls;
    jclass c = (*env)->FindClass(env, n);
    if (!c && class_loader) {           // the app's own classes (classes.dex): FindClass on the main thread looks in
        (*env)->ExceptionClear(env);    // the framework's loader, so ask the activity's
        snprintf(n, sizeof n, "%s", name);
        for (char *p = n; *p; p++) if (*p == '/') *p = '.';
        c = (*env)->CallObjectMethod(env, class_loader, m_load_class, (*env)->NewStringUTF(env, n));
        if ((*env)->ExceptionCheck(env)) c = NULL;
        for (char *p = n; *p; p++) if (*p == '.') *p = '/';
    }
    if (!c) return NULL;
    jclass g = (*env)->NewGlobalRef(env, c);
    (*env)->DeleteLocalRef(env, c);
    if (n_classes < 256) { classes[n_classes].name = strdup(n); classes[n_classes++].cls = g; }
    return g;
}

static const char *sig_next(const char *s) {          // past one type in a signature
    while (*s == '[') s++;
    if (*s == 'L') { while (*s && *s != ';') s++; if (*s) s++; }
    else if (*s) s++;
    return s;
}

static jclass jc_integer, jc_long, jc_double, jc_float, jc_boolean, jc_number, jc_charseq, jc_string,
    jc_character, jc_motion, jc_key, jc_object, jc_bytes;

// a byte[]'s bytes as they are: B, the length, the bytes (as unsigned bytes to Lisp)
static void put_bytes(JNIEnv *env, struct buf *b, jbyteArray a) {
    jsize n = (*env)->GetArrayLength(env, a);
    put_u8(b, 'B'); put_u32(b, n);
    jbyte *p = (*env)->GetByteArrayElements(env, a, NULL);
    put(b, p, n);
    (*env)->ReleaseByteArrayElements(env, a, p, JNI_ABORT);
}

static jobject box(JNIEnv *env, int tag, int64_t i, double d) {
    if (tag == 'Z') return (*env)->CallStaticObjectMethod(env, jc_boolean,
        (*env)->GetStaticMethodID(env, jc_boolean, "valueOf", "(Z)Ljava/lang/Boolean;"), (jboolean)(i != 0));
    if (tag == 'D') return (*env)->CallStaticObjectMethod(env, jc_double,
        (*env)->GetStaticMethodID(env, jc_double, "valueOf", "(D)Ljava/lang/Double;"), d);
    if (i == (int32_t)i) return (*env)->CallStaticObjectMethod(env, jc_integer,
        (*env)->GetStaticMethodID(env, jc_integer, "valueOf", "(I)Ljava/lang/Integer;"), (jint)i);
    return (*env)->CallStaticObjectMethod(env, jc_long,
        (*env)->GetStaticMethodID(env, jc_long, "valueOf", "(J)Ljava/lang/Long;"), (jlong)i);
}

// One value of the request, as a Java value of the type at SIG.
static jvalue arg_value(JNIEnv *env, struct rd *r, const char *sig) {
    jvalue v; memset(&v, 0, sizeof v);
    int tag = rd_u8(r);
    int64_t i = 0; double d = 0; jobject o = NULL;
    switch (tag) {
    case 'N': break;
    case 'Z': i = rd_u8(r); d = i; break;
    case 'I': i = (int64_t)rd_u64(r); d = (double)i; break;
    case 'D': { uint64_t w = rd_u64(r); memcpy(&d, &w, 8); i = (int64_t)d; break; }
    case 'S': { uint32_t n = rd_u32(r);
                if ((size_t)(r->end - r->p) < n) { r->bad = 1; return v; }
                o = new_string(env, r->p, n); r->p += n; break; }
    case 'H': o = handle_obj(rd_u32(r)); break;
    case 'A': {
        uint32_t n = rd_u32(r);
        const char *el = sig + 1;
        switch (*el) {
        case 'I': { jintArray a = (*env)->NewIntArray(env, n);
                    for (uint32_t k = 0; k < n && !r->bad; k++) { jint x = arg_value(env, r, "I").i; (*env)->SetIntArrayRegion(env, a, k, 1, &x); }
                    o = a; break; }
        case 'F': { jfloatArray a = (*env)->NewFloatArray(env, n);
                    for (uint32_t k = 0; k < n && !r->bad; k++) { jfloat x = arg_value(env, r, "F").f; (*env)->SetFloatArrayRegion(env, a, k, 1, &x); }
                    o = a; break; }
        case 'J': { jlongArray a = (*env)->NewLongArray(env, n);
                    for (uint32_t k = 0; k < n && !r->bad; k++) { jlong x = arg_value(env, r, "J").j; (*env)->SetLongArrayRegion(env, a, k, 1, &x); }
                    o = a; break; }
        case 'Z': { jbooleanArray a = (*env)->NewBooleanArray(env, n);
                    for (uint32_t k = 0; k < n && !r->bad; k++) { jboolean x = arg_value(env, r, "Z").z; (*env)->SetBooleanArrayRegion(env, a, k, 1, &x); }
                    o = a; break; }
        case 'B': { jbyteArray a = (*env)->NewByteArray(env, n);
                    for (uint32_t k = 0; k < n && !r->bad; k++) { jbyte x = arg_value(env, r, "B").b; (*env)->SetByteArrayRegion(env, a, k, 1, &x); }
                    o = a; break; }
        case 'D': { jdoubleArray a = (*env)->NewDoubleArray(env, n);
                    for (uint32_t k = 0; k < n && !r->bad; k++) { jdouble x = arg_value(env, r, "D").d; (*env)->SetDoubleArrayRegion(env, a, k, 1, &x); }
                    o = a; break; }
        default: {
            char cn[256]; jclass ec;
            if (*el == 'L') { const char *e = sig_next(el); snprintf(cn, sizeof cn, "%.*s", (int)(e - el - 2), el + 1); ec = find_class(env, cn); }
            else { const char *e = sig_next(el); snprintf(cn, sizeof cn, "%.*s", (int)(e - el), el); ec = find_class(env, cn); }
            if (!ec) { (*env)->ExceptionClear(env); ec = jc_object; }
            jobjectArray a = (*env)->NewObjectArray(env, n, ec, NULL);
            for (uint32_t k = 0; k < n && !r->bad; k++) {
                jvalue x = arg_value(env, r, el);
                (*env)->SetObjectArrayElement(env, a, k, x.l);
            }
            o = a;
        }
        }
        break;
    }
    default: r->bad = 1; return v;
    }
    switch (*sig) {
    case 'Z': v.z = i != 0; break;
    case 'B': v.b = i; break;
    case 'C': v.c = i; break;
    case 'S': v.s = i; break;
    case 'I': v.i = i; break;
    case 'J': v.j = i; break;
    case 'F': v.f = d; break;
    case 'D': v.d = d; break;
    default: v.l = (tag == 'I' || tag == 'D' || tag == 'Z') ? box(env, tag, i, d) : o;
    }
    return v;
}

static void put_object(JNIEnv *env, struct buf *b, jobject o) {
    if (!o) put_u8(b, 'N');
    else if ((*env)->IsInstanceOf(env, o, jc_string)) put_string(env, b, o);
    else if ((*env)->IsInstanceOf(env, o, jc_bytes)) put_bytes(env, b, o);
    else { put_u8(b, 'H'); put_u32(b, new_handle(env, o)); }
}

static void put_result(JNIEnv *env, struct buf *b, char ret, jvalue v) {
    switch (ret) {
    case 'V': put_u8(b, 'N'); break;
    case 'Z': put_u8(b, 'Z'); put_u8(b, v.z); break;
    case 'B': put_i64(b, v.b); break;
    case 'C': put_i64(b, v.c); break;
    case 'S': put_i64(b, v.s); break;
    case 'I': put_i64(b, v.i); break;
    case 'J': put_i64(b, v.j); break;
    case 'F': put_f64(b, v.f); break;
    case 'D': put_f64(b, v.d); break;
    default: put_object(env, b, v.l);
    }
}

// a string value of the request, into S (NUL-terminated); 0 when it is not one
static int rd_str(struct rd *r, char *s, size_t cap) {
    if (rd_u8(r) != 'S') { r->bad = 1; return 0; }
    uint32_t n = rd_u32(r);
    if ((size_t)(r->end - r->p) < n || n >= cap) { r->bad = 1; return 0; }
    memcpy(s, r->p, n); s[n] = 0; r->p += n;
    return 1;
}

// TARGET: an instance (H) or a class (S); *CLS its class, *OBJ the instance or NULL
static int rd_target(JNIEnv *env, struct rd *r, jclass *cls, jobject *obj) {
    if (r->p < r->end && *r->p == 'S') {
        char n[256];
        if (!rd_str(r, n, sizeof n)) return 0;
        *obj = NULL; *cls = find_class(env, n);
        return *cls != NULL;
    }
    if (rd_u8(r) != 'H') { r->bad = 1; return 0; }
    *obj = handle_obj(rd_u32(r));
    if (!*obj) return 0;
    *cls = (*env)->GetObjectClass(env, *obj);
    return 1;
}

// THE PROXIES: a handler (an org.modus_lisp.Handler) per proxy
static jclass handler_class;
static struct px { jobject handler; int id; int ret; } *pxs;
static int n_px, cap_px;
static jmethodID m_method_name, m_method_ret, m_class_name, m_tostring, m_newproxy, m_forname,
    m_number_long, m_number_double, m_bool_value, m_char_value, m_ident_hash,
    m_me_action, m_me_x, m_me_y, m_me_rawx, m_me_rawy, m_ke_action, m_ke_code, m_ke_meta, m_ke_char,
    m_me_axis, m_ie_source, m_ie_device;
struct cb { struct cb *next; size_t n; unsigned char data[]; };
static struct cb *cb_head, **cb_tail = &cb_head;           // under lk

static void push_key(uint64_t ks);
static uint64_t keysym_of(int code, int meta);
static void push_event(int type, float x, float y);

static void put_callback_arg(JNIEnv *env, struct buf *b, jobject o) {
    if (!o) put_u8(b, 'N');
    else if ((*env)->IsInstanceOf(env, o, jc_charseq)) {
        jstring s = (*env)->CallObjectMethod(env, o, m_tostring);
        put_string(env, b, s);
    } else if ((*env)->IsInstanceOf(env, o, jc_boolean)) {
        put_u8(b, 'Z'); put_u8(b, (*env)->CallBooleanMethod(env, o, m_bool_value));
    } else if ((*env)->IsInstanceOf(env, o, jc_double) || (*env)->IsInstanceOf(env, o, jc_float)) {
        put_f64(b, (*env)->CallDoubleMethod(env, o, m_number_double));
    } else if ((*env)->IsInstanceOf(env, o, jc_number)) {
        put_i64(b, (*env)->CallLongMethod(env, o, m_number_long));
    } else if ((*env)->IsInstanceOf(env, o, jc_character)) {
        put_i64(b, (*env)->CallCharMethod(env, o, m_char_value));
    } else if ((*env)->IsInstanceOf(env, o, jc_motion)) {
        put_u8(b, 'M'); put_u8(b, (*env)->CallIntMethod(env, o, m_me_action));
        put_raw_f64(b, (*env)->CallFloatMethod(env, o, m_me_x)); put_raw_f64(b, (*env)->CallFloatMethod(env, o, m_me_y));
        put_raw_f64(b, (*env)->CallFloatMethod(env, o, m_me_rawx)); put_raw_f64(b, (*env)->CallFloatMethod(env, o, m_me_rawy));
    } else if ((*env)->IsInstanceOf(env, o, jc_key)) {
        put_u8(b, 'K'); put_u32(b, (*env)->CallIntMethod(env, o, m_ke_action));
        put_u32(b, (*env)->CallIntMethod(env, o, m_ke_code)); put_u32(b, (*env)->CallIntMethod(env, o, m_ke_meta));
        put_u32(b, (*env)->CallIntMethod(env, o, m_ke_char));
    } else if ((*env)->IsInstanceOf(env, o, jc_bytes)) put_bytes(env, b, o);
    else { put_u8(b, 'H'); put_u32(b, new_handle(env, o)); }
}

// A listener's call, put together in B, queued for the image (JPOLL) with a wake-up in the desk's events.
static void queue_callback(struct buf *b) {
    struct cb *c = malloc(sizeof *c + b->n);
    c->next = NULL; c->n = b->n; memcpy(c->data, b->p, b->n); free(b->p);
    pthread_mutex_lock(&lk);
    *cb_tail = c; cb_tail = &c->next;
    if (ev_tail - ev_head < NEV) events[ev_tail++ % NEV] = 5ULL << 40;
    pthread_mutex_unlock(&lk);
}

struct jaxis { JNIEnv *env; jobject ev; };
static float java_axis(void *u, int a) {
    struct jaxis *j = u;
    return (*j->env)->CallFloatMethod(j->env, j->ev, m_me_axis, a);
}

static jobject JNICALL handler_invoke(JNIEnv *env, jobject self, jobject proxy, jobject method, jobjectArray args) {
    struct px *p = NULL;
    for (int i = 0; i < n_px; i++)
        if ((*env)->IsSameObject(env, self, pxs[i].handler)) { p = &pxs[i]; break; }
    jstring jname = (*env)->CallObjectMethod(env, method, m_method_name);
    const char *name = (*env)->GetStringUTFChars(env, jname, NULL);
    jsize nargs = args ? (*env)->GetArrayLength(env, args) : 0;
    jobject result = NULL;
    jstring jret = (*env)->CallObjectMethod(env, (*env)->CallObjectMethod(env, method, m_method_ret), m_class_name);
    const char *ret = (*env)->GetStringUTFChars(env, jret, NULL);
    if (!strcmp(name, "hashCode") && nargs == 0)
        result = box(env, 'I', (*env)->CallStaticIntMethod(env, find_class(env, "java/lang/System"), m_ident_hash, proxy), 0);
    else if (!strcmp(name, "equals") && nargs == 1)
        result = box(env, 'Z', (*env)->IsSameObject(env, proxy, (*env)->GetObjectArrayElement(env, args, 0)), 0);
    else if (!strcmp(name, "toString") && nargs == 0)
        result = (*env)->NewStringUTF(env, "modus proxy");
    else if (p && p->id == -1 && nargs == 2) {               // the desk's touches: onTouch(View, MotionEvent)
        jobject ev = (*env)->GetObjectArrayElement(env, args, 1);
        int a = (*env)->CallIntMethod(env, ev, m_me_action);
        int type = a == 0 ? 1 : a == 2 ? 2 : (a == 1 || a == 3) ? 3 : 0;
        if (type) push_event(type, (*env)->CallFloatMethod(env, ev, m_me_x), (*env)->CallFloatMethod(env, ev, m_me_y));
        result = box(env, 'Z', 1, 0);
    } else if (p && p->id == -3 && nargs == 2) {             // a controller's axes: onGenericMotion(View, MotionEvent)
        jobject ev = (*env)->GetObjectArrayElement(env, args, 1);
        int src = (*env)->CallIntMethod(env, ev, m_ie_source);
        if (pad_source(src)) {
            struct jaxis ja = { env, ev };
            pad_axes((*env)->CallIntMethod(env, ev, m_ie_device), java_axis, &ja);
        }
        result = box(env, 'Z', pad_source(src), 0);
    } else if (p && p->id == -2 && nargs == 3 &&              // a controller's buttons
               pad_key((*env)->CallIntMethod(env, (*env)->GetObjectArrayElement(env, args, 2), m_ie_device),
                       (*env)->CallIntMethod(env, (*env)->GetObjectArrayElement(env, args, 2), m_ie_source),
                       (*env)->CallIntMethod(env, (*env)->GetObjectArrayElement(env, args, 2), m_ke_code),
                       (*env)->CallIntMethod(env, (*env)->GetObjectArrayElement(env, args, 2), m_ke_action) == 0)) {
        result = box(env, 'Z', 1, 0);
    } else if (p && p->id == -2 && nargs == 3) {             // the desk's keys: onKey(View, int, KeyEvent)
        jobject ev = (*env)->GetObjectArrayElement(env, args, 2);
        uint64_t ks = keysym_of((*env)->CallIntMethod(env, ev, m_ke_code), (*env)->CallIntMethod(env, ev, m_ke_meta));
        if (ks && (*env)->CallIntMethod(env, ev, m_ke_action) == 0) push_key(ks);
        result = box(env, 'Z', ks != 0, 0);
    } else if (p) {
        struct buf b = {0};
        put_i64(&b, p->id);
        put_string(env, &b, jname);
        put_i64(&b, nargs);
        for (jsize i = 0; i < nargs; i++) {
            jobject a = (*env)->GetObjectArrayElement(env, args, i);
            put_callback_arg(env, &b, a);
            (*env)->DeleteLocalRef(env, a);
        }
        queue_callback(&b);
        if (!strcmp(ret, "boolean")) result = box(env, 'Z', p->ret != 0, 0);
    }
    if (!result) {                                          // a primitive return must not be null
        if (!strcmp(ret, "boolean")) result = box(env, 'Z', 0, 0);
        else if (!strcmp(ret, "int") || !strcmp(ret, "short") || !strcmp(ret, "byte") || !strcmp(ret, "char"))
            result = box(env, 'I', 0, 0);
        else if (!strcmp(ret, "long")) result = box(env, 'I', 1LL << 40, 0);   // a Long
        else if (!strcmp(ret, "float") || !strcmp(ret, "double")) result = box(env, 'D', 0, 0);
    }
    (*env)->ReleaseStringUTFChars(env, jret, ret);
    (*env)->ReleaseStringUTFChars(env, jname, name);
    return result;
}

static jobject new_proxy(JNIEnv *env, const char *ifaces, int id, int ret) {
    jclass cc = find_class(env, "java/lang/Class");
    int n = 1;
    for (const char *s = ifaces; *s; s++) n += *s == ',';
    jobjectArray arr = (*env)->NewObjectArray(env, n, cc, NULL);
    const char *s = ifaces;
    for (int i = 0; i < n; i++) {
        const char *e = strchr(s, ',');
        if (!e) e = s + strlen(s);
        char nm[256];
        snprintf(nm, sizeof nm, "%.*s", (int)(e - s), s);
        for (char *q = nm; *q; q++) if (*q == '/') *q = '.';
        jobject c = (*env)->CallStaticObjectMethod(env, cc, m_forname, (*env)->NewStringUTF(env, nm), JNI_FALSE,
                                                  class_loader);
        if ((*env)->ExceptionCheck(env)) return NULL;
        (*env)->SetObjectArrayElement(env, arr, i, c);
        s = *e ? e + 1 : e;
    }
    jobject h = (*env)->AllocObject(env, handler_class);
    if (!h) return NULL;
    jobject p = (*env)->CallStaticObjectMethod(env, find_class(env, "java/lang/reflect/Proxy"), m_newproxy,
                                              class_loader, arr, h);
    if ((*env)->ExceptionCheck(env) || !p) return NULL;
    if (n_px == cap_px) { cap_px = cap_px ? cap_px * 2 : 64; pxs = realloc(pxs, cap_px * sizeof *pxs); }
    pxs[n_px].handler = (*env)->NewGlobalRef(env, h); pxs[n_px].id = id; pxs[n_px].ret = ret; n_px++;
    return p;
}

// One request (job_req), its reply into job_rep.  On the main thread.
static void run_job(JNIEnv *env) {
    struct rd r = { job_req, job_req + job_req_n, 0 };
    struct buf *b = &job_rep;
    char name[256], sig[1024];
    (*env)->PushLocalFrame(env, 128);
    int op = rd_u8(&r);
    switch (op) {
    case 'c': case 'n': {
        jclass cls; jobject obj = NULL;
        if (op == 'c') { if (!rd_target(env, &r, &cls, &obj)) break; rd_str(&r, name, sizeof name); }
        else { char cn[256]; rd_str(&r, cn, sizeof cn); cls = find_class(env, cn); strcpy(name, "<init>"); if (!cls) break; }
        rd_str(&r, sig, sizeof sig);
        if (r.bad) break;
        jmethodID m = obj || op == 'n' ? (*env)->GetMethodID(env, cls, name, sig) : (*env)->GetStaticMethodID(env, cls, name, sig);
        if (!m) break;
        jvalue args[32]; int n = 0;
        const char *t = sig + 1;
        while (*t && *t != ')' && n < 32) { args[n++] = arg_value(env, &r, t); t = sig_next(t); }
        if (r.bad) break;
        char ret = t[0] == ')' ? t[1] : 'V';
        jvalue v; memset(&v, 0, sizeof v);
        if (op == 'n') { v.l = (*env)->NewObjectA(env, cls, m, args); ret = 'L'; }
        else if (obj) switch (ret) {
            case 'V': (*env)->CallVoidMethodA(env, obj, m, args); break;
            case 'Z': v.z = (*env)->CallBooleanMethodA(env, obj, m, args); break;
            case 'B': v.b = (*env)->CallByteMethodA(env, obj, m, args); break;
            case 'C': v.c = (*env)->CallCharMethodA(env, obj, m, args); break;
            case 'S': v.s = (*env)->CallShortMethodA(env, obj, m, args); break;
            case 'I': v.i = (*env)->CallIntMethodA(env, obj, m, args); break;
            case 'J': v.j = (*env)->CallLongMethodA(env, obj, m, args); break;
            case 'F': v.f = (*env)->CallFloatMethodA(env, obj, m, args); break;
            case 'D': v.d = (*env)->CallDoubleMethodA(env, obj, m, args); break;
            default: v.l = (*env)->CallObjectMethodA(env, obj, m, args);
        } else switch (ret) {
            case 'V': (*env)->CallStaticVoidMethodA(env, cls, m, args); break;
            case 'Z': v.z = (*env)->CallStaticBooleanMethodA(env, cls, m, args); break;
            case 'B': v.b = (*env)->CallStaticByteMethodA(env, cls, m, args); break;
            case 'C': v.c = (*env)->CallStaticCharMethodA(env, cls, m, args); break;
            case 'S': v.s = (*env)->CallStaticShortMethodA(env, cls, m, args); break;
            case 'I': v.i = (*env)->CallStaticIntMethodA(env, cls, m, args); break;
            case 'J': v.j = (*env)->CallStaticLongMethodA(env, cls, m, args); break;
            case 'F': v.f = (*env)->CallStaticFloatMethodA(env, cls, m, args); break;
            case 'D': v.d = (*env)->CallStaticDoubleMethodA(env, cls, m, args); break;
            default: v.l = (*env)->CallStaticObjectMethodA(env, cls, m, args);
        }
        if (!(*env)->ExceptionCheck(env)) put_result(env, b, ret, v);
        break;
    }
    case 'g': case 's': {
        jclass cls; jobject obj;
        if (!rd_target(env, &r, &cls, &obj)) break;
        rd_str(&r, name, sizeof name); rd_str(&r, sig, sizeof sig);
        if (r.bad) break;
        jfieldID f = obj ? (*env)->GetFieldID(env, cls, name, sig) : (*env)->GetStaticFieldID(env, cls, name, sig);
        if (!f) break;
        jvalue v; memset(&v, 0, sizeof v);
        if (op == 's') {
            v = arg_value(env, &r, sig);
            if (r.bad) break;
            if (obj) switch (*sig) {
                case 'Z': (*env)->SetBooleanField(env, obj, f, v.z); break;
                case 'B': (*env)->SetByteField(env, obj, f, v.b); break;
                case 'C': (*env)->SetCharField(env, obj, f, v.c); break;
                case 'S': (*env)->SetShortField(env, obj, f, v.s); break;
                case 'I': (*env)->SetIntField(env, obj, f, v.i); break;
                case 'J': (*env)->SetLongField(env, obj, f, v.j); break;
                case 'F': (*env)->SetFloatField(env, obj, f, v.f); break;
                case 'D': (*env)->SetDoubleField(env, obj, f, v.d); break;
                default: (*env)->SetObjectField(env, obj, f, v.l);
            } else switch (*sig) {
                case 'Z': (*env)->SetStaticBooleanField(env, cls, f, v.z); break;
                case 'I': (*env)->SetStaticIntField(env, cls, f, v.i); break;
                case 'J': (*env)->SetStaticLongField(env, cls, f, v.j); break;
                case 'F': (*env)->SetStaticFloatField(env, cls, f, v.f); break;
                case 'D': (*env)->SetStaticDoubleField(env, cls, f, v.d); break;
                default: (*env)->SetStaticObjectField(env, cls, f, v.l);
            }
            put_u8(b, 'N');
        } else {
            if (obj) switch (*sig) {
                case 'Z': v.z = (*env)->GetBooleanField(env, obj, f); break;
                case 'B': v.b = (*env)->GetByteField(env, obj, f); break;
                case 'C': v.c = (*env)->GetCharField(env, obj, f); break;
                case 'S': v.s = (*env)->GetShortField(env, obj, f); break;
                case 'I': v.i = (*env)->GetIntField(env, obj, f); break;
                case 'J': v.j = (*env)->GetLongField(env, obj, f); break;
                case 'F': v.f = (*env)->GetFloatField(env, obj, f); break;
                case 'D': v.d = (*env)->GetDoubleField(env, obj, f); break;
                default: v.l = (*env)->GetObjectField(env, obj, f);
            } else switch (*sig) {
                case 'Z': v.z = (*env)->GetStaticBooleanField(env, cls, f); break;
                case 'B': v.b = (*env)->GetStaticByteField(env, cls, f); break;
                case 'C': v.c = (*env)->GetStaticCharField(env, cls, f); break;
                case 'S': v.s = (*env)->GetStaticShortField(env, cls, f); break;
                case 'I': v.i = (*env)->GetStaticIntField(env, cls, f); break;
                case 'J': v.j = (*env)->GetStaticLongField(env, cls, f); break;
                case 'F': v.f = (*env)->GetStaticFloatField(env, cls, f); break;
                case 'D': v.d = (*env)->GetStaticDoubleField(env, cls, f); break;
                default: v.l = (*env)->GetStaticObjectField(env, cls, f);
            }
            put_result(env, b, *sig, v);
        }
        break;
    }
    case 'F':
        while (!r.bad && r.p < r.end) { if (rd_u8(&r) == 'H') free_handle(env, rd_u32(&r)); else r.bad = 1; }
        put_u8(b, 'N');
        break;
    case 'p': {
        rd_str(&r, sig, sizeof sig);
        int id = rd_u8(&r) == 'I' ? (int)(int64_t)rd_u64(&r) : 0;
        int ret = rd_u8(&r) == 'I' ? (int)(int64_t)rd_u64(&r) : 0;
        if (r.bad) break;
        jobject p = new_proxy(env, sig, id, ret);
        if (p) put_object(env, b, p);
        break;
    }
    case 'q': {
        pthread_mutex_lock(&lk);
        struct cb *c = cb_head;
        if (c) { cb_head = c->next; if (!cb_head) cb_tail = &cb_head; }
        pthread_mutex_unlock(&lk);
        if (c) { put(b, c->data, c->n); free(c); }
        break;
    }
    default: r.bad = 1;
    }
    if ((*env)->ExceptionCheck(env)) {
        jthrowable t = (*env)->ExceptionOccurred(env);
        (*env)->ExceptionClear(env);
        b->n = 0; put_u8(b, 'X');
        jstring s = (*env)->CallObjectMethod(env, t, m_tostring);
        if ((*env)->ExceptionCheck(env) || !s) { (*env)->ExceptionClear(env); s = (*env)->NewStringUTF(env, "?"); }
        put_string(env, b, s);
    } else if (r.bad || (b->n == 0 && op != 'q')) {
        b->n = 0; put_u8(b, 'X');
        char m[300]; snprintf(m, sizeof m, "bad request '%c' (%s %s)", op, name, sig);
        put_string(env, b, (*env)->NewStringUTF(env, m));
    }
    (*env)->PopLocalFrame(env, NULL);
}

static int on_job(int fd, int evs, void *data) {
    (void)evs; (void)data;
    char c;
    while (read(fd, &c, 1) == 1) {
        pthread_mutex_lock(&job_lk);
        if (job_req && !job_done) { job_rep.n = 0; run_job(the_act->env); job_done = 1; pthread_cond_broadcast(&job_cv); }
        pthread_mutex_unlock(&job_lk);
    }
    return 1;
}

// On the serve thread: a 1030 request, run on the main thread; its reply to modus.
static int jni_request(size_t n) {
    unsigned char *req = malloc(n ? n : 1);
    if (!req || read_full(sock, req, n)) { free(req); return -1; }
    pthread_mutex_lock(&job_lk);
    job_req = req; job_req_n = n; job_done = 0;
    write(job_pipe[1], "j", 1);
    while (!job_done) pthread_cond_wait(&job_cv, &job_lk);
    uint64_t len = job_rep.n;
    int ok = write_full(sock, &len, 8) == 0 && write_full(sock, job_rep.p, len) == 0;
    job_req = NULL;
    pthread_mutex_unlock(&job_lk);
    free(req);
    return ok ? 0 : -1;
}

static jclass global_class(JNIEnv *env, const char *n) { return find_class(env, n); }

// ---- org.modus_lisp.MediaCallback (app-dex.py): a media session's buttons, each its listener's call (field id) ------
static void media_forward(JNIEnv *env, jobject self, const char *name, int has_arg, jlong arg) {
    jint id = (*env)->GetIntField(env, self, (*env)->GetFieldID(env, (*env)->GetObjectClass(env, self), "id", "I"));
    if (!id) return;
    struct buf b = {0};
    put_i64(&b, id);
    put_string(env, &b, (*env)->NewStringUTF(env, name));
    put_i64(&b, has_arg);
    if (has_arg) put_i64(&b, arg);
    queue_callback(&b);
}
static void JNICALL media_play(JNIEnv *e, jobject s) { media_forward(e, s, "onPlay", 0, 0); }
static void JNICALL media_pause(JNIEnv *e, jobject s) { media_forward(e, s, "onPause", 0, 0); }
static void JNICALL media_stop(JNIEnv *e, jobject s) { media_forward(e, s, "onStop", 0, 0); }
static void JNICALL media_next(JNIEnv *e, jobject s) { media_forward(e, s, "onSkipToNext", 0, 0); }
static void JNICALL media_previous(JNIEnv *e, jobject s) { media_forward(e, s, "onSkipToPrevious", 0, 0); }
static void JNICALL media_seek(JNIEnv *e, jobject s, jlong ms) { media_forward(e, s, "onSeekTo", 1, ms); }

// ---- Bluetooth LE's callbacks (app-dex.py's GattCallback, GattServerCallback, ScanCallback, AdvertiseCallback) -------
// Each call is its listener's (field id), on a binder thread: the device as its address (the image keeps its own
// objects, by address), then the call's numbers and bytes as FMT says -- i an int, z a boolean, b a byte[] (or null).
// The server's requests are answered here at once, success, from the callback's field server: the remote waits.
static void ble_forward(JNIEnv *env, jobject self, const char *name, jobject device, const char *fmt, ...) {
    jint id = (*env)->GetIntField(env, self, (*env)->GetFieldID(env, (*env)->GetObjectClass(env, self), "id", "I"));
    if (!id) return;
    struct buf b = {0};
    put_i64(&b, id);
    put_string(env, &b, (*env)->NewStringUTF(env, name));
    put_i64(&b, (device ? 1 : 0) + (int)strlen(fmt));
    if (device) {
        jstring a = (*env)->CallObjectMethod(env, device,
            (*env)->GetMethodID(env, (*env)->GetObjectClass(env, device), "getAddress", "()Ljava/lang/String;"));
        if ((*env)->ExceptionCheck(env)) { (*env)->ExceptionClear(env); a = NULL; }
        put_object(env, &b, a);
    }
    va_list ap;
    va_start(ap, fmt);
    for (const char *f = fmt; *f; f++)
        if (*f == 'i') put_i64(&b, va_arg(ap, jint));
        else if (*f == 'z') { put_u8(&b, 'Z'); put_u8(&b, va_arg(ap, jint) != 0); }
        else { jobject o = va_arg(ap, jobject); if (o) put_bytes(env, &b, o); else put_u8(&b, 'N'); }
    va_end(ap);
    queue_callback(&b);
}
static jobject gatt_device(JNIEnv *env, jobject gatt) {
    return (*env)->CallObjectMethod(env, gatt,
        (*env)->GetMethodID(env, (*env)->GetObjectClass(env, gatt), "getDevice", "()Landroid/bluetooth/BluetoothDevice;"));
}
static void JNICALL gatt_state(JNIEnv *e, jobject s, jobject g, jint status, jint state) {
    ble_forward(e, s, "onConnectionStateChange", gatt_device(e, g), "ii", status, state);
}
static void JNICALL gatt_services(JNIEnv *e, jobject s, jobject g, jint status) {
    ble_forward(e, s, "onServicesDiscovered", gatt_device(e, g), "i", status);
}
static void JNICALL gatt_mtu(JNIEnv *e, jobject s, jobject g, jint mtu, jint status) {
    ble_forward(e, s, "onMtuChanged", gatt_device(e, g), "ii", mtu, status);
}
static void JNICALL gatt_descriptor_write(JNIEnv *e, jobject s, jobject g, jobject d, jint status) {
    (void)d; ble_forward(e, s, "onDescriptorWrite", gatt_device(e, g), "i", status);
}
static void JNICALL gatt_write(JNIEnv *e, jobject s, jobject g, jobject c, jint status) {
    (void)c; ble_forward(e, s, "onCharacteristicWrite", gatt_device(e, g), "i", status);
}
static void JNICALL gatt_changed(JNIEnv *e, jobject s, jobject g, jobject c, jbyteArray v) {
    (void)c; ble_forward(e, s, "onCharacteristicChanged", gatt_device(e, g), "b", v);
}
static void JNICALL gatt_changed_old(JNIEnv *e, jobject s, jobject g, jobject c) {   // before Android 13
    jbyteArray v = (*e)->CallObjectMethod(e, c, (*e)->GetMethodID(e, (*e)->GetObjectClass(e, c), "getValue", "()[B"));
    gatt_changed(e, s, g, c, v);
}
static void server_respond(JNIEnv *e, jobject self, jobject device, jint request, jint offset, jbyteArray value) {
    jobject server = (*e)->GetObjectField(e, self,
        (*e)->GetFieldID(e, (*e)->GetObjectClass(e, self), "server", "Landroid/bluetooth/BluetoothGattServer;"));
    if (!server) return;
    (*e)->CallBooleanMethod(e, server, (*e)->GetMethodID(e, (*e)->GetObjectClass(e, server), "sendResponse",
                            "(Landroid/bluetooth/BluetoothDevice;III[B)Z"), device, request, 0, offset, value);
    if ((*e)->ExceptionCheck(e)) (*e)->ExceptionClear(e);
}
static void JNICALL server_state(JNIEnv *e, jobject s, jobject d, jint status, jint state) {
    ble_forward(e, s, "onConnectionStateChange", d, "ii", status, state);
}
static void JNICALL server_added(JNIEnv *e, jobject s, jint status, jobject service) {
    (void)service; ble_forward(e, s, "onServiceAdded", NULL, "i", status);
}
static void JNICALL server_mtu(JNIEnv *e, jobject s, jobject d, jint mtu) { ble_forward(e, s, "onMtuChanged", d, "i", mtu); }
static void JNICALL server_sent(JNIEnv *e, jobject s, jobject d, jint status) {
    ble_forward(e, s, "onNotificationSent", d, "i", status);
}
static void JNICALL server_read(JNIEnv *e, jobject s, jobject d, jint request, jint offset, jobject c) {
    (void)c; server_respond(e, s, d, request, offset, (*e)->NewByteArray(e, 0));
}
static void JNICALL server_descriptor_read(JNIEnv *e, jobject s, jobject d, jint request, jint offset, jobject c) {
    (void)c; jbyteArray v = (*e)->NewByteArray(e, offset ? 0 : 2);         // notifications: as they were asked for
    server_respond(e, s, d, request, offset, v);
}
static void JNICALL server_write(JNIEnv *e, jobject s, jobject d, jint request, jobject c, jboolean prepared,
                                 jboolean reply, jint offset, jbyteArray v) {
    (void)c; (void)prepared;
    if (reply) server_respond(e, s, d, request, offset, v);
    ble_forward(e, s, "onCharacteristicWriteRequest", d, "b", v);
}
static void JNICALL server_descriptor_write(JNIEnv *e, jobject s, jobject d, jint request, jobject c, jboolean prepared,
                                            jboolean reply, jint offset, jbyteArray v) {
    (void)c; (void)prepared;
    if (reply) server_respond(e, s, d, request, offset, v);
    ble_forward(e, s, "onDescriptorWriteRequest", d, "b", v);
}
static void JNICALL scan_result(JNIEnv *e, jobject s, jint type, jobject r) {
    (void)type;
    jclass rc = (*e)->GetObjectClass(e, r);
    jobject d = (*e)->CallObjectMethod(e, r, (*e)->GetMethodID(e, rc, "getDevice", "()Landroid/bluetooth/BluetoothDevice;"));
    jint rssi = (*e)->CallIntMethod(e, r, (*e)->GetMethodID(e, rc, "getRssi", "()I"));
    ble_forward(e, s, "onScanResult", d, "i", rssi);
}
static void JNICALL scan_failed(JNIEnv *e, jobject s, jint code) { ble_forward(e, s, "onScanFailed", NULL, "i", code); }
static void JNICALL advertise_ok(JNIEnv *e, jobject s, jobject settings) {
    (void)settings; ble_forward(e, s, "onStartSuccess", NULL, "");
}
static void JNICALL advertise_failed(JNIEnv *e, jobject s, jint code) { ble_forward(e, s, "onStartFailure", NULL, "i", code); }

#define BG "Landroid/bluetooth/BluetoothGatt;"
#define BC "Landroid/bluetooth/BluetoothGattCharacteristic;"
#define BD "Landroid/bluetooth/BluetoothGattDescriptor;"
#define BV "Landroid/bluetooth/BluetoothDevice;"
static const JNINativeMethod gatt_natives[] = {
    { "onConnectionStateChange", "(" BG "II)V", (void *)gatt_state },
    { "onServicesDiscovered", "(" BG "I)V", (void *)gatt_services },
    { "onMtuChanged", "(" BG "II)V", (void *)gatt_mtu },
    { "onDescriptorWrite", "(" BG BD "I)V", (void *)gatt_descriptor_write },
    { "onCharacteristicWrite", "(" BG BC "I)V", (void *)gatt_write },
    { "onCharacteristicChanged", "(" BG BC ")V", (void *)gatt_changed_old },
    { "onCharacteristicChanged", "(" BG BC "[B)V", (void *)gatt_changed } };
static const JNINativeMethod server_natives[] = {
    { "onConnectionStateChange", "(" BV "II)V", (void *)server_state },
    { "onServiceAdded", "(ILandroid/bluetooth/BluetoothGattService;)V", (void *)server_added },
    { "onMtuChanged", "(" BV "I)V", (void *)server_mtu },
    { "onNotificationSent", "(" BV "I)V", (void *)server_sent },
    { "onCharacteristicReadRequest", "(" BV "II" BC ")V", (void *)server_read },
    { "onDescriptorReadRequest", "(" BV "II" BD ")V", (void *)server_descriptor_read },
    { "onCharacteristicWriteRequest", "(" BV "I" BC "ZZI[B)V", (void *)server_write },
    { "onDescriptorWriteRequest", "(" BV "I" BD "ZZI[B)V", (void *)server_descriptor_write } };
static const JNINativeMethod scan_natives[] = {
    { "onScanResult", "(ILandroid/bluetooth/le/ScanResult;)V", (void *)scan_result },
    { "onScanFailed", "(I)V", (void *)scan_failed } };
static const JNINativeMethod advertise_natives[] = {
    { "onStartSuccess", "(Landroid/bluetooth/le/AdvertiseSettings;)V", (void *)advertise_ok },
    { "onStartFailure", "(I)V", (void *)advertise_failed } };
#undef BG
#undef BC
#undef BD
#undef BV

// ---- org.modus_lisp.Picker (app-dex.py): an activity that asks another for a result, for the image ----------------
// The image starts it with an intent whose extras are "modus.intent" (the intent to ask with) and "modus.id" (the
// listener whose onActivityResult(request, result, data, picker) the answer becomes).  Nothing shows of it: it asks
// at once, and the image finishes it once it has used the answer -- a document's read grant is this activity's, and
// goes when it does.  With "modus.permissions" (a String[]) instead of "modus.intent" it asks for those permissions,
// and the answer is the listener's onRequestPermissionsResult(request, granted, picker): granted's bit i set when
// the i-th permission was granted.  With "modus.notified" (a notification's handle: the Picker is what a notification
// opens when tapped) it tells the listener onNotified(handle, picker).  Where no app is running -- a notification
// tapped after the process went, the Picker made first -- it starts the app instead.
static void JNICALL picker_on_create(JNIEnv *env, jobject self, jobject saved) {
    jclass act = find_class(env, "android/app/Activity");
    (*env)->CallNonvirtualVoidMethod(env, self, act,
        (*env)->GetMethodID(env, act, "onCreate", "(Landroid/os/Bundle;)V"), saved);
    if (saved) return;                                     // made again after its process went: it asked before
    if (!handler_class) {                                  // no app running (a notification tapped after it went):
        jobject pm = (*env)->CallObjectMethod(env, self,   // start it, which is what the tap asks for
            (*env)->GetMethodID(env, act, "getPackageManager", "()Landroid/content/pm/PackageManager;"));
        jobject name = (*env)->CallObjectMethod(env, self, (*env)->GetMethodID(env, act, "getPackageName", "()Ljava/lang/String;"));
        jobject launch = (*env)->CallObjectMethod(env, pm, (*env)->GetMethodID(env, (*env)->GetObjectClass(env, pm),
            "getLaunchIntentForPackage", "(Ljava/lang/String;)Landroid/content/Intent;"), name);
        if (launch) (*env)->CallVoidMethod(env, self,
            (*env)->GetMethodID(env, act, "startActivity", "(Landroid/content/Intent;)V"), launch);
        if ((*env)->ExceptionCheck(env)) { (*env)->ExceptionDescribe(env); (*env)->ExceptionClear(env); }
        (*env)->CallVoidMethod(env, self, (*env)->GetMethodID(env, act, "finish", "()V"));
        return;
    }
    jclass ic = find_class(env, "android/content/Intent");
    jobject intent = (*env)->CallObjectMethod(env, self, (*env)->GetMethodID(env, act, "getIntent", "()Landroid/content/Intent;"));
    jint notified = intent ? (*env)->CallIntMethod(env, intent,
        (*env)->GetMethodID(env, ic, "getIntExtra", "(Ljava/lang/String;I)I"), (*env)->NewStringUTF(env, "modus.notified"), 0) : 0;
    if (notified) {                                        // a notification tapped: the listener's onNotified(h, picker)
        jint id = (*env)->CallIntMethod(env, intent,
            (*env)->GetMethodID(env, ic, "getIntExtra", "(Ljava/lang/String;I)I"), (*env)->NewStringUTF(env, "modus.id"), 0);
        if (!id) { (*env)->CallVoidMethod(env, self, (*env)->GetMethodID(env, act, "finish", "()V")); return; }
        struct buf b = {0};
        put_i64(&b, id);
        put_string(env, &b, (*env)->NewStringUTF(env, "onNotified"));
        put_i64(&b, 2);
        put_i64(&b, notified);
        put_u8(&b, 'H'); put_u32(&b, new_handle(env, self));
        queue_callback(&b);
        return;
    }
    jobject perms = intent ? (*env)->CallObjectMethod(env, intent,
        (*env)->GetMethodID(env, ic, "getStringArrayExtra", "(Ljava/lang/String;)[Ljava/lang/String;"),
        (*env)->NewStringUTF(env, "modus.permissions")) : NULL;
    if (perms) {
        (*env)->CallVoidMethod(env, self,
            (*env)->GetMethodID(env, act, "requestPermissions", "([Ljava/lang/String;I)V"), perms, 2);
        if (!(*env)->ExceptionCheck(env)) return;
        (*env)->ExceptionDescribe(env); (*env)->ExceptionClear(env);
        LOGE("picker: could not ask for permissions");
        (*env)->CallVoidMethod(env, self, (*env)->GetMethodID(env, act, "onRequestPermissionsResult",
                                                              "(I[Ljava/lang/String;[I)V"), 2, perms, NULL);
        return;
    }
    jobject ask = intent ? (*env)->CallObjectMethod(env, intent,
        (*env)->GetMethodID(env, ic, "getParcelableExtra", "(Ljava/lang/String;)Landroid/os/Parcelable;"),
        (*env)->NewStringUTF(env, "modus.intent")) : NULL;
    if (ask) (*env)->CallVoidMethod(env, self,
        (*env)->GetMethodID(env, act, "startActivityForResult", "(Landroid/content/Intent;I)V"), ask, 1);
    if ((*env)->ExceptionCheck(env) || !ask) {             // nothing can answer it: the answer is "cancelled"
        (*env)->ExceptionDescribe(env); (*env)->ExceptionClear(env);
        LOGE("picker: nothing to ask with");
        (*env)->CallVoidMethod(env, self, (*env)->GetMethodID(env, act, "onActivityResult", "(IILandroid/content/Intent;)V"),
                               1, 0, NULL);
    }
}

static void JNICALL picker_on_result(JNIEnv *env, jobject self, jint request, jint result, jobject data) {
    jclass act = find_class(env, "android/app/Activity"), ic = find_class(env, "android/content/Intent");
    jobject intent = (*env)->CallObjectMethod(env, self, (*env)->GetMethodID(env, act, "getIntent", "()Landroid/content/Intent;"));
    jint id = intent ? (*env)->CallIntMethod(env, intent,
        (*env)->GetMethodID(env, ic, "getIntExtra", "(Ljava/lang/String;I)I"), (*env)->NewStringUTF(env, "modus.id"), 0) : 0;
    if (id) {
        struct buf b = {0};
        put_i64(&b, id);
        put_string(env, &b, (*env)->NewStringUTF(env, "onActivityResult"));
        put_i64(&b, 4);
        put_i64(&b, request); put_i64(&b, result);
        if (data) { put_u8(&b, 'H'); put_u32(&b, new_handle(env, data)); } else put_u8(&b, 'N');
        put_u8(&b, 'H'); put_u32(&b, new_handle(env, self));
        queue_callback(&b);
    } else (*env)->CallVoidMethod(env, self, (*env)->GetMethodID(env, act, "finish", "()V"));
}

static void JNICALL picker_on_permissions(JNIEnv *env, jobject self, jint request, jobjectArray perms, jintArray results) {
    (void)perms;
    jclass act = find_class(env, "android/app/Activity"), ic = find_class(env, "android/content/Intent");
    jobject intent = (*env)->CallObjectMethod(env, self, (*env)->GetMethodID(env, act, "getIntent", "()Landroid/content/Intent;"));
    jint id = intent ? (*env)->CallIntMethod(env, intent,
        (*env)->GetMethodID(env, ic, "getIntExtra", "(Ljava/lang/String;I)I"), (*env)->NewStringUTF(env, "modus.id"), 0) : 0;
    jsize n = results ? (*env)->GetArrayLength(env, results) : 0;
    int64_t granted = 0;                   // none answered (the request was cut short): none granted
    for (jsize i = 0; i < n && i < 63; i++) {
        jint r; (*env)->GetIntArrayRegion(env, results, i, 1, &r);
        if (r == 0) granted |= (int64_t)1 << i;    // PERMISSION_GRANTED is 0
    }
    if (id) {
        struct buf b = {0};
        put_i64(&b, id);
        put_string(env, &b, (*env)->NewStringUTF(env, "onRequestPermissionsResult"));
        put_i64(&b, 3);
        put_i64(&b, request); put_i64(&b, granted);
        put_u8(&b, 'H'); put_u32(&b, new_handle(env, self));
        queue_callback(&b);
    } else (*env)->CallVoidMethod(env, self, (*env)->GetMethodID(env, act, "finish", "()V"));
}

// The natives of the app's own classes (app-dex.py).  From bridge_init, and from JNI_OnLoad when the Picker loads this
// library itself (a Picker made in a process the activity did not start).
// an app class (classes.dex) by its name, through LOADER's loadClass (LC) or, with no loader, FindClass
static jclass app_class(JNIEnv *env, jobject loader, jmethodID lc, const char *dotted) {
    jclass c;
    if (loader) c = (*env)->CallObjectMethod(env, loader, lc, (*env)->NewStringUTF(env, dotted));
    else {
        char n[128]; snprintf(n, sizeof n, "%s", dotted);
        for (char *p = n; *p; p++) if (*p == '.') *p = '/';
        c = (*env)->FindClass(env, n);
    }
    if ((*env)->ExceptionCheck(env)) { (*env)->ExceptionClear(env); c = NULL; }
    return c;
}

static void register_ble_natives(JNIEnv *env, jobject loader, jmethodID lc) {
    struct { const char *name; const JNINativeMethod *m; int n; } k[] = {
        { "org.modus_lisp.GattCallback", gatt_natives, sizeof gatt_natives / sizeof *gatt_natives },
        { "org.modus_lisp.GattServerCallback", server_natives, sizeof server_natives / sizeof *server_natives },
        { "org.modus_lisp.ScanCallback", scan_natives, sizeof scan_natives / sizeof *scan_natives },
        { "org.modus_lisp.AdvertiseCallback", advertise_natives, sizeof advertise_natives / sizeof *advertise_natives } };
    for (unsigned i = 0; i < sizeof k / sizeof *k; i++) {
        jclass c = app_class(env, loader, lc, k[i].name);
        if (!c || (*env)->RegisterNatives(env, c, k[i].m, k[i].n) != 0) {
            (*env)->ExceptionClear(env);
            if (loader) LOGE("no %s: no Bluetooth LE", k[i].name);    // (JNI_OnLoad's try may not see them)
        }
    }
}

static void register_app_natives(JNIEnv *env, jclass pc, jclass mc2) {
    JNINativeMethod pm[] = {
        { "onCreate", "(Landroid/os/Bundle;)V", (void *)picker_on_create },
        { "onActivityResult", "(IILandroid/content/Intent;)V", (void *)picker_on_result },
        { "onRequestPermissionsResult", "(I[Ljava/lang/String;[I)V", (void *)picker_on_permissions } };
    if (!pc || (*env)->RegisterNatives(env, pc, pm, 3) != 0) {
        (*env)->ExceptionClear(env); LOGE("no picker activity: no answers from other apps");
    }
    JNINativeMethod mm[] = {
        { "onPlay", "()V", (void *)media_play }, { "onPause", "()V", (void *)media_pause },
        { "onStop", "()V", (void *)media_stop }, { "onSkipToNext", "()V", (void *)media_next },
        { "onSkipToPrevious", "()V", (void *)media_previous }, { "onSeekTo", "(J)V", (void *)media_seek } };
    if (!mc2 || (*env)->RegisterNatives(env, mc2, mm, 6) != 0) {
        (*env)->ExceptionClear(env); LOGE("no media callback: no media keys");
    }
}

JNIEXPORT jint JNI_OnLoad(JavaVM *vm, void *reserved) {
    (void)reserved;
    JNIEnv *env;
    if ((*vm)->GetEnv(vm, (void **)&env, JNI_VERSION_1_6) != JNI_OK) return JNI_VERSION_1_6;
    jclass pc = (*env)->FindClass(env, "org/modus_lisp/Picker");
    if ((*env)->ExceptionCheck(env)) { (*env)->ExceptionClear(env); pc = NULL; }
    jclass mc2 = (*env)->FindClass(env, "org/modus_lisp/MediaCallback");
    if ((*env)->ExceptionCheck(env)) { (*env)->ExceptionClear(env); mc2 = NULL; }
    register_app_natives(env, pc, mc2);
    register_ble_natives(env, NULL, NULL);
    return JNI_VERSION_1_6;
}

// On the main thread, in onCreate: the handle table, the handler class, the method ids.
static void bridge_init(ANativeActivity *act) {
    JNIEnv *env = act->env;
    if (!handles) { n_handles = 2; cap_handles = 256; handles = calloc(cap_handles, sizeof *handles); }
    if (handles[1]) (*env)->DeleteGlobalRef(env, handles[1]);
    handles[1] = (*env)->NewGlobalRef(env, act->clazz);
    if (handler_class) return;
    jc_integer = global_class(env, "java/lang/Integer"); jc_long = global_class(env, "java/lang/Long");
    jc_double = global_class(env, "java/lang/Double"); jc_float = global_class(env, "java/lang/Float");
    jc_boolean = global_class(env, "java/lang/Boolean"); jc_number = global_class(env, "java/lang/Number");
    jc_charseq = global_class(env, "java/lang/CharSequence"); jc_string = global_class(env, "java/lang/String");
    jc_character = global_class(env, "java/lang/Character"); jc_object = global_class(env, "java/lang/Object");
    jc_motion = global_class(env, "android/view/MotionEvent"); jc_key = global_class(env, "android/view/KeyEvent");
    jc_bytes = global_class(env, "[B");
    jclass mc = global_class(env, "java/lang/reflect/Method"), cc = global_class(env, "java/lang/Class");
    m_method_name = (*env)->GetMethodID(env, mc, "getName", "()Ljava/lang/String;");
    m_method_ret = (*env)->GetMethodID(env, mc, "getReturnType", "()Ljava/lang/Class;");
    m_class_name = (*env)->GetMethodID(env, cc, "getName", "()Ljava/lang/String;");
    m_forname = (*env)->GetStaticMethodID(env, cc, "forName", "(Ljava/lang/String;ZLjava/lang/ClassLoader;)Ljava/lang/Class;");
    m_tostring = (*env)->GetMethodID(env, jc_object, "toString", "()Ljava/lang/String;");
    m_newproxy = (*env)->GetStaticMethodID(env, global_class(env, "java/lang/reflect/Proxy"), "newProxyInstance",
        "(Ljava/lang/ClassLoader;[Ljava/lang/Class;Ljava/lang/reflect/InvocationHandler;)Ljava/lang/Object;");
    m_number_long = (*env)->GetMethodID(env, jc_number, "longValue", "()J");
    m_number_double = (*env)->GetMethodID(env, jc_number, "doubleValue", "()D");
    m_bool_value = (*env)->GetMethodID(env, jc_boolean, "booleanValue", "()Z");
    m_char_value = (*env)->GetMethodID(env, jc_character, "charValue", "()C");
    m_ident_hash = (*env)->GetStaticMethodID(env, global_class(env, "java/lang/System"), "identityHashCode", "(Ljava/lang/Object;)I");
    m_me_action = (*env)->GetMethodID(env, jc_motion, "getActionMasked", "()I");
    m_me_x = (*env)->GetMethodID(env, jc_motion, "getX", "()F");
    m_me_y = (*env)->GetMethodID(env, jc_motion, "getY", "()F");
    m_me_rawx = (*env)->GetMethodID(env, jc_motion, "getRawX", "()F");
    m_me_rawy = (*env)->GetMethodID(env, jc_motion, "getRawY", "()F");
    m_ke_action = (*env)->GetMethodID(env, jc_key, "getAction", "()I");
    m_ke_code = (*env)->GetMethodID(env, jc_key, "getKeyCode", "()I");
    m_ke_meta = (*env)->GetMethodID(env, jc_key, "getMetaState", "()I");
    m_ke_char = (*env)->GetMethodID(env, jc_key, "getUnicodeChar", "()I");
    m_me_axis = (*env)->GetMethodID(env, jc_motion, "getAxisValue", "(I)F");
    jclass iec = global_class(env, "android/view/InputEvent");
    m_ie_source = (*env)->GetMethodID(env, iec, "getSource", "()I");
    m_ie_device = (*env)->GetMethodID(env, iec, "getDeviceId", "()I");
    // the handler class, from the dex in this library, under the activity's class loader
    jobject act_loader = (*env)->CallObjectMethod(env, act->clazz,
        (*env)->GetMethodID(env, (*env)->GetObjectClass(env, act->clazz), "getClassLoader", "()Ljava/lang/ClassLoader;"));
    class_loader = (*env)->NewGlobalRef(env, act_loader);
    m_load_class = (*env)->GetMethodID(env, global_class(env, "java/lang/ClassLoader"), "loadClass",
                                       "(Ljava/lang/String;)Ljava/lang/Class;");
    jobject bb = (*env)->NewDirectByteBuffer(env, (void *)handler_dex, sizeof handler_dex);
    jclass imc = (*env)->FindClass(env, "dalvik/system/InMemoryDexClassLoader");
    jobject dl = (*env)->NewObject(env, imc,
        (*env)->GetMethodID(env, imc, "<init>", "(Ljava/nio/ByteBuffer;Ljava/lang/ClassLoader;)V"), bb, act_loader);
    jclass hc = dl ? (*env)->CallObjectMethod(env, dl,
        (*env)->GetMethodID(env, (*env)->GetObjectClass(env, dl), "loadClass", "(Ljava/lang/String;)Ljava/lang/Class;"),
        (*env)->NewStringUTF(env, "org.modus_lisp.Handler")) : NULL;
    if ((*env)->ExceptionCheck(env) || !hc) {
        (*env)->ExceptionDescribe(env); (*env)->ExceptionClear(env);
        LOGE("the JNI bridge has no handler class: no listeners");
        return;
    }
    JNINativeMethod nm = { "invoke",
        "(Ljava/lang/Object;Ljava/lang/reflect/Method;[Ljava/lang/Object;)Ljava/lang/Object;", (void *)handler_invoke };
    if ((*env)->RegisterNatives(env, hc, &nm, 1) != 0) {
        (*env)->ExceptionClear(env); LOGE("RegisterNatives failed: no listeners"); return;
    }
    handler_class = (*env)->NewGlobalRef(env, hc);
    // the app's own classes (classes.dex), found through the activity's class loader
    jmethodID lc = (*env)->GetMethodID(env, (*env)->GetObjectClass(env, act_loader), "loadClass", "(Ljava/lang/String;)Ljava/lang/Class;");
    jclass pc = (*env)->CallObjectMethod(env, act_loader, lc, (*env)->NewStringUTF(env, "org.modus_lisp.Picker"));
    if ((*env)->ExceptionCheck(env)) { (*env)->ExceptionClear(env); pc = NULL; }
    jclass mc2 = (*env)->CallObjectMethod(env, act_loader, lc, (*env)->NewStringUTF(env, "org.modus_lisp.MediaCallback"));
    if ((*env)->ExceptionCheck(env)) { (*env)->ExceptionClear(env); mc2 = NULL; }
    register_app_natives(env, pc, mc2);
    register_ble_natives(env, act_loader, lc);
    LOGI("JNI bridge ready");
}

// ---- motion (1013): the latest game rotation vector, from a thread of its own with a looper --------------------------
static pthread_mutex_t mo_lk = PTHREAD_MUTEX_INITIALIZER;
static float mo_q[4];               // x y z w, the latest report
static int mo_have, mo_on, mo_started, mo_absent;
static ASensorEventQueue *mo_queue;
static const ASensor *mo_sensor;

static void mo_apply(void) {        // on the motion thread, or under mo_lk before it runs: follow as mo_on says
    if (!mo_queue || !mo_sensor) return;
    if (mo_on) {
        ASensorEventQueue_enableSensor(mo_queue, mo_sensor);
        ASensorEventQueue_setEventRate(mo_queue, mo_sensor, 16667);       // 60 Hz
    } else {
        ASensorEventQueue_disableSensor(mo_queue, mo_sensor);
        mo_have = 0;
    }
}

static int mo_wake[2] = {-1, -1};   // a byte: mo_on changed

static void *motion_thread(void *arg) {
    (void)arg;
    ALooper *looper = ALooper_prepare(ALOOPER_PREPARE_ALLOW_NON_CALLBACKS);   // idents, not callbacks
    ASensorManager *sm = ASensorManager_getInstanceForPackage("org.modus_lisp.modus");
    mo_sensor = ASensorManager_getDefaultSensor(sm, ASENSOR_TYPE_GAME_ROTATION_VECTOR);
    if (!mo_sensor) mo_sensor = ASensorManager_getDefaultSensor(sm, ASENSOR_TYPE_ROTATION_VECTOR);
    pthread_mutex_lock(&mo_lk);
    if (!mo_sensor) { mo_absent = 1; pthread_mutex_unlock(&mo_lk); return NULL; }
    mo_queue = ASensorManager_createEventQueue(sm, looper, 1, NULL, NULL);
    LOGI("motion: %s", ASensor_getName(mo_sensor));
    ALooper_addFd(looper, mo_wake[0], 2, ALOOPER_EVENT_INPUT, NULL, NULL);
    mo_apply();
    pthread_mutex_unlock(&mo_lk);
    for (;;) {
        int id = ALooper_pollOnce(-1, NULL, NULL, NULL);
        if (id == 2) { char c; read(mo_wake[0], &c, 1); pthread_mutex_lock(&mo_lk); mo_apply(); pthread_mutex_unlock(&mo_lk); }
        ASensorEvent ev;
        while (ASensorEventQueue_getEvents(mo_queue, &ev, 1) > 0) {
            pthread_mutex_lock(&mo_lk);
            if (mo_on) {
                mo_q[0] = ev.data[0]; mo_q[1] = ev.data[1]; mo_q[2] = ev.data[2];
                float w2 = 1 - mo_q[0] * mo_q[0] - mo_q[1] * mo_q[1] - mo_q[2] * mo_q[2];
                mo_q[3] = ev.data[3] != 0 ? ev.data[3] : (w2 > 0 ? __builtin_sqrtf(w2) : 0);
                mo_have = 1;
            }
            pthread_mutex_unlock(&mo_lk);
        }
    }
    return NULL;
}

static uint64_t motion(int op) {
    pthread_mutex_lock(&mo_lk);
    uint64_t r = 0;
    if (op == 2) {
        if (mo_have)
            for (int i = 0; i < 4; i++) {
                int v = (int)(mo_q[i] * 32767.0f);
                r |= (uint64_t)(uint16_t)(v < -32767 ? -32767 : v > 32767 ? 32767 : v) << (16 * i);
            }
    } else {
        mo_on = op == 1;
        if (!mo_started) {
            mo_started = 1;
            pipe(mo_wake);
            pthread_t t; pthread_create(&t, NULL, motion_thread, NULL); pthread_detach(t);
        } else if (mo_wake[1] >= 0) write(mo_wake[1], "m", 1);
        r = op == 1 ? 1 : 0;
    }
    pthread_mutex_unlock(&mo_lk);
    if (op == 1) {                  // where there is no sensor the thread says so at once: wait for its word
        for (int i = 0; i < 100; i++) {
            pthread_mutex_lock(&mo_lk);
            int known = mo_absent || mo_queue;
            int absent = mo_absent;
            pthread_mutex_unlock(&mo_lk);
            if (known) return absent ? 0 : 1;
            usleep(2000);
        }
    }
    return r;
}

// ---- THE CAMERA (1016) ---------------------------------------------------------------------------------------------
// The NDK's camera, all in C (Camera2's Java callbacks are abstract classes): a capture session whose repeating request
// feeds a YUV reader (each frame made BGRA, the latest kept for the image), and a preview Surface and a recorder's
// when the image gives them; a still is a JPEG reader's, written where the image said.  Rebuilt whenever its outputs
// change.  The camera's callbacks come on its own threads; cam_lk keeps the state.
static pthread_mutex_t cam_lk = PTHREAD_MUTEX_INITIALIZER;
static ACameraManager *cam_mgr;
static ACameraDevice *cam_dev;
static ACameraCaptureSession *cam_session;
static ACaptureSessionOutputContainer *cam_outputs;
static ACaptureRequest *cam_request;
static AImageReader *cam_frames, *cam_stills;
static ANativeWindow *cam_preview, *cam_recorder;
static uint8_t *cam_bgra;                 // the latest frame
static int cam_w, cam_h, cam_new;
static char cam_photo_path[1024];
static int cam_photo_state;               // 0 taking, 1 written, -1 failed

static int cam_ids(ACameraIdList **ids) {
    if (!cam_mgr) cam_mgr = ACameraManager_create();
    return ACameraManager_getCameraIdList(cam_mgr, ids) == ACAMERA_OK ? 0 : -1;
}

static void cam_on_frame(void *ctx, AImageReader *r) {
    (void)ctx;
    AImage *im = NULL;
    if (AImageReader_acquireLatestImage(r, &im) != AMEDIA_OK || !im) return;
    int32_t w, h, ys, us, vs, ups, vps; uint8_t *y, *u, *v; int yn, un, vn;
    AImage_getWidth(im, &w); AImage_getHeight(im, &h);
    AImage_getPlaneData(im, 0, &y, &yn); AImage_getPlaneData(im, 1, &u, &un); AImage_getPlaneData(im, 2, &v, &vn);
    AImage_getPlaneRowStride(im, 0, &ys); AImage_getPlaneRowStride(im, 1, &us); AImage_getPlaneRowStride(im, 2, &vs);
    AImage_getPlanePixelStride(im, 1, &ups); AImage_getPlanePixelStride(im, 2, &vps);
    pthread_mutex_lock(&cam_lk);
    if (!cam_bgra || cam_w != w || cam_h != h) { free(cam_bgra); cam_bgra = malloc((size_t)w * h * 4); cam_w = w; cam_h = h; }
    for (int j = 0; j < h; j++) {                          // BT.601, video range
        uint8_t *o = cam_bgra + (size_t)j * w * 4;
        for (int i = 0; i < w; i++) {
            int Y = y[j * ys + i] - 16, U = u[(j / 2) * us + (i / 2) * ups] - 128, V = v[(j / 2) * vs + (i / 2) * vps] - 128;
            int c = 298 * (Y < 0 ? 0 : Y);
            int R = (c + 409 * V + 128) >> 8, G = (c - 100 * U - 208 * V + 128) >> 8, B = (c + 516 * U + 128) >> 8;
            o[4 * i] = B < 0 ? 0 : B > 255 ? 255 : B; o[4 * i + 1] = G < 0 ? 0 : G > 255 ? 255 : G;
            o[4 * i + 2] = R < 0 ? 0 : R > 255 ? 255 : R; o[4 * i + 3] = 255;
        }
    }
    cam_new = 1;
    pthread_mutex_unlock(&cam_lk);
    AImage_delete(im);
}

static void cam_on_still(void *ctx, AImageReader *r) {
    (void)ctx;
    AImage *im = NULL;
    if (AImageReader_acquireNextImage(r, &im) != AMEDIA_OK || !im) return;
    uint8_t *d; int n;
    int ok = AImage_getPlaneData(im, 0, &d, &n) == AMEDIA_OK;
    pthread_mutex_lock(&cam_lk);
    FILE *f = ok && cam_photo_path[0] ? fopen(cam_photo_path, "wb") : NULL;
    if (f) { ok = fwrite(d, 1, n, f) == (size_t)n; ok = fclose(f) == 0 && ok; } else ok = 0;
    cam_photo_state = ok ? 1 : -1;
    pthread_mutex_unlock(&cam_lk);
    AImage_delete(im);
}

static void cam_dev_gone(void *c, ACameraDevice *d) { (void)c; (void)d; LOGI("camera disconnected"); }
static void cam_dev_error(void *c, ACameraDevice *d, int e) { (void)c; (void)d; LOGE("camera error %d", e); }
static void cam_nothing(void *c, ACameraCaptureSession *s) { (void)c; (void)s; }

// A size the camera gives FORMAT in: the largest no bigger than MAXW x MAXH (else the smallest).
static void cam_size(const char *id, int32_t format, int maxw, int maxh, int32_t *w, int32_t *h) {
    ACameraMetadata *m = NULL; ACameraMetadata_const_entry e;
    *w = 640; *h = 480;
    if (ACameraManager_getCameraCharacteristics(cam_mgr, id, &m) != ACAMERA_OK) return;
    if (ACameraMetadata_getConstEntry(m, ACAMERA_SCALER_AVAILABLE_STREAM_CONFIGURATIONS, &e) == ACAMERA_OK) {
        int64_t best = -1, least = -1; int32_t bw = 0, bh = 0, lw = 0, lh = 0;
        for (uint32_t i = 0; i + 3 < e.count; i += 4) {
            const int32_t *q = e.data.i32 + i;
            if (q[0] != format || q[3]) continue;          // an output of FORMAT
            int64_t a = (int64_t)q[1] * q[2];
            if (q[1] <= maxw && q[2] <= maxh && a > best) { best = a; bw = q[1]; bh = q[2]; }
            if (least < 0 || a < least) { least = a; lw = q[1]; lh = q[2]; }
        }
        if (best > 0) { *w = bw; *h = bh; } else if (least > 0) { *w = lw; *h = lh; }
    }
    ACameraMetadata_free(m);
}

static void cam_drop_session(void) {          // under cam_lk
    if (cam_session) { ACameraCaptureSession_close(cam_session); cam_session = NULL; }
    if (cam_request) { ACaptureRequest_free(cam_request); cam_request = NULL; }
    if (cam_outputs) { ACaptureSessionOutputContainer_free(cam_outputs); cam_outputs = NULL; }
}

// The session again, with the frames, the stills, and the preview and recorder when there are: 0, or < 0.
static int cam_rebuild(void) {                // under cam_lk
    static ACameraCaptureSession_stateCallbacks scb = { NULL, cam_nothing, cam_nothing, cam_nothing };
    cam_drop_session();
    if (!cam_dev) return -1;
    ANativeWindow *fw = NULL, *sw = NULL;
    AImageReader_getWindow(cam_frames, &fw); AImageReader_getWindow(cam_stills, &sw);
    ANativeWindow *outs[4] = { fw, sw, cam_preview, cam_recorder };
    ACaptureSessionOutputContainer_create(&cam_outputs);
    for (int i = 0; i < 4; i++) if (outs[i]) {
        ACaptureSessionOutput *o; ACaptureSessionOutput_create(outs[i], &o);
        ACaptureSessionOutputContainer_add(cam_outputs, o);
    }
    if (ACameraDevice_createCaptureSession(cam_dev, cam_outputs, &scb, &cam_session) != ACAMERA_OK) {
        LOGE("camera: no capture session"); cam_drop_session(); return -2;
    }
    ACameraDevice_createCaptureRequest(cam_dev, cam_recorder ? TEMPLATE_RECORD : TEMPLATE_PREVIEW, &cam_request);
    ANativeWindow *targets[3] = { fw, cam_preview, cam_recorder };
    for (int i = 0; i < 3; i++) if (targets[i]) {
        ACameraOutputTarget *t; ACameraOutputTarget_create(targets[i], &t); ACaptureRequest_addTarget(cam_request, t);
    }
    if (ACameraCaptureSession_setRepeatingRequest(cam_session, NULL, 1, &cam_request, NULL) != ACAMERA_OK) {
        LOGE("camera: no repeating request"); cam_drop_session(); return -3;
    }
    return 0;
}

// Under cam_lk, which it lets go of meanwhile: closing the device and deleting a reader wait for their callbacks,
// which take cam_lk.
static void cam_close(void) {
    cam_drop_session();
    ACameraDevice *dev = cam_dev; AImageReader *fr = cam_frames, *st = cam_stills;
    cam_dev = NULL; cam_frames = cam_stills = NULL;
    if (cam_preview) { ANativeWindow_release(cam_preview); cam_preview = NULL; }
    if (cam_recorder) { ANativeWindow_release(cam_recorder); cam_recorder = NULL; }
    cam_new = 0;
    pthread_mutex_unlock(&cam_lk);
    if (dev) ACameraDevice_close(dev);
    if (fr) AImageReader_delete(fr);
    if (st) AImageReader_delete(st);
    pthread_mutex_lock(&cam_lk);
}

static int cam_open(int index) {              // under cam_lk
    static ACameraDevice_StateCallbacks dcb = { NULL, cam_dev_gone, cam_dev_error };
    cam_close();
    ACameraIdList *ids = NULL;
    if (cam_ids(&ids) || index < 0 || index >= ids->numCameras) {
        LOGE("camera %d: not there (%d cameras)", index, ids ? ids->numCameras : -1);
        if (ids) ACameraManager_deleteCameraIdList(ids);
        return -1;
    }
    const char *id = ids->cameraIds[index];
    int32_t fw, fh, sw, sh;
    cam_size(id, AIMAGE_FORMAT_YUV_420_888, 640, 480, &fw, &fh);
    cam_size(id, AIMAGE_FORMAT_JPEG, 1920, 1080, &sw, &sh);
    int r = -2;
    if (AImageReader_new(fw, fh, AIMAGE_FORMAT_YUV_420_888, 3, &cam_frames) == AMEDIA_OK
        && AImageReader_new(sw, sh, AIMAGE_FORMAT_JPEG, 2, &cam_stills) == AMEDIA_OK) {
        static AImageReader_ImageListener fl = { NULL, cam_on_frame }, sl = { NULL, cam_on_still };
        AImageReader_setImageListener(cam_frames, &fl);
        AImageReader_setImageListener(cam_stills, &sl);
        camera_status_t st = ACameraManager_openCamera(cam_mgr, id, &dcb, &cam_dev);
        if (st != ACAMERA_OK) { LOGE("camera %s: open: %d", id, st); r = -3; }
        else { r = cam_rebuild(); if (!r) LOGI("camera %s: frames %dx%d, stills %dx%d", id, fw, fh, sw, sh); }
    } else LOGE("camera %s: no image readers (%dx%d, %dx%d)", id, fw, fh, sw, sh);
    ACameraManager_deleteCameraIdList(ids);
    if (r) cam_close();
    return r;
}

static ANativeWindow *window_of_handle(uint32_t h) {    // a Surface's window (acquired), from the serve thread
    JNIEnv *env = NULL;
    if (!h || !the_act || (*the_act->vm)->AttachCurrentThread(the_act->vm, &env, NULL) != JNI_OK) return NULL;
    jobject o = handle_obj(h);
    return o ? ANativeWindow_fromSurface(env, o) : NULL;
}

static void cam_names(struct buf *b) {
    ACameraIdList *ids = NULL;
    if (cam_ids(&ids)) return;
    for (int i = 0; i < ids->numCameras; i++) {
        ACameraMetadata *m = NULL; ACameraMetadata_const_entry e;
        const char *name = "Camera";
        if (ACameraManager_getCameraCharacteristics(cam_mgr, ids->cameraIds[i], &m) == ACAMERA_OK
            && ACameraMetadata_getConstEntry(m, ACAMERA_LENS_FACING, &e) == ACAMERA_OK && e.count)
            name = e.data.u8[0] == ACAMERA_LENS_FACING_FRONT ? "Front Camera"
                 : e.data.u8[0] == ACAMERA_LENS_FACING_BACK ? "Back Camera" : "External Camera";
        if (m) ACameraMetadata_free(m);
        char line[64]; snprintf(line, sizeof line, "%s%s", i ? "\n" : "", name);
        put(b, line, strlen(line));
    }
    ACameraManager_deleteCameraIdList(ids);
}

// One 1016 request; nonzero when the socket failed.
static int camera_request(uint32_t op, uint32_t b, uint32_t c) {
    uint64_t reply = 0;
    if (op == 9) {
        struct buf t = {0};
        cam_names(&t);
        uint64_t n = t.n;
        int bad = write_full(sock, &n, 8) || (n && write_full(sock, t.p, n));
        free(t.p);
        return bad;
    }
    if (op == 3) {
        pthread_mutex_lock(&cam_lk);
        uint64_t n = cam_new && cam_bgra ? (uint64_t)cam_w * cam_h * 4 : 0;
        uint8_t *copy = n ? malloc(n) : NULL;
        if (copy) { memcpy(copy, cam_bgra, n); cam_new = 0; } else n = 0;
        pthread_mutex_unlock(&cam_lk);
        int bad = write_full(sock, &n, 8) || (n && write_full(sock, copy, n));
        free(copy);
        return bad;
    }
    if (op == 5) {                                // the path follows
        char path[1024] = {0};
        if (c >= sizeof path || read_full(sock, path, c)) return 1;
        pthread_mutex_lock(&cam_lk);
        ACaptureRequest *still = NULL; ANativeWindow *sw = NULL;
        reply = (uint64_t)-1;
        if (cam_session && cam_stills && AImageReader_getWindow(cam_stills, &sw) == AMEDIA_OK
            && ACameraDevice_createCaptureRequest(cam_dev, TEMPLATE_STILL_CAPTURE, &still) == ACAMERA_OK) {
            ACameraOutputTarget *t; ACameraOutputTarget_create(sw, &t); ACaptureRequest_addTarget(still, t);
            snprintf(cam_photo_path, sizeof cam_photo_path, "%s", path);
            cam_photo_state = 0;
            if (ACameraCaptureSession_capture(cam_session, NULL, 1, &still, NULL) == ACAMERA_OK) reply = 0;
            else cam_photo_state = -1;
        }
        if (still) ACaptureRequest_free(still);
        pthread_mutex_unlock(&cam_lk);
        return write_full(sock, &reply, 8);
    }
    ANativeWindow *w = (op == 4 || op == 7) ? window_of_handle(b) : NULL;
    pthread_mutex_lock(&cam_lk);
    switch (op) {
    case 0: cam_close(); break;
    case 1: reply = (uint64_t)(int64_t)cam_open((int)b); break;
    case 2: reply = cam_new && cam_bgra ? (uint64_t)cam_w | (uint64_t)cam_h << 16 : 0; break;
    case 4: case 7: {
        ANativeWindow **slot = op == 4 ? &cam_preview : &cam_recorder;
        if (*slot) ANativeWindow_release(*slot);
        *slot = w;
        reply = (uint64_t)(int64_t)(cam_dev ? cam_rebuild() : -1);
        LOGI("camera: %s %s: %d", op == 4 ? "preview" : "recorder", w ? "on" : "off", (int)(int64_t)reply);
        break;
    }
    case 6: reply = (uint64_t)(int64_t)cam_photo_state; break;
    default: reply = (uint64_t)-38;
    }
    pthread_mutex_unlock(&cam_lk);
    return write_full(sock, &reply, 8);
}

// ---- THE GPU (1017) ------------------------------------------------------------------------------------------------
// gpu.lisp's calls on OpenGL ES 3.1, all on this (the serve) thread, which holds the one context.  A view is a
// TextureView's Surface with an EGL window surface (a pbuffer stands in while no view is current).  Objects are
// named by the image's handles.  A shader module is GLSL ES text compiled once per stage of a pipeline: VERTEX,
// FRAGMENT or COMPUTE defined, VARYING `out` in the vertex stage and `in` in the fragment's, and the stage's function
// named main -- the vertex function through a main of ours that moves depth from Metal's 0..1 to GL's -1..1.  A buffer
// is a shader storage buffer, bound at its index (vertex pulling, as Metal's and Direct3D's shaders do), constants a
// small one at theirs, a texture unit INDEX's sampler; faces are counter-clockwise in front, as Metal's.  A pipeline
// keeps its blend (1 none, 2 alpha, 3 add, 4 premultiplied; 0, a caller before them, alpha), set as it is used.  A
// frame of more than one pass: each ended without its swap but the last, and begun with the colour kept (clear -1).
enum { G_SHADER = 1, G_PROGRAM, G_BUFFER, G_TEXTURE, G_VIEW };
struct gobj { uint32_t id; int kind; GLuint name; GLsizeiptr size; char *text; ANativeWindow *win; EGLSurface surf;
              int blend; int xr; /* a headset's eye (1, 2): modus-xr.c */ };
#define NGOBJ 1024
static struct gobj gobjs[NGOBJ];
static EGLDisplay g_dpy = EGL_NO_DISPLAY;
static EGLConfig g_cfg;
static EGLContext g_ctx = EGL_NO_CONTEXT;
static EGLSurface g_pbuf = EGL_NO_SURFACE;
static GLuint g_consts[64]; static int g_nconsts;     // this pass's constants buffers
static GLuint g_vao;
static int g_depth_mode = 1;
static EGLint g_pass_h;                               // the pass's view's height: GL's rectangles are from its bottom
static GLuint g_samplers[4];                          // +1 nearest, +2 clamped (gpu.lisp's %SAMPLER)

static void gpu_blend(int b) {
    if (b == 1) { glDisable(GL_BLEND); return; }
    glEnable(GL_BLEND);
    if (b == 3) glBlendFuncSeparate(GL_SRC_ALPHA, GL_ONE, GL_ONE, GL_ONE);                      // added
    else if (b == 4) glBlendFunc(GL_ONE, GL_ONE_MINUS_SRC_ALPHA);                               // premultiplied, over
    else glBlendFuncSeparate(GL_SRC_ALPHA, GL_ONE_MINUS_SRC_ALPHA, GL_ONE, GL_ONE_MINUS_SRC_ALPHA);   // straight, over
}

static struct gobj *gobj(uint32_t id, int kind) {
    for (int i = 0; i < NGOBJ; i++) if (gobjs[i].id == id && gobjs[i].kind == kind) return &gobjs[i];
    return NULL;
}
static struct gobj *gobj_new(uint32_t id, int kind) {
    struct gobj *o = gobj(id, kind);
    if (o) return o;
    for (int i = 0; i < NGOBJ; i++) if (!gobjs[i].id) { memset(&gobjs[i], 0, sizeof gobjs[i]); gobjs[i].id = id; gobjs[i].kind = kind; return &gobjs[i]; }
    LOGE("gpu: too many objects"); return NULL;
}

static int gpu_init(void) {
    if (g_ctx != EGL_NO_CONTEXT) return 0;
    g_dpy = eglGetDisplay(EGL_DEFAULT_DISPLAY);
    if (!eglInitialize(g_dpy, NULL, NULL)) { LOGE("gpu: no EGL display"); return -1; }
    const EGLint ca[] = { EGL_RENDERABLE_TYPE, 0x40 /* EGL_OPENGL_ES3_BIT */, EGL_SURFACE_TYPE, EGL_WINDOW_BIT | EGL_PBUFFER_BIT,
                          EGL_RED_SIZE, 8, EGL_GREEN_SIZE, 8, EGL_BLUE_SIZE, 8, EGL_ALPHA_SIZE, 8, EGL_DEPTH_SIZE, 24, EGL_NONE };
    EGLint n = 0;
    if (!eglChooseConfig(g_dpy, ca, &g_cfg, 1, &n) || n < 1) { LOGE("gpu: no EGL config"); return -1; }
    const EGLint xa[] = { EGL_CONTEXT_CLIENT_VERSION, 3, EGL_NONE };
    g_ctx = eglCreateContext(g_dpy, g_cfg, EGL_NO_CONTEXT, xa);
    if (g_ctx == EGL_NO_CONTEXT) { LOGE("gpu: no GLES 3 context (%x)", eglGetError()); return -1; }
    const EGLint pa[] = { EGL_WIDTH, 16, EGL_HEIGHT, 16, EGL_NONE };
    g_pbuf = eglCreatePbufferSurface(g_dpy, g_cfg, pa);
    eglMakeCurrent(g_dpy, g_pbuf, g_pbuf, g_ctx);
    GLint vs = 0, fs = 0;
    glGetIntegerv(GL_MAX_VERTEX_SHADER_STORAGE_BLOCKS, &vs);
    glGetIntegerv(GL_MAX_FRAGMENT_SHADER_STORAGE_BLOCKS, &fs);
    LOGI("gpu: %s, %s; storage blocks: vertex %d, fragment %d", glGetString(GL_RENDERER), glGetString(GL_VERSION), vs, fs);
    glGenVertexArrays(1, &g_vao);
    glGenSamplers(4, g_samplers);
    for (int k = 0; k < 4; k++) {
        GLint wrap = k & 2 ? GL_CLAMP_TO_EDGE : GL_REPEAT;
        glSamplerParameteri(g_samplers[k], GL_TEXTURE_MIN_FILTER, k & 1 ? GL_NEAREST_MIPMAP_NEAREST : GL_LINEAR_MIPMAP_LINEAR);
        glSamplerParameteri(g_samplers[k], GL_TEXTURE_MAG_FILTER, k & 1 ? GL_NEAREST : GL_LINEAR);
        glSamplerParameteri(g_samplers[k], GL_TEXTURE_WRAP_S, wrap);
        glSamplerParameteri(g_samplers[k], GL_TEXTURE_WRAP_T, wrap);
    }
    return 0;
}

static GLuint gpu_compile(GLenum stage, const char *text, const char *fn, const char *len_name) {
    (void)len_name;
    const char *def = stage == GL_VERTEX_SHADER ? "#define VERTEX 1\n#define VARYING out\n"
                    : stage == GL_FRAGMENT_SHADER ? "#define FRAGMENT 1\n#define VARYING in\n" : "#define COMPUTE 1\n";
    char head[512];
    snprintf(head, sizeof head, "#version 310 es\nprecision highp float;\nprecision highp int;\n%s#define %s %s\n#line 1\n",
             def, fn, stage == GL_VERTEX_SHADER ? "vessel_vertex" : "main");
    const char *tail = stage == GL_VERTEX_SHADER
        ? "\nvoid main() { vessel_vertex(); gl_Position.z = 2.0 * gl_Position.z - gl_Position.w; }\n" : "\n";
    const char *parts[3] = { head, text, tail };
    GLuint sh = glCreateShader(stage);
    glShaderSource(sh, 3, parts, NULL);
    glCompileShader(sh);
    GLint ok = 0; glGetShaderiv(sh, GL_COMPILE_STATUS, &ok);
    if (!ok) {
        char log[2048] = {0}; glGetShaderInfoLog(sh, sizeof log - 1, NULL, log);
        LOGE("gpu: %s (%s): %s", fn, stage == GL_VERTEX_SHADER ? "vertex" : stage == GL_FRAGMENT_SHADER ? "fragment" : "compute", log);
        glDeleteShader(sh); return 0;
    }
    return sh;
}

static GLuint gpu_link(GLuint a, GLuint b) {
    GLuint p = glCreateProgram();
    glAttachShader(p, a); if (b) glAttachShader(p, b);
    glLinkProgram(p);
    glDeleteShader(a); if (b) glDeleteShader(b);
    GLint ok = 0; glGetProgramiv(p, GL_LINK_STATUS, &ok);
    if (!ok) { char log[2048] = {0}; glGetProgramInfoLog(p, sizeof log - 1, NULL, log); LOGE("gpu: link: %s", log); glDeleteProgram(p); return 0; }
    return p;
}

static void gpu_view_surface(struct gobj *v, uint32_t surface) {
    if (v->surf != EGL_NO_SURFACE) {
        eglMakeCurrent(g_dpy, g_pbuf, g_pbuf, g_ctx);
        eglDestroySurface(g_dpy, v->surf); v->surf = EGL_NO_SURFACE;
    }
    if (v->win) { ANativeWindow_release(v->win); v->win = NULL; }
    if (surface && (v->win = window_of_handle(surface))) {
        v->surf = eglCreateWindowSurface(g_dpy, g_cfg, v->win, NULL);
        if (v->surf == EGL_NO_SURFACE) LOGE("gpu: no window surface (%x)", eglGetError());
    }
}

static void gpu_depth(int mode) {
    g_depth_mode = mode;
    if (mode == 0) glDisable(GL_DEPTH_TEST); else { glEnable(GL_DEPTH_TEST); glDepthFunc(GL_LESS); }
    glDepthMask(mode == 1);
}
static GLenum gpu_prim(uint32_t p) { return p == 1 ? GL_TRIANGLE_STRIP : p == 2 ? GL_LINES : p == 3 ? GL_POINTS : GL_TRIANGLES; }

#ifdef MODUS_XR
#include "modus-xr.c"
#endif

// One GPU command SUB with its N bytes of arguments and data: its reply (0, a value, or < 0).  Nothing is written.
static int64_t gpu_exec(uint32_t sub, const uint8_t *in, uint32_t n) {
    const uint32_t *a = (const uint32_t *)in;
    int64_t reply = 0;
    #define ARGS(k) if (n < 4 * (k)) { reply = -22; break; }
    #define DATA(k) (in + 4 * (k)), (n - 4 * (k))
    switch (sub) {
    case 0: reply = 4; break;                                        // the language: GLSL ES
    case 1: {                                                        // view id, surface handle (0: none)
        ARGS(2);
        struct gobj *v = gobj_new(a[0], G_VIEW);
        if (v) gpu_view_surface(v, a[1]);
        LOGI("gpu: view %u: %s", a[0], v && v->surf != EGL_NO_SURFACE ? "on the screen" : "off it");
        break;
    }
    case 2: {                                                        // view id: its size, w * 65536 + h
        ARGS(1);
        struct gobj *v = gobj(a[0], G_VIEW);
        EGLint w = 0, h = 0;
#ifdef MODUS_XR
        if (v && v->xr) { reply = xr_view_size(v); break; }
#endif
        if (v && v->surf != EGL_NO_SURFACE) { eglQuerySurface(g_dpy, v->surf, EGL_WIDTH, &w); eglQuerySurface(g_dpy, v->surf, EGL_HEIGHT, &h); }
        reply = (int64_t)w * 65536 + h;
        break;
    }
    case 3: {                                                        // shader id, its text
        ARGS(1);
        struct gobj *o = gobj_new(a[0], G_SHADER);
        if (o) { free(o->text); o->text = malloc(n - 4 + 1); memcpy(o->text, in + 4, n - 4); o->text[n - 4] = 0; }
        break;
    }
    case 4: case 5: {                                                // pipeline id, shader, len1[, len2, blend], names
        ARGS(sub == 4 ? 5 : 3);
        struct gobj *sh = gobj(a[1], G_SHADER), *o = gobj_new(a[0], G_PROGRAM);
        char f1[128] = {0}, f2[128] = {0};
        const char *names = (const char *)(in + 4 * (sub == 4 ? 5 : 3));
        if (o) o->blend = sub == 4 ? (int)a[4] : 0;
        uint32_t l1 = a[2] < 127 ? a[2] : 127, l2 = sub == 4 ? (a[3] < 127 ? a[3] : 127) : 0;
        memcpy(f1, names, l1); if (sub == 4) memcpy(f2, names + a[2], l2);
        reply = -1;
        if (sh && o) {
            GLuint p = 0;
            if (sub == 4) {
                GLuint v = gpu_compile(GL_VERTEX_SHADER, sh->text, f1, NULL);
                GLuint f = v ? gpu_compile(GL_FRAGMENT_SHADER, sh->text, f2, NULL) : 0;
                if (v && f) p = gpu_link(v, f); else if (v) glDeleteShader(v);
            } else {
                GLuint c = gpu_compile(GL_COMPUTE_SHADER, sh->text, f1, NULL);
                if (c) p = gpu_link(c, 0);
            }
            if (p) { if (o->name) glDeleteProgram(o->name); o->name = p; reply = 0; }
        }
        break;
    }
    case 6: {                                                        // buffer id, size, [data]
        ARGS(2);
        struct gobj *o = gobj_new(a[0], G_BUFFER);
        if (!o) { reply = -1; break; }
        if (!o->name) glGenBuffers(1, &o->name);
        o->size = a[1] < 16 ? 16 : a[1];
        glBindBuffer(GL_SHADER_STORAGE_BUFFER, o->name);
        glBufferData(GL_SHADER_STORAGE_BUFFER, o->size, NULL, GL_DYNAMIC_DRAW);
        if (n > 8) glBufferSubData(GL_SHADER_STORAGE_BUFFER, 0, (GLsizeiptr)(n - 8) < o->size ? (GLsizeiptr)(n - 8) : o->size, in + 8);
        break;
    }
    case 7: {                                                        // buffer id, offset, data
        ARGS(2);
        struct gobj *o = gobj(a[0], G_BUFFER);
        if (!o || a[1] + (n - 8) > (uint64_t)o->size) { reply = -1; break; }
        glBindBuffer(GL_SHADER_STORAGE_BUFFER, o->name);
        glBufferSubData(GL_SHADER_STORAGE_BUFFER, a[1], n - 8, in + 8);
        break;
    }
    case 9: {                                                        // buffer id: freed
        ARGS(1);
        struct gobj *o = gobj(a[0], G_BUFFER);
        if (o) { glDeleteBuffers(1, &o->name); o->id = 0; }
        break;
    }
    case 10: {                                                       // texture id, w, h, RGBA rows
        ARGS(3);
        struct gobj *o = gobj_new(a[0], G_TEXTURE);
        if (!o || n - 12 < (uint64_t)a[1] * a[2] * 4) { reply = -1; break; }
        if (!o->name) glGenTextures(1, &o->name);
        glBindTexture(GL_TEXTURE_2D, o->name);
        glPixelStorei(GL_UNPACK_ALIGNMENT, 1);
        glTexImage2D(GL_TEXTURE_2D, 0, GL_RGBA8, a[1], a[2], 0, GL_RGBA, GL_UNSIGNED_BYTE, in + 12);
        glGenerateMipmap(GL_TEXTURE_2D);
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MIN_FILTER, GL_LINEAR_MIPMAP_LINEAR);
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_MAG_FILTER, GL_LINEAR);
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_S, GL_REPEAT);
        glTexParameteri(GL_TEXTURE_2D, GL_TEXTURE_WRAP_T, GL_REPEAT);
        break;
    }
    case 11: {                                                       // view id, clear RGB (-1: kept): the pass begins
        ARGS(2);
        struct gobj *v = gobj(a[0], G_VIEW);
#ifdef MODUS_XR
        if (v && v->xr) { reply = xr_pass_begin(v, a[1]); break; }
#endif
        if (!v || v->surf == EGL_NO_SURFACE || !eglMakeCurrent(g_dpy, v->surf, v->surf, g_ctx)) { reply = -1; break; }
        EGLint w = 0, h = 0;
        eglQuerySurface(g_dpy, v->surf, EGL_WIDTH, &w); eglQuerySurface(g_dpy, v->surf, EGL_HEIGHT, &h);
        g_pass_h = h;
        glViewport(0, 0, w, h);
        glDisable(GL_SCISSOR_TEST);
        glBindVertexArray(g_vao);
        glDisable(GL_CULL_FACE); glFrontFace(GL_CCW);
        gpu_blend(2);
        gpu_depth(1);
        glClearColor(((a[1] >> 16) & 255) / 255.0f, ((a[1] >> 8) & 255) / 255.0f, (a[1] & 255) / 255.0f, 1.0f);
        glClearDepthf(1.0f);
        glClear(a[1] == 0xFFFFFFFFu ? GL_DEPTH_BUFFER_BIT : GL_COLOR_BUFFER_BIT | GL_DEPTH_BUFFER_BIT);
        g_nconsts = 0;
        break;
    }
    case 12: {                                                       // view id[, present]: the pass ends, shown (2: not)
        ARGS(1);
        struct gobj *v = gobj(a[0], G_VIEW);
#ifdef MODUS_XR
        if (v && v->xr) { xr_pass_end(); break; }
#endif
        if (!v || v->surf == EGL_NO_SURFACE) reply = -1;
        else if (n >= 8 && a[1] == 2) glFlush();                     // the frame goes on in the next pass
        else if (!eglSwapBuffers(g_dpy, v->surf)) reply = -1;
        eglMakeCurrent(g_dpy, g_pbuf, g_pbuf, g_ctx);
        break;
    }
    case 13: {                                                       // pipeline id
        ARGS(1);
        struct gobj *o = gobj(a[0], G_PROGRAM);
        glUseProgram(o ? o->name : 0);
        if (o && o->blend) gpu_blend(o->blend); else if (o) gpu_blend(2);
        break;
    }
    case 24: case 25: {                                              // x, y, w, h from the top left: viewport and scissor, or scissor
        ARGS(4);
        GLint y = g_pass_h - (GLint)a[1] - (GLint)a[3];
        if (sub == 24) glViewport(a[0], y, a[2], a[3]);
        glScissor(a[0], y, a[2], a[3]);
        glEnable(GL_SCISSOR_TEST);
        break;
    }
    case 14: {                                                       // buffer id, index
        ARGS(2);
        struct gobj *o = gobj(a[0], G_BUFFER);
        if (o) glBindBufferBase(GL_SHADER_STORAGE_BUFFER, a[1], o->name);
        break;
    }
    case 15: {                                                       // index, constants
        ARGS(1);
        if (g_nconsts == 64) { reply = -1; break; }
        GLuint *b = &g_consts[g_nconsts++];
        if (!*b) glGenBuffers(1, b);
        glBindBuffer(GL_SHADER_STORAGE_BUFFER, *b);
        glBufferData(GL_SHADER_STORAGE_BUFFER, n - 4 < 16 ? 16 : n - 4, NULL, GL_STREAM_DRAW);
        glBufferSubData(GL_SHADER_STORAGE_BUFFER, 0, n - 4, in + 4);
        glBindBufferBase(GL_SHADER_STORAGE_BUFFER, a[0], *b);
        break;
    }
    case 16: ARGS(3); glDrawArrays(gpu_prim(a[0]), a[1], a[2]); break;            // primitive, start, count
    case 17: {                                                       // primitive, indices id, count, first[, bits]
        ARGS(4);
        struct gobj *o = gobj(a[1], G_BUFFER);
        if (!o) { reply = -1; break; }
        int wide = n >= 20 && a[4] == 32;
        glBindBuffer(GL_ELEMENT_ARRAY_BUFFER, o->name);
        glDrawElements(gpu_prim(a[0]), a[2], wide ? GL_UNSIGNED_INT : GL_UNSIGNED_SHORT,
                       (const void *)(uintptr_t)((wide ? 4 : 2) * a[3]));
        break;
    }
    case 18: ARGS(1); gpu_depth(a[0]); break;
    case 19: ARGS(1);
        if (a[0] == 0) glDisable(GL_CULL_FACE); else { glEnable(GL_CULL_FACE); glCullFace(a[0] == 1 ? GL_BACK : GL_FRONT); }
        break;
    case 20: {                                                       // texture id, index[, sampler]
        ARGS(2);
        struct gobj *o = gobj(a[0], G_TEXTURE);
        glActiveTexture(GL_TEXTURE0 + a[1]);
        glBindTexture(GL_TEXTURE_2D, o ? o->name : 0);
        glBindSampler(a[1], g_samplers[n >= 12 ? a[2] & 3 : 0]);
        glActiveTexture(GL_TEXTURE0);
        break;
    }
    case 21: eglMakeCurrent(g_dpy, g_pbuf, g_pbuf, g_ctx); g_nconsts = 0; break;     // a compute pass begins
    case 22: ARGS(3); glDispatchCompute(a[0], a[1], a[2]); glMemoryBarrier(GL_ALL_BARRIER_BITS); break;
    case 23: glFlush(); break;                                       // it ends
    default: reply = -38;
    }
    #undef ARGS
    #undef DATA
    GLenum e = glGetError();
    if (e != GL_NO_ERROR) { LOGE("gpu: request %u: GL error %x", sub, e); if (!reply) reply = -(int64_t)e; }
    return reply;
}

// One 1017 request: SUB, and its N bytes (arguments, then data); nonzero when the socket failed.
// SUB 26 is a BATCH: records <sub u32, n u32, n bytes padded to 4>, run in order with one reply -- the first
// negative one, else 0.  The child batches the commands whose replies it never reads (state, uploads, draws, a
// pass's end), so a frame is a few requests and not a round trip per call (16% of a Quest frame was these waits).
static int gpu_request(uint32_t sub, uint32_t n) {
    uint8_t *in = n ? malloc(n) : NULL;
    if (n && (!in || read_full(sock, in, n))) { free(in); return 1; }
    const uint32_t *a = (const uint32_t *)in;
    int64_t reply = 0;
    if (sub != 0 && gpu_init()) { free(in); reply = -1; return write_full(sock, &reply, 8); }
#ifdef MODUS_XR
    if (sub >= 40 && sub <= 49) { int bad = xr_request(sub, in, n); free(in); return bad; }   // a headset: modus-xr.c
#endif
    if (sub == 8) {  // buffer id, offset, count: the count, then the bytes
        if (n < 12) { int64_t r = -22; free(in); return write_full(sock, &r, 8); }
        struct gobj *o = gobj(a[0], G_BUFFER);
        uint64_t k = o && a[1] + (uint64_t)a[2] <= (uint64_t)o->size ? a[2] : 0;
        void *m = NULL;
        if (k) {
            glMemoryBarrier(GL_BUFFER_UPDATE_BARRIER_BIT);
            glBindBuffer(GL_SHADER_STORAGE_BUFFER, o->name);
            m = glMapBufferRange(GL_SHADER_STORAGE_BUFFER, a[1], k, GL_MAP_READ_BIT);
            if (!m) k = 0;
        }
        int bad = write_full(sock, &k, 8) || (k && write_full(sock, m, k));
        if (m) glUnmapBuffer(GL_SHADER_STORAGE_BUFFER);
        free(in);
        return bad;
    }
    if (sub == 26) {
        uint32_t off = 0;
        while (off + 8 <= n) {
            uint32_t s = a[off / 4], k = a[off / 4 + 1];
            off += 8;
            if (k > n - off || s == 8 || s == 26 || (s >= 40 && s <= 49)) { if (!reply) reply = -22; break; }
            int64_t r = gpu_exec(s, in + off, k);
            if (r < 0 && !reply) reply = r;
            off += (k + 3) & ~3u;
        }
    } else
        reply = gpu_exec(sub, in, n);
    free(in);
    return write_full(sock, &reply, 8);
}

// One request <op a b c>, its payload still to read; nonzero when the connection failed.
static int serve_one(const uint32_t *rec) {
    uint64_t reply = 0;
    switch (rec[0]) {
    case 1001:
        pthread_mutex_lock(&lk);
        while (!fb) pthread_cond_wait(&ready_cv, &lk);   // like iOS: wait for the view
        reply = rec[1] == 0 ? (uint64_t)fb_w : rec[1] == 1 ? (uint64_t)fb_h : (uint64_t)ui_scale;
        pthread_mutex_unlock(&lk);
        write_full(sock, &reply, 8);
        break;
    case 1002: fill(rec[1], rec[2], rec[3]); break;
    case 1003:
        pthread_mutex_lock(&lk); present_locked(); dirty = 0; pthread_mutex_unlock(&lk);
        break;
    case 1004:
        pthread_mutex_lock(&lk);
        if (ev_head != ev_tail) reply = events[ev_head++ % NEV];
        pthread_mutex_unlock(&lk);
        write_full(sock, &reply, 8);
        break;
    case 1005: {
        uint64_t *px = malloc(rec[3] ? rec[3] : 1);
        if (!px || read_full(sock, px, rec[3])) { free(px); goto done; }
        {   // 4 bytes a pixel sent: packed words; 8: tagged ones
            uint64_t n = (uint64_t)(rec[1] & 0xFFFF) * (rec[1] >> 16);
            if (n * 8 <= rec[3]) blit(rec[1], rec[2], px, 0);
            else if (n * 4 == rec[3]) blit(rec[1], rec[2], px, 1);
        }
        free(px);
        break;
    }
    case 1006: {
        char c = rec[1] ? '1' : '0';
        LOGI("keyboard %s", rec[1] ? "on" : "off");
        if (ime_pipe[1] >= 0) write(ime_pipe[1], &c, 1);
        break;
    }
    case 1010:
        reply = (uint64_t)(int64_t)audio_open((int)rec[1]);
        write_full(sock, &reply, 8);
        break;
    case 1011: {
        size_t n = rec[1];
        int64_t *w = malloc(n * 8 + 8);
        if (!w || read_full(sock, w, n * 8)) { free(w); goto done; }
        pthread_mutex_lock(&lk);
        for (size_t i = 0; i < n && a_in - a_out < ARING; i++) aring[a_in++ % ARING] = (int16_t)(w[i] >> 1);
        pthread_mutex_unlock(&lk);
        free(w);
        break;
    }
    case 1012:
        pthread_mutex_lock(&lk); reply = a_in - a_out; pthread_mutex_unlock(&lk);
        write_full(sock, &reply, 8);
        break;
    case 1013:
        reply = motion(rec[1]);
        write_full(sock, &reply, 8);
        break;
    case 1014:
        if (rec[1] == 2) {                 // read: the count, then the samples
            pthread_mutex_lock(&lk);
            uint64_t n = m_in - m_out;
            if (n > rec[2]) n = rec[2];
            int16_t *t = malloc(n * 2 + 2);
            for (uint64_t i = 0; i < n; i++) t[i] = mring[m_out++ % MRING];
            pthread_mutex_unlock(&lk);
            write_full(sock, &n, 8);
            if (n && write_full(sock, t, n * 2)) { free(t); goto done; }
            free(t);
            break;
        }
        pthread_mutex_lock(&lk);
        reply = rec[1] == 3 ? m_in - m_out : rec[1] == 4 ? m_dropped : rec[1] == 5 ? (uint64_t)(m_level * 1e6) : 0;
        pthread_mutex_unlock(&lk);
        if (rec[1] == 1) reply = (uint64_t)(int64_t)mic_open((int)rec[2]);
        else if (rec[1] == 0) mic_close();
        write_full(sock, &reply, 8);
        break;
    case 1015: {
        int16_t st[9] = {0};
        uint64_t n = 9;
        pthread_mutex_lock(&lk);
        for (int i = 0; i < n_pads; i++)
            if (pads[i].dev == (int32_t)rec[2]) {
                for (int k = 0; k < 8; k++) {
                    float a = pads[i].ax[k] < -1 ? -1 : pads[i].ax[k] > 1 ? 1 : pads[i].ax[k];
                    st[k] = (int16_t)(a * 32767);
                }
                st[8] = (int16_t)pads[i].buttons;
            }
        pthread_mutex_unlock(&lk);
        if (write_full(sock, &n, 8) || write_full(sock, st, sizeof st)) goto done;
        break;
    }
    case 1016:
        if (camera_request(rec[1], rec[2], rec[3])) goto done;
        break;
    case 1017:
        if (gpu_request(rec[1], rec[2])) goto done;
        break;
    case 1030:
        if (jni_request(rec[1])) goto done;
        break;
    default:
        LOGE("unknown request %u", rec[0]);
        reply = (uint64_t)-38;
        write_full(sock, &reply, 8);
    }
    return 0;
done:
    return 1;
}

// The child's requests, in order, until it closes its end.
static void *serve(void *arg) {
    (void)arg;
    uint32_t rec[4];
    while (read_full(sock, rec, sizeof rec) == 0)
        if (serve_one(rec)) break;
    LOGI("modus closed the UI socket");
    return NULL;
}

#ifdef MODUS_INPROC
// How many payload bytes follow request REC (the table at the top of this file).
static size_t payload_bytes(const uint32_t *rec) {
    switch (rec[0]) {
    case 1005: return rec[3];
    case 1011: return (size_t)rec[1] * 8;
    case 1016: return rec[1] == 5 ? rec[3] : 0;
    case 1017: return rec[2];
    case 1030: return rec[1];
    default:   return 0;
    }
}

static pthread_mutex_t ch_lk = PTHREAD_MUTEX_INITIALIZER;

// modus-inproc.c's hook: the image's read (63) and write (64) of fd 3.  One request at a time, as the socket
// ordered them; the image's own lock (android-jni's callers) keeps a request and its reply together.
static int inproc_io(int64_t nr, int64_t fd, int64_t buf, int64_t n, int64_t *res) {
    if (fd != 3 || (nr != 63 && nr != 64)) return 0;
    pthread_mutex_lock(&ch_lk);
    if (nr == 64) {
        ch_put(&ch_rq, (const void *)(uintptr_t)buf, (size_t)n);
        while (ch_rq.n - ch_rq.off >= 16) {
            uint32_t rec[4];
            memcpy(rec, ch_rq.p + ch_rq.off, 16);
            if (ch_rq.n - ch_rq.off - 16 < payload_bytes(rec)) break;   // the rest is still to come
            ch_rq.off += 16;
            if (serve_one(rec)) LOGE("in-process request %u failed", rec[0]);
        }
        if (ch_rq.off == ch_rq.n) ch_rq.off = ch_rq.n = 0;
        *res = n;
    } else {
        size_t k = ch_rp.n - ch_rp.off;
        if (k > (size_t)n) k = (size_t)n;
        memcpy((void *)(uintptr_t)buf, ch_rp.p + ch_rp.off, k);
        ch_rp.off += k;
        if (ch_rp.off == ch_rp.n) ch_rp.off = ch_rp.n = 0;
        if (!k) LOGE("in-process read of fd 3 with no reply waiting");
        *res = (int64_t)k;
    }
    pthread_mutex_unlock(&ch_lk);
    return 1;
}
#endif

// Child stdout/stderr -> logcat, a line at a time.
static volatile int pump_done;
static void *pump(void *arg) {
    int fd = (int)(intptr_t)arg;
    char buf[1024]; size_t n = 0;
    for (;;) {
        ssize_t k = read(fd, buf + n, sizeof buf - 1 - n);
        if (k <= 0) break;
        n += k;
        char *s = buf, *nl;
        while ((nl = memchr(s, '\n', buf + n - s))) { *nl = 0; LOGI("%s", s); s = nl + 1; }
        n -= s - buf; memmove(buf, s, n);
        if (n == sizeof buf - 1) { buf[n] = 0; LOGI("%s", buf); n = 0; }
    }
    if (n) { buf[n] = 0; LOGI("%s", buf); }
    pump_done = 1;
    return NULL;
}

#ifdef MODUS_INPROC
// The image is ending the process: close its stdout and stderr, so the pump reads to the end and logs it, and give
// it a second.  Without this an uncaught fault's report (one line on fd 2, then exit_group(70)) died in the pipe.
static void inproc_exiting(int status) {
    LOGI("modus exiting (%d)", status);
    close(1); close(2);
    for (int i = 0; i < 100 && !pump_done; i++) usleep(10000);
}
#endif

static char *asset_text(AAssetManager *am, const char *name) {
    AAsset *a = AAssetManager_open(am, name, AASSET_MODE_BUFFER);
    if (!a) return NULL;
    off_t n = AAsset_getLength(a);
    char *t = malloc(n + 1);
    memcpy(t, AAsset_getBuffer(a), n); t[n] = 0;
    AAsset_close(a);
    return t;
}

static void mkdirs_for(char *path) {
    for (char *p = strchr(path + 1, '/'); p; p = strchr(p + 1, '/')) {
        *p = 0; mkdir(path, 0700); *p = '/';
    }
}

// Copy every asset named in files.list into DATA, once per build (build.id), and remove what the build before
// extracted that this one does not ship.
static void extract_assets(AAssetManager *am, const char *data) {
    char *id = asset_text(am, "build.id"), *list = asset_text(am, "files.list");
    if (!id || !list) { free(id); free(list); return; }
    char stamp[600], *old = NULL;
    snprintf(stamp, sizeof stamp, "%s/.build.id", data);
    FILE *f = fopen(stamp, "rb");
    if (f) { old = calloc(1, 256); fread(old, 1, 255, f); fclose(f); }
    if (old && strcmp(old, id) == 0) { free(old); free(id); free(list); return; }
    // what the build before this one extracted and this one does not ship goes (an asset dropped in an update)
    char known[600];
    snprintf(known, sizeof known, "%s/.files.list", data);
    if ((f = fopen(known, "rb"))) {
        char line[512];
        while (fgets(line, sizeof line, f)) {
            line[strcspn(line, "\n")] = 0;
            if (!*line || strstr(line, "..")) continue;
            int kept = 0; size_t n = strlen(line);
            for (const char *p = list; (p = strstr(p, line)); p += n)
                if ((p == list || p[-1] == '\n') && (p[n] == '\n' || p[n] == 0)) { kept = 1; break; }
            if (!kept) { char dst[800]; snprintf(dst, sizeof dst, "%s/%s", data, line); unlink(dst); }
        }
        fclose(f);
    }
    if ((f = fopen(known, "wb"))) { fputs(list, f); fclose(f); }
    for (char *name = strtok(list, "\n"); name; name = strtok(NULL, "\n")) {
        AAsset *a = AAssetManager_open(am, name, AASSET_MODE_STREAMING);
        if (!a) { LOGE("asset %s missing", name); continue; }
        char dst[800];
        snprintf(dst, sizeof dst, "%s/%s", data, name);
        mkdirs_for(dst);
        FILE *o = fopen(dst, "wb");
        char buf[65536]; int k;
        while (o && (k = AAsset_read(a, buf, sizeof buf)) > 0) fwrite(buf, 1, k, o);
        if (o) fclose(o);
        AAsset_close(a);
    }
    if ((f = fopen(stamp, "wb"))) { fputs(id, f); fclose(f); }
    LOGI("assets extracted for build %s", id);
    free(old); free(id); free(list);
}

static void start_modus(ANativeActivity *act) {
    // The native-library directory is wherever this library was loaded from.
    Dl_info di;
    if (!dladdr((void *)&start_modus, &di) || !di.dli_fname) { LOGE("dladdr failed"); return; }
    char libdir[512];
    snprintf(libdir, sizeof libdir, "%s", di.dli_fname);
    char *slash = strrchr(libdir, '/'); if (slash) *slash = 0;
    char image[600], script[600];
    snprintf(image, sizeof image, "%s/libmodus.so", libdir);
    snprintf(script, sizeof script, "%s/" MODUS_SCRIPT_NAME, act->internalDataPath);

    FILE *f = fopen(script, "wb");
    if (!f) { LOGE("cannot write %s: %s", script, strerror(errno)); return; }
    fwrite(modus_script, 1, modus_script_len, f); fclose(f);
    extract_assets(act->assetManager, act->internalDataPath);

    // argv: modus.args if the build has one, else --script <embedded script>.
    static char *argv[64];
    int argc = 0;
    argv[argc++] = "modus";
    char *args = asset_text(act->assetManager, "modus.args");
    if (args) {
        for (char *a = strtok(args, "\n"); a && argc < 63; a = strtok(NULL, "\n")) {
            if (*a == '@') {
                char *p = malloc(strlen(act->internalDataPath) + strlen(a) + 2);
                sprintf(p, "%s/%s", act->internalDataPath, a + 1);
                argv[argc++] = p;
            } else argv[argc++] = a;
        }
    } else { argv[argc++] = "--script"; argv[argc++] = script; }
    argv[argc] = NULL;

#ifdef MODUS_INPROC
    {
        // In this process (modus-inproc.c): stdout and stderr -- the app's, which go nowhere -- become a pipe to
        // logcat; fd 3 is held, so no file the image opens can be it (its reads and writes are the channel's).
        int out[2];
        if (pipe2(out, O_CLOEXEC)) { LOGE("pipe: %s", strerror(errno)); return; }
        dup2(out[1], 1); dup2(out[1], 2); close(out[1]);
        if (fcntl(3, F_GETFD) < 0) { int z = open("/dev/null", O_RDWR); if (z >= 0 && z != 3) { dup2(z, 3); close(z); } }
        setenv("HOME", act->internalDataPath, 1);
        chdir(act->internalDataPath);
        sock = INPROC_SOCK;
        modus_inproc_io = inproc_io;
        modus_inproc_exiting = inproc_exiting;
        pthread_t t;
        pthread_create(&t, NULL, pump, (void *)(intptr_t)out[0]); pthread_detach(t);
        extern char **environ;
        if (!modus_inproc_start(image, argc, argv, environ)) { LOGE("could not start %s in this process", image); return; }
        LOGI("started modus in this process: %s (%d args)", image, argc);
        return;
    }
#endif
    int sp[2], out[2];
    if (socketpair(AF_UNIX, SOCK_STREAM | SOCK_CLOEXEC, 0, sp) || pipe2(out, O_CLOEXEC)) {
        LOGE("socketpair/pipe: %s", strerror(errno)); return;
    }
    child = fork();
    if (child == 0) {
        dup2(sp[1], 3); dup2(out[1], 1); dup2(out[1], 2);
        setenv("HOME", act->internalDataPath, 1);
        chdir(act->internalDataPath);
        execv(image, argv);
        dprintf(2, "exec %s: %s\n", image, strerror(errno));
        _exit(127);
    }
    close(sp[1]); close(out[1]);
    if (child < 0) { LOGE("fork: %s", strerror(errno)); close(sp[0]); close(out[0]); return; }
    sock = sp[0];
    LOGI("started modus pid %d: %s (%d args)", child, image, argc);
    pthread_t t;
    pthread_create(&t, NULL, serve, NULL); pthread_detach(t);
    pthread_create(&t, NULL, pump, (void *)(intptr_t)out[0]); pthread_detach(t);
}

// ---- the soft keyboard (1006), on the MAIN thread ------------------------------
// ANativeActivity_showSoftInput asks the input-method manager to show for the
// activity's content view, which has no input connection; recent Android
// declines that without a word.  So the request goes through JNI to
// InputMethodManager.showSoftInput on the window's DECOR view, from the main
// thread (whose looper this pipe is on): what an app's own Java would do.

static jobject decor_view(JNIEnv *env, jobject act) {
    jclass ac = (*env)->GetObjectClass(env, act);
    jobject win = (*env)->CallObjectMethod(env, act,
        (*env)->GetMethodID(env, ac, "getWindow", "()Landroid/view/Window;"));
    jclass wc = (*env)->GetObjectClass(env, win);
    return (*env)->CallObjectMethod(env, win,
        (*env)->GetMethodID(env, wc, "getDecorView", "()Landroid/view/View;"));
}

static void ime(int show) {
    JNIEnv *env = the_act->env;                    // the main thread's
    jobject act = the_act->clazz;
    jclass ac = (*env)->GetObjectClass(env, act);
    jstring name = (*env)->NewStringUTF(env, "input_method");
    jobject imm = (*env)->CallObjectMethod(env, act,
        (*env)->GetMethodID(env, ac, "getSystemService", "(Ljava/lang/String;)Ljava/lang/Object;"), name);
    jclass ic = (*env)->GetObjectClass(env, imm);
    jobject view = decor_view(env, act);
    jboolean ok;
    if (show) {
        jclass vc = (*env)->GetObjectClass(env, view);
        (*env)->CallVoidMethod(env, view, (*env)->GetMethodID(env, vc, "setFocusableInTouchMode", "(Z)V"), JNI_TRUE);
        (*env)->CallBooleanMethod(env, view, (*env)->GetMethodID(env, vc, "requestFocus", "()Z"));
        ok = (*env)->CallBooleanMethod(env, imm,
            (*env)->GetMethodID(env, ic, "showSoftInput", "(Landroid/view/View;I)Z"), view, 0);
    } else {
        jclass vc = (*env)->GetObjectClass(env, view);
        jobject tok = (*env)->CallObjectMethod(env, view,
            (*env)->GetMethodID(env, vc, "getWindowToken", "()Landroid/os/IBinder;"));
        ok = (*env)->CallBooleanMethod(env, imm,
            (*env)->GetMethodID(env, ic, "hideSoftInputFromWindow", "(Landroid/os/IBinder;I)Z"), tok, 0);
    }
    if ((*env)->ExceptionCheck(env)) { (*env)->ExceptionDescribe(env); (*env)->ExceptionClear(env); }
    LOGI("ime %s -> %d", show ? "show" : "hide", ok);
}

static int on_ime(int fd, int evs, void *data) {
    (void)evs; (void)data;
    char c;
    while (read(fd, &c, 1) == 1) ime(c == '1');
    return 1;
}

// ---- touch input -------------------------------------------------------------

static void push_event(int type, float x, float y) {
    uint64_t xi = x < 0 ? 0 : (uint64_t)x, yi = y < 0 ? 0 : (uint64_t)y;
    uint64_t e = ((uint64_t)type << 40) | ((yi & 0xFFFFF) << 20) | (xi & 0xFFFFF);
    pthread_mutex_lock(&lk);
    if (ev_tail - ev_head < NEV) events[ev_tail++ % NEV] = e;
    pthread_mutex_unlock(&lk);
}

// A key's X11 keysym (what glass's desk reads), US layout; 0 = not ours.
// NativeActivity's soft keyboard arrives as key events: the system turns typed
// text into them with the key character map, so a keycode + shift is enough.
static uint64_t keysym_of(int code, int meta) {
    int shift = (meta & (AMETA_SHIFT_ON | AMETA_CAPS_LOCK_ON)) != 0;
    if (code >= AKEYCODE_A && code <= AKEYCODE_Z) return (shift ? 'A' : 'a') + (code - AKEYCODE_A);
    if (code >= AKEYCODE_0 && code <= AKEYCODE_9)
        return shift ? (uint64_t)")!@#$%^&*("[code - AKEYCODE_0] : (uint64_t)('0' + code - AKEYCODE_0);
    switch (code) {
    case AKEYCODE_SPACE: return ' ';
    case AKEYCODE_ENTER: case AKEYCODE_NUMPAD_ENTER: return 0xff0d;
    case AKEYCODE_DEL: return 0xff08;               // backspace
    case AKEYCODE_FORWARD_DEL: return 0xffff;
    case AKEYCODE_TAB: return 0xff09;
    case AKEYCODE_ESCAPE: return 0xff1b;
    case AKEYCODE_BACK: return 0x1008ff26;          // XF86Back: the app's back, else the desk's
    case AKEYCODE_DPAD_LEFT: return 0xff51;
    case AKEYCODE_DPAD_UP: return 0xff52;
    case AKEYCODE_DPAD_RIGHT: return 0xff53;
    case AKEYCODE_DPAD_DOWN: return 0xff54;
    case AKEYCODE_COMMA: return shift ? '<' : ',';
    case AKEYCODE_PERIOD: return shift ? '>' : '.';
    case AKEYCODE_GRAVE: return shift ? '~' : '`';
    case AKEYCODE_MINUS: return shift ? '_' : '-';
    case AKEYCODE_EQUALS: return shift ? '+' : '=';
    case AKEYCODE_LEFT_BRACKET: return shift ? '{' : '[';
    case AKEYCODE_RIGHT_BRACKET: return shift ? '}' : ']';
    case AKEYCODE_BACKSLASH: return shift ? '|' : '\\';
    case AKEYCODE_SEMICOLON: return shift ? ':' : ';';
    case AKEYCODE_APOSTROPHE: return shift ? '"' : '\'';
    case AKEYCODE_SLASH: return shift ? '?' : '/';
    case AKEYCODE_AT: return '@';
    case AKEYCODE_PLUS: return '+';
    case AKEYCODE_STAR: return '*';
    case AKEYCODE_POUND: return '#';
    }
    return 0;
}

static void push_key(uint64_t ks) {
    pthread_mutex_lock(&lk);
    if (ev_tail - ev_head < NEV) events[ev_tail++ % NEV] = (4ULL << 40) | (ks & 0xFFFFFFFFFFULL);
    pthread_mutex_unlock(&lk);
}

static int on_input(int fd, int evs, void *data) {
    (void)fd; (void)evs;
    AInputQueue *q = data;
    AInputEvent *ev;
    while (AInputQueue_getEvent(q, &ev) >= 0) {
        if (AInputQueue_preDispatchEvent(q, ev)) continue;
        int handled = 0;
        int32_t src = AInputEvent_getSource(ev), dev = AInputEvent_getDeviceId(ev);
        if (AInputEvent_getType(ev) == AINPUT_EVENT_TYPE_MOTION && pad_source(src)) {
            pad_axes(dev, queue_axis, ev); handled = 1;
        } else if (AInputEvent_getType(ev) == AINPUT_EVENT_TYPE_KEY
                   && pad_key(dev, src, AKeyEvent_getKeyCode(ev), AKeyEvent_getAction(ev) == AKEY_EVENT_ACTION_DOWN)) {
            handled = 1;
        } else if (AInputEvent_getType(ev) == AINPUT_EVENT_TYPE_MOTION) {
            int a = AMotionEvent_getAction(ev) & AMOTION_EVENT_ACTION_MASK;
            int type = a == AMOTION_EVENT_ACTION_DOWN ? 1 : a == AMOTION_EVENT_ACTION_MOVE ? 2
                     : a == AMOTION_EVENT_ACTION_UP ? 3 : 0;
            if (type) { push_event(type, AMotionEvent_getX(ev, 0), AMotionEvent_getY(ev, 0)); handled = 1; }
        } else if (AInputEvent_getType(ev) == AINPUT_EVENT_TYPE_KEY
                   && AKeyEvent_getAction(ev) == AKEY_EVENT_ACTION_DOWN) {
            // one event per press: the desk makes its own press + release
            uint64_t ks = keysym_of(AKeyEvent_getKeyCode(ev), AKeyEvent_getMetaState(ev));
            if (ks) { push_key(ks); handled = 1; }
        }
        AInputQueue_finishEvent(q, ev, handled);
    }
    return 1;
}

static void onInputQueueCreated(ANativeActivity *a, AInputQueue *q) {
    (void)a;
    AInputQueue_attachLooper(q, ALooper_forThread(), 1, on_input, q);
}
static void onInputQueueDestroyed(ANativeActivity *a, AInputQueue *q) { (void)a; AInputQueue_detachLooper(q); }

// ---- window ------------------------------------------------------------------

static void onNativeWindowCreated(ANativeActivity *a, ANativeWindow *w) {
    (void)a;
    ANativeWindow_setBuffersGeometry(w, 0, 0, WINDOW_FORMAT_RGBX_8888);
    pthread_mutex_lock(&lk);
    win = w;
    int nw = ANativeWindow_getWidth(w), nh = ANativeWindow_getHeight(w);
    if (!fb) {                      // first window: the size modus is told
        fb_w = nw; fb_h = nh;
        fb = calloc((size_t)fb_w * fb_h, 4);
        LOGI("window %dx%d", fb_w, fb_h);
        pthread_cond_broadcast(&ready_cv);
    }
    present_locked();               // a recreated window shows the last frame
    pthread_mutex_unlock(&lk);
}
static void onNativeWindowRedrawNeeded(ANativeActivity *a, ANativeWindow *w) {
    (void)a; (void)w;
    pthread_mutex_lock(&lk); present_locked(); pthread_mutex_unlock(&lk);
}
static void onNativeWindowDestroyed(ANativeActivity *a, ANativeWindow *w) {
    (void)a; (void)w;
    pthread_mutex_lock(&lk); win = NULL; pthread_mutex_unlock(&lk);
}

static void onDestroy(ANativeActivity *a) {
    (void)a;
    if (child > 0) { kill(child, SIGTERM); waitpid(child, NULL, 0); child = -1; }
    if (sock >= 0) { close(sock); sock = -1; }   // (in-process: the image goes with the process)
}

JNIEXPORT void ANativeActivity_onCreate(ANativeActivity *act, void *saved, size_t saved_size) {
    (void)saved; (void)saved_size;
    the_act = act;
    if (ime_pipe[0] < 0 && pipe2(ime_pipe, O_CLOEXEC | O_NONBLOCK) == 0)
        ALooper_addFd(ALooper_forThread(), ime_pipe[0], 2, ALOOPER_EVENT_INPUT, on_ime, NULL);
    if (job_pipe[0] < 0 && pipe2(job_pipe, O_CLOEXEC | O_NONBLOCK) == 0)
        ALooper_addFd(ALooper_forThread(), job_pipe[0], 3, ALOOPER_EVENT_INPUT, on_job, NULL);
    bridge_init(act);
    act->callbacks->onNativeWindowCreated = onNativeWindowCreated;
    act->callbacks->onNativeWindowRedrawNeeded = onNativeWindowRedrawNeeded;
    act->callbacks->onNativeWindowDestroyed = onNativeWindowDestroyed;
    act->callbacks->onInputQueueCreated = onInputQueueCreated;
    act->callbacks->onInputQueueDestroyed = onInputQueueDestroyed;
    act->callbacks->onDestroy = onDestroy;
    signal(SIGPIPE, SIG_IGN);
    AConfiguration *cfg = AConfiguration_new();
    AConfiguration_fromAssetManager(cfg, act->assetManager);
    int dpi = AConfiguration_getDensity(cfg);
    AConfiguration_delete(cfg);
    ui_scale = dpi >= 160 ? (dpi + 80) / 160 : 1;
    if (child < 0) start_modus(act);
}
