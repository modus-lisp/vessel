// modus-inproc.c — run a Modus aarch64 image INSIDE this process (Linux: glibc or Android's bionic).
//
// The image is built with MODUS_HOST_SHIM=1 (modus mvm/hosted-layout-env.lisp): every system call it makes
// is `ldr x16, [slot]; blr x16' to modus_syscall_stub (inproc-stub.S) instead of SVC, and its per-thread
// window delta lives at TPIDR_EL0 + 16 -- bionic's TLS_SLOT_APP -- because TPIDR_EL0 is libc's here.  So
// the image shares the process with libc, ART and the GL driver: a C function is one call away (C-CALL,
// pseudo-syscall 1041), not a socket round trip.
//
// Most calls go straight to the kernel (syscall(2)).  The shim keeps what libc must know about:
//   220 clone       a THREAD becomes a pthread (libc's TLS, its signal stack), resumed at the clone site
//   93  exit        a clone ends its pthread (clearing CHILD_CLEARTID, waking its joiner)
//   134 rt_sigaction through libc's sigaction: in an app ART's libsigchain must chain the image's
//                   handlers, not be replaced by them
//   214 brk         ENOMEM: the program break is libc malloc's
//   1000            set this thread's window delta (the translator stores it directly; kept for old images)
//   1041 / 1042     C-CALL and C-SYMBOL, as host/macos/modus-shim.c defines them
//
// Built standalone (MODUS_INPROC_MAIN) it is `modus-inproc IMAGE ARGS...', the image's own REPL, for a shell
// (glibc: cc -DMODUS_INPROC_MAIN modus-inproc.c inproc-stub.S -ldl -lpthread; adb shell: the NDK's clang); in
// the Android launcher (build-apk.sh, MODUS_ANDROID_INPROC=1) modus_inproc_start runs the image on its own thread.
//
// MODUS_SHIM_STRACE=1 prints every call and its result; MODUS_SHIM_NO_FAULT_HANDLERS=1 keeps the image's fault
// handlers out, so a fault reaches debuggerd (a tombstone with the registers) instead of the image.

#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <signal.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#include <time.h>
#include <ucontext.h>
#include <unistd.h>
#include <linux/futex.h>
#ifdef __BIONIC__
#include <malloc.h>
#endif

typedef int64_t lw;

#define PAGE16K 0x4000ull
#define ROUND_UP(x, a) (((x) + (a) - 1) & ~((uint64_t)(a) - 1))
#define TLS_DELTA_OFFSET 16        // hosted-layout-env +LAYOUT-HOST-SHIM-TLS-OFFSET+
#define LX_SYS_SET_THREAD_DELTA 1000

static void die(const char *what, long v) {
    fprintf(stderr, "modus-inproc: %s (%ld)\n", what, v);
    _exit(70);
}

// ------------------------------------------------------------ the delta ---
static inline uint64_t *delta_word(void) {
    uint64_t tp;
    __asm__ volatile("mrs %0, tpidr_el0" : "=r"(tp));
    return (uint64_t *)(uintptr_t)(tp + TLS_DELTA_OFFSET);
}
static void set_delta(int64_t d) { *delta_word() = (uint64_t)d; }
static int64_t get_delta(void) { return (int64_t)*delta_word(); }

#ifndef __BIONIC__
// glibc has no app slot: TPIDR_EL0 + 16 is the start of the EXECUTABLE's static TLS block.  This is the
// executable's only TLS variable, so the word is ours; modus_inproc_start checks it is where the image looks.
__thread uint64_t modus_glibc_delta_slot __attribute__((aligned(16)));
#endif

// Per-thread shim state, NOT __thread (see above): keyed by the pthread.
static pthread_key_t state_key;
struct thread_state { uint32_t *ctid; int is_clone; };
static struct thread_state *my_state(void) { return pthread_getspecific(state_key); }

// --------------------------------------------------------------- frames ---
struct stub_frame {                       // inproc-stub.S, 608 bytes
    uint64_t x1_15[15];                   // x1..x15            @0
    uint64_t x17, x29, x30;               //                    @120
    uint64_t q[48];                       // q0-7, q16-31       @144
    uint64_t x19_28[10];                  // x19..x28           @528
};
struct resume_ctx { uint64_t x[31]; uint64_t sp, pc; };
extern void modus_resume(struct resume_ctx *) __attribute__((noreturn));
extern void modus_enter(uint64_t sp, uint64_t entry) __attribute__((noreturn));
extern void modus_syscall_stub(void);

static pid_t leader_tid;                  // the image's first thread: answers getpid() to gettid, as on Linux

// --------------------------------------------------------------- clone ---
struct clone_start { struct resume_ctx ctx; int64_t delta; uint32_t *ctid; pid_t *tid_out; };

static void altstack_here(void) {
    // The image's fault handlers run SA_ONSTACK; a clone arms its own (hosted-sync %THR-SIGALTSTACK), but
    // a stack here too costs nothing and covers a fault before it does.
    stack_t ss = { .ss_sp = malloc(1 << 16), .ss_size = 1 << 16, .ss_flags = 0 };
    sigaltstack(&ss, NULL);
}

static void *clone_child(void *arg) {
    struct clone_start cs = *(struct clone_start *)arg;
    struct thread_state *st = calloc(1, sizeof *st);
    st->is_clone = 1;
    st->ctid = cs.ctid;
    pthread_setspecific(state_key, st);
    set_delta(cs.delta);                  // the parent's window, as Linux inherits TPIDR_EL0
    __atomic_store_n(cs.tid_out, (pid_t)syscall(SYS_gettid), __ATOMIC_RELEASE);
    syscall(SYS_futex, cs.tid_out, FUTEX_WAKE, 1, NULL, NULL, 0);
    free(arg);
    altstack_here();
    modus_resume(&cs.ctx);
}

static lw dx_clone(lw flags, lw newsp, uint32_t *ptid, uint32_t *ctid, struct stub_frame *f) {
    if ((flags & 0x10000) == 0) return -38;       // only CLONE_THREAD: a fork is not done here
    struct clone_start *cs = calloc(1, sizeof *cs);
    for (int i = 1; i <= 15; i++) cs->ctx.x[i] = f->x1_15[i - 1];
    cs->ctx.x[17] = f->x17;
    for (int i = 19; i <= 28; i++) cs->ctx.x[i] = f->x19_28[i - 19];
    cs->ctx.x[29] = f->x29;
    cs->ctx.x[30] = f->x30;
    cs->ctx.x[0] = 0;
    // The stub returns past its BLR, where the image pops its saved LR: start 16 below the new stack so the
    // pop leaves SP where clone put it.
    cs->ctx.sp = (uint64_t)newsp - 16;
    cs->ctx.pc = f->x30;
    cs->delta = get_delta();
    cs->ctid = (flags & 0x200000) ? ctid : NULL;
    pid_t tid = 0;
    cs->tid_out = &tid;
    pthread_attr_t at;
    pthread_attr_init(&at);
    pthread_attr_setdetachstate(&at, PTHREAD_CREATE_DETACHED);
    // The pthread's stack is INSIDE the one the image mapped for the thread: a thread the JVM attaches (a JNI
    // call from Lisp) must be running above the low end of the stack libc reports, or ART aborts
    // (Thread::InitStack).  Not its top: the image left the thread's start-up words just below NEWSP, which
    // the pthread's own first frames would overwrite -- so libc's stack ends GAP below, and the image runs
    // above it.  4 MB of the image's 16 (net/hosted-sync's thread stacks) is what libc is told of; modern bionic
    // keeps its thread data in a mapping of its own.
    uint64_t top = (uint64_t)newsp, gap = 64 << 10, span = 4 << 20;
    if ((top & 4095) || pthread_attr_setstack(&at, (void *)(uintptr_t)(top - gap - span), span))
        pthread_attr_setstacksize(&at, 1 << 18);
    pthread_t th;
    int e = pthread_create(&th, &at, clone_child, cs);
    pthread_attr_destroy(&at);
    if (e) { free(cs); return -e; }
    // The image's join polls PARENT_SETTID, which Linux writes before clone returns: wait for the child's
    // kernel TID (it writes it first thing).
    while (__atomic_load_n(&tid, __ATOMIC_ACQUIRE) == 0)
        syscall(SYS_futex, &tid, FUTEX_WAIT, 0, NULL, NULL, 0);
    if (flags & 0x100000) __atomic_store_n(ptid, (uint32_t)tid, __ATOMIC_SEQ_CST);
    return tid;
}

static void thread_exit(struct thread_state *st) {
    if (st->ctid) {
        __atomic_store_n(st->ctid, 0, __ATOMIC_SEQ_CST);
        syscall(SYS_futex, st->ctid, FUTEX_WAKE, 0x7FFFFFFF, NULL, NULL, 0);
    }
    pthread_exit(NULL);
}

// ------------------------------------------------------------- signals ---
// Linux aarch64's struct sigaction as rt_sigaction takes it; libc's differs (glibc's mask is 128 bytes,
// bionic's fields are ordered otherwise), so convert.  Signal numbers and flag bits are the kernel's in
// both.
struct lx_sigaction { uint64_t handler, flags, restorer, mask; };

static int no_fault_handlers = -1;    // MODUS_SHIM_NO_FAULT_HANDLERS: let a fault crash (debuggerd reports it)

static lw dx_rt_sigaction(lw sig, const struct lx_sigaction *nw, struct lx_sigaction *old) {
    if (no_fault_handlers < 0) no_fault_handlers = getenv("MODUS_SHIM_NO_FAULT_HANDLERS") != NULL;
    if (no_fault_handlers && (sig == 4 || sig == 7 || sig == 8 || sig == 11)) {
        if (old) memset(old, 0, sizeof *old);
        return 0;
    }
    struct sigaction sn, so;
    memset(&sn, 0, sizeof sn);
    if (nw) {
        sn.sa_sigaction = (void (*)(int, siginfo_t *, void *))(uintptr_t)nw->handler;
        sn.sa_flags = (int)(nw->flags & ~0x04000000ull);     // SA_RESTORER is libc's business
        sigemptyset(&sn.sa_mask);
        for (int s = 1; s <= 64; s++)
            if (nw->mask & (1ull << (s - 1))) sigaddset(&sn.sa_mask, s);
    }
    if (sigaction((int)sig, nw ? &sn : NULL, &so) < 0) return -errno;
    if (old) {
        old->handler = (uint64_t)(uintptr_t)so.sa_sigaction;
        old->flags = (uint64_t)(uint32_t)so.sa_flags;
        old->restorer = 0;
        old->mask = 0;
        for (int s = 1; s <= 64; s++)
            if (sigismember(&so.sa_mask, s) == 1) old->mask |= 1ull << (s - 1);
    }
    return 0;
}

// ------------------------------------------------------- C from Lisp ---
// 1041 C-CALL: host/macos/modus-shim.c's record, word for word.
typedef struct { uint64_t x0, x1; } c_pair;
typedef struct { double d0, d1, d2, d3; } c_quad;
typedef struct { uint64_t w[16]; } c_big;
#define C_ARGS uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, \
               double, double, double, double, double, double, double, double, \
               uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t, uint64_t
typedef c_pair (*c_call_x)(C_ARGS);
typedef c_quad (*c_call_d)(C_ARGS);
typedef c_big (*c_call_m)(C_ARGS);

static lw c_call(uint64_t *r) {
    double d[8];
    memcpy(d, r + 9, sizeof d);
    if (!r[0]) return -22;
#define C_VALS r[1], r[2], r[3], r[4], r[5], r[6], r[7], r[8], d[0], d[1], d[2], d[3], d[4], d[5], d[6], d[7], \
               r[17], r[18], r[19], r[20], r[21], r[22], r[23], r[24]
    if (r[25] & 2) {
        c_big v = ((c_call_m)(uintptr_t)r[0])(C_VALS);
        if (r[26]) memcpy((void *)(uintptr_t)r[26], &v, sizeof v);
    } else if (r[25] & 1) {
        c_quad v = ((c_call_d)(uintptr_t)r[0])(C_VALS);
        memcpy(r + 27, &v, 32);
    } else {
        c_pair v = ((c_call_x)(uintptr_t)r[0])(C_VALS);
        r[26] = v.x0;
        r[31] = v.x1;
    }
#undef C_VALS
    return 0;
}
void modus_c_call(void *record) { c_call((uint64_t *)record); }

// The embedding program's view of the image's reads and writes (the Android launcher's fd 3): nonzero when it
// answered the call, in *RES.
int (*modus_inproc_io)(lw nr, lw fd, lw buf, lw n, lw *res);
void (*modus_inproc_exiting)(int status);

static void process_exit(int status) {
    if (modus_inproc_exiting) modus_inproc_exiting(status);
    _exit(status);
}

// Handlers the embedding program adds (the Android launcher's screen, input, GPU ...): pseudo-syscalls
// 1001 and up that the shim itself does not know.  NULL: ENOSYS.
lw (*modus_inproc_extra)(lw nr, lw a0, lw a1, lw a2, lw a3, lw a4, lw a5);

static lw c_symbol(const char *name) {
    if (!strcmp(name, "modus_c_call")) return (lw)(uintptr_t)modus_c_call;
    return (lw)(uintptr_t)dlsym(RTLD_DEFAULT, name);
}

// ------------------------------------------------------------ profiler ---
// A sampling profiler of ONE image thread, by CPU time (the thread's own CPU clock, so a thread waiting in a
// call is not sampled, and the app's other threads -- the GL driver's, ART's -- never are):
//   1082 PROFILE-START path us   sample the calling thread every US microseconds of its CPU (0: 1000) into a
//                                buffer; 0, or < 0 when one is running or it cannot
//   1083 PROFILE-STOP            stop, and write the samples to PATH and the names of the C code in them to
//                                PATH.names; the count
// Each sample is a line of hex LINK addresses, innermost first: the PC, the LR, then the return addresses up the
// frame chain ([x29] the caller's x29, [x29+8] the return address) -- host/macos/modus-prof.py's input.  Name the
// image's code with the build's MODUS_SYMMAP, the JIT arena's with modus's %JIT-NAME-MAP-WRITE, and the rest
// with PATH.names (dladdr: library and symbol); concatenate the three maps.
#define PROF_DEPTH 48
#define PROF_MAX 100000
static uint64_t *prof_buf;              // PROF_MAX samples of PROF_DEPTH+3 words: count, pc, lr, returns...
static volatile long prof_n;
static char prof_path[512];
static int prof_timer = -1;
static uint64_t prof_stack_lo, prof_stack_hi;   // the sampled thread's stack: the only memory the walk reads

static void on_prof(int sig, siginfo_t *si, void *uc_) {
    (void)sig; (void)si;
    long i = __atomic_fetch_add(&prof_n, 1, __ATOMIC_RELAXED);
    if (i >= PROF_MAX) return;
    uint64_t *s = prof_buf + i * (PROF_DEPTH + 3);
    ucontext_t *uc = uc_;
    uint64_t fp = uc->uc_mcontext.regs[29];
    s[1] = uc->uc_mcontext.pc;
    s[2] = uc->uc_mcontext.regs[30];
    uint64_t k = 2;
    while (k < PROF_DEPTH + 2 && (fp & 7) == 0 && fp >= prof_stack_lo && fp + 16 <= prof_stack_hi) {
        uint64_t next = ((uint64_t *)(uintptr_t)fp)[0], ret = ((uint64_t *)(uintptr_t)fp)[1];
        if (ret < 4096) break;
        s[++k] = ret;
        if (next <= fp) break;
        fp = next;
    }
    s[0] = k;
}

static lw prof_start(const char *path, lw us) {
    if (prof_timer >= 0 || !path) return -16;                   // EBUSY
    snprintf(prof_path, sizeof prof_path, "%s", path);
    if (!prof_buf) prof_buf = calloc((size_t)PROF_MAX * (PROF_DEPTH + 3), sizeof(uint64_t));
    if (!prof_buf) return -12;
    prof_n = 0;
    pthread_attr_t at;
    void *lo = NULL; size_t sz = 0;
    if (pthread_getattr_np(pthread_self(), &at) == 0) { pthread_attr_getstack(&at, &lo, &sz); pthread_attr_destroy(&at); }
    prof_stack_lo = (uint64_t)(uintptr_t)lo; prof_stack_hi = prof_stack_lo + sz;
    struct sigaction sa; memset(&sa, 0, sizeof sa);
    sa.sa_sigaction = on_prof; sa.sa_flags = SA_SIGINFO | SA_RESTART;
    sigaction(SIGPROF, &sa, NULL);
    // timer_create(CLOCK_THREAD_CPUTIME_ID, SIGEV_THREAD_ID -> this thread): the kernel's own sigevent, 64 bytes
    struct { uint64_t value; int32_t signo, notify, tid, pad[11]; } ev;
    memset(&ev, 0, sizeof ev);
    ev.signo = SIGPROF; ev.notify = 4 /* SIGEV_THREAD_ID */; ev.tid = (int32_t)syscall(SYS_gettid);
    int id = -1;
    if (syscall(SYS_timer_create, 3 /* CLOCK_THREAD_CPUTIME_ID */, &ev, &id) < 0) return -errno;
    long ns = (us > 0 ? us : 1000) * 1000;
    struct timespec iv[2] = { { 0, ns }, { 0, ns } };            // struct itimerspec: interval, value
    if (syscall(SYS_timer_settime, id, 0, iv, NULL) < 0) { lw e = -errno; syscall(SYS_timer_delete, id); return e; }
    prof_timer = id;
    return 0;
}

static int cmp_u64(const void *a, const void *b) {
    uint64_t x = *(const uint64_t *)a, y = *(const uint64_t *)b;
    return x < y ? -1 : x > y;
}

static lw prof_stop(void) {
    if (prof_timer < 0) return -22;
    syscall(SYS_timer_delete, prof_timer);
    prof_timer = -1;
    long n = prof_n < PROF_MAX ? prof_n : PROF_MAX;
    FILE *f = fopen(prof_path, "w");
    if (!f) return -errno;
    size_t nall = 0;
    for (long i = 0; i < n; i++) nall += prof_buf[i * (PROF_DEPTH + 3)];
    uint64_t *all = malloc((nall + 1) * sizeof *all);
    size_t na = 0;
    for (long i = 0; i < n; i++) {
        uint64_t *s = prof_buf + i * (PROF_DEPTH + 3);
        for (uint64_t k = 0; k < s[0] && k < PROF_DEPTH + 2; k++) {
            fprintf(f, k ? " %llx" : "%llx", (unsigned long long)s[k + 1]);
            if (all) all[na++] = s[k + 1];
        }
        fputc('\n', f);
    }
    fclose(f);
    // the C code's names: every distinct address dladdr knows, as a symbol-map line of its own
    char np[600]; snprintf(np, sizeof np, "%s.names", prof_path);
    if (all && (f = fopen(np, "w"))) {
        qsort(all, na, sizeof *all, cmp_u64);
        for (size_t i = 0; i < na; i++) {
            if (i && all[i] == all[i - 1]) continue;
            Dl_info di;
            if (!dladdr((void *)(uintptr_t)all[i], &di) || !di.dli_fname) continue;
            const char *lib = strrchr(di.dli_fname, '/');
            fprintf(f, "%llx\t4\t0\t%s:%s\n", (unsigned long long)all[i], lib ? lib + 1 : di.dli_fname,
                    di.dli_sname ? di.dli_sname : "?");
        }
        fclose(f);
    }
    free(all);
    return n;
}

// ------------------------------------------------------------ dispatch ---
static int strace_on = -1;

static lw modus_syscall_1(lw a0, lw a1, lw a2, lw a3, lw a4, lw a5, lw nr, struct stub_frame *frame) {
    switch (nr) {
    case 220: return dx_clone(a0, a1, (uint32_t *)(uintptr_t)a2, (uint32_t *)(uintptr_t)a4, frame);
    case 93: {
        struct thread_state *st = my_state();
        if (st && st->is_clone) thread_exit(st);
        process_exit((int)a0);
    }
    case 94: process_exit((int)a0);
    case 134: return dx_rt_sigaction(a0, (const struct lx_sigaction *)(uintptr_t)a1,
                                     (struct lx_sigaction *)(uintptr_t)a2);
    case 214: return -12;                                    // brk: ENOMEM
    case 172: return getpid();
    case 178: {                                              // gettid: the leader's is the PID, as on Linux
        pid_t t = (pid_t)syscall(SYS_gettid);
        return t == leader_tid ? getpid() : t;
    }
    case 107: {                                              // timer_create: gettid's answer, back to the kernel's tid
        // A SIGEV_THREAD_ID sigevent names a thread by the tid gettid gave the image -- the PID, for its first
        // thread, which in this process is the host's main thread.  modus's tools/prof (PROF-START :THREAD T)
        // then sampled the wrong thread.  The kernel's struct sigevent: value 8, signo 4, notify 4, tid 4; 64 bytes.
        const unsigned char *ev = (const unsigned char *)(uintptr_t)a1;
        int32_t notify = 0, tid = 0;
        if (ev) { memcpy(&notify, ev + 12, 4); memcpy(&tid, ev + 16, 4); }
        if (ev && notify == 4 /* SIGEV_THREAD_ID */ && tid == getpid() && leader_tid) {
            unsigned char cp[64];
            memcpy(cp, ev, sizeof cp);
            memcpy(cp + 16, &leader_tid, 4);
            long r = syscall(SYS_timer_create, a0, cp, a2);
            return r == -1 ? -errno : r;
        }
        long r = syscall(SYS_timer_create, a0, a1, a2);
        return r == -1 ? -errno : r;
    }
    case LX_SYS_SET_THREAD_DELTA: set_delta(a0); return 0;
    case 1041: return c_call((uint64_t *)(uintptr_t)a0);
    case 1042: return c_symbol((const char *)(uintptr_t)a0);
    case 1082: return prof_start((const char *)(uintptr_t)a0, a1);
    case 1083: return prof_stop();
    case 63: case 64: {
        lw r;
        if (modus_inproc_io && modus_inproc_io(nr, a0, a1, a2, &r)) return r;
        r = syscall(nr, a0, a1, a2);
        return r == -1 ? -errno : r;
    }
    default:
        if (nr >= 1000) return modus_inproc_extra ? modus_inproc_extra(nr, a0, a1, a2, a3, a4, a5) : -38;
        {
            long r = syscall(nr, a0, a1, a2, a3, a4, a5);
            return r == -1 ? -errno : r;
        }
    }
}

lw modus_syscall(lw a0, lw a1, lw a2, lw a3, lw a4, lw a5, lw nr, struct stub_frame *frame) {
    // errno is libc's per-thread word; the image never reads it, but a call that sets it must not leak a
    // stale value into the next -1 check.
    errno = 0;
    lw r = modus_syscall_1(a0, a1, a2, a3, a4, a5, nr, frame);
    if (strace_on > 0)
        fprintf(stderr, "[%ld] sys %lld(%#llx, %#llx, %#llx, %#llx) = %lld\n", (long)syscall(SYS_gettid),
                (long long)nr, (unsigned long long)a0, (unsigned long long)a1, (unsigned long long)a2,
                (unsigned long long)a3, (long long)r);
    return r;
}

// --------------------------------------------------------------- load ---
struct elf64_ehdr { unsigned char ident[16]; uint16_t type, machine; uint32_t version; uint64_t entry, phoff, shoff;
                    uint32_t flags; uint16_t ehsize, phentsize, phnum, shentsize, shnum, shstrndx; };
struct elf64_phdr { uint32_t type, flags; uint64_t offset, vaddr, paddr, filesz, memsz, align; };

struct start_args { uint64_t *words; size_t n; uint64_t entry; };

// The code was written as data: clean it to the point of unification and drop stale instruction lines (no
// compiler-rt here for __clear_cache).  64-byte steps are the smallest line any arm64 core has had.
static void sync_icache(uint64_t lo, uint64_t hi) {
    for (uint64_t a = lo & ~63ull; a < hi; a += 64) __asm__ volatile("dc cvau, %0" :: "r"(a) : "memory");
    __asm__ volatile("dsb ish" ::: "memory");
    for (uint64_t a = lo & ~63ull; a < hi; a += 64) __asm__ volatile("ic ivau, %0" :: "r"(a) : "memory");
    __asm__ volatile("dsb ish\n\tisb" ::: "memory");
}

static void *image_thread(void *arg) {
    struct start_args sa = *(struct start_args *)arg;
    free(arg);
    leader_tid = (pid_t)syscall(SYS_gettid);
    pthread_setspecific(state_key, calloc(1, sizeof(struct thread_state)));
    set_delta(0);                                // the main thread's window is the region itself
    altstack_here();
    // The image runs on THIS thread's stack (see dx_clone: the JVM must find it where libc says): its initial
    // stack words go just below this frame, and it grows down from there.
    uint64_t *sp = (uint64_t *)(((uintptr_t)__builtin_alloca(sa.n * 8 + 64) + 15) & ~(uintptr_t)15);
    memcpy(sp, sa.words, sa.n * 8);
    free(sa.words);
    modus_enter((uint64_t)(uintptr_t)sp, sa.entry);
}

// Load the image at PATH at its link address, build a Linux initial stack (argc, argv, NULL, envp, NULL,
// AT_NULL) and start it on a new thread.  Returns that thread, or 0 (and says why on stderr).
pthread_t modus_inproc_start(const char *path, int argc, char **argv, char **envp) {
    if (strace_on < 0) strace_on = getenv("MODUS_SHIM_STRACE") != NULL;
    pthread_key_create(&state_key, NULL);
#ifdef __BIONIC__
    // ANDROID TAGS HEAP POINTERS (Top-Byte Ignore): malloc answers 0xB4000072_xxxxxxxx.  The image reads an
    // address as an integer and does arithmetic on it, so a tag makes it a bignum, or a fixnum-shaped load
    // (the argv strings below) mangles it.  Turn tagging off for the process: irreversible, and allowed with
    // threads running (an app's manifest can say so too: android:allowNativeHeapPointerTagging="false").
    mallopt(-204 /* M_BIONIC_SET_HEAP_TAGGING_LEVEL */, 0 /* M_HEAP_TAGGING_LEVEL_NONE */);
#endif
#ifndef __BIONIC__
    if ((void *)&modus_glibc_delta_slot != (void *)delta_word())
        die("the executable's TLS block is not at TPIDR_EL0 + 16", (long)((char *)&modus_glibc_delta_slot - (char *)delta_word()));
#endif
    int fd = open(path, O_RDONLY | O_CLOEXEC);
    if (fd < 0) { fprintf(stderr, "modus-inproc: %s: %s\n", path, strerror(errno)); return 0; }
    struct elf64_ehdr eh;
    struct elf64_phdr ph;
    if (pread(fd, &eh, sizeof eh, 0) != sizeof eh || memcmp(eh.ident, "\177ELF", 4) || eh.machine != 183)
        { fprintf(stderr, "modus-inproc: %s: not an aarch64 ELF\n", path); close(fd); return 0; }
    if (pread(fd, &ph, sizeof ph, (off_t)eh.phoff) != sizeof ph || ph.type != 1 || ph.offset != 0)
        { fprintf(stderr, "modus-inproc: %s: unexpected program header\n", path); close(fd); return 0; }
    // The code, writable: the image patches its own code (the JIT, the boot fixups), as its Linux PT_LOAD
    // (RWX) lets it.  The syscall slot is the page below.
    uint64_t lo = ph.vaddr - PAGE16K, span = ROUND_UP(ph.vaddr + ph.memsz, PAGE16K) - lo;
    void *m = mmap((void *)(uintptr_t)lo, span, PROT_READ | PROT_WRITE | PROT_EXEC,
                   MAP_PRIVATE | MAP_ANONYMOUS | MAP_FIXED_NOREPLACE, -1, 0);
    if (m == MAP_FAILED || (uint64_t)(uintptr_t)m != lo) {
        fprintf(stderr, "modus-inproc: cannot map the image at %#llx: %s\n", (unsigned long long)lo, strerror(errno));
        close(fd); return 0;
    }
    for (uint64_t done = 0; done < ph.filesz; ) {
        ssize_t n = pread(fd, (char *)(uintptr_t)ph.vaddr + done, ph.filesz - done, (off_t)done);
        if (n <= 0) { fprintf(stderr, "modus-inproc: short read of %s\n", path); close(fd); return 0; }
        done += (uint64_t)n;
    }
    close(fd);
    sync_icache(ph.vaddr, ph.vaddr + ph.filesz);
    *(uint64_t *)(uintptr_t)(ph.vaddr - PAGE16K) = (uint64_t)(uintptr_t)modus_syscall_stub;

    int envc = 0; while (envp && envp[envc]) envc++;
    size_t words = 1 + (size_t)argc + 1 + (size_t)envc + 1 + 2;
    uint64_t *sp = calloc(words, 8);
    // Every string at a 16-byte-aligned home: some runtime paths read a char * back through a fixnum-shaped
    // load that drops bit 0 (host/macos/modus-shim.c).
    // From mmap, not malloc: even with tagging off, an address the image is handed must be a plain one.
    size_t strbytes = 0;
    for (int i = 0; i < argc + envc; i++) strbytes += ROUND_UP(strlen(i < argc ? argv[i] : envp[i - argc]) + 1, 16);
    char *strs = mmap(NULL, ROUND_UP(strbytes + 16, 4096), PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANONYMOUS, -1, 0);
    if (strs == MAP_FAILED) die("could not map the argument strings", errno);
    size_t k = 0;
    sp[k++] = (uint64_t)argc;
    for (int i = 0; i < argc + envc; i++) {
        const char *src = i < argc ? argv[i] : envp[i - argc];
        size_t n = strlen(src) + 1;
        char *dst = strs;
        strs += ROUND_UP(n, 16);
        memcpy(dst, src, n);
        sp[k++] = (uint64_t)(uintptr_t)dst;
        if (i == argc - 1) sp[k++] = 0;
    }
    if (argc == 0) sp[k++] = 0;
    sp[k++] = 0;
    sp[k++] = 0; sp[k++] = 0;                    // auxv: AT_NULL

    struct start_args *sa = malloc(sizeof *sa);
    sa->words = sp;
    sa->n = k;
    sa->entry = eh.entry;
    pthread_attr_t at;
    pthread_attr_init(&at);
    pthread_attr_setstacksize(&at, 64ull << 20);   // the image's main stack
    pthread_t th;
    int e = pthread_create(&th, &at, image_thread, sa);
    pthread_attr_destroy(&at);
    if (e) { fprintf(stderr, "modus-inproc: pthread_create: %s\n", strerror(e)); return 0; }
    return th;
}

#ifdef MODUS_INPROC_MAIN
extern char **environ;
int main(int argc, char **argv) {
    if (argc < 2) { fprintf(stderr, "usage: modus-inproc IMAGE [ARGS...]\n"); return 2; }
    pthread_t th = modus_inproc_start(argv[1], argc - 1, argv + 1, environ);
    if (!th) return 1;
    pthread_join(th, NULL);                      // the image ends the process with exit_group
    return 0;
}
#endif
