// modus-inproc.h — a Modus image inside this process (modus-inproc.c).
#include <pthread.h>
#include <stdint.h>

// Load the MODUS_HOST_SHIM image at PATH and run it on a new thread with ARGV and ENVP; 0 when it could not.
pthread_t modus_inproc_start(const char *path, int argc, char **argv, char **envp);
// The image's read (63) and write (64): answer one by returning nonzero with the result in *RES.
extern int (*modus_inproc_io)(int64_t nr, int64_t fd, int64_t buf, int64_t n, int64_t *res);
// Pseudo-syscalls 1001 and up that the shim does not answer itself.
extern int64_t (*modus_inproc_extra)(int64_t nr, int64_t a0, int64_t a1, int64_t a2, int64_t a3, int64_t a4, int64_t a5);
// Called once before the image ends the process (exit, exit_group), with its status: the host's last chance to
// hand on what the image wrote -- an uncaught fault's one line goes to fd 2 just before exit_group(70).
extern void (*modus_inproc_exiting)(int status);
