/* Copyright 2025-2026 Lennart Augustsson
 * See LICENSE file for full license.
 */

#include <limits.h>             /* ULONG_MAX, ULLONG_MAX for the FFS selection */

/*
 * Find First Set
 * This macro should be defined.
 * It returns the number of the least significant bit that is set.
 * Numberings starts from 1.  If no bit is set, it should return 0.
 */
#if INTPTR_MAX == 0x7fffffff
/* 32 bit platform */
#if _POSIX_VERSION >= 200112L
#define FFS ffs
#endif  /* _POSIX_VERSION */

#else  /* INTPTR_MAX == 0x7fffffff */
/* 64 bit platform */
#if defined(__gnu_linux__) || defined(__APPLE__) || defined(__FreeBSD__)
/* Only some platforms have 64 bit ffsl function directly. */
#define FFS ffsl

#elif defined(__has_builtin)
#if UINTPTR_MAX == ULONG_MAX && __has_builtin(__builtin_ffsl)
#define FFS __builtin_ffsl
#elif UINTPTR_MAX == ULLONG_MAX && __has_builtin(__builtin_ffsll)
#define FFS __builtin_ffsll
#endif  /* __has_builtin(__builtin_ffsl) */
#endif  /* if defined(...) */
#endif  /* INTPTR_MAX == 0x7fffffff */

#if defined(USE_WEB_INPUT)
#include <emscripten.h>
/*
 * When using mhs interactively on the web, we need a special input routine.
 */

/* A circular buffer.  The characters can arrive quicker than getraw consumes them.
 * This happens both for cursore keys and pasting.
 * We don't check for buffer overflow.
 */
#define IN_BUF_SIZE 16384
volatile int getraw_last_chars[IN_BUF_SIZE];
volatile int getraw_last_char_in = 0;
volatile int getraw_last_char_out = 0;
volatile int getraw_waiting = 0;

void handle_sigint(int);

/* JavaScript pushes the input character by calling this function */
EMSCRIPTEN_KEEPALIVE
void set_input_char(int c) {
  if (!getraw_waiting && c == 3) { /* CTRL-C */
    handle_sigint(0);
  }
  getraw_last_chars[getraw_last_char_in] = c;
  getraw_last_char_in = (getraw_last_char_in + 1) % IN_BUF_SIZE;
}

static int
getraw(void)
{
  getraw_waiting = 1;
  for(;;) {
    /* Busy-wait for a character to appear */
    if (getraw_last_char_in != getraw_last_char_out) {
      int ch = getraw_last_chars[getraw_last_char_out];
      getraw_last_char_out = (getraw_last_char_out + 1) % IN_BUF_SIZE;

      getraw_waiting = 0;
      return ch;
    }
    emscripten_sleep(10);
  }
}

/* While we are drawing we don't want to emscripten_sleep(),
 * because that may yield inside the renering loop and can
 * cause a premature transfer of the drawing buffer and flickering.
 */
int is_drawing = 0;

void c_begin_draw(void) {
    is_drawing = 1;
}

void c_end_draw(void) {
    is_drawing = 0;
}

/* Allow a thread switch in yield() */
static inline void
yield_extra(void)
{
  static double last;
  double now = emscripten_get_now();
  if (!is_drawing && (now - last) > 32) {
    /* Only do this a few time a second.  If done too often JS will enforce a minimum 4ms delay. */
    last = now;
    emscripten_sleep(0);
  }
}

#define YIELD_EXTRA yield_extra()

// Create a C function called c_waitForFrame
// that executes the JavaScript inside the block.
EM_ASYNC_JS(void, c_waitForFrame, (), {
    return new Promise(function(resolve) {
        requestAnimationFrame(function() {
            resolve();
        });
    });
});

/* Fetch a URL using the browser Fetch API and save it to Emscripten MEMFS.
 * Returns 0 on success, HTTP status (>0) on HTTP error, or -2 on network error.
 */
EM_ASYNC_JS(int, mhs_fetch_url, (const char *url_ptr, const char *dest_ptr), {
    try {
        const url = UTF8ToString(url_ptr);
        const dest = UTF8ToString(dest_ptr);
        const resp = await fetch(url);
        if (!resp.ok) {
            return resp.status || 1;
        }
        const buf = new Uint8Array(await resp.arrayBuffer());
        FS.writeFile(dest, buf);
        return 0;
    } catch (e) {
        return -2;
    }
});
#define HAVE_MHS_FETCH_URL 1

#else  /* USE_WEB_INPUT */

/*
 * Set the terminal in raw mode and read a single character.
 * Return this character, or -1 on any kind of failure.
 */
static int
getraw(void)
{
  struct termios old, new;
  unsigned char c;
  int r;

#if defined(USE_SYSTEM_RAW)

  /* For, e.g., execution with WASM in node the ioctl() doesn't seem to work */
  system("stty raw");
  r = read(0, &c, 1);
  system("stty -raw");

#else  /* USE_SYSTEM_RAW */

  if (tcgetattr(0, &old)) {
#if WANT_STDIO
    fprintf(stderr, "tcgetattr failed: errno=%d\n", errno);
#endif  /* WANT_STDIO */
    return -1;
  }
  new = old;
  new.c_iflag &= ~(IGNBRK | BRKINT | PARMRK | ISTRIP
                   | INLCR | IGNCR | ICRNL | IXON);
  new.c_oflag &= ~OPOST;
  new.c_lflag &= ~(ECHO | ECHONL | ICANON | ISIG | IEXTEN);
  new.c_cflag &= ~(CSIZE | PARENB);
  new.c_cflag |= CS8;
  if (tcsetattr(0, TCSANOW, &new)) {
#if WANT_STDIO
    fprintf(stderr, "tcsetattr 1 failed: errno=%d\n", errno);
#endif  /* WANT_STDIO */
    return -1;
  }
  r = read(0, &c, 1);
  if (tcsetattr(0, TCSANOW, &old)) {
#if WANT_STDIO
    fprintf(stderr, "tcsetattr 2 failed: errno=%d\n", errno);
#endif  /* WANT_STDIO */
    return -1;
  }

#endif  /* USE_SYSTEM_RAW */

  if (r == 1)
    return c;
  else {
#if WANT_STDIO
    fprintf(stderr, "read failed: errno=%d\n", errno);
#endif  /* WANT_STDIO */
    return -1;
  }
}
#endif  /* USE_WEB_INPUT */

/*
 * Get a raw input character.
 * If undefined, the default always returns -1
 */
#define GETRAW getraw

/*
 * Get time since some epoch in milliseconds.
 */
uintptr_t
gettimemicro(void)
{
  struct timeval tv;
  (void)gettimeofday(&tv, NULL);
  return (uintptr_t)(tv.tv_sec * 1000000 + tv.tv_usec);
}
#define GETTIMEMICRO gettimemicro

/*
 * Create a unique file name.
 */
char*
tmpname(const char* pre, const char* suf)
{
  const char *tmpdir = getenv("TMPDIR");
  if (!tmpdir)
    tmpdir = "/tmp";

  char *path = malloc(PATH_MAX);
  if (!path)
    return 0;
  strncpy(path, tmpdir, PATH_MAX);
  strncat(path, "/", PATH_MAX - strlen(path) - 1);
  strncat(path, pre, PATH_MAX - strlen(path) - 1);
  strncat(path, "XXXXXX", PATH_MAX - strlen(path) - 1);
  strncat(path, suf, PATH_MAX - strlen(path) - 1);
  int fd = mkstemps(path, strlen(suf));
  if (fd < 0)
    return 0;
  close(fd);                    /* XXX Not great */
  return path;
}
#define TMPNAME tmpname

/*
 * Define CLOCK_INIT is there is a ticking clock.
 * CLOCK_INIT will be called for initializing the clock
 */
/* On Unix we just use gettimeofday() to get the clock,
 * so no initialization is needed.
 */
#define CLOCK_INIT() do { } while(0)
/* CLOCK_T is the type of the clock values. */
#define CLOCK_T int64_t       /* large enough for 290Myears */
/* CLOCK_GET returns the current clock in microseconds. */
#define CLOCK_GET clock_get
/* CLOCK_SLEEP sleeps some number of microseconds */
#define CLOCK_SLEEP usleep
CLOCK_T CLOCK_GET(void)
{
  struct timeval tv;
  (void)gettimeofday(&tv, 0);   /* this is very fast, about 16ns on an M4 MacMini */
  return (uint64_t)(tv.tv_sec * 1000000 + tv.tv_usec);
}

void
getcputime(long *sec, long *nsec)
{
#if WANT_TIME
  struct timespec ts;

  if (clock_gettime(CLOCK_PROCESS_CPUTIME_ID, &ts) == 0) {
    *sec = ts.tv_sec;
    *nsec = ts.tv_nsec;
    return;
  }
#endif
  *sec = 0;
  *nsec = 0;
}
#define GETCPUTIME getcputime

#if WANT_KPERF

#if defined(__APPLE__) && defined(__MACH__) && (defined(__aarch64__) || defined(__arm64__))
#include "kperf-macos.c"
#else  /* apple-arm */
#if defined(__linux__) && (defined(__x86_64__) || defined(__amd64__))
#include "kperf-linux.c"
#else  /* linux */
/* No instruction counters */
int start_kperf(void) { return 1; }
uint64_t end_kperf(void) { return 0; }
#endif  /* linux */
#endif  /* apple-arm */

#endif  /* WANT_KPERF */

#include <stdlib.h>

#if defined(__linux__)
#include <unistd.h>
#include <limits.h>
#elif defined(__APPLE__) && defined(__MACH__)
#include <mach-o/dyld.h>
#include <limits.h>
#elif defined(__FreeBSD__)
#include <sys/auxv.h>
#include <limits.h>
#endif

/* Return path to executable as a null-terminated UTF-8 string. */
char*
get_executable_path(void)
{
#if defined(__linux__)
    return realpath("/proc/self/exe", NULL);

#elif defined(__APPLE__) && defined(__MACH__)
    uint32_t size = 0;
    _NSGetExecutablePath(NULL, &size);
    char *buf = malloc(size);
    if (!buf)
      return NULL;

    if (_NSGetExecutablePath(buf, &size) == 0) {
        char *canonical = realpath(buf, NULL);
        free(buf);
        return canonical;
    }
    free(buf);
    return NULL;

#elif defined(__FreeBSD__)
    /* The path the program was started by, which the kernel passes in the
       auxiliary vector, as it does for the run-time linker's $ORIGIN */
    char buf[PATH_MAX];
    if (elf_aux_info(AT_EXECPATH, buf, sizeof buf) != 0)
      return NULL;
    return realpath(buf, NULL);

#else  /* Unsupported */
    return NULL;
#endif
}
#define GET_EXECUTABLE_PATH get_executable_path

#if defined(WANT_DIR)
#include <sys/stat.h>
#include <sys/types.h>
#include <unistd.h>
#include <fcntl.h>
#include <dirent.h>
#if WANT_THREADS
#include <pthread.h>
#endif

/* Encoding shared with the Haskell side */
#define PERM_ISDIR  16
#define PERM_SEARCH 8
#define PERM_READ   4
#define PERM_WRITE  2
#define PERM_EXEC   1

int
get_permissions(const char *path)
{
  struct stat st;
  int perms = 0;

  if (stat(path, &st) == -1) {
    return -1;
  }

  if (S_ISDIR(st.st_mode))
    perms |= PERM_ISDIR;
  if (st.st_mode & S_IRUSR)
    perms |= PERM_READ;
  if (st.st_mode & S_IWUSR)
    perms |= PERM_WRITE;
  if (st.st_mode & S_IXUSR) {
    if (S_ISDIR(st.st_mode)) {
      perms |= PERM_SEARCH;
    } else {
      perms |= PERM_EXEC;
    }
  }

  return perms;
}

int
set_permissions(const char *path, int perms)
{
  struct stat st;
  mode_t uperms;
  mode_t mask;
  int result;

  int fd = open(path, O_RDONLY | O_NONBLOCK);
  if (fd == -1) {
    return -1;
  }

  if (fstat(fd, &st) == -1) {
    close(fd);
    return -1;
  }

  uperms = 0;
  if (perms & PERM_READ)
    uperms |= S_IRUSR;
  if (perms & PERM_WRITE)
    uperms |= S_IWUSR;
  if ((perms & PERM_EXEC) || (perms & PERM_SEARCH)) {
    uperms |= S_IXUSR;
  }
  uperms |= (uperms >> 3) | (uperms >> 6); /* copy user permissions to all field */
#if WANT_THREADS
  static pthread_mutex_t umask_mtx = PTHREAD_MUTEX_INITIALIZER;
  pthread_mutex_lock(&umask_mtx);
#endif
  mask = umask(0);                         /* grab current umask */
  umask(mask);
#if WANT_THREADS
  pthread_mutex_unlock(&umask_mtx);
#endif
  uperms &= ~mask;                         /* mask new permission according to umask */

  uperms |= st.st_mode & ~0777;            /* copy other mode bits */
  result = fchmod(fd, uperms);

  close(fd);
  return result;
}

int64_t
get_file_size(const char *path)
{
  struct stat st;

  if (stat(path, &st) < 0) {
    return -1;
  }
  return st.st_size;
}

char *
canon_path(const char *path)
{
  return realpath(path, NULL);
}

int
rename_path(const char *old, const char *new, int replace)
{
  (void)replace;
  return rename(old, new);
}

int
is_symlink(const char *path)
{
  struct stat st;
  if (lstat(path, &st) < 0)
    return -1;
  return S_ISLNK(st.st_mode) ? 1 : 0;
}

int64_t
get_fd_size(int fd)
{
  struct stat st;

  if (fstat(fd, &st) < 0) {
    return -1;
  }
  return st.st_size;
}

#if WANT_STDIO
int64_t
get_FILE_size(FILE *f)
{
  int fd = fileno(f);
  if (fd < 0) {
    return -1;
  }
  return get_fd_size(fd);
}
#endif  /* WANT_STDIO */

int
set_fd_size(int fd, int64_t size)
{
  if (size < 0 || size != (off_t)size) {
    return -1;
  }
  return ftruncate(fd, (off_t)size) == 0 ? 0 : -1;
}

#if WANT_STDIO
int
set_FILE_size(FILE *f, int64_t size)
{
  int fd = fileno(f);
  if (fd < 0) {
    return -1;
  }
  return set_fd_size(fd, size);
}
#endif  /* WANT_STDIO */

#endif  /* WANT_DIR */

#if WANT_FILE_TIME
#include <sys/types.h>
#include <sys/stat.h>
#include <time.h>

/* The time of the last modification of a file, -1 on error */
time_t
get_file_mtime(const char *path)
{
  struct stat st;

  if (stat(path, &st) < 0) {
    return -1;
  }
  return st.st_mtime;
}

/* The time of the last access of a file, -1 on error */
time_t
get_file_atime(const char *path)
{
  struct stat st;

  if (stat(path, &st) < 0) {
    return -1;
  }
  return st.st_atime;
}
#endif  /* WANT_FILE_TIME */

#if WANT_THREADS
/*
 * Locks and condition variables are those of the C11 <threads.h>.
 * A C library without it (macOS, and glibc before 2.28), or where it lives
 * in a separate library (FreeBSD's libstdthreads, not libc/libpthread), gets
 * c11threads.h instead, which implements <threads.h> with pthreads.
 */
#if defined(__STDC_NO_THREADS__) || defined(__FreeBSD__)
#define USE_C11THREADS 1
#elif defined(__has_include)
#if !__has_include(<threads.h>)
#define USE_C11THREADS 1
#endif
#endif
#if defined(USE_C11THREADS)
#include "c11threads.h"
#else
#include <threads.h>
#endif
#include <pthread.h>
#if WANT_SIGINT
#include <signal.h>
#if !defined(__EMSCRIPTEN__)
#include <spawn.h>
#include <sys/wait.h>
extern char **environ;
#endif

static void
mhs_atfork_child(void)
{
  sigset_t sigs;
  sigemptyset(&sigs);
  sigaddset(&sigs, SIGINT);
  (void)pthread_sigmask(SIG_UNBLOCK, &sigs, NULL);
}

static void
mhs_register_atfork(void)
{
  (void)pthread_atfork(NULL, NULL, mhs_atfork_child);
}

#if !defined(__EMSCRIPTEN__)
/* Run a shell command like system(cmd), unblocking SIGINT in the child when
 * called from a worker or child-engine thread where thread_create() blocked it. */
static int
mhs_unix_system(const char *cmd)
{
  sigset_t cur;
  if (!cmd || pthread_sigmask(SIG_SETMASK, NULL, &cur) != 0 || !sigismember(&cur, SIGINT))
    return system(cmd);
  posix_spawnattr_t attr;
  if (posix_spawnattr_init(&attr) != 0)
    return -1;
  sigdelset(&cur, SIGINT);
  (void)posix_spawnattr_setsigmask(&attr, &cur);
  (void)posix_spawnattr_setflags(&attr, POSIX_SPAWN_SETSIGMASK);
  char *argv[4] = { (char *)"sh", (char *)"-c", (char *)cmd, NULL };
  pid_t pid;
  int err = posix_spawn(&pid, "/bin/sh", NULL, &attr, argv, environ);
  (void)posix_spawnattr_destroy(&attr);
  if (err != 0) {
    errno = err;
    return -1;
  }
  int status;
  while (waitpid(pid, &status, 0) < 0) {
    if (errno != EINTR)
      return -1;
  }
  return status;
}
#define MHS_SYSTEM mhs_unix_system
#endif  /* !__EMSCRIPTEN__ */
#endif  /* WANT_SIGINT */

struct thread_start {
  void (*fun)(void *);
  void *arg;
};

static void *
thread_main(void *p)
{
  struct thread_start ts = *(struct thread_start *)p;
  free(p);
  ts.fun(ts.arg);
  return 0;
}

/*
 * Start an OS thread that runs fun(arg), with a stack of stack_size bytes.
 * The thread is detached: it ends when fun returns, and nobody waits for it.
 * Returns 0 if the thread cannot be started.
 * (This is not thrd_create() from <threads.h>, which cannot set the stack size.)
 */
int
thread_create(void (*fun)(void *), void *arg, size_t stack_size)
{
  struct thread_start *ts;
  pthread_attr_t attr;
  pthread_t thr;
  int r;

  ts = malloc(sizeof *ts);
  if (!ts)
    return 0;
  ts->fun = fun;
  ts->arg = arg;
  if (pthread_attr_init(&attr) != 0) {
    free(ts);
    return 0;
  }
  (void)pthread_attr_setdetachstate(&attr, PTHREAD_CREATE_DETACHED);
  (void)pthread_attr_setstacksize(&attr, stack_size); /* on failure the thread gets the default size */
#if WANT_SIGINT
  /* Block only SIGINT in worker and child-engine threads so Ctrl-C is
   * delivered to the main thread (interrupting its poll()).  Leave all other
   * signals (SIGTERM, SIGPIPE, etc.) unblocked so foreign calls and
   * subprocesses inherit the normal signal mask. */
  static pthread_once_t atfork_once = PTHREAD_ONCE_INIT;
  (void)pthread_once(&atfork_once, mhs_register_atfork);
  sigset_t sigs, old;
  sigemptyset(&sigs);
  sigaddset(&sigs, SIGINT);
  (void)pthread_sigmask(SIG_BLOCK, &sigs, &old);
#endif
  r = pthread_create(&thr, &attr, thread_main, ts);
#if WANT_SIGINT
  (void)pthread_sigmask(SIG_SETMASK, &old, 0);
#endif
  (void)pthread_attr_destroy(&attr);
  if (r != 0)
    free(ts);
  return r == 0;
}
#endif  /* WANT_THREADS */
