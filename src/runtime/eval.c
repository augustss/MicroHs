/* Copyright 2023-2026 Lennart Augustsson
 * See LICENSE file for full license.
 */
#include "mhsffi.h"  /* this includes config.h */
#include "extra.c"

#if !defined(EXTRASANITY)
#define EXTRASANITY 0           /* sanity checks that cost time, unlike SANITY */
#endif

/* Extra asserts for debugging */
#if EXTRASANITY
#if WANT_STDIO
#define XASSERT(p) do { if (!(p)) { fprintf(stderr, "XASSERT line %d: %s\n", __LINE__, #p); EXIT(1); } } while(0)
#else
#define XASSERT(p) do { if (!(p)) { FATAL("XASSERT"); } } while(0)
#endif
#else
#define XASSERT(p) ((void)0)
#endif

//#define ROUND_UP(x, d) ((((x) + (d) - 1) / (d)) * (d))

#if !defined(WANT_GMP)
#define WANT_GMP 0
#endif /* defined(WANT_GMP) */

#if !defined(WANT_IMATH) && !WANT_GMP
#define WANT_IMATH 1
#endif /* defined(WANT_MATH) */

#if WANT_GMP && WANT_IMATH
#error "Cannot have both WANT_GMP and WANT_IMATH"
#endif

#if !defined(WANT_OVERFLOW)
#define WANT_OVERFLOW 0
#endif /* defined(WANT_OVERFLOW) */

#if !defined(WANT_IO_POLL)
#define WANT_IO_POLL 0
#endif /* defined(WANT_IO_POLL) */

#if !defined(WANT_SOCKET)
#define WANT_SOCKET 0
#endif /* defined(WANT_SOCKET) */

#if !defined(BUMP_ALLOC)
#define BUMP_ALLOC 1
#endif

#if !defined(WANT_SAMPLE)
#define WANT_SAMPLE 0           /* sampling profiler for hot function nodes */
#endif /* defined(WANT_SAMPLE) */
#if WANT_SAMPLE && !WANT_STDIO
#error "WANT_SAMPLE needs WANT_STDIO"
#endif

/* Assembly evaluator (eval_asm.S): resolves HAS_ASM from WANT_ASM and build config. */
#include "eval_asm_defs.h"
#if HAS_ASM
#include <sys/mman.h>
#include <unistd.h>
#if defined(__APPLE__)
#include <libkern/OSCacheControl.h>
#include <pthread.h>
#endif
extern void * const evala_jit_helpers[];
extern char L_jit_resume[];
#define ASM_EXTERN
#else
#define ASM_EXTERN static
#endif

/* Extracting the code of a function from the graph (extract.c), for the JIT,
 * which needs the assembly evaluator, and for the sampler. */
#define WANT_EXTRACT (HAS_ASM || WANT_SAMPLE)
/* The JIT compiler (jit.c), behind the compile primitive.  Its code runs in the assembly evaluator. */
#define WANT_JIT HAS_ASM

#if !defined(WANT_ENGINES)
#define WANT_ENGINES WANT_THREADS
#endif /* defined(WANT_ENGINES) */
#if WANT_ENGINES && !WANT_THREADS
#error "WANT_ENGINES requires WANT_THREADS"
#endif
#if WANT_ENGINES
#if !defined(WANT_C11_ATOMICS)
#if !defined(__STDC_NO_ATOMICS__) && defined(__has_include)
#if __has_include(<stdatomic.h>)
#define WANT_C11_ATOMICS 1
#endif
#endif
#if !defined(WANT_C11_ATOMICS)
#define WANT_C11_ATOMICS 0
#endif
#endif
#if WANT_C11_ATOMICS
#include <stdatomic.h>
#endif
#endif
#if WANT_STDIO
#include <stdio.h>
#include <stdarg.h>
#include <locale.h>
#endif
#include <stdlib.h>
#include <limits.h>
#include <string.h>
#include <ctype.h>
#include <setjmp.h>
#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__NetBSD__) || defined(__OpenBSD__) || defined(__DragonFly__)
/* On macOS and BSDs, setjmp()/longjmp() save and restore the signal mask.
 * Child engines start with signals blocked (see thread_create()), and on macOS
 * longjmp() restores that mask process-wide, blocking SIGINT/SIGTERM.
 * None of our jumps cross a signal handler, so skip the signal mask. */
#define MHS_SETJMP(buf)      _setjmp(buf)
#define MHS_LONGJMP(buf, v)  _longjmp((buf), (v))
#else
#define MHS_SETJMP(buf)      setjmp(buf)
#define MHS_LONGJMP(buf, v)  longjmp((buf), (v))
#endif
#if WANT_MATH
#include <math.h>
#endif  /* WANT_MATH */
#if defined(__EMSCRIPTEN__)
#include "emscripten.h"
#include "jsffi.h"
#ifndef EM_ASM_PTR
#define EM_ASM_PTR(...) (void*)(uintptr_t)EM_ASM_INT(__VA_ARGS__)
#endif
#endif /* __EMSCRIPTEN__ */
#if WANT_DIR
#include <sys/stat.h>
#include <sys/types.h>
#endif  /* WANT_DIR */
#if WANT_TIME || WANT_FILE_TIME
#include <time.h>
#endif
#if !defined(RAW_MALLOC)
#if defined(MALLOC)
#define RAW_MALLOC MALLOC
#undef MALLOC
#else
#define RAW_MALLOC malloc
#endif
#endif

#if !defined(RAW_REALLOC)
#if defined(REALLOC)
#define RAW_REALLOC REALLOC
#undef REALLOC
#else
#define RAW_REALLOC realloc
#endif
#endif

#if !defined(RAW_CALLOC)
#if defined(CALLOC)
#define RAW_CALLOC CALLOC
#undef CALLOC
#else
#define RAW_CALLOC calloc
#endif
#endif

#if !defined(RAW_FREE)
#if defined(FREE)
#define RAW_FREE FREE
#undef FREE
#else
#define RAW_FREE free
#endif
#endif

static void *mhs_rt_malloc(size_t s);
static void *mhs_rt_calloc(size_t n, size_t s);
static void *mhs_rt_realloc(void *q, size_t s);
static void *mhs_rt_realloc_sz(void *q, size_t old_s, size_t new_s);
static void  mhs_rt_free_sz(void *p, size_t s);

#define MALLOC     mhs_rt_malloc
#define CALLOC     mhs_rt_calloc
#define REALLOC    mhs_rt_realloc
#define REALLOC_SZ mhs_rt_realloc_sz
#define FREE       RAW_FREE
#define FREE_SZ    mhs_rt_free_sz

#if WANT_GMP
#include <gmp.h>
#endif  /* WANT_GMP */
#if WANT_IMATH
#include "imgmp.h"
#endif  /* WANT_IMATH */
#if WANT_SIGINT
#include <signal.h>
#endif
#if WANT_IO_POLL
#include <poll.h>
#endif

extern char **environ;          /* should probably be behind some WANT_ */

#if WANT_MD5
#include "md5.h"
#endif

#if !defined(WANT_UTF8)
#define WANT_UTF8 1
#endif

#if !defined(WANT_BUF)
#define WANT_BUF 1
#endif

#if !defined(WANT_CRLF)
#define WANT_CRLF 1
#endif

#if !defined(WANT_BASE64)
#define WANT_BASE64 1
#endif

#if !defined(WANT_LZ77)
#define WANT_LZ77 1
#endif

#if !defined(WANT_LZMA)
#define WANT_LZMA 1
#endif

#if !defined(WANT_RLE)
#define WANT_RLE 1
#endif

#if !defined(WANT_BWT)
#define WANT_BWT 1
#endif

#if !defined(WANT_ENV)
#define WANT_ENV 1
#endif

#if !defined(WANT_ERRNO)
#define WANT_ERRNO 0
#else
#include "ffi_errno.c"
#endif

#if !defined(GET_EXECUTABLE_PATH)
char *get_executable_path(void) { return NULL; }
#endif

#if !defined(YIELD_EXTRA)
#define YIELD_EXTRA do {} while(0)
#endif

#if !defined(MKDIR)
#define MKDIR mkdir
#endif

#if !defined(RMDIR)
#define RMDIR rmdir
#endif

#if WANT_LZ77
size_t lz77d(uint8_t *src, size_t srclen, uint8_t **bufp);
size_t lz77c(uint8_t *src, size_t srclen, uint8_t **bufp);
#endif

const struct ffi_entry ffi_table[];
extern const int num_ffi;
#define FFI_IX(i) ((i) < num_ffi ? ffi_table[i] : xffi_table[i - num_ffi])

#if WANT_STDIO
#define THREAD_DEBUG 1
#else
#define THREAD_DEBUG 0
#endif


#define VERSION "v9.4\n"

#define PRIvalue PRIdPTR
#define PRIuvalue PRIuPTR
typedef uintptr_t heapoffs_t;   /* Heap offsets */
#define PRIheap PRIuPTR

typedef uintptr_t counter_t;    /* Statistics counter, can be smaller since overflow doesn't matter */
#define PRIcounter PRIuPTR
typedef uintptr_t bits_t;       /* One word of bits */

#if !defined(WANT_ARGS)
#define WANT_ARGS 1
#endif

#if !defined(EXIT)
#define EXIT exit
#endif

#if !defined(PRINT)
#define PRINT printf
#endif

#if !defined(PCOMMA)
#define PCOMMA "'"
#endif  /* !defined(PCOMMA) */

#if !defined(GETRAW)
int GETRAW(void) { return -1; }
#endif  /* !defined(GETRAW) */

#if !defined(HAVE_MHS_FETCH_URL)
int mhs_fetch_url(const char *url, const char *dest) { (void)url; (void)dest; return -1; }
#endif  /* !defined(HAVE_MHS_FETCH_URL) */

#if !defined(GETTIMEMICRO)
value_t GETTIMEMICRO(void) { return 0; }
#endif  /* !define(GETTIMEMICRO) */
#define GETTIMEMILLI() (GETTIMEMICRO() / 1000)

#if !defined(GETCPUTIME)
void GETCPUTIME(long *sec, long *nsec) { *sec = 0; *nsec = 0; }
#endif  /* !define(GETCPUTIME) */

#if !defined(INLINE)
#define INLINE inline
#endif  /* !define(INLINE) */

#if !defined(NOINLINE)
#if defined(__GNUC__) || defined(__clang__)
#define NOINLINE __attribute__((noinline))
#else
#define NOINLINE
#endif
#endif  /* !defined(NOINLINE) */

#if !defined(ALWAYS_INLINE)
#if defined(__GNUC__) || defined(__clang__)
#define ALWAYS_INLINE inline __attribute__((always_inline))
#else
#define ALWAYS_INLINE inline
#endif
#endif  /* !defined(ALWAYS_INLINE) */

#if !defined(UNLIKELY)
#if defined(__GNUC__) || defined(__clang__)
#define UNLIKELY(x) __builtin_expect(!!(x), 0)
#else
#define UNLIKELY(x) (x)
#endif
#endif  /* !defined(UNLIKELY) */

#if !defined(NORETURN)
/*#define NORETURN [[noreturn]]*/
#define NORETURN _Noreturn
#endif /* !defined(NORETURN) */

#if !defined(PACKED)
#if WORD_SIZE == 32
/* Avoid 64 bit alignment to keep nodes to 12 bytes */
#define PACKED __attribute__((packed, aligned(4)))
#else
#define PACKED
#endif  /* WORD_SIZE == 32 */
#endif  /* !defined(PACKED) */

/* tcc doesn't understand noreturn attribute */
#if defined(__TCC__)
#define NOTREACHED return 0
#else
#define NOTREACHED
#endif

#if !defined(SLICE)
#define SLICE 100000
#endif

NORETURN void memerr(void);

void *
mmalloc(size_t s)
{
  if (s == 0) s = 1;            /* avoid malloc() returning NULL */
  void *p = MALLOC(s);
  if (!p)
    memerr();
  return p;
}

void *
mrealloc(void *q, size_t s)
{
  if (s == 0) s = 1;            /* avoid realloc() returning NULL */
  void *p = REALLOC(q, s);
  if (!p)
    memerr();
  return p;
}

static void *
mrealloc_sz(void *q, size_t old_s, size_t new_s)
{
  if (new_s == 0) new_s = 1;    /* avoid realloc() returning NULL */
  void *p = REALLOC_SZ(q, old_s, new_s);
  if (!p)
    memerr();
  return p;
}

void *
mcalloc(size_t n, size_t s)
{
  if (n * s == 0) n = s = 1;    /* avoid calloc() returning NULL */
  void *p = CALLOC(n, s);
  if (!p)
    memerr();
  return p;
}

/*
 * Errors are split into two kinds:
 *  - FATAL: runtime internal inconsistency, or no engine yet (bad flags, no
 *    code file), or an error on an OS thread that is not an engine's evaluator.
 *    Always prints and exits the whole process.
 *  - ERR: per-engine failure (heap/stack/memory exhausted, deadlock, bad input
 *    or misuse of a primitive).  Only the engine that called it stops (in the
 *    first engine this exits the process).
 * ERR must not be called with a lock held.
 */
#if !defined(FATAL)
#if WANT_STDIO
static NORETURN NOINLINE void
mhs_fatal(const char *s)
{
  fprintf(stderr, "FATAL: %s\n", s);
  EXIT(1);
}
#if defined(__GNUC__) || defined(__clang__)
__attribute__((format(printf, 1, 2)))
#endif
static NORETURN NOINLINE void
mhs_fatal1(const char *fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
  vfprintf(stderr, fmt, ap);
  va_end(ap);
  EXIT(1);
}
#define FATAL(s)    mhs_fatal(s)
#define FATAL1(s,a) mhs_fatal1("FATAL: " s "\n", (a))
#else  /* WANT_STDIO */
#define FATAL(s)    EXIT(1)
#define FATAL1(s,a) EXIT(1)
#endif  /* WANT_STDIO */
#endif  /* !defined(FATAL) */

#if WANT_ENGINES
/* If this OS thread is running a non-glob engine, print the error with its
 * engine ID, tear down only that engine (without running finalizers), and exit
 * this OS thread.  Otherwise returns so the caller exits the whole process. */
#if WANT_STDIO
static void engine_err_child_v(const char *fmt, va_list ap);
#if defined(__GNUC__) || defined(__clang__)
__attribute__((format(printf, 1, 2)))
#endif
static void engine_err_child(const char *fmt, ...);
#else
static void engine_err_child_quiet(void);
#endif
#endif  /* WANT_ENGINES */

#if !defined(ERR)
#if WANT_STDIO
ASM_EXTERN NORETURN NOINLINE void
mhs_err(const char *s)
{
#if WANT_ENGINES
  engine_err_child("%s", s);
#endif
  fprintf(stderr, "ERR: %s\n", s);
  EXIT(1);
}
#if defined(__GNUC__) || defined(__clang__)
__attribute__((format(printf, 1, 2)))
#endif
static NORETURN NOINLINE void
mhs_err1(const char *fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
#if WANT_ENGINES
  engine_err_child_v(fmt, ap);
#endif
  fputs("ERR: ", stderr);
  vfprintf(stderr, fmt, ap);
  fputc('\n', stderr);
  va_end(ap);
  EXIT(1);
}
#if HAS_ASM
NORETURN NOINLINE void
mhs_err_baddyn(const char *s)
{
  mhs_err1("FFI unknown %s", s);
}
#endif
#define ERR(s)    mhs_err(s)
#define ERR1(s,a) mhs_err1(s, (a))
#else  /* WANT_STDIO */
#if WANT_ENGINES
static NORETURN NOINLINE void
mhs_err_quiet(void)
{
  engine_err_child_quiet();
  EXIT(1);
}
#define ERR(s)    mhs_err_quiet()
#define ERR1(s,a) mhs_err_quiet()
#else
#define ERR(s)    EXIT(1)
#define ERR1(s,a) EXIT(1)
#endif
#endif  /* WANT_STDIO */
#endif  /* !defined(ERR) */

/* Thread-local pointer to the engine this OS thread belongs to (either as its
 * evaluator while running, or as one of its FFI pool threads).  NULL on
 * external OS threads, which fall back to glob_engine. */
#if WANT_THREADS
#if defined(__STDC_VERSION__) && __STDC_VERSION__ >= 202311L
#define MHS_THREAD_LOCAL thread_local
#elif defined(__STDC_VERSION__) && __STDC_VERSION__ >= 201112L && !defined(__STDC_NO_THREADS__)
#define MHS_THREAD_LOCAL _Thread_local
#elif defined(thread_local)
#define MHS_THREAD_LOCAL thread_local
#elif defined(_MSC_VER)
#define MHS_THREAD_LOCAL __declspec(thread)
#elif defined(__GNUC__) || defined(__clang__)
#define MHS_THREAD_LOCAL __thread
#endif
#endif

#if WANT_THREADS && defined(MHS_THREAD_LOCAL)
static MHS_THREAD_LOCAL struct engine *this_engine;
static MHS_THREAD_LOCAL struct engine *eval_engine;

static INLINE struct engine *
get_this_engine(void)
{
  return this_engine;
}

static INLINE void
set_this_engine(struct engine *eng)
{
  this_engine = eng;
  eval_engine = eng;
}

/* Pool threads belong to an engine for callbacks, but are not its evaluator thread. */
static INLINE void
set_pool_engine(struct engine *eng)
{
  this_engine = eng;
  eval_engine = 0;
}

/* Non-NULL only on an engine's evaluator OS thread. */
static INLINE struct engine *
get_eval_engine(void)
{
  return eval_engine;
}
#elif WANT_THREADS
static once_flag this_engine_once = ONCE_FLAG_INIT;
static tss_t     this_engine_key;
static tss_t     eval_engine_key;
static bool      this_engine_ready = false;

static void
init_this_engine_key(void)
{
  if (tss_create(&this_engine_key, 0) != thrd_success)
    FATAL("tss_create");
  if (tss_create(&eval_engine_key, 0) != thrd_success)
    FATAL("tss_create");
  this_engine_ready = true;
}

static INLINE struct engine *
get_this_engine(void)
{
  call_once(&this_engine_once, init_this_engine_key);
  return (struct engine *)tss_get(this_engine_key);
}

static INLINE void
set_this_engine(struct engine *eng)
{
  call_once(&this_engine_once, init_this_engine_key);
  (void)tss_set(this_engine_key, eng);
  (void)tss_set(eval_engine_key, eng);
}

/* Pool threads belong to an engine for callbacks, but are not its evaluator thread. */
static INLINE void
set_pool_engine(struct engine *eng)
{
  call_once(&this_engine_once, init_this_engine_key);
  (void)tss_set(this_engine_key, eng);
  (void)tss_set(eval_engine_key, 0);
}

/* Non-NULL only on an engine's evaluator OS thread; avoids call_once on malloc/free. */
static INLINE struct engine *
get_eval_engine(void)
{
  return this_engine_ready ? (struct engine *)tss_get(eval_engine_key) : 0;
}
#else  /* WANT_THREADS */
static struct engine *this_engine;

static INLINE struct engine *
get_this_engine(void)
{
  return this_engine;
}

static INLINE void
set_this_engine(struct engine *eng)
{
  this_engine = eng;
}

static INLINE struct engine *
get_eval_engine(void)
{
  return this_engine;
}
#endif  /* WANT_THREADS */

#if !defined(TMPNAME)
/* This is a really bad implementation, since it doesn't check for anything. */
char* TMPNAME(const char* pre, const char* suf) {
  ERR("no TMPNAME");
}
#endif

#if !defined(FFS)
/* This is pretty bad, could use deBruijn multiplication instead. */
int
FFS(bits_t x)
{
  int i;
  if (!x)
    return 0;
  for(i = 1; !(x & 1); x >>= 1, i++)
    ;
  return i;
}
#endif  /* !defined(FFS) */

/***** popcount *****/
#if defined(__has_builtin)

#if UINTPTR_MAX == ULONG_MAX && __has_builtin(__builtin_popcountl)
#define BUILTIN_POPCOUNT __builtin_popcountl
#elif UINTPTR_MAX == ULLONG_MAX && __has_builtin(__builtin_popcountll)
#define BUILTIN_POPCOUNT __builtin_popcountll
#elif UINTPTR_MAX == UINT_MAX && __has_builtin(__builtin_popcount)
#define BUILTIN_POPCOUNT __builtin_popcount
#endif

#if ULLONG_MAX == UINT64_MAX && __has_builtin(__builtin_popcountll)
#define BUILTIN_POPCOUNT64 __builtin_popcountll
#elif ULONG_MAX == UINT64_MAX && __has_builtin(__builtin_popcountl)
#define BUILTIN_POPCOUNT64 __builtin_popcountl
#endif

/* If there are compiler intrinsics to detect overflow, do so */
#if __has_builtin(__builtin_add_overflow) && WANT_OVERFLOW
#define ADD_OVERFLOW(T, r, a, b, ovf) do { T vr; if (__builtin_add_overflow((T)(a), (T)(b), &(vr))) ovf(exn_overflow); (r) = vr; } while(0)
#endif
#if __has_builtin(__builtin_sub_overflow) && WANT_OVERFLOW
#define SUB_OVERFLOW(T, r, a, b, ovf) do { T vr; if (__builtin_sub_overflow((T)(a), (T)(b), &(vr))) ovf(exn_overflow); (r) = vr; } while(0)
#endif
#if __has_builtin(__builtin_mul_overflow) && WANT_OVERFLOW
#define MUL_OVERFLOW(T, r, a, b, ovf) do { T vr; if (__builtin_mul_overflow((T)(a), (T)(b), &(vr))) ovf(exn_overflow); (r) = vr; } while(0)
#endif

#endif

/* If we can't detect overflow, just ignore it. */
#if !defined(ADD_OVERFLOW)
#define ADD_OVERFLOW(T, r, a, b, ovf) ((r) = (a) + (b))
#endif
#if !defined(SUB_OVERFLOW)
#define SUB_OVERFLOW(T, r, a, b, ovf) ((r) = (a) - (b))
#endif
#if !defined(MUL_OVERFLOW)
#define MUL_OVERFLOW(T, r, a, b, ovf) ((r) = (a) * (b))
#endif


#if !defined(POPCOUNT)
uvalue_t POPCOUNT(uvalue_t x) {
#if defined(BUILTIN_POPCOUNT)
  return BUILTIN_POPCOUNT(x);
#else   /* !defined(BUILTIN_POPCOUNT) */
  uvalue_t count = 0;
  while (x) {
    x = x & (x - 1); // clear lowest 1 bit
    count++;
  }
  return count;
#endif   /* !defined(BUILTIN_POPCOUNT) */
}
#endif  /* !defined(POPCOUNT) */

#if !defined(POPCOUNT64)
uvalue_t POPCOUNT64(uint64_t x) {
#if defined(BUILTIN_POPCOUNT64)
  return BUILTIN_POPCOUNT64(x);
#else   /* !defined(BUILTIN_POPCOUNT64) */
  uvalue_t count = 0;
  while (x) {
    x = x & (x - 1); // clear lowest 1 bit
    count++;
  }
  return count;
#endif   /* !defined(BUILTIN_POPCOUNT64) */
}
#endif  /* !defined(POPCOUNT64) */
/***** end popcount *****/

/***** clz *****/
#if defined(__has_builtin)

#if UINTPTR_MAX == ULONG_MAX && __has_builtin(__builtin_clzl)
#define BUILTIN_CLZ __builtin_clzl
#elif UINTPTR_MAX == ULLONG_MAX && __has_builtin(__builtin_clzll)
#define BUILTIN_CLZ __builtin_clzll
#elif UINTPTR_MAX == UINT_MAX && __has_builtin(__builtin_clz)
#define BUILTIN_CLZ __builtin_clz
#endif

#if ULLONG_MAX == UINT64_MAX && __has_builtin(__builtin_clzll)
#define BUILTIN_CLZ64 __builtin_clzll
#elif ULONG_MAX == UINT64_MAX && __has_builtin(__builtin_clzl)
#define BUILTIN_CLZ64 __builtin_clzl
#endif

#endif


#if !defined(CLZ)
uvalue_t CLZ(uvalue_t x) {
#if defined(BUILTIN_CLZ)
  if (x == 0) return WORD_SIZE;
  return BUILTIN_CLZ(x);
#else   /* defined(BUILTIN_CLZ) */
  value_t count = WORD_SIZE;
  while (x) {
    x = x >> 1;
    count--;
  }
  return count;
#endif  /* defined(BUILTIN_CLZ) */
}
#endif  /* !defined(CLZ) */

#if !defined(CLZ64)
uvalue_t CLZ64(uint64_t x) {
#if defined(BUILTIN_CLZ64)
  if (x == 0) return 64;
  return BUILTIN_CLZ64(x);
#else   /* defined(BUILTIN_CLZ64) */
  value_t count = 64;
  while (x) {
    x = x >> 1;
    count--;
  }
  return count;
#endif  /* defined(BUILTIN_CLZ64) */
}
#endif  /* !defined(CLZ64) */
/***** end clz *****/

/***** ctz *****/
#if defined(__has_builtin)

#if UINTPTR_MAX == ULONG_MAX && __has_builtin(__builtin_ctzl)
#define BUILTIN_CTZ __builtin_ctzl
#elif UINTPTR_MAX == ULLONG_MAX && __has_builtin(__builtin_ctzll)
#define BUILTIN_CTZ __builtin_ctzll
#elif UINTPTR_MAX == UINT_MAX && __has_builtin(__builtin_ctz)
#define BUILTIN_CTZ __builtin_ctz
#endif

#if ULLONG_MAX == UINT64_MAX && __has_builtin(__builtin_ctzll)
#define BUILTIN_CTZ64 __builtin_ctzll
#elif ULONG_MAX == UINT64_MAX && __has_builtin(__builtin_ctzl)
#define BUILTIN_CTZ64 __builtin_ctzl
#endif

#endif  /* defined(__has_builtin) */


#if !defined(CTZ)
uvalue_t CTZ(uvalue_t x) {
  if (x == 0) return WORD_SIZE;
#if defined(BUILTIN_CTZ)
  return BUILTIN_CTZ(x);
#else  /* defined(BUILTIN_CTZ) */
  uvalue_t count = 0;
  while ((x & 1) == 0) {
    x = x >> 1;
    count += 1;
  }
  return count;
#endif  /* defined(BUILTIN_CTZ) */
}
#endif  /* !defined(CTZ) */

#if !defined(CTZ64)
uvalue_t CTZ64(uint64_t x) {
  if (x == 0) return 64;
#if defined(BUILTIN_CTZ64)
  return BUILTIN_CTZ64(x);
#else  /* defined(BUILTIN_CTZ64) */
  uvalue_t count = 0;
  while ((x & 1) == 0) {
    x = x >> 1;
    count++;
  }
  return count;
#endif  /* defined(BUILTIN_CTZ64) */
}
#endif  /* !defined(CTZ) */

/***** end ctz *****/

#if !defined(COUNT)
#define COUNT(n) ++(n)
#endif

value_t
iswindows(void)
{
#if defined(ISWINDOWS)
  return 1;
#else
  return 0;
#endif
}

/* Was the runtime compiled with MinGW (rather than, e.g., cl)? */
value_t
ismingw(void)
{
#if defined(__MINGW32__)
  return 1;
#else
  return 0;
#endif
}

value_t
ismacos(void)
{
#if defined(ISMACOS)
  return 1;
#else
  return 0;
#endif
}

value_t
islinux(void)
{
#if defined(ISLINUX)
  return 1;
#else
  return 0;
#endif
}

value_t
wantOverflow(void)
{
  return WANT_OVERFLOW;
}

/***************************************/

/* Keep permanent nodes for LOW_INT <= i < HIGH_INT */
#define LOW_INT (-10)
#define HIGH_INT 256

#if !defined(HEAP_CELLS)
#define HEAP_CELLS 50000000
#endif

#if !defined(STACK_SIZE)
#define STACK_SIZE 300000
#endif

/***************************************/

/* All node tags for nodes with a payload.
 * WARNING: Tags D_NONE..T_ZTOD (0..180) MUST be kept in sync with
 * eval_asm_defs_<arch>.h (rebuild with `make gen-asm-defs`) and eval_arm64.S /
 * eval_x86_64.S (jump table order and tag values). */

enum node_tag { D_NONE,
                X_AP,           /* if we need to indicate an AP node */

                /* NODEPTR with a "virtual" pointer, and special tags */
                D_IND,          /* indirection, pointer payload */
                /* Tags with a payload */
                D_INT, D_INT64, D_DBL, D_FLT32, D_PTR, D_FUNPTR, D_FORPTR,
                D_ARR, D_THID, D_MVAR, D_WEAK,
                D_IO_CCALL,
                D_BADDYN, D_TICK, D_JIT,

                /* Tags with extra info */
                V_CONSTR, V_TAG, V_CASED, V_LOOKD, V_CASES, V_LOOKS,

                T_FIRST_REAL_TAG,
                /* NODEPTR with a "virtual" pointer, and regular tags */
                /* Regular tags */
                T_S, T_K, T_I, T_B, T_C,
                T_A, T_Y, T_SS, T_BB, T_CC, T_P, T_R, T_O, T_U, T_Z,
                T_K2, T_CCB,
                T_ADD, T_SUB, T_MUL, T_QUOT, T_REM, T_SUBR,
                T_UADD, T_USUB, T_UMUL, T_UQUOT, T_UREM, T_USUBR,
                T_AND, T_OR, T_XOR, T_SHL, T_SHR, T_ASHR,
                T_EQ, T_NE, T_LT, T_LE, T_GT, T_GE, T_ULT, T_ULE, T_UGT, T_UGE, T_ICMP, T_UCMP,
                T_NEG, T_UNEG, T_INV, T_POPCOUNT, T_CLZ, T_CTZ,
                T_SEQ, T_IO_BIND, T_IO_THEN, T_IO_RETURN,
                T_BSEQ, T_BSNE, T_BSLT, T_BSLE, T_BSGT, T_BSGE, T_BSCMP,
                T_ADD64, T_SUB64, T_MUL64, T_QUOT64, T_REM64, T_SUBR64, T_NEG64,
                T_UADD64, T_USUB64, T_UMUL64, T_UQUOT64, T_UREM64, T_USUBR64, T_UNEG64,
                T_AND64, T_OR64, T_XOR64, T_INV64, T_SHL64, T_SHR64, T_ASHR64,
                T_POPCOUNT64, T_CLZ64, T_CTZ64,
                T_EQ64, T_NE64, T_LT64, T_LE64, T_GT64, T_GE64, T_ULT64, T_ULE64, T_UGT64, T_UGE64, T_ICMP64, T_UCMP64,
                T_FADD, T_FSUB, T_FMUL, T_FDIV, T_FNEG, T_FEQ, T_FNE, T_FLT, T_FLE, T_FGT, T_FGE,
                T_DADD, T_DSUB, T_DMUL, T_DDIV, T_DNEG, T_DEQ, T_DNE, T_DLT, T_DLE, T_DGT, T_DGE,
                T_BSAPPEND, T_BSAPPENDDOT,
                T_ZADD, T_ZSUB, T_ZMUL, T_ZSUBR,
                T_ZQUOT, T_ZREM, T_ZDIV, T_ZMOD, T_ZQUOTREM, T_ZDIVMOD, T_ZGCD,
                T_ZAND, T_ZOR, T_ZXOR,
                T_ZEQ, T_ZNE, T_ZLT, T_ZLE, T_ZGT, T_ZGE, T_ZCMP,
                T_ZSHL, T_ZSHR, T_ZTSTBIT,
                T_ZNEG, T_ZABS, T_ZPOPCOUNT, T_ZLOG2,
                T_ZTOI, T_ZTOI64, T_ZTOF, T_ZTOD,
                T_ITOI64, T_I64TOI, T_UTOU64, T_U64TOU,
                T_FPADD, T_FP2P, T_FPNEW, T_FPFIN,
                T_FP2BS, T_BS2FP,
                T_TOPTR, T_TOINT, T_TODBL, T_TOFLT, T_TOFUNPTR,
                T_FROMDBL, T_FROMFLT,
                T_BININT2, T_BININT1, T_UNINT1,
                T_BININT64_2, T_BININT64_1, T_UNINT64_1,
                T_BINFLT2, T_BINFLT1, T_UNFLT1,
                T_BINDBL2, T_BINDBL1, T_UNDBL1,
                T_BINBS2, T_BINBS1,
                T_BINZ2, T_BINZ1, T_UNZ1,
                T_ITOZ, T_UTOZ, T_I64TOZ, T_U64TOZ, T_FTOZ, T_DTOZ,
                T_ISINT,
                T_ITOF, T_I64TOF, T_U64TOF, T_FTOI, T_FTOI64, T_UTOF,
                T_FTRUNC, T_FFLOOR, T_FCEIL, T_FRINT,
                T_ITOD, T_I64TOD, T_U64TOD, T_DTOI, T_DTOI64, T_UTOD,
                T_DTRUNC, T_DFLOOR, T_DCEIL, T_DRINT,
                T_FTOD, T_DTOF,
                T_ARR_ALLOC, T_ARR_COPY, T_ARR_SIZE, T_ARR_READ, T_ARR_WRITE, T_ARR_TRUNC, T_ARR_EQ,
                T_RAISE, T_RNF,
                T_IO_SERIALIZE, T_IO_DESERIALIZE,
                T_IO_GETARGREF,
                T_IO_PERFORMIO, T_IO_ATOMIC, T_IO_PRINT, T_CATCH, T_CATCHR,
                T_IO_GC, T_IO_STATS,
                T_IO_LAZYBIND, T_IO_STRICT, T_IO_LAZYBINDST,
                T_IO_FORK, T_IO_THID, T_THNUM, T_IO_THROWTO, T_IO_YIELD,
                T_IO_NEWMVAR,
                T_IO_TAKEMVAR, T_IO_PUTMVAR, T_IO_READMVAR,
                T_IO_JSAWAIT,
                T_IO_TRYTAKEMVAR, T_IO_TRYPUTMVAR, T_IO_TRYREADMVAR,
                T_IO_THREADDELAY, T_IO_THREADSTATUS,
                T_IO_GETMASKINGSTATE, T_IO_SETMASKINGSTATE,
                T_PACKCSTRING, T_PACKCSTRINGLEN,
                T_BSUNPACK, T_BSREPLICATE, T_BSLENGTH, T_BSSUBSTR, T_BSINDEX,
                T_BSNEW, T_BSREAD, T_BSWRITE, T_BSFREEZE, T_BSAPPBYTE, T_BSAPPCHAR, 
                T_BSFROMUTF8, T_BSHEADUTF8, T_BSTAILUTF8,
                T_UTF8LENGTH, T_UTF8OFFSET, T_UTF8OFFSETEND, T_UTF8OFFSETFROM, T_UTF8OFFSETENDBEFORE,
                T_UTF8DECODE, T_UTF8DECODEEND,
                T_UTF8REVERSE, T_UTF8SKIPSPACE, T_UTF8SKIPNONSPACE, T_UTF8TRIMSPACEEND,
                T_BSFIND, T_BSRFIND, T_BSASCIICASE, T_BSISASCII, T_BSCONCAT,
                T_BSGRAB, T_BSGRABLEN,
                T_SPNEW, T_SPDEREF, T_SPFREE,
                T_WKNEWFIN, T_WKNEW, T_WKDEREF, T_WKFINAL,
                T_IO_PP,           /* for debugging */
                T_NODEADDR, T_IO_RTSINFO, /* for reading the graph, see rts_info */
                T_IO_STDIN, T_IO_STDOUT, T_IO_STDERR,
                T_IO_WAITRDFD, T_IO_WAITWRFD,
                T_IO_MKJIT, T_IO_JITHELPERS, T_IO_NUMTAGS,
                T_IO_MKJITSTUB, T_IO_SETJITREF, T_IO_FFINODE, T_IO_PTRTONODE,
                T_COMPILE,
                T_IO_ENGINEID, T_IO_NEWENGINE, T_IO_SENDENGINE, T_IO_MAILBOX, T_IO_STDMVAR,
                T_FPFINENV, T_FPFINALIZE, T_IO_TOUCH, T_IO_GETCONTENTS,
                T_BS_READ, T_BS_WRITE,
                T_LAST_TAG,
                T_XXX = 0x7fffffff
};

/* Element kinds for BS.read / BS.write; must match lib/Mhs/MutUArr.hs. */
enum bs_elem_kind {
  BSK_WORD8  = 0,
  BSK_WORD16 = 1,
  BSK_WORD32 = 2,
  BSK_INT8   = 3,
  BSK_INT16  = 4,
  BSK_INT32  = 5,
  BSK_WORD   = 6,
  BSK_INT64  = 7,
  BSK_FLT32  = 8,
  BSK_DBL    = 9,
  BSK_PTR    = 10,
  BSK_FUNPTR = 11,
};

/* Most entries are initialized from the primops table. */
static const char* tag_names [T_LAST_TAG+1] =
  { [D_NONE] = "NONE", [X_AP] = "AP", [D_IND] = "IND",
    [D_INT] = "INT", [D_INT64] = "INT64", [D_DBL] = "DBL", [D_FLT32] = "FLT32", [D_PTR] = "PTR",
    [D_FUNPTR] = "FUNPTR", [D_FORPTR] = "FORPTR", [D_ARR] = "ARR", [D_THID] = "THID", [D_MVAR] = "MVAR", [D_WEAK] = "WEAK",
    [D_IO_CCALL] = "IO.ccall", [D_BADDYN] = "BADDYN", [D_TICK] = "TICK", [D_JIT] = "JIT",
    [V_CONSTR] = "C_", [V_TAG] = "TAG", [V_CASED] = "D_", [V_LOOKD] = "L_", [V_CASES] = "E_", [V_LOOKS] = "M_",
  };
#define TAGNAME(t) tag_names[t]
/* The arity of each tag, from primops[], see arity_virt. */
static uint8_t tag_arity[T_LAST_TAG+1];

/***************************************/

/*
 * A NODEPTR is a basically a pointer to a struct node.
 * But to save memory references, we never point to a constant
 * node that is just a tag, instead we encode the tag straight in
 * the NODEPTR.
 * A struct node is always at least 4 byte aligned, so the two lower
 * bits of a real pointer are always 0.
 * A NODEPTR always has an LSB=0.
 * ...pppp00         real pointer = ...pppp00
 * ...tttt10         tag = ...tttt, basically a node_tag
 */

/*
 * For a node (i.e., two NODEPTR) the low bits (and value) of the FUN part
 * decide what kind of node it is:
 * xxx0  yyyy        AP node, xxx0 and yyyy are NODEPTRs
 * xx11  yyyy        <= MK_DATA_TAG(D_JIT): node with payload (IND, INT, DBL, ..., JIT),
 *                   xx = D_IND..D_JIT, yyyy is the payload
 * xxx1  yyyy        >  MK_DATA_TAG(D_JIT): compact 1-cell C_0_2 / C_1_2 constructor
 *                   (ufun = e0 | 1, uarg = e1 | k, k in {0, 1}); see is_COMPACT2_fun()
 */

/*
 * For a NODEPTR we have
 * ppppppppp00        ppppppppp00 is a real pointer
 * nnnkkkttt10        ttt 11 bits is a node_tag, kkk 11 bits, nnn 8 bits
 *   when ttt=
 *     V_CONSTR       kkk = constructor number, nnn = number of constructor arguments
 *     V_CASED        nnnkkk = index in the table of case arities, see below
 *     V_CASES        as above
 *     V_LOOKD        kkk = number of arms, nnn unused
 *     V_LOOKS        as V_CASES
 *     otherwise      kkk, nnn unused
 * 
 */
typedef uintptr_t tag_t;
typedef union NodePtr {
  tag_t          node_bits;
  struct node   *node_ptr;
  union NodePtr *node_pptr;      /* only used during GC for values on the stack */
} NODEPTR;

const NODEPTR NIL_NODEPTR = { 0 };

/* To fit in a word we should have
 * PTR_TAG_BITS + PTR_TAG_TAG_BITS + PTR_TAG_NCON_BITS + PTR_TAG_NARG_BITS <= size_in_bits(tag_t)
 * We make them add to 32.
 * WARNING: Keep pointer tag bit widths/values in sync with eval_asm_defs_<arch>.h
 * (rebuild with `make gen-asm-defs`).
 */
#define PTR_TAG_BITS 2                                   /* number of reserved tag bits in every pointer */
#define PTR_TAG_MASK ((1 << PTR_TAG_BITS) - 1)           /* 0x3 */
#define PTR_TAG_PTR  0
#define PTR_TAG_TAG  2
#define PTR_TAG_DATA 3
#define PTR_AP_MASK  1
#define PTR_AP_AP    0
#define PTR_TAG_TAG_BITS 11     /* max number of bits in a enum node_tag */
#define PTR_TAG_TAG_MASK ((1 << PTR_TAG_TAG_BITS) - 1)   /* 0x7ff */
#define PTR_TAG_NCON_BITS 11    /* max number of constructors/case-arms */
#define PTR_TAG_NCON_MASK ((1 << PTR_TAG_NCON_BITS) - 1) /* 0x7ff */
#define PTR_TAG_NARG_BITS 8     /* max number of constructor arguments */
#define PTR_TAG_NARG_MASK ((1 << PTR_TAG_NARG_BITS) - 1) /* 0xff */

#define MK_TAG(t) (((tag_t)(t) << PTR_TAG_BITS) | PTR_TAG_TAG)
#define MK_DATA_TAG(t) (((tag_t)(t) << PTR_TAG_BITS) | PTR_TAG_DATA)
/* Encode the CASEx/LOOKx/CON/ARM as above */
#define MK_CASE(t, m) MK_TAG(((tag_t)(m) << PTR_TAG_TAG_BITS) | (t))
#define MK_CON(t, k, n) MK_CASE(t, ((tag_t)(n) << PTR_TAG_NCON_BITS) | (k))

/* is it NIL_NODEPTR? */
static INLINE bool
is_NIL(NODEPTR n)
{
  return n.node_bits == 0;
}

/* Is the NODEPTR a virtual pointer, i.e., an encoded tag?
 * Every NODEPTR has LSB=0 (...00 real pointer, ...10 virtual), so
 * testing PTR_TAG_TAG alone is sufficient.
 */
static ALWAYS_INLINE bool
is_VIRT(NODEPTR n)
{
  XASSERT((n.node_bits & PTR_AP_MASK) == 0);
  return (n.node_bits & PTR_TAG_TAG) != 0;
}

/* If the NODEPTR is a real pointer, return it. */
static INLINE struct node*
get_node_ptr(NODEPTR n)
{
  if (!is_VIRT(n))
    return n.node_ptr;
  else
    return NULL;
}

/* For a FUN part of a struct node */
static INLINE bool
is_AP(NODEPTR n)
{
  return (n.node_bits & PTR_AP_MASK) == PTR_AP_AP;
}

#if EXTRASANITY
/* For a FUN part of a struct node */
static INLINE bool
is_DATA(NODEPTR n)
{
  return (n.node_bits & PTR_TAG_MASK) == PTR_TAG_DATA;
}
#endif

/* For a non-AP FUN part of a struct node (i.e., is_DATA(n) is true) */
static ALWAYS_INLINE enum node_tag
get_DATA_TAG(NODEPTR n)
{
  XASSERT(is_DATA(n));
  return (enum node_tag)(n.node_bits >> PTR_TAG_BITS);
}

static INLINE NODEPTR
mk_TAG(enum node_tag t)
{
  NODEPTR n;
  n.node_bits = MK_TAG(t);
  return n;
}

static INLINE NODEPTR
mk_DATA_TAG(enum node_tag t)
{
  NODEPTR n;
  n.node_bits = MK_DATA_TAG(t);
  return n;
}

static INLINE NODEPTR
mk_CASE(enum node_tag t, int num_constr)
{
  NODEPTR n;
  n.node_bits = MK_CASE(t, num_constr);
  return n;
}

/* t is V_CONSTR, k is the constructor number, n the number of arguments */
static INLINE NODEPTR
mk_CON(enum node_tag t, int constr_no, int num_arg)
{
  NODEPTR n;
  n.node_bits = MK_CON(t, constr_no, num_arg);
  return n;
}

/* The tag of a virtual NODEPTR (without the extra info) */
static INLINE enum node_tag
get_VIRT_TAG(NODEPTR n)
{
  return (enum node_tag)((n.node_bits >> PTR_TAG_BITS) & PTR_TAG_TAG_MASK);
}

static INLINE bool
eq_NODEPTR(NODEPTR p, NODEPTR q)
{
  return p.node_ptr == q.node_ptr;
}

/***************************************/


struct ioarray;
struct bytestring;
struct forptr;
struct mthread;
struct mvar;
struct weak_ptr;
struct jit_desc;

/* WARNING: Keep struct node size and ufun/uarg offsets in sync with eval_asm_defs_<arch>.h
 * (rebuild with `make gen-asm-defs`). */
typedef struct PACKED node {
  NODEPTR            ufun;
  union {
    NODEPTR          uuarg;
    NODEPTR          uuind;
    value_t          uuvalue;
#if WANT_FLOAT32
    flt32_t          uuflt32value;
    uint32_t         uuint32value;
#endif  /* WANT_FLOAT32 */
#if WANT_FLOAT64
    flt64_t          uuflt64value;
#endif  /* WANT_FLOAT32 */
#if WANT_INT64
    int64_t          uuint64value;
#endif  /* WANT_INT64 */
    const char      *uucstring;
    void            *uuptr;
    HsFunPtr         uufunptr;
    struct ioarray  *uuarray;
    struct forptr   *uuforptr;      /* foreign pointers and byte arrays */
    struct mthread  *uuthread;
    struct mvar     *uumvar;
    struct weak_ptr *uuweak;
    struct jit_desc *uujit;
  } uarg;
} node;

#if 0
/* If the NODEPTR points to an application, return the FUN */
static INLINE NODEPTR
get_FUN(NODEPTR n)
{
  struct node *p = get_node_ptr(n);
  if (p) {
    NODEPTR q = p->ufun;
    if ((q.node_bits & PTR_AP_MASK) == PTR_AP_AP)
      return q;
  }
  return NIL_NODEPTR;
}
#endif

#if !HAS_ASM
/* Is the non-NIL NODEPTR a data node with tag t? */
static ALWAYS_INLINE bool
is_DATA_NODE(NODEPTR n, enum node_tag t)
{
  XASSERT(!is_NIL(n));
  return !is_VIRT(n) && n.node_ptr->ufun.node_bits == MK_DATA_TAG(t);
}
#endif

/* If the NODEPTR points to an indirection, return it */
static INLINE NODEPTR
get_IND(NODEPTR n)
{
  struct node *p = get_node_ptr(n);
  if (p && p->ufun.node_bits == MK_DATA_TAG(D_IND))
    return p->uarg.uuind;
  return NIL_NODEPTR;
}

static ALWAYS_INLINE void
set_IND(NODEPTR n, NODEPTR t)
{
#if EXTRASANITY
  struct node *p = get_node_ptr(n);
  if (!p)
    FATAL("set_IND");
#else
  struct node *p = n.node_ptr;
#endif
  p->ufun = mk_DATA_TAG(D_IND);
  p->uarg.uuind = t;
}

/* Set the tag of a data node, n is a real pointer */
static ALWAYS_INLINE void
set_DATA_TAG(NODEPTR n, enum node_tag t)
{
  XASSERT(get_node_ptr(n) != NULL);
  n.node_ptr->ufun = mk_DATA_TAG(t);
}

/*
 * Compact 1-cell representation for saturated C_0_2 and C_1_2 constructors.
 *
 * Rationale:
 *   Normally a saturated 2-argument constructor occupies two heap cells:
 *     AP (AP C_k_2 e0) e1
 *   The two most common 2-argument constructors in Haskell are C_0_2 (pairs
 *   (,) and 2-field single-constructor types) and C_1_2 (list cons (:)), which
 *   account for a large fraction of all live heap cells.  Packing saturated
 *   C_0_2 and C_1_2 into a single cell halves their memory footprint (typically
 *   cutting peak live cells by ~25-35% and reducing GC/allocation time).
 *
 * Bit layout and disjointness:
 *   Every ordinary NODEPTR (e0, e1) has LSB=0 (...00 for a real heap pointer,
 *   ...10 for a virtual tag).  In a cell's ufun slot:
 *     - (ufun & 1) == 0                        -> ordinary AP node
 *     - (ufun & 1) == 1 && ufun <= MK_DATA_TAG(D_JIT) -> D_* payload node
 *     - (ufun & 1) == 1 && ufun >  MK_DATA_TAG(D_JIT) -> compact C_0_2 / C_1_2:
 *         ufun = e0 | 1   (real ptrs end in ...01; virtual tags >= V_CONSTR > D_JIT
 *                          end in ...11 with value > MK_DATA_TAG(D_JIT))
 *         uarg = e1 | k   (k = 0 for C_0_2, k = 1 for C_1_2)
 *   This relies on D_JIT being the highest D_* payload tag and all virtual tags
 *   having enum value > D_JIT (and real heap pointers having address > MK_DATA_TAG(D_JIT)).
 *
 * Scope and invariants:
 *   - Only *saturated* C_0_2 and C_1_2 use this encoding.  Partially applied
 *     C_0_2, C_1_2, (C_0_2 e0), and (C_1_2 e0) remain ordinary V_CONSTR / AP
 *     nodes, and compact in-place once the 2nd argument is supplied (in evali,
 *     eval_arm64.S, eval_x86_64.S); the JIT also constructs and unpacks compact
 *     cells directly (jit.c, jit_arm64.c, jit_x86_64.c).
 *   - Because bit 0 of ufun and uarg carries the compact marker / constructor
 *     tag, GC mark() must preserve (np->node_bits & 1) when short-circuiting
 *     indirections in place.
 *   - Code inspecting FUN(n) must NOT assume !is_AP(f) implies a D_* tag:
 *     either compare against MK_DATA_TAG(D_...) directly or check is_COMPACT2_fun(f)
 *     / get_XTAG(n).
 *   - Serialization, deserialization, and Mhs.Extract treat compact cells as
 *     equivalent to AP (AP C_k_2 e0) e1.
 */
static ALWAYS_INLINE bool
is_COMPACT2_fun(NODEPTR f)
{
  return (f.node_bits & PTR_AP_MASK) != 0 && f.node_bits > MK_DATA_TAG(D_JIT);
}

static ALWAYS_INLINE bool
is_COMPACT2(NODEPTR n)
{
  return !is_VIRT(n) && is_COMPACT2_fun(n.node_ptr->ufun);
}

static ALWAYS_INLINE NODEPTR
compact2_e0(NODEPTR n)
{
  NODEPTR r;
  r.node_bits = n.node_ptr->ufun.node_bits & ~(tag_t)1;
  return r;
}

static ALWAYS_INLINE NODEPTR
compact2_e1(NODEPTR n)
{
  NODEPTR r;
  r.node_bits = n.node_ptr->uarg.uuarg.node_bits & ~(tag_t)1;
  return r;
}

static ALWAYS_INLINE int
compact2_tag(NODEPTR n)
{
  return (int)(n.node_ptr->uarg.uuarg.node_bits & 1);
}

static ALWAYS_INLINE void
set_COMPACT2(NODEPTR n, int k, NODEPTR e0, NODEPTR e1)
{
  XASSERT((k & ~1) == 0);
  XASSERT((e0.node_bits & 1) == 0 && (e1.node_bits & 1) == 0);
  n.node_ptr->ufun.node_bits = e0.node_bits | 1;
  n.node_ptr->uarg.uuarg.node_bits = e1.node_bits | (tag_t)k;
}

/*
 * The tag of any NODEPTR (this is what GETTAG used to be):
 *  - virtual pointer: the encoded tag (T_xxx or V_xxx)
 *  - real pointer to an application: X_AP
 *  - real pointer to a compact C_0_2/C_1_2 cell: V_CONSTR
 *  - real pointer to a data node: the D_xxx tag (including D_IND)
 */
static INLINE enum node_tag
get_XTAG(NODEPTR n)
{
  if (is_VIRT(n))
    return get_VIRT_TAG(n);
  NODEPTR f = n.node_ptr->ufun;
  if (is_AP(f))
    return X_AP;
  if (f.node_bits > MK_DATA_TAG(D_JIT))
    return V_CONSTR;
  return get_DATA_TAG(f);
}

/* Number of arms of a virtual V_LOOKD */
static ALWAYS_INLINE int
get_CASE_size(NODEPTR n)
{
  XASSERT(is_VIRT(n));
  tag_t t = n.node_bits >> PTR_TAG_BITS;
  return (t >> PTR_TAG_TAG_BITS) & PTR_TAG_NCON_MASK;
}

/*
 * Case arities.
 * A dense case, D_a0_..._a{m-1}, has m arms, and the arm for constructor k
 * takes ak arguments, the fields of the constructor.  A sparse case,
 * E_k1_n1_..._km_nm, has m arms, and arm j is for constructor kj, which has
 * nj fields; the kj are increasing.  The interpreter uses m, and the
 * constructor numbers of a sparse case, but the arities are only needed to
 * turn the graph back into code, since they cannot be read back from the arms.
 * They are kept in a table, and a V_CASED or V_CASES holds an index into it.
 * Equal entries are shared, and the entries are never freed.
 * WARNING: Keep struct case_arity layout in sync with eval_asm_defs_<arch>.h
 * (rebuild with `make gen-asm-defs`).
 */
struct case_arity {
  uint16_t m;                   /* number of arms */
  uint8_t *arities;             /* arities[j] is the number of fields of the constructor of arm j */
  uint16_t *tags;               /* sparse: tags[j] is the constructor number of arm j; dense: NULL */
};

#define PTR_TAG_CASED_BITS (PTR_TAG_NCON_BITS + PTR_TAG_NARG_BITS)  /* bits for the table index */
#define MAX_CASE_ARITIES ((uint32_t)1 << PTR_TAG_CASED_BITS)

/* The index in the table of a virtual V_CASED, V_CASES, or V_LOOKS */
static ALWAYS_INLINE uint32_t
get_case_index(NODEPTR n)
{
  XASSERT(is_VIRT(n));
  tag_t t = n.node_bits >> PTR_TAG_BITS;
  return (t >> PTR_TAG_TAG_BITS) & (MAX_CASE_ARITIES - 1);
}

/* Constructor number and number of arguments of a virtual V_CONSTR */
static ALWAYS_INLINE void
get_CON_info(NODEPTR n, int *kp, int *np)
{
  XASSERT(is_VIRT(n));
  tag_t t = n.node_bits >> PTR_TAG_BITS;
  *kp = (t >> PTR_TAG_TAG_BITS) & PTR_TAG_NCON_MASK;
  *np = (t >> (PTR_TAG_TAG_BITS + PTR_TAG_NCON_BITS)) & PTR_TAG_NARG_MASK;
}

static INLINE void
mk_AP(NODEPTR n, NODEPTR fun, NODEPTR arg)
{
  n.node_ptr->ufun = fun;
  n.node_ptr->uarg.uuarg = arg;
}

#define HEAPREF(i) &eng->cells[(i)]
#define NPTR(n) ((n).node_ptr)
#define GETVALUE(p) NPTR(p)->uarg.uuvalue
#define GETINT64VALUE(p) NPTR(p)->uarg.uuint64value
#define GETINT32VALUE(p) NPTR(p)->uarg.uuint32value
#define GETFLTVALUE(p) NPTR(p)->uarg.uuflt32value
#define GETDBLVALUE(p) NPTR(p)->uarg.uuflt64value
#define SETVALUE(p,v) NPTR(p)->uarg.uuvalue = v
#define SETINT64VALUE(p,v) NPTR(p)->uarg.uuint64value = v
#define SETINT32VALUE(p,v) NPTR(p)->uarg.uuint32value = v
#define SETFLTVALUE(p,v) NPTR(p)->uarg.uuflt32value = v
#define SETDBLVALUE(p,v) NPTR(p)->uarg.uuflt64value = v
#define FUN(p) NPTR(p)->ufun
#define ARG(p) NPTR(p)->uarg.uuarg
#define CSTR(p) NPTR(p)->uarg.uucstring
#define PTR(p) NPTR(p)->uarg.uuptr
#define FUNPTR(p) NPTR(p)->uarg.uufunptr
#define FORPTR(p) NPTR(p)->uarg.uuforptr
#define BSTR(p) NPTR(p)->uarg.uuforptr->payload
#define ARR(p) NPTR(p)->uarg.uuarray
#define THR(p) NPTR(p)->uarg.uuthread
#define MVAR(p) NPTR(p)->uarg.uumvar
#define WEAK(p) NPTR(p)->uarg.uuweak
#define JIT(p) NPTR(p)->uarg.uujit

#define NODE_SIZE sizeof(node)
#define LABEL(n) ((heapoffs_t)((n).node_ptr - eng->cells))

/* Prefetch a node we know we'll need soon but haven't dereferenced yet. */
#if defined(__GNUC__) || defined(__clang__)
#define PREFETCH_READ(addr) __builtin_prefetch((addr), 0, 2)
#else
#define PREFETCH_READ(addr) do { } while(0)
#endif

/*
 * Byte arrays.
 * This is used for both immutable and mutable arrays.
 * This struct is often passed by value.
 * WARNING: Keep struct bytestring, enum fptype, struct final, and struct forptr
 * layouts in sync with eval_asm_defs_<arch>.h (rebuild with `make gen-asm-defs`).
 */
struct bytestring {
  size_t   bs_size;                  /* current size of string */
  size_t   bs_capacity;              /* size allocated for string, 0 if immutable */
  void    *bs_array;                 /* bytes */
};

/* Create a new immutable bytestring, if buf is NULL also allocates the array */
struct bytestring
mk_ro_bytestring(size_t size, void *buf)
{
  struct bytestring bs;
  bs.bs_capacity = 0;
  bs.bs_size = size;
  bs.bs_array = buf ? buf : mmalloc(size);
  return bs;
}

/*
 * Arrays are allocated with malloc()/free().
 * During GC they are marked, and all elements in the array are
 * recursively marked.
 * At the end of the the mark phase there is a scan of all
 * arrays, and the unmarked ones are freed.
 */
struct ioarray {
  struct ioarray *next;         /* all ioarrays are linked together */
  struct ioarray **prev;        /* pointer to link pointing to this node (O(1) relink on realloc) */
  bool permanent;               /* this array should never be GC-ed or moved by realloc */
  size_t marked;                /* marked during GC */
  size_t size;                  /* number of elements in the array */
  NODEPTR array[];              /* actual size may be bigger */
};

/* Call-site metadata for on-demand checkpointing of a suspended JIT frame on resched(). */
enum {
  JSF_SELF_LOOP = 1,            /* function is a self-loop */
  JSF_SAVED_STK = 2,            /* JB_SEQ_DIRECT/EVAL pushed JR_STK on C stack before blr */
  JSF_YIELD     = 4,            /* JB_JIT_YIELD inside a self-loop */
};
struct jit_site {
  uint32_t js_ret_off;          /* byte offset from jd_code of return PC after blr */
  uint32_t js_resume_off;       /* byte offset from jd_code of resume target */
  uint16_t js_depth;            /* eval-stack depth at call site */
  uint8_t  js_cpush;            /* JB_SAVE unboxed words on C stack */
  uint8_t  js_flags;            /* JSF_* */
};

/* Active JIT call frame linked on the C stack by L_jit_evala / L_jit_yield_loop.
 * +0/+8 match L_evala's [saved_rstk, x30] pair so EVALA_RET returns directly
 * to the JIT call site (single blr/ret, no RSB doubling); the 2-insn JIT
 * epilogue then pops +16..+47 and unlinks eng->jit_frame_top.
 * WARNING: Keep struct jit_frame and struct jit_desc layouts in sync with
 * eval_asm_defs_<arch>.h (rebuild with `make gen-asm-defs`). */
struct jit_frame {
  NODEPTR          *jf_saved_rstk; /* +0:  saved rstk (popped by EVALA_RET) */
  void             *jf_ret_pc;     /* +8:  return PC in JIT code (popped by EVALA_RET) */
  struct jit_frame *jf_prev;       /* +16: previous active JIT frame */
  void             *jf_top_addr;   /* +24: unused padding (keeps 48B 16-byte aligned frame) */
  NODEPTR          *jf_stk;        /* +32: caller's rstack_ptr at call site */
  NODEPTR           jf_arg;        /* +40: thunk passed to L_evala (or NIL for yield) */
};

/* Descriptor for a JIT-compiled code node (D_JIT).
 * Kept in writable C heap so GC can mark/short-circuit jd_refs[] without
 * touching RX MAP_JIT pages.
 * For a normal function (jd_size > 0): jd_aux = struct jit_site *, jd_aux1 = nsites, jd_aux2 = max_push.
 * For a continuation (jd_size == 0):   jd_aux = resume_pc, jd_aux1 = max_push, jd_aux2 = n_slots, jd_aux3 = n_cpush.
 */
struct jit_desc {
  void *jd_code;
  size_t jd_size;
  struct jit_desc *jd_next;
  size_t jd_marked;
  uint32_t jd_arity;
  uint32_t jd_nrefs;
  NODEPTR jd_orig;
  void *jd_aux;
  uint32_t jd_aux1;
  uint16_t jd_aux2;
  uint16_t jd_aux3;
  NODEPTR jd_refs[];
};

#if HAS_ASM
/*
 * The memory for the code of the compiled functions: chunks of executable
 * memory, each filled from the front.  The code of a function is freed with
 * its descriptor, by the GC, but the memory is only used again when all the
 * functions of a chunk are gone.  So the code of functions that stay, which
 * is the normal case, is packed, and the code of a lot of functions that are
 * dropped together, e.g., by a benchmark of the compiler, is given back.
 */
#define JIT_CHUNK ((size_t)1 << 20) /* the size of a chunk; a bigger function gets a chunk of its own */
#define JIT_ALIGN 16
struct jit_chunk {
  struct jit_chunk *jk_next;
  char  *jk_base;
  size_t jk_size;
  size_t jk_used;               /* bytes used, from the front */
  size_t jk_live;               /* number of functions in it */
  char  *jk_rw_lo;              /* non-Apple: page-aligned writable range [lo, hi) */
  char  *jk_rw_hi;
};
#endif

enum fptype {
  FP_FORPTR = 0,                /* a regular foreign pointer to unknown memory */
  FP_BSTR,                      /* a bytestring */
  FP_MPZ,                       /* a GMP MPZ pointer */
  FP_JSVAL,                     /* a JavaScript value (an index into a table on the JavaScript side) */
};

/*
 * A Haskell ForeignPtr has a normal pointer, and a finalizer
 * function that is to be called when there are no more references
 * to the ForeignPtr.
 * A complication is that using plusForeignPtr creates a new
 * ForeignPtr that must share the same finalizer.
 * There is one struct forptr for each ForeignPtr.  It has pointer
 * to the actual data, and to a struct final which is shared between
 * all ForeignPtrs that have been created with plusForeignPtr.
 * During GC the used bit is set for any references to the forptr.
 * The scan phase will traverse the struct final chain and run
 * the finalizer, and free associated structs.
 */
struct cfinal {
  struct cfinal *next;
  HsFunPtr       final;
  void          *env;
  bool           has_env;
};

struct final {
  struct final  *next;      /* the next finalizer */
  HsFunPtr       final;     /* function to call to release resource */
  void          *arg;       /* argument to final when called */
  size_t         size;      /* size of memory, if known, otherwise NOSIZE */
#define NOSIZE (~(size_t)0) /* used as the size in payload for actual foreign pointers */
  struct forptr *back;      /* back pointer to the first forptr */
  short          marked;    /* mark bit for GC */
  enum fptype    fptype;    /* what kind of foreign pointer */
  struct cfinal *extra_finals; /* additional C / env finalizers, run LIFO before 'final' */
};

/*
 * Foreign pointers are also used to represent bytestrings.
 * The difference between a foreign pointer and a bytestring
 * is that we can serialize the latter.
 * The size field is non-zero only for bytestrings.
 */
struct forptr {
  struct forptr *next;       /* the next ForeignPtr that shares the same finalizer */
  struct final  *finalizer;  /* the finalizer for this ForeignPtr */
  struct bytestring payload; /* the actual pointer to allocated data, and maybe a size */
  //  char          *desc;
};

/*
 * For Haskell code that reads the graph, see lib/Mhs/Extract.hs.
 * The primitive nodeAddr gives the NODEPTR of a value, without evaluating it,
 * and IO.rtsinfo a pointer to this: the layout of the nodes, and the tables
 * and tags needed to make sense of them.  Every field is a word, so field i
 * is at offset i * sizeof(void*), and the Haskell code knows them by their
 * positions; change the version when they change.  It also relies on the
 * layout of struct case_arity (three words) and the prefix of struct ffi_entry
 * (ffi_name, ffi_arity, stride = ffi_entry_size).
 */
struct rts_info {
  uintptr_t                version;
  /* The nodes */
  uintptr_t                node_size;         /* sizeof(struct node) */
  uintptr_t                node_payload;      /* offsetof(struct node, uarg) */
  /* The tables */
  uintptr_t                last_tag;          /* T_LAST_TAG */
  const char             **tag_names;         /* the name of each tag, or NULL */
  const uint8_t           *tag_arity;         /* the arity of each tag, see arity_virt */
  struct case_arity      **case_arities;      /* the table, which moves when it grows */
  const struct ffi_entry  *ffi_table;         /* the FFI functions of the runtime, */
  const int               *num_ffi;           /*   and how many there are, */
  const struct ffi_entry **xffi_table;        /*   then those of the program, see FFI_IX */
  /* Tags */
  uintptr_t                d_ind, d_int, d_int64, d_dbl, d_flt32, d_ptr, d_funptr, d_forptr,
                           d_arr, d_thid, d_mvar, d_weak, d_io_ccall, d_baddyn, d_tick;
  uintptr_t                v_constr, v_cased, v_cases;
  /* Bytestrings */
  uintptr_t                forptr_finalizer;  /* offsetof(struct forptr, finalizer) */
  uintptr_t                forptr_payload;    /* offsetof(struct forptr, payload) */
  uintptr_t                final_fptype;      /* offsetof(struct final, fptype) */
  uintptr_t                fp_bstr;           /* FP_BSTR */
  /* JIT code, see lib/Mhs/Compile.hs */
  uintptr_t                jit_desc_refs;     /* offsetof(struct jit_desc, jd_refs) */
  uintptr_t                ffi_entry_size;    /* sizeof(struct ffi_entry) */
};

static const struct rts_info rts_info_init = {
  4,
  sizeof(struct node), offsetof(struct node, uarg),
  T_LAST_TAG, tag_names, tag_arity, 0 /* set per-engine */, ffi_table, &num_ffi, &xffi_table,
  D_IND, D_INT, D_INT64, D_DBL, D_FLT32, D_PTR, D_FUNPTR, D_FORPTR,
  D_ARR, D_THID, D_MVAR, D_WEAK, D_IO_CCALL, D_BADDYN, D_TICK,
  V_CONSTR, V_CASED, V_CASES,
  offsetof(struct forptr, finalizer), offsetof(struct forptr, payload),
  offsetof(struct final, fptype), FP_BSTR,
  offsetof(struct jit_desc, jd_refs),
  sizeof(struct ffi_entry),
};

#define MAIN_THREAD 1

#define MAXSTACKDEPTH 0
#if MAXSTACKDEPTH
#define MAXSTACK if (STACK_INDEX(REG(stack_ptr)) > eng->max_stack_depth) eng->max_stack_depth = STACK_INDEX(REG(stack_ptr))
#else
#define MAXSTACK
#endif

#if STACKOVL
#define PUSH(x) do { if (REG(stack_ptr) <= REG(stack_limit)) stackerr(); *--REG(stack_ptr) = (x); MAXSTACK; } while(0)
#else  /* STACKOVL */
#define PUSH(x) do {                                        *--REG(stack_ptr) = (x); MAXSTACK; } while(0)
#endif  /* STACKOVL */
#define TOP(n) REG(stack_ptr)[(n)]
#define POP(n) REG(stack_ptr) += (n)
#define POPTOP() (*REG(stack_ptr)++)
/* The number of entries pushed after stack_ptr was p */
#define STACK_ABOVE(p) ((p) - REG(stack_ptr))
/* The index of the stack slot p, counting from the bottom, i.e., stack_bot[-1] has index 0 */
#define STACK_INDEX(p) (eng->stack_bot - 1 - (p))
#define GCCHECK(n) eng_gc_check(eng, (n))
#define CLEARSTK() do { REG(stack_ptr) = eng->stack_bot; } while(0)
#define GCCHECKSAVE(p, n) do { PUSH(p); GCCHECK(n); (p) = TOP(0); POP(1); } while(0)

#define BITS_PER_WORD (sizeof(bits_t) * 8)
enum gc_red { gc_red_never, gc_red_startup, gc_red_pow2, gc_red_always };
#if GCRED
#define GC_POST_MAX 256
#endif

NORETURN void
memerr(void)
{
  ERR("Out of memory");
}

NORETURN
void
stackerr(void)
{
  ERR("stack overflow");
}

struct mthread;
struct mqueue {
  struct mthread *mq_head;
  struct mthread *mq_tail;
};

/*
 * The parameters of an engine: what the +RTS flags can set, and the program arguments.
 * new_engine() is given the parameters, and the engine keeps a copy of them.
 */
struct engine_params {
  heapoffs_t      heap_size;        /* number of heap cells, -H */
  stackptr_t      stack_size;       /* number of stack slots, -K */
  int             verbose;          /* how much to print, -v */
  int             gcbell;           /* ring the bell at every GC, -B */
  int             argc;             /* the program name and the program arguments, i.e., */
  char          **argv;             /*   without the +RTS flags.  argv must stay around. */
  heapoffs_t      gc_soft_cells;    /* soft GC limit in cells, -g; 0 disables */
};

/*
 * All the state of one evaluation engine.
 * Things that are the same for all engines (the tables of primitives etc.) are ordinary globals.
 */
#if WANT_THREADS
struct ffi_job;
struct ffi_free_sp;
struct ffi_queue {
  struct ffi_job *fq_head;
  struct ffi_job *fq_tail;
};
struct ffi_cb_queue {
  struct ffi_cb *cq_head;
  struct ffi_cb *cq_tail;
};
#endif

typedef value_t engine_id_t;
#define NO_ENGINE_ID   ((engine_id_t)0)
#define MAIN_ENGINE_ID ((engine_id_t)1)

struct engine_entry;

#if WANT_ENGINES
/* A message queued in an engine's mailbox (bytes owned by the queue until the
 * receiving engine moves them into a ByteString). */
struct engine_msg {
  struct engine_msg *em_next;
  uint8_t           *em_data;
  size_t             em_size;
};

/* One live engine's entry in the engine registry.  Allocated before the engine
 * starts so messages can be queued as soon as its ID exists, and removed when
 * the engine ends.  Protected by runtime_mtx. */
struct engine_entry {
  engine_id_t          ee_id;
  struct engine       *ee_eng;          /* attached by new_engine(); never dereferenced by senders */
  struct engine_msg   *ee_mbox_head;    /* FIFO mailbox queue */
  struct engine_msg   *ee_mbox_tail;
#if WANT_C11_ATOMICS
  atomic_bool          ee_has_msg;      /* lock-free fast-path hint; updated only under runtime_mtx */
#endif
  bool                 ee_sleeping;     /* true while the engine sleeps waiting for messages */
#if WANT_IO_POLL
  bool                 ee_wake_open;    /* ee_wake pipe has been opened */
  int                  ee_wake[2];      /* pipe: engine polls [0], sender writes [1] */
#else
  cnd_t                ee_wake;         /* engine waits here when !WANT_IO_POLL */
#endif
  struct engine_entry *ee_next;         /* hash bucket chain in engine_registry[] */
};
#endif  /* WANT_ENGINES */

#if WANT_SAMPLE
struct sample_entry;
#if WANT_JIT
#define JIT_MAX_WHY 32
#define JX_NKINDS   5           /* JX_CUT + 1, verified by _Static_assert */
#endif
#endif

struct engine {
  /*
   * Fixed-layout prefix accessed directly by assembly evaluators (eval_arm64.S, etc.).
   * WARNING: Do NOT reorder, change types of, or insert fields before the end of
   * this prefix without regenerating src/runtime/eval_asm_defs_<arch>.h via
   * `make gen-asm-defs` (verified by _Static_asserts when HAS_ASM=1).
   * Keep this prefix free of OS/feature-dependent fields (except BUMP_ALLOC)
   * so offsets match across OSes and WANT_* configs.
   */
  NODEPTR           *stack_ptr;     /* the top element */
#if BUMP_ALLOC
  struct node       *bump_ptr;      /* current run: [bump_ptr, bump_end) */
  struct node       *bump_end;
#endif  /* BUMP_ALLOC */
  struct case_arity *case_arities;  /* case arities table */
  struct jit_frame  *jit_frame_top; /* active JIT call frame chain */
  NODEPTR           *stack_limit;   /* PUSH fails when stack_ptr reaches this */
  int                glob_slice;    /* reductions left until slice_end() */
  counter_t          num_free;
  counter_t          gc_free_floor; /* collect when num_free is below this, see gc_update_free_floor() and ext_alloc_add(); 0 disables (checked by asm slow paths) */
  node              *cells;         /* All cells */
  bits_t            *free_map;      /* 1 bit per node, 0=free, 1=used */
  heapoffs_t         free_map_nwords;
  heapoffs_t         next_scan_index;
  counter_t          num_alloc;
  heapoffs_t         heap_size;     /* mirror of params.heap_size for asm */

  struct engine_params params;      /* what the engine was created with */
  engine_id_t     id;               /* monotonic engine ID (MAIN_ENGINE_ID for the first) */
  bool            is_glob_engine;   /* true only for the first (glob_engine) engine */
#if WANT_ENGINES
  struct engine_entry *entry;       /* registry entry for this engine */
  struct BFILE   *init_bf;          /* input BFILE during startup (for cleanup on ERR) */
  uint8_t        *owned_code;       /* malloc'd code buffer owned by child engine (freed after parse) */
  char          **owned_argv;       /* malloc'd argv strings owned by child engine */
  int             owned_argc;
#endif

  /* The heap */
  heapoffs_t      heap_start;       /* first location in heap that needs GC */
  int             gc_depth;         /* non-zero while a collection is running */

  /* The stack grows downwards, stack_ptr points to the top element.
   * The empty stack has stack_ptr == stack_bot, just past the end of the stack area. */
  NODEPTR        *stack_bot;        /* the empty stack_ptr; the first element is stack_bot[-1] */

  /* Things in the heap */
  NODEPTR         prog;             /* the program, until run_engine() runs it, then NIL */
  NODEPTR         atptr;
  NODEPTR         intTable[HIGH_INT - LOW_INT];
  NODEPTR         spare_node;       /* an unused node in the heap, used in printrec */
  NODEPTR         combShowExn;
  NODEPTR         comb_stdin, comb_stdout, comb_stderr;
  NODEPTR         combPFst, combPSnd;
  NODEPTR         combPUnit;
  NODEPTR         combWorld;
#if WANT_ARGS
  /* This single element array hold a list of the program arguments. */
  struct ioarray *argarray;
#endif  /* WANT_ARGS */
  /* The per-engine mailbox MVar (created lazily on first IO.mailbox, permanently rooted). */
  struct mvar    *mailbox;
  /* Per-engine state MVars for stdin/stdout/stderr (created lazily on first IO.stdmvar). */
  struct mvar    *std_mvar[3];
  /* Their initial contents, valid when std_mvar[i] exists.  Used when serializing the MVar. */
  NODEPTR         std_mvar_init[3];

  /* Things outside the heap */
  enum gc_red     want_gc_red;      /* do reductions during GC */
  struct ioarray *array_root;       /* root of all allocated arrays, linked by next */
  struct final   *final_root;       /* root of all allocated foreign pointers, linked by next */
  struct weak_ptr *allweaks;        /* head of all weak pointers */
  struct jit_desc *all_jits;        /* all JIT code descriptors */
#if HAS_ASM
  struct jit_chunk *jit_chunks;     /* executable JIT code chunks; first is being filled */
#endif
  size_t          sp_capacity;      /* size of stable pointer table */
  size_t          sp_count;         /* number of live stable pointers */
  NODEPTR        *sp_table;         /* stable pointer table */
#if WANT_TICK
  struct tick_entry *tick_table;
  size_t          tick_table_size;
  size_t          tick_index;
#endif  /* WANT_TICK */
  uint32_t        num_case_arities; /* number of entries in use */
  uint32_t        max_case_arities; /* number of entries allocated */
  struct rts_info rts_info;         /* per-engine RTS info (with &eng->case_arities) */

  /* For mhs_main / main_finish */
  size_t          main_file_size;
#if WANT_STDIO
  heapoffs_t      main_start_size;
#endif
#if WANT_TICK
  int             main_dump_ticks;
#endif
#if defined(__EMSCRIPTEN__)
  int             js_keep_alive;    /* the number of live JavaScript callbacks */
  int             js_awaiting;      /* threads waiting for a Promise (IO.jsawait) */
  uvalue_t        num_jsval_alloc;  /* JSVal handles created since the last GC */
  int             main_started;     /* set when main has started (mhs_main_body) */
  int             main_finished;    /* set when the main thread has finished */
  int             in_js_callback;   /* non-zero while a JavaScript callback runs Haskell */
  int             js_in_event_loop; /* set while mhs_js_run_threads() runs the threads */
#endif

  /* Threads and exceptions */
  struct handler *cur_handler;
  struct mthread *all_threads;      /* all threads */
  struct mqueue   runq;             /* runnable threads */
  struct mqueue   timeq;            /* waiting for a timer to expire, sorted in time order */
  struct mqueue   pollq;            /* waiting for I/O on a file descriptor */
  struct mvar    *all_mvars;        /* all mvars */
  struct mthread *main_thread;      /* If this is non-0 it means that the threading system is active. */
  jmp_buf         sched;            /* jump here to yield */
  bool            must_resched;     /* the stack of the running thread must not be used again,
                                     * so the next yield() reschedules, even if there is no other thread */
  NODEPTR         the_exn;          /* Used to propagate the exception for longjmp(sched, mt_raise) */
  bool            in_raise;         /* Used to detect calls to error while we are already in a call to error. */
  int             in_direct_callback; /* Nesting depth of synchronous callbacks from unsafe foreign calls */
  bool            doing_rnf;        /* This is a yucky hack */
  jmp_buf         rnf_skip;         /* rnf() without errors: give up evaluating a node */
  struct jit_frame *rnf_jf;         /* jit_frame_top when rnf_skip was armed */
  struct rnf_state *cur_rnf;        /* the active rnf() calls, innermost first */
  struct parse_ctx *cur_parse_ctx;  /* the parse in progress, if any */

#if WANT_THREADS
  /* Per-engine OS thread pool for safe foreign imports and callbacks */
  mtx_t               ffi_mtx;          /* protects fields from here to ffi_sleeping */
  cnd_t               ffi_work;         /* idle pool threads wait here */
  cnd_t               ffi_stopped;      /* free_engine() waits here for pool threads to exit */
  struct ffi_queue    ffi_todo;         /* calls waiting for a pool thread */
  struct ffi_queue    ffi_done;         /* finished calls, until check_ffi() takes them */
  struct ffi_cb_queue ffi_cb_queue;     /* callbacks from other OS threads */
  struct ffi_free_sp *ffi_free_sp_head; /* deferred hs_free_stable_ptr() */
  int                 ffi_num_todo;     /* length of ffi_todo */
  int                 ffi_num_idle;     /* pool threads waiting for work */
  int                 ffi_num_threads;  /* live pool threads */
  int                 ffi_max_threads;  /* peak pool threads */
  int                 ffi_num_cb_waiters; /* OS threads currently in ffi_submit_cb_ex() */
  int                 ffi_num_cb_pending; /* queued or running async callbacks not yet cb_done */
  bool                ffi_scheduling;   /* evaluator is running the scheduler */
  bool                ffi_stopping;     /* engine is shutting down (free_engine) */
  bool                ffi_sleeping;     /* evaluator sleeps until a call/callback arrives */
#if WANT_IO_POLL
  bool                ffi_wake_open;    /* ffi_wake pipe has been opened */
  int                 ffi_wake[2];      /* pipe: evaluator polls [0], worker writes [1] */
#else
  cnd_t               ffi_wake;         /* evaluator sleeps here */
#endif
  /* Only the evaluator uses these. */
  bool                ffi_active;       /* ffi_init() has been called */
  thrd_t              ffi_evaluator;    /* OS thread running this engine */
  int                 ffi_num_waiting;  /* Haskell threads in ts_wait_ffi */
  int                 ffi_num_in_cb;    /* pool threads currently waiting for a Haskell callback */
  counter_t           num_ffi_thread;   /* foreign calls made by pool threads */
#endif  /* WANT_THREADS */

  /* Statistics */
  counter_t       num_reductions;
  counter_t       num_gc;
  counter_t       num_yield;
  counter_t       num_resched;
  counter_t       num_jit_funs;     /* number of compiled functions */
  counter_t       jit_code_bytes;   /* the size of their code */
  counter_t       jit_code_alloc;   /* the memory that is allocated for code now */
  counter_t       jit_micros;       /* the time spent in the compiler, in microseconds */
  counter_t       num_jit_pap;      /* under-applied C'B/B'/Z nodes rewritten before JIT compilation */
  counter_t       num_thread_reap;
  counter_t       num_mvar_alloc;
  counter_t       num_mvar_free;
  counter_t       num_stable_alloc;
  counter_t       num_stable_free;
  counter_t       num_new_weak;
  counter_t       num_gc_weak;
  uintptr_t       gc_mark_time;
  uintptr_t       gc_scan_time;
  uintptr_t       run_time;
  uintptr_t       boot_time;
  counter_t       num_system;       /* number of system() calls */
  counter_t       sys_micros;       /* time spent in system(), in microseconds */
  uvalue_t        num_thread_create;
  counter_t       num_marked;
  counter_t       max_num_marked;
  counter_t       num_arr_alloc;
  counter_t       num_arr_free;
  counter_t       num_fin_alloc;
  counter_t       num_fin_free;
  counter_t       num_bs_alloc;
  counter_t       num_bs_alloc_max;
  counter_t       num_bs_free;
  counter_t       num_bs_bytes;
  counter_t       num_bs_inuse;
  counter_t       num_bs_inuse_max;
  size_t          ext_bytes;        /* net malloc'd bytes since the last GC */
  size_t          ext_limit;        /* collect when ext_bytes reaches this (0 = not armed) */
#if MAXSTACKDEPTH
  stackptr_t      max_stack_depth;
  counter_t       max_c_stack;
  counter_t       cur_c_stack;
#endif  /* MAXSTACKDEPTH */
#if GCRED
  counter_t       red_a, red_k, red_i, red_int, red_flip, red_bi, red_bxi, red_ccbi, red_cc, red_cci, red_ccbbcp;
  counter_t       red_ssi, red_bbi, red_zi, red_zk, red_ci, red_ki, red_bk, red_b_b, red_c_c, red_gck2, red_gcbb, red_gcz, red_gcr, red_ccb3, red_sel, red_prim;
  counter_t       gc_post_max_depth;
  counter_t       gc_post_overflow;
  size_t          gc_post_len;
  counter_t       gc_post_seen;
  NODEPTR         gc_post_buf[GC_POST_MAX];
  int             do_gc_red;
#endif  /* GCRED */
#if WANT_SAMPLE
  counter_t       sample_ticks;     /* samples in this time slice */
  uint32_t        sample_rand;      /* LCG state for sample_next() */
  struct sample_entry *sample_table;
  uint32_t        sample_table_bits; /* the table has 2^sample_table_bits entries */
  counter_t       num_samples;       /* number of samples */
  counter_t       num_samples_hit;   /* samples where some candidate recurred */
  counter_t       num_samples_none;  /* samples without any candidate */
  counter_t       num_samples_hot;   /* nodes that got hot */
  counter_t       sample_miss_heads[T_LAST_TAG+1]; /* the heads of the samples where no candidate recurred */
#if WANT_JIT
  struct { const char *why; counter_t count; } jit_whys[JIT_MAX_WHY]; /* why compilations failed */
  counter_t       num_jit_done;     /* hot nodes that were compiled */
  counter_t       num_jit_failed;   /* hot nodes that could not be compiled */
  counter_t       num_jit_resched;  /* the ones that were on the stack, so the thread was rescheduled */
  counter_t       num_jit_deferred; /* times a compilation was put off for lack of free cells */
  counter_t       num_jit_waited;   /* times it was put off since the node was on the stack */
  counter_t       jit_hot_micros;   /* time spent compiling them */
  counter_t       num_jit_kind[JX_NKINDS]; /* the entries of the compiled nodes, by kind */
#endif  /* WANT_JIT */
#endif  /* WANT_SAMPLE */
};

/* The case arities of a virtual V_CASED, V_CASES, or V_LOOKS */
static ALWAYS_INLINE struct case_arity *
get_case_arity(struct engine *eng, NODEPTR n)
{
  return &eng->case_arities[get_case_index(n)];
}

/* Find the entry in the engine's table, or add it, and return the index.
 * tags is NULL for a dense case.
 * Combinator code is rarely loaded, and the table is small,
 * so a linear search will do. */
static uint32_t
find_case_arity(struct engine *eng, uint32_t m, const uint16_t *tags, const uint8_t *arities)
{
  for (uint32_t i = 0; i < eng->num_case_arities; i++) {
    struct case_arity *c = &eng->case_arities[i];
    if (c->m == m && memcmp(c->arities, arities, m) == 0 &&
        (tags ? c->tags && memcmp(c->tags, tags, m * sizeof(uint16_t)) == 0 : !c->tags))
      return i;
  }
  if (eng->num_case_arities >= eng->max_case_arities) {
    if (eng->num_case_arities >= MAX_CASE_ARITIES)
      ERR("too many case arities");
    size_t old_sz = eng->max_case_arities * sizeof(struct case_arity);
    eng->max_case_arities = eng->max_case_arities ? 2 * eng->max_case_arities : 64;
    eng->case_arities = mrealloc_sz(eng->case_arities, old_sz, eng->max_case_arities * sizeof(struct case_arity));
  }
  struct case_arity *c = &eng->case_arities[eng->num_case_arities];
  c->m = m;
  c->arities = mmalloc(m);
  memcpy(c->arities, arities, m);
  c->tags = 0;
  if (tags) {
    c->tags = mmalloc(m * sizeof(uint16_t));
    memcpy(c->tags, tags, m * sizeof(uint16_t));
  }
  return eng->num_case_arities++;
}

/* REG(f) is the field f of the engine.  evali keeps some fields in locals
 * (see EV_SAVE below), and inside evali REG(f) is that local. */
#define REG(f) (eng->f)

/* The program name and arguments of an engine that is given none. */
static char * const default_argv[] = { "<mhs_init>", 0 };

/* The parameters of an engine when no flags are given. */
const struct engine_params default_engine_params = {
  HEAP_CELLS,                   /* heap_size */
  STACK_SIZE,                   /* stack_size */
  0,                            /* verbose */
  0,                            /* gcbell */
  1, (char **)default_argv,     /* argc, argv */
  0                             /* gc_soft_cells */
};

/* The first engine that was created, see new_engine().
 * It is the only engine with foreign exports.  A foreign export is an ordinary
 * C function, with no engine argument, so mhs_ffe_call() runs it on glob_engine.
 * apply_sp and hs_free_stable_ptr resolve the owning engine from the StablePtr
 * itself (when WANT_ENGINES); hs_perform_gc uses the thread-local engine
 * (falling back to glob_engine on external OS threads). */
struct engine *glob_engine;
static engine_id_t next_engine_id = MAIN_ENGINE_ID;
#if WANT_THREADS
/* Protects process-wide engine state (glob_engine, next_engine_id, and the engine registry). */
static mtx_t runtime_mtx;
#endif
#if WANT_JIT && WANT_ENGINES
/* Serializes JIT extraction/compilation scratch state across concurrent engines. */
static mtx_t jit_mtx;
#endif
#if WANT_ENGINES
#define ENGINE_HASH_BUCKETS 64
static struct engine_entry *engine_registry[ENGINE_HASH_BUCKETS];
#endif

/***************************************/

#include "bfile.c"

/***************************************/

/* Memory outside the cell heap allocated via MALLOC/CALLOC/REALLOC.
 * Collect when this much net memory has been allocated since the last GC,
 * or more if there is much live data in the cell heap; see gc_update_free_floor(). */
#if !defined(EXT_GC_BYTES)
#define EXT_GC_BYTES (64 * 1024 * 1024)
#endif

static INLINE void
ext_alloc_add(size_t sz)
{
  struct engine *eng = get_eval_engine();
  if (eng && eng->ext_limit) {
    if (UNLIKELY(sz >= eng->ext_limit || eng->ext_bytes >= eng->ext_limit - sz)) {
      eng->ext_bytes = eng->ext_limit;
      if (!eng->gc_depth)
        eng->gc_free_floor = eng->params.heap_size + 1;
    } else {
      eng->ext_bytes += sz;
    }
  }
}

static INLINE void
ext_alloc_sub(size_t sz)
{
  struct engine *eng = get_eval_engine();
  if (eng && eng->ext_limit) {
    if (eng->ext_bytes > sz)
      eng->ext_bytes -= sz;
    else
      eng->ext_bytes = 0;
  }
}

static INLINE void
ext_alloc_delta(size_t old_sz, size_t new_sz)
{
  if (new_sz > old_sz)
    ext_alloc_add(new_sz - old_sz);
  else if (old_sz > new_sz)
    ext_alloc_sub(old_sz - new_sz);
}

static void *
mhs_rt_malloc(size_t s)
{
  void *p = RAW_MALLOC(s);
  if (p)
    ext_alloc_add(s);
  return p;
}

static void *
mhs_rt_calloc(size_t n, size_t s)
{
  void *p = RAW_CALLOC(n, s);
  if (p)
    ext_alloc_add(n * s);
  return p;
}

static void *
mhs_rt_realloc(void *q, size_t s)
{
  void *p = RAW_REALLOC(q, s);
  if (p)
    ext_alloc_add(s);
  return p;
}

static void *
mhs_rt_realloc_sz(void *q, size_t old_s, size_t new_s)
{
  void *p = RAW_REALLOC(q, new_s);
  if (p) {
    ext_alloc_delta(q ? old_s : 0, new_s);
  } else if (new_s == 0 && q) {
    ext_alloc_sub(old_s);
  }
  return p;
}

static void
mhs_rt_free_sz(void *p, size_t s)
{
  if (p) {
    ext_alloc_sub(s);
    RAW_FREE(p);
  }
}

#if WANT_GMP
static void *
mhs_gmp_alloc(size_t s)
{
  return mmalloc(s);
}

static void *
mhs_gmp_realloc(void *p, size_t old_s, size_t new_s)
{
  return mrealloc_sz(p, old_s, new_s);
}

static void
mhs_gmp_free(void *p, size_t s)
{
  FREE_SZ(p, s);
}
#endif  /* WANT_GMP */

struct ioarray*
arr_alloc(struct engine *eng, size_t sz, NODEPTR e)
{
  if (sz > (SIZE_MAX - offsetof(struct ioarray, array)) / sizeof(NODEPTR))
    ERR("ARR_ALLOC");
  struct ioarray *arr = mmalloc(offsetof(struct ioarray, array) + sz * sizeof(NODEPTR));
  size_t i;

  arr->next = eng->array_root;
  arr->prev = &eng->array_root;
  if (eng->array_root)
    eng->array_root->prev = &arr->next;
  eng->array_root = arr;
  arr->marked = 0;
  arr->permanent = false;
  arr->size = sz;
  for(i = 0; i < sz; i++)
    arr->array[i] = e;
  //PRINT("arr_alloc(%d, %p) = %p\n", (int)sz, e, arr);
  eng->num_arr_alloc++;
  return arr;
}

struct ioarray*
arr_copy(struct engine *eng, struct ioarray *oarr)
{
  size_t sz = oarr->size;
  struct ioarray *arr = mmalloc(offsetof(struct ioarray, array) + sz * sizeof(NODEPTR));

  arr->next = eng->array_root;
  arr->prev = &eng->array_root;
  if (eng->array_root)
    eng->array_root->prev = &arr->next;
  eng->array_root = arr;
  arr->marked = 0;
  arr->permanent = false;
  arr->size = sz;
  memcpy(arr->array, oarr->array, sz * sizeof(NODEPTR));
  eng->num_arr_alloc++;
  return arr;
}

#if HAS_ASM
#if !defined(__APPLE__)
/* Finish writing to JIT chunks: flip any writable page ranges back to RX (W^X). */
static void
jit_code_finish_write(struct engine *eng)
{
  for (struct jit_chunk *k = eng->jit_chunks; k; k = k->jk_next) {
    if (k->jk_rw_lo < k->jk_rw_hi) {
      if (mprotect(k->jk_rw_lo, (size_t)(k->jk_rw_hi - k->jk_rw_lo), PROT_READ | PROT_EXEC) != 0)
        ERR("mprotect JIT failed");
      k->jk_rw_lo = k->jk_rw_hi = NULL;
    }
  }
}
#endif

/* Ensure eng->jit_chunks has room for at least `bytes` (aligned to JIT_ALIGN)
 * and return the target address where the next function will be placed.
 * On non-Apple x86-64 / aarch64, pass an mmap hint near evala_jit_helpers[0]
 * so JIT code lands within direct branch range (+/-2 GB on x86-64, +/-128 MB
 * on aarch64) of runtime helpers and other JIT chunks. */
static void *
jit_code_reserve_try(struct engine *eng, size_t bytes, const char **errp)
{
  size_t n = (bytes + JIT_ALIGN - 1) / JIT_ALIGN * JIT_ALIGN;
  struct jit_chunk *k = eng->jit_chunks;
  size_t pagesz = (size_t)sysconf(_SC_PAGESIZE);
  if (!k || n > k->jk_size - k->jk_used) {
    size_t sz = n > JIT_CHUNK ? (n + pagesz - 1) / pagesz * pagesz : JIT_CHUNK;
#if defined(__APPLE__)
    /* Memory that is writable or executable, by pthread_jit_write_protect_np. */
    void *mem = mmap(NULL, sz, PROT_READ | PROT_WRITE | PROT_EXEC, MAP_PRIVATE | MAP_ANON | MAP_JIT, -1, 0);
#else
    void *hint = NULL;
#if defined(__x86_64__)
    if (k)
      hint = (void *)(((uintptr_t)k->jk_base + k->jk_size + pagesz - 1) & ~(pagesz - 1));
    else
      hint = (void *)(((uintptr_t)evala_jit_helpers[0] + 0x20000000ULL) & ~(pagesz - 1));
#elif defined(__aarch64__)
    if (k)
      hint = (void *)(((uintptr_t)k->jk_base + k->jk_size + pagesz - 1) & ~(pagesz - 1));
    else
      hint = (void *)(((uintptr_t)evala_jit_helpers[0] + 0x02000000ULL) & ~(pagesz - 1));
#endif
    /* New chunk starts RW (no RW mprotect needed until first RX transition). */
    void *mem = mmap(hint, sz, PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON, -1, 0);
#endif
    if (mem == MAP_FAILED) {
      if (errp) *errp = "mmap JIT failed";
      return NULL;
    }
    k = MALLOC(sizeof(struct jit_chunk));
    if (!k) {
      munmap(mem, sz);
      if (errp) *errp = "Out of memory";
      return NULL;
    }
    k->jk_base = mem;
    k->jk_size = sz;
    k->jk_used = 0;
    k->jk_live = 0;
#if defined(__APPLE__)
    k->jk_rw_lo = k->jk_rw_hi = NULL;
#else
    k->jk_rw_lo = k->jk_base;
    k->jk_rw_hi = k->jk_base + sz;
#endif
    k->jk_next = eng->jit_chunks;
    eng->jit_chunks = k;
    eng->jit_code_alloc += sz;
  }
  return k->jk_base + k->jk_used;
}

/* Copy the code to executable memory.  When batch_write is true (during
 * jit_compile_ex), non-Apple chunks mark only the touched pages RW and defer
 * flipping them back to RX until jit_code_finish_write() at the end of the
 * compilation batch (strict W^X, minimal mprotect syscalls and TLB flushes).
 * Returns NULL on failure (never calls ERR). */
static void *
jit_code_alloc_copy_try(struct engine *eng, const void *code, size_t bytes, bool batch_write, const char **errp)
{
  char *mem = jit_code_reserve_try(eng, bytes, errp);
  if (!mem)
    return NULL;
  size_t n = (bytes + JIT_ALIGN - 1) / JIT_ALIGN * JIT_ALIGN;
  struct jit_chunk *k = eng->jit_chunks;
#if defined(__APPLE__)
  (void)batch_write;
  pthread_jit_write_protect_np(0);
  memcpy(mem, code, bytes);
  pthread_jit_write_protect_np(1);
  sys_icache_invalidate(mem, bytes);
#else
  size_t pagesz = (size_t)sysconf(_SC_PAGESIZE);
  char *p0 = (char *)((uintptr_t)mem & ~(pagesz - 1));
  char *p1 = (char *)(((uintptr_t)mem + bytes + pagesz - 1) & ~(pagesz - 1));
  if (p0 < k->jk_rw_lo || p1 > k->jk_rw_hi) {
    /* Only mprotect the newly touched page(s) RW (chunk fills linearly from front,
     * so when a range is already open, p0 >= jk_rw_lo and at most [max(p0, jk_rw_hi), p1) needs RW). */
    char *mp_lo = (k->jk_rw_lo < k->jk_rw_hi && p0 < k->jk_rw_hi) ? k->jk_rw_hi : p0;
    if (mp_lo < p1) {
      if (mprotect(mp_lo, (size_t)(p1 - mp_lo), PROT_READ | PROT_WRITE) != 0) {
        if (errp) *errp = "mprotect JIT failed";
        return NULL;
      }
    }
    if (k->jk_rw_lo == k->jk_rw_hi) {
      k->jk_rw_lo = p0;
      k->jk_rw_hi = p1;
    } else {
      if (p0 < k->jk_rw_lo) k->jk_rw_lo = p0;
      if (p1 > k->jk_rw_hi) k->jk_rw_hi = p1;
    }
  }
  memcpy(mem, code, bytes);
  if (!batch_write) {
    if (mprotect(k->jk_rw_lo, (size_t)(k->jk_rw_hi - k->jk_rw_lo), PROT_READ | PROT_EXEC) != 0) {
      if (errp) *errp = "mprotect JIT failed";
      return NULL;
    }
    k->jk_rw_lo = k->jk_rw_hi = NULL;
  }
  __builtin___clear_cache(mem, mem + bytes);
#endif
  k->jk_used += n;
  k->jk_live++;
  return mem;
}

/* The code of a function is no longer used. */
static void
jit_code_free(struct engine *eng, void *code)
{
  for (struct jit_chunk **kp = &eng->jit_chunks; *kp; kp = &(*kp)->jk_next) {
    struct jit_chunk *k = *kp;
    if ((char *)code < k->jk_base || (char *)code >= k->jk_base + k->jk_size)
      continue;
    if (--k->jk_live > 0)
      return;
    if (k == eng->jit_chunks) {
      k->jk_used = 0;           /* fill it again */
    } else {
      *kp = k->jk_next;
      munmap(k->jk_base, k->jk_size);
      eng->jit_code_alloc -= k->jk_size;
      FREE(k);
    }
    return;
  }
  ERR("jit_code_free");
}

static struct jit_desc *
new_jit_raw_try(struct engine *eng, const void *code, size_t bytes, uint32_t arity,
                size_t nrefs, const NODEPTR *refs, NODEPTR orig, bool batch_write, const char **errp)
{
  struct jit_desc *jd = MALLOC(sizeof(struct jit_desc) + nrefs * sizeof(NODEPTR));
  if (!jd) {
    if (errp) *errp = "Out of memory";
    return NULL;
  }
  void *mem = jit_code_alloc_copy_try(eng, code, bytes, batch_write, errp);
  if (!mem) {
    FREE(jd);
    return NULL;
  }
  jd->jd_code = mem;
  jd->jd_size = bytes;
  jd->jd_marked = 0;
  jd->jd_arity = arity;
  jd->jd_nrefs = (uint32_t)nrefs;
  jd->jd_orig = orig;
  jd->jd_aux = NULL;
  jd->jd_aux1 = 0;
  jd->jd_aux2 = 0;
  jd->jd_aux3 = 0;
  for (size_t i = 0; i < nrefs; i++)
    jd->jd_refs[i] = refs[i];
  jd->jd_next = eng->all_jits;
  eng->all_jits = jd;
  eng->num_jit_funs++;
  eng->jit_code_bytes += bytes;
  return jd;
}

static struct jit_desc *
new_jit_raw(struct engine *eng, const void *code, size_t bytes, uint32_t arity,
            size_t nrefs, const NODEPTR *refs, NODEPTR orig)
{
  const char *err = "Out of memory";
  struct jit_desc *jd = new_jit_raw_try(eng, code, bytes, arity, nrefs, refs, orig, false, &err);
  if (!jd)
    ERR(err);
  return jd;
}

static struct jit_desc *
new_jit(struct engine *eng, const void *code, size_t bytes, uint32_t arity,
        struct ioarray *refs, NODEPTR orig)
{
  return new_jit_raw(eng, code, bytes, arity, refs ? refs->size : 0, refs ? refs->array : NULL, orig);
}
#endif

/*****************************************************************************/

#if WANT_TICK
struct tick_entry {
  struct bytestring tick_name;
  counter_t tick_count;
};

/* Allocate a new tick table entry and return the index. */
size_t
add_tick_table(struct engine *eng, struct bytestring name)
{
  if (!eng->tick_table) {
    eng->tick_table_size = 100;
    eng->tick_table = mmalloc(eng->tick_table_size * sizeof(struct tick_entry));
    eng->tick_index = 0;
  }
  if (eng->tick_index >= eng->tick_table_size) {
    size_t old_sz = eng->tick_table_size * sizeof(struct tick_entry);
    eng->tick_table_size *= 2;
    eng->tick_table = mrealloc_sz(eng->tick_table, old_sz, eng->tick_table_size * sizeof(struct tick_entry));
  }
  eng->tick_table[eng->tick_index].tick_name = name;
  eng->tick_table[eng->tick_index].tick_count = 0;
  return eng->tick_index++;
}

/* Called with the tick index. */
static INLINE void
dotick(struct engine *eng, value_t i)
{
  eng->tick_table[i].tick_count++;
}

void
dump_tick_table(struct engine *eng, FILE *f)
{
  if (!eng->tick_table) {
    fprintf(f, "Tick table empty\n");
    return;
  }
  for (size_t i = 0; i < eng->tick_index; i++) {
    counter_t n = eng->tick_table[i].tick_count;
    if (n)
      fprintf(f, "%-60s %10"PRIcounter"\n", (char *)eng->tick_table[i].tick_name.bs_array, n);
  }
}
#endif

enum th_sched { mt_main, mt_resched, mt_raise };
/* The two enums below are known by the Haskell code.  Do not change order */
enum th_state {
  ts_runnable,
  ts_wait_mvar,
  ts_wait_time,
  ts_finished,
  ts_died,
  ts_wait_io,   /* not visible to Haskell; must stay after ts_died */
#if WANT_THREADS
  ts_wait_ffi,  /* waiting for a foreign call that another OS thread makes, see mhs_ffi_call() */
#endif
};
enum mask_state { mask_unmasked, mask_interruptible, mask_uninterruptible };

/***************** HANDLER *****************/

struct handler {
  jmp_buf           hdl_buf;    /* env storage */
  struct handler   *hdl_old;    /* old handler */
  struct jit_frame *hdl_jf;     /* jit_frame_top when handler was installed */
  NODEPTR           hdl_exn;    /* used temporarily to pass the exception value */
};

/***************** THREAD ******************/

struct ffi_cb;

struct mthread {
  enum th_state   mt_state;      /* thread state */
  enum mask_state mt_mask;       /* making state. */
  struct mthread *mt_next;       /* all threads linked together */
  struct mthread *mt_queue;      /* runq/waitq link */
  counter_t       mt_slice;      /* reduction steps until yielding */
  counter_t       mt_num_slices; /* number of slices so far */
  NODEPTR         mt_root;       /* root of the graph to reduce */
  struct mvar    *mt_exn;        /* possible thrown exception */
  struct mthread *mt_throwto;    /* When set, we are in throwTo to this thread and have
                                  * already handed over the exception; we are waiting for
                                  * the target to take it.  See throwto(). */
  bool            mt_throwdone;  /* The target has taken the exception (or is gone). */
  NODEPTR         mt_mval;       /* When blocked in put_mvar: value to put.
                                  * When woken from take_mvar/read_mvar: value handed over by put_mvar. */
  bool            mt_mvdone;     /* Set when a blocked put_mvar completes by handoff in take_mvar. */
  bool            mt_mark;       /* marked as accessible */
  bool            mt_callback;   /* a JavaScript callback's thread: report an uncaught exception */
  uvalue_t        mt_id;         /* thread number, thread 1 is the main thread */
#if WANT_IO_POLL
  int             mt_fd;         /* The file descriptor that we are waiting on,
                                  * IO_POLL_WAITING_FOR_NONE, or IO_POLL_EVENT_HAS_HAPPENED */
#define             IO_POLL_WAITING_FOR_NONE (-1)
#define             IO_POLL_EVENT_HAS_HAPPENED (-2)
  int             mt_events;     /* POLLIN or POLLOUT */
#endif /* WANT_IO_POLL */
#if defined(CLOCK_INIT)
  CLOCK_T         mt_at;         /* time to wake up when in threadDelay */
#endif
#if WANT_THREADS
  struct ffi_job *mt_ffi;        /* A finished foreign call that another OS thread made for us,
                                  * until we take its result.  See mhs_ffi_call(). */
#endif
  struct ffi_cb  *mt_cb;         /* Foreign export / apply_sp callback waiting for this thread. */
#if WANT_ERRNO
  int             mt_errno;      /* saved C errno for this thread */
#endif
};

struct mvar {
  struct mvar    *mv_next;      /* all mvars linked together */
  NODEPTR         mv_data;      /* contents of the mvar, or NIL when empty */
  struct mqueue   mv_take;      /* queue of threads waiting for take (only when empty) */
  struct mqueue   mv_put;       /* queue of threads waiting for put (only when full) */
  struct mqueue   mv_read;      /* queue of threads waiting for read (only when empty) */
  bool            mv_mark;      /* marked as accessible */
};

#if WANT_ENGINES
static INLINE bool
mbox_has_waiters(struct engine *eng)
{
  return eng->mailbox && (eng->mailbox->mv_take.mq_head || eng->mailbox->mv_read.mq_head);
}

static void check_mailbox(struct engine *eng);
static value_t send_engine_msg(engine_id_t target_id, struct bytestring bs);
#if WANT_IO_POLL
static bool mbox_sleep(struct engine *eng);
static void mbox_awake(struct engine *eng);
#else
static void mbox_wait(struct engine *eng, int64_t usecs);
#endif
#endif  /* WANT_ENGINES */
static const counter_t slice = SLICE;     /* normal time slice;
                                           * on an M4 Mac this is about 0.3ms */
#if WANT_SAMPLE
#if !defined(SAMPLE_INTERVAL)
#define SAMPLE_INTERVAL   1000  /* the default number of reductions per sample */
#endif
#if !defined(SAMPLE_THRESHOLD)
#define SAMPLE_THRESHOLD  8     /* the default number of samples as the outermost node before a node is hot */
#endif
/* For testing the JIT: with -DJIT_DEFAULT=1 a runtime has +RTS -j on from the
 * start, so a test suite runs with it; add, e.g., -DSAMPLE_INTERVAL=10
 * -DSAMPLE_THRESHOLD=2 to have nearly everything compiled. */
#if !defined(JIT_DEFAULT)
#define JIT_DEFAULT 0
#endif
counter_t sample_interval = JIT_DEFAULT ? SAMPLE_INTERVAL : 0; /* reductions per sample (+RTS -S, -j); 0 means no sampling */
int sample_report_on = 0;           /* +RTS -S: report the hottest nodes at exit */
int jit_auto = JIT_DEFAULT;         /* +RTS -j / -nj: compile the nodes that get hot */
/* What glob_slice counts down from: a time slice, or a sample interval when sampling. */
#define SLICE_LEN (sample_interval ? sample_interval : slice)
#else
#define SLICE_LEN slice
#endif

/****** StablePtr ******/

#if WANT_ENGINES
/* Pack (engine_id - 1, slot_index) into a StablePtr word so apply_sp() and
 * hs_free_stable_ptr() route back to the owning engine even from external OS
 * threads, and cross-engine misuse is detected.  Because the main engine has
 * id == 1, its StablePtr values remain 1, 2, ... */
#if WORD_SIZE >= 64
#define SP_IDX_BITS 32
#else
#define SP_IDX_BITS 16
#endif
#define SP_IDX_MASK       (((uvalue_t)1 << SP_IDX_BITS) - 1)
#define SP_ENG_MAX        (((uvalue_t)1 << (WORD_SIZE - SP_IDX_BITS)) - 1)
#define SP_MAKE(eid, idx) ((((uvalue_t)((eid) - 1)) << SP_IDX_BITS) | (uvalue_t)(idx))
#define SP_ENG_ID(sp)     ((engine_id_t)(((uvalue_t)(sp) >> SP_IDX_BITS) + 1))
#define SP_INDEX(sp)      ((size_t)((uvalue_t)(sp) & SP_IDX_MASK))
#endif

static void
init_stableptr(struct engine *eng)
{
  eng->sp_table = mmalloc(eng->sp_capacity * sizeof(NODEPTR)); /* stable pointer table, all free */
  for (size_t i = 0; i < eng->sp_capacity; i++)
    eng->sp_table[i] = NIL_NODEPTR;
}

static uvalue_t
new_stableptr(struct engine *eng, NODEPTR n)
{
  size_t i;

  COUNT(eng->num_stable_alloc);
  /* Linear search for an empty slot. */
  /* Not ideal, but fine for a small number of StablePtr. */
  for(i = 1; i < eng->sp_capacity; i++) { /* index 0 reserved according to the spec */
    if (is_NIL(eng->sp_table[i]))
      break;
  }
#if WANT_ENGINES
  if (eng->id <= NO_ENGINE_ID || (uvalue_t)(eng->id - 1) > SP_ENG_MAX || i > SP_IDX_MASK)
    ERR("new_stableptr");
#endif
  if (i == eng->sp_capacity) {
    /* table is full, so double its size */
    size_t old_sz = eng->sp_capacity * sizeof(NODEPTR);
    eng->sp_capacity *= 2;
    eng->sp_table = mrealloc_sz(eng->sp_table, old_sz, eng->sp_capacity * sizeof(NODEPTR));
    for(size_t j = i; j < eng->sp_capacity; j++)
      eng->sp_table[j] = NIL_NODEPTR;
  }
  eng->sp_table[i] = n;
  eng->sp_count++;
#if WANT_ENGINES
  return SP_MAKE(eng->id, i);
#else
  return (uvalue_t)i;
#endif
}

static NODEPTR
deref_stableptr(struct engine *eng, uvalue_t sp)
{
#if WANT_ENGINES
  if (SP_ENG_ID(sp) != eng->id)
    ERR("deref_stableptr");
  size_t idx = SP_INDEX(sp);
#else
  size_t idx = (size_t)sp;
#endif
  if (idx >= eng->sp_capacity || is_NIL(eng->sp_table[idx]))
    ERR("deref_stableptr");
  return eng->sp_table[idx];
}

static void
free_stableptr(struct engine *eng, uvalue_t sp)
{
#if WANT_ENGINES
  if (SP_ENG_ID(sp) != eng->id)
    ERR("free_stableptr");
  size_t idx = SP_INDEX(sp);
#else
  size_t idx = (size_t)sp;
#endif
  if (idx >= eng->sp_capacity || is_NIL(eng->sp_table[idx]))
    ERR("free_stableptr");
  COUNT(eng->num_stable_free);
  eng->sp_table[idx] = NIL_NODEPTR;
  eng->sp_count--;
}

/* The order of these must be kept in sync with Control.Exception.Internal.rtsExn
 * and eval_asm_defs_<arch>.h (ASM_EXN_*, rebuild with `make gen-asm-defs`). */
enum rts_exn { exn_stackoverflow, exn_heapoverflow, exn_threadkilled, exn_userinterrupt,
               exn_dividebyzero, exn_blockedmvar, exn_blockedstm, exn_overflow,
               exn_serialize, exn_deserialize, exn_nontermination, exn_last };

NORETURN void raise_exn(struct engine *eng, NODEPTR exn);
struct mvar* new_mvar(struct engine *eng);
NODEPTR take_mvar(struct engine *eng, bool try, struct mvar *mv);
NORETURN void die_exn(struct engine *eng, NODEPTR exn);
static const char *exn_msg(struct engine *eng, NODEPTR exn);
void thread_intr(struct engine *eng, struct mthread *mt);
void check_thrown(struct engine *eng, bool intr);
int put_mvar(struct engine *eng, bool try, struct mvar *mv, NODEPTR v);
NODEPTR mkInt(struct engine *eng, value_t i);
NODEPTR mkInt64(struct engine *eng, int64_t i);
NODEPTR mkFlt32(struct engine *eng, flt32_t d);
NODEPTR mkFlt64(struct engine *eng, flt64_t d);
NODEPTR mkPtr(struct engine *eng, void* p);
struct mthread* new_thread(struct engine *eng, NODEPTR root);
void gc(struct engine *eng);
void async_throwto(struct engine *eng, struct mthread*, NODEPTR);

#if WANT_STDIO
void pp(struct engine *eng, FILE*, NODEPTR);
#endif

#define combS               mk_TAG(T_S)
#define combK               mk_TAG(T_K)
#define combA               mk_TAG(T_A)
#define combI               mk_TAG(T_I)
#define combB               mk_TAG(T_B)
#define combC               mk_TAG(T_C)
#define combZ               mk_TAG(T_Z)
#define combU               mk_TAG(T_U)
#define combK2              mk_TAG(T_K2)
#define combBB              mk_TAG(T_BB)
#define combCC              mk_TAG(T_CC)
#define combCCB             mk_TAG(T_CCB)
#define combP               mk_TAG(T_P)
#define combR               mk_TAG(T_R)
#define combIOBIND          mk_TAG(T_IO_BIND)
#define combIORETURN        mk_TAG(T_IO_RETURN)
#define combIOTHEN          mk_TAG(T_IO_THEN)
#define combSETMASKINGSTATE mk_TAG(T_IO_SETMASKINGSTATE)
#define combPERFORMIO       mk_TAG(T_IO_PERFORMIO)
#define combTAKEMVAR        mk_TAG(T_IO_TAKEMVAR)
#define combBININT1         mk_TAG(T_BININT1)
#define combBININT2         mk_TAG(T_BININT2)
#define combUNINT1          mk_TAG(T_UNINT1)
#define combBININT64_1      mk_TAG(T_BININT64_1)
#define combBININT64_2      mk_TAG(T_BININT64_2)
#define combUNINT64_1       mk_TAG(T_UNINT64_1)
#define combBINFLT1         mk_TAG(T_BINFLT1)
#define combBINFLT2         mk_TAG(T_BINFLT2)
#define combUNFLT1          mk_TAG(T_UNFLT1)
#define combBINDBL1         mk_TAG(T_BINDBL1)
#define combBINDBL2         mk_TAG(T_BINDBL2)
#define combUNDBL1          mk_TAG(T_UNDBL1)
#define combBINBS1          mk_TAG(T_BINBS1)
#define combBINBS2          mk_TAG(T_BINBS2)
#define combBINZ1           mk_TAG(T_BINZ1)
#define combBINZ2           mk_TAG(T_BINZ2)
#define combUNZ1            mk_TAG(T_UNZ1)
#define combTHROWTO         mk_TAG(T_IO_THROWTO)
#define combCATCHR          mk_TAG(T_CATCHR)
#define combFP2P            mk_TAG(T_FP2P)

#define combFalse           mk_CON(V_CONSTR, 0, 0)
#define combTrue            mk_CON(V_CONSTR, 1, 0)
#define combNothing         mk_CON(V_CONSTR, 0, 0)
#define combJust            mk_CON(V_CONSTR, 1, 1)
#define combUnit            mk_CON(V_CONSTR, 0, 0)
#define combNil             mk_CON(V_CONSTR, 0, 0)
#define combCons            mk_CON(V_CONSTR, 1, 2)
#define combPair            mk_CON(V_CONSTR, 0, 2)
#define combLT              mk_CON(V_CONSTR, 0, 0)
#define combEQ              mk_CON(V_CONSTR, 1, 0)
#define combGT              mk_CON(V_CONSTR, 2, 0)

/*******************************/

#if WANT_SIGINT
volatile sig_atomic_t has_sigint = 0;
void
handle_sigint(int s)
{
  (void)s;
  has_sigint = 1;
}
#endif

#if WANT_THREADS
static void ffi_check_evaluator(struct engine *eng);
#endif

/* Run GC and verify at least k nodes are free afterward. */
ASM_EXTERN NOINLINE void
gc_for(struct engine *eng, size_t k)
{
#if WANT_THREADS
  ffi_check_evaluator(eng);     /* not on an OS thread that makes a foreign call */
#endif
  gc(eng);
  if (k >= eng->num_free)
    ERR("heap exhausted");
}

/* Recompute gc_free_floor from the current num_free.  The soft
 * threshold for cells in use (excluding the permanent heap_start
 * cells) is max(gc_soft_cells, 1.5 * live), where live is the
 * post-collection in-use count usable - num_free; backing off to
 * 1.5x live stops a live set that already passes the soft limit
 * from recollecting every few allocations.  If the threshold
 * reaches the usable heap size the floor is 0, so the soft limit
 * never fires early and collection happens only on exhaustion,
 * as without -g.  Callers compare the global num_free (unclaimed
 * cells) against gc_free_floor: it is reset wholesale by gc() and
 * init_nodes(), the only places this is called, and between those
 * points bump_refill only ever decreases it, so the comparison is
 * conservative (it may fire while the current bump run still has
 * spare cells, never late). */
static void
gc_update_free_floor(struct engine *eng)
{
  counter_t usable = (eng->params.heap_size > eng->heap_start) ? (counter_t)(eng->params.heap_size - eng->heap_start) : 0;
  counter_t live   = (eng->num_free <= usable) ? (usable - eng->num_free) : eng->num_marked;
  counter_t thr    = live + live / 2;
  counter_t soft   = (counter_t)eng->params.gc_soft_cells;
  if (thr < soft) thr = soft;
  eng->gc_free_floor = (soft && thr < usable) ? (usable - thr) : 0;

  /* External (malloc'd) memory threshold before triggering GC.
   * At least EXT_GC_BYTES (or 1.5x live cell heap if larger),
   * capped at the usable cell heap size so a small -H lowers it too. */
  size_t top = (size_t)usable * sizeof(struct node);
  size_t lim = (size_t)live * sizeof(struct node);
  lim += lim / 2;
  if (lim < EXT_GC_BYTES) lim = EXT_GC_BYTES;
  eng->ext_limit = (lim < top) ? lim : top;
  eng->ext_bytes = 0;
}

/* Check that there are k nodes available, if not then GC.  The
 * soft-limit trigger is suppressed while a collection is already
 * running (gc_depth, e.g. a finalizer allocating): a nested soft
 * gc() would be re-entrant, and the hard-exhaustion path below
 * still collects when k cells really are unavailable. */
static INLINE void
eng_gc_check(struct engine *eng, size_t k)
{
  if (k < eng->num_free
      && (eng->gc_depth || eng->num_free >= eng->gc_free_floor)
#if defined(__EMSCRIPTEN__)
      && eng->num_jsval_alloc < JSVAL_GC_LIMIT
#endif
      )
    return;
  gc_for(eng, k);
}

/* For the FFI */
void
gc_check(struct engine *eng, size_t k)
{
  eng_gc_check(eng, k);
}

/* Add the thread to the tail of runq */
void
add_q_tail(struct mqueue *q, struct mthread *mt)
{
  if (!q->mq_head) {
    /* q is empty, so mt goes first */
    q->mq_head = mt;
  } else {
    /* link mt to the end of the runq */
    q->mq_tail->mt_queue = mt;
  }
  q->mq_tail = mt;               /* mt is now last */
  mt->mt_queue = 0;           /* mt is last, so no next */
}

void
add_runq_tail(struct engine *eng, struct mthread *mt)
{
  mt->mt_state = ts_runnable;
  add_q_tail(&eng->runq, mt);
}

/* Add the thread to the head of runq */
void
add_runq_head(struct engine *eng, struct mthread *mt)
{
  mt->mt_state = ts_runnable;
  mt->mt_queue = eng->runq.mq_head;
  eng->runq.mq_head = mt;
  if (!eng->runq.mq_tail)
    eng->runq.mq_tail = mt;           /* runq was empty */
}

/* Add the thread k to runq right after mt, which is in runq */
void
add_runq_after(struct engine *eng, struct mthread *mt, struct mthread *k)
{
  k->mt_state = ts_runnable;
  k->mt_queue = mt->mt_queue;
  mt->mt_queue = k;
  if (eng->runq.mq_tail == mt)
    eng->runq.mq_tail = k;            /* mt was last */
}

struct mthread*
remove_q_head(struct mqueue *q)
{
  struct mthread *mt = q->mq_head; /* front thread */
  if (!mt)
    return 0;
  q->mq_head = mt->mt_queue;       /* skip to next thread */
  if (!q->mq_head)
    q->mq_tail = 0;                /* q is now empty */
  return mt;
}

int
find_and_unlink(struct mqueue *mq, struct mthread *mt)
{
  struct mthread **mtp;

  for(mtp = &mq->mq_head; *mtp && *mtp != mt; mtp = &(*mtp)->mt_queue)
    ;
  if (!*mtp)
    return 0;                   /* not found */
  *mtp = mt->mt_queue;          /* unlink */
  if (*mtp)
    return 1;                   /* the unlinked thread was not the tail */
  if (mq->mq_head) {
    for (mt = mq->mq_head; mt->mt_queue; mt = mt->mt_queue)
      ;                         /* find the last element */
    mq->mq_tail = mt;
  } else {
    /* q is empty */
    mq->mq_tail = 0;
  }
  return 1;
}

struct rnf_state {
  bits_t           *rs_done;         /* visited-node bitmap to free on unwind */
  struct handler   *rs_hdl;          /* cur_handler active when rnf() started */
  struct rnf_state *rs_old;
};
#if THREAD_DEBUG
const bool thread_trace = false;
#endif  /* THREAD_DEBUG */

#if WANT_THREADS
/* Drop any unconsumed finished foreign call on mt, preserving errno. */
static INLINE void
ffi_drop(struct mthread *mt)
{
  if (mt && mt->mt_ffi) {
#if WANT_ERRNO
    int saved_errno = errno;
#endif
    FREE(mt->mt_ffi);
    mt->mt_ffi = 0;
#if WANT_ERRNO
    errno = saved_errno;
#endif
  }
}
#endif  /* WANT_THREADS */

/* clean up temporary engine state to prepare for rescheduling */
void
cleanup(struct engine *eng, struct mthread *mt, enum th_state ts)
{
  /* We are going to reschedule, so clean up thread state:
   *  stack pointer
   *  error handlers
   */
#if THREAD_DEBUG
  if (thread_trace)
    printf("cleanup: %d state=%d\n", (int)mt->mt_id, ts);
#endif  /* THREAD_DEBUG */
  mt->mt_slice = STACK_INDEX(eng->stack_ptr); /* we need this many reductions to just reach where we left off */
  mt->mt_state = ts;
#if WANT_THREADS
  /* If the thread is blocking on another primitive (not a preemptive slice-end
   * yield), any unconsumed foreign-call result is stale and must not match a
   * later call. */
  if (ts != ts_runnable)
    ffi_drop(mt);
#endif
#if WANT_ERRNO
  mt->mt_errno = errno;
#endif
  CLEARSTK();                 /* reset stack */
  eng->doing_rnf = false;
  for (struct rnf_state *rs = eng->cur_rnf; rs; rs = rs->rs_old)
    FREE_SZ(rs->rs_done, eng->free_map_nwords * sizeof(bits_t));
  eng->cur_rnf = 0;
  /* free all error handlers */
  for (struct handler *h = eng->cur_handler; h; ) {
    struct handler *n = h;
    h = h->hdl_old;
    FREE(n);
  }
  eng->cur_handler = 0;
  eng->jit_frame_top = NULL;
  eng->rnf_jf = NULL;
}

#if WANT_JIT
static void jit_checkpoint_frames(struct engine *eng);
static void jit_restore_self_loops(struct engine *eng, struct jit_frame *stop);

/* Permanent D_INT node (< heap_start) for an RTS exception code, safe to embed
 * directly in JIT code without a jd_refs slot. */
static INLINE NODEPTR
rts_exn_int(struct engine *eng, enum rts_exn e)
{
  return eng->intTable[e - LOW_INT];
}
#endif

/* reschedule, does not return */
NORETURN void
resched(struct engine *eng, struct mthread *mt, enum th_state ts)
{
#if WANT_JIT
  if (eng->jit_frame_top)
    jit_checkpoint_frames(eng);
#endif
  cleanup(eng, mt, ts);
  MHS_LONGJMP(eng->sched, mt_resched);
}

#if THREAD_DEBUG
void
dump_q(const char *s, struct mqueue q)
{
  printf("   %s=[", s);
  for(struct mthread *mt = q.mq_head; mt; mt = mt->mt_queue) {
    printf("%d ", (int)mt->mt_id);
  }
  printf("]\n");
}
#endif  /* THREAD_DEBUG */

/* Foreign export / apply_sp callback request.
 * When called from another OS thread (cb_async = true), this lives on the
 * caller's C stack while it waits on cb_cond, and contains only C values (no
 * NODEPTRs, so GC never needs to scan ffi_cb_queue). */
enum ffi_cb_kind { CB_EXPORT, CB_APPLY_SP, CB_GC };

struct ffi_cb {
#if WANT_THREADS
  struct ffi_cb    *cb_next;      /* next in ffi_cb_queue */
  cnd_t             cb_cond;      /* caller waits here until cb_done */
  bool              cb_done;      /* evaluator has finished the callback */
  bool              cb_async;     /* true: another OS thread waits on cb_cond */
  bool              cb_from_pool; /* true: caller is an FFI pool thread */
#endif
  enum ffi_cb_kind  cb_kind;
  int               cb_export;    /* index into xffe_table (CB_EXPORT) */
  uvalue_t          cb_sp;        /* StablePtr (CB_APPLY_SP) */
  bool              cb_io;        /* IO action vs pure value */
  const char       *cb_args;      /* argument type codes */
  char              cb_ret;       /* result type code */
  int               cb_nargs;     /* number of arguments */
  union mhs_ffi_val *cb_vals;     /* cb_nargs arguments, then result slot */
#if WANT_ERRNO
  int               cb_errno;     /* caller's errno in, callback's errno out */
#endif
};

static NODEPTR ffe_build_cb(struct engine *eng, struct ffi_cb *cb);
static void ffe_complete_cb(struct engine *eng, struct mthread *mt, NODEPTR res);

#if WANT_THREADS
/***************** FOREIGN CALLS ON OTHER OS THREADS *****************/
/*
 * All Haskell threads of an engine run on one OS thread, its evaluator, so while
 * a C function runs nothing else in that engine does.  A foreign import that is
 * not marked unsafe (so one that is safe or interruptible, or has no safety
 * annotation) is therefore called on another OS thread, a pool thread of that
 * engine, when another Haskell thread could run in the meantime (or when C could
 * call back into Haskell).  The function for such an import, which the
 * FFISAFECALL macro in mhsffi.h defines, puts the arguments in an array of C
 * values and calls mhs_ffi_call().
 *
 * The Haskell thread waits as it does for a file descriptor: it leaves the run
 * queue and is rescheduled, which discards its stack.  When the call is done the
 * thread becomes runnable, executes the import again, and this time mhs_ffi_call()
 * finds the finished call and returns its result.
 *
 * Only the evaluator touches the heap, the stack and the queues of Haskell threads.
 * A pool thread sees the C values of a call, and the variables that eng->ffi_mtx
 * protects; there is no lock on the run queue.  The evaluator moves the finished
 * calls to their Haskell threads in check_ffi().
 *
 * A thread that waits for a call is not interrupted: an exception thrown to it is
 * raised when the call has returned.
 *
 * Each OS thread belonging to an engine (either its evaluator while running, or
 * one of its pool threads) stores a pointer to that engine in C11 TLS
 * (this_engine_key).  When C code on another OS thread calls back into Haskell
 * (a foreign export, apply_sp, hs_perform_gc, or hs_free_stable_ptr), it finds
 * the target engine (glob_engine for foreign exports, this_engine or glob_engine
 * for StablePtr/GC), packs its C arguments into a stack-local struct ffi_cb,
 * posts it to eng->ffi_cb_queue, wakes the evaluator, and waits on cb_cond.
 * The evaluator spawns a fresh green thread for the callback in check_ffi() (so
 * callbacks can freely block on MVars, forkIO, and make nested safe FFI calls),
 * and signals cb_cond with the result and errno when that green thread finishes.
 */

/* The most pool threads that wait for a call.  A call for which no thread waits
 * gets a new thread, and a thread that finds this many waiting already ends. */
#if !defined(THREAD_MAX_IDLE)
#define THREAD_MAX_IDLE 4
#endif

/* The size of the C stack of a pool thread, in bytes. */
#if !defined(THREAD_STACK_SIZE)
#define THREAD_STACK_SIZE (1024 * 1024)
#endif

/* A foreign call for a pool thread. */
struct ffi_job {
  struct ffi_job   *fj_next;    /* next in ffi_todo or ffi_done */
  struct mthread   *fj_thread;  /* the Haskell thread that waits for the call */
  void            (*fj_run)(union mhs_ffi_val *); /* makes the call */
  int               fj_nargs;   /* number of arguments */
#if WANT_ERRNO
  int               fj_errno;   /* errno: what the Haskell thread had, then what the call left */
#endif
  union mhs_ffi_val fj_vals[];  /* the arguments, then the result */
};

/* Deferred hs_free_stable_ptr() calls from non-evaluator OS threads. */
struct ffi_free_sp {
  struct ffi_free_sp *fs_next;
  uvalue_t            fs_sp;
};

/* Can C code possibly call back into Haskell on eng? */
static INLINE bool
ffi_can_callback(struct engine *eng)
{
  return (eng->is_glob_engine && xffe_table && xffe_table[0].ffe_name) || eng->sp_count > 0;
}

static void
ffi_put(struct ffi_queue *q, struct ffi_job *job)
{
  job->fj_next = 0;
  if (q->fq_tail)
    q->fq_tail->fj_next = job;
  else
    q->fq_head = job;
  q->fq_tail = job;
}

static void
ffi_put_cb(struct ffi_cb_queue *q, struct ffi_cb *cb)
{
  cb->cb_next = 0;
  if (q->cq_tail)
    q->cq_tail->cb_next = cb;
  else
    q->cq_head = cb;
  q->cq_tail = cb;
}

/* Wake the evaluator if it is sleeping.  Called with eng->ffi_mtx held. */
static void
ffi_wake_evaluator(struct engine *eng)
{
  if (eng->ffi_sleeping) {
    /* Clearing the flag makes this the only wake-up until the evaluator sleeps again. */
    eng->ffi_sleeping = false;
#if WANT_IO_POLL
    char c = 0;
    ssize_t r;
    do {
      r = write(eng->ffi_wake[1], &c, 1);
    } while (r < 0 && errno == EINTR);
    if (r != 1)
      FATAL("ffi_wake_evaluator: write");
#else
    cnd_signal(&eng->ffi_wake);
#endif
  }
}

/* A pool thread for engine arg: make calls from eng->ffi_todo. */
static void
ffi_worker(void *arg)
{
  struct engine *eng = (struct engine *)arg;
  set_pool_engine(eng);
  mtx_lock(&eng->ffi_mtx);
  for (;;) {
    if (eng->ffi_stopping)
      break;
    struct ffi_job *job = eng->ffi_todo.fq_head;
    if (!job) {
      if (eng->ffi_num_idle >= THREAD_MAX_IDLE)
        break;                  /* enough threads wait already, so this one ends */
      eng->ffi_num_idle++;
      cnd_wait(&eng->ffi_work, &eng->ffi_mtx);
      eng->ffi_num_idle--;
      continue;
    }
    eng->ffi_todo.fq_head = job->fj_next;
    if (!eng->ffi_todo.fq_head)
      eng->ffi_todo.fq_tail = 0;
    eng->ffi_num_todo--;
    mtx_unlock(&eng->ffi_mtx);

#if WANT_ERRNO
    errno = job->fj_errno;      /* errno belongs to the Haskell thread, not to this OS thread */
#endif
    job->fj_run(job->fj_vals);
#if WANT_ERRNO
    job->fj_errno = errno;
#endif

    mtx_lock(&eng->ffi_mtx);
    ffi_put(&eng->ffi_done, job);
    ffi_wake_evaluator(eng);
  }
  set_pool_engine(0);
  eng->ffi_num_threads--;
  if (eng->ffi_stopping && eng->ffi_num_threads == 0)
    (void)cnd_signal(&eng->ffi_stopped);
  mtx_unlock(&eng->ffi_mtx);
}

static void
ffi_init(struct engine *eng)
{
  if (eng->ffi_active)
    return;
  if (mtx_init(&eng->ffi_mtx, mtx_plain) != thrd_success ||
      cnd_init(&eng->ffi_work) != thrd_success ||
      cnd_init(&eng->ffi_stopped) != thrd_success)
    ERR("ffi_init");
#if !WANT_IO_POLL
  if (cnd_init(&eng->ffi_wake) != thrd_success)
    ERR("ffi_init");
#endif
  eng->ffi_evaluator = thrd_current();
  eng->ffi_active = true;
}

/* Stop all pool threads of eng and release its FFI thread-pool resources. */
static void
ffi_shutdown(struct engine *eng)
{
  if (!eng->ffi_active)
    return;
  mtx_lock(&eng->ffi_mtx);
  if (eng->ffi_num_in_cb > 0 || eng->ffi_cb_queue.cq_head || eng->ffi_num_cb_pending > 0) {
    /* A thread is blocked in ffi_submit_cb() waiting for a Haskell result
     * that can never arrive because this engine is terminating. */
    mtx_unlock(&eng->ffi_mtx);
    FATAL("engine terminated while an FFI pool thread was inside a Haskell callback");
  }
  eng->ffi_scheduling = false;
  eng->ffi_stopping = true;
  (void)cnd_broadcast(&eng->ffi_work);
  while (eng->ffi_num_threads > 0 || eng->ffi_num_cb_waiters > 0)
    (void)cnd_wait(&eng->ffi_stopped, &eng->ffi_mtx);
  struct ffi_job *todo = eng->ffi_todo.fq_head;
  struct ffi_job *done = eng->ffi_done.fq_head;
  struct ffi_free_sp *fsp = eng->ffi_free_sp_head;
  eng->ffi_todo.fq_head = eng->ffi_todo.fq_tail = 0;
  eng->ffi_done.fq_head = eng->ffi_done.fq_tail = 0;
  eng->ffi_free_sp_head = 0;
  mtx_unlock(&eng->ffi_mtx);

  while (todo) {
    struct ffi_job *next = todo->fj_next;
    FREE(todo);
    todo = next;
  }
  while (done) {
    struct ffi_job *next = done->fj_next;
    FREE(done);
    done = next;
  }
  while (fsp) {
    struct ffi_free_sp *next = fsp->fs_next;
    free(fsp);
    fsp = next;
  }
#if WANT_IO_POLL
  if (eng->ffi_wake_open) {
    close(eng->ffi_wake[0]);
    close(eng->ffi_wake[1]);
    eng->ffi_wake_open = false;
  }
#else
  cnd_destroy(&eng->ffi_wake);
#endif
  cnd_destroy(&eng->ffi_stopped);
  cnd_destroy(&eng->ffi_work);
  mtx_destroy(&eng->ffi_mtx);
  eng->ffi_active = false;
}

/* Give a call to eng's pool.  Returns false if there is no thread to make it. */
static bool
ffi_submit(struct engine *eng, struct ffi_job *job)
{
  bool ok = true;

  mtx_lock(&eng->ffi_mtx);
  if (eng->ffi_num_todo < eng->ffi_num_idle) {
    /* A waiting thread is left for this call.  (A thread that has been woken
     * but has not run yet still counts as waiting, and so does its call as todo.) */
    cnd_signal(&eng->ffi_work);
  } else if (thread_create(ffi_worker, eng, THREAD_STACK_SIZE)) {
    eng->ffi_num_threads++;
    if (eng->ffi_num_threads > eng->ffi_max_threads)
      eng->ffi_max_threads = eng->ffi_num_threads;
  } else if (eng->ffi_num_threads == 0) {
    ok = false;                 /* no new thread, and none that will get to it later */
  }
  if (ok) {
    ffi_put(&eng->ffi_todo, job);
    eng->ffi_num_todo++;
  }
  mtx_unlock(&eng->ffi_mtx);
  return ok;
}

/* Submit a callback from a non-evaluator OS thread and wait for its result.
 * When unlock_runtime is true, runtime_mtx is held on entry and released once
 * eng->ffi_mtx is acquired (keeping eng alive until ffi_num_cb_waiters is bumped). */
static void
ffi_submit_cb_ex(struct engine *eng, struct ffi_cb *cb, bool unlock_runtime)
{
  if (cnd_init(&cb->cb_cond) != thrd_success) {
    if (unlock_runtime)
      mtx_unlock(&runtime_mtx);
    FATAL("ffi_submit_cb: cnd_init");
  }
  cb->cb_done = false;
  cb->cb_async = true;
  cb->cb_from_pool = (get_this_engine() == eng);
  mtx_lock(&eng->ffi_mtx);
  if (unlock_runtime)
    mtx_unlock(&runtime_mtx);
  if (!eng->ffi_scheduling || eng->ffi_stopping) {
    /* Nothing would take the callback, so this OS thread would wait for ever. */
    mtx_unlock(&eng->ffi_mtx);
    cnd_destroy(&cb->cb_cond);
    FATAL("Haskell was called from another OS thread while the OS thread of the runtime is not running Haskell");
  }
  eng->ffi_num_cb_waiters++;
  eng->ffi_num_cb_pending++;
  ffi_put_cb(&eng->ffi_cb_queue, cb);
  ffi_wake_evaluator(eng);
  while (!cb->cb_done)
    (void)cnd_wait(&cb->cb_cond, &eng->ffi_mtx);
  eng->ffi_num_cb_waiters--;
  if (eng->ffi_stopping && eng->ffi_num_cb_waiters == 0)
    (void)cnd_signal(&eng->ffi_stopped);
  mtx_unlock(&eng->ffi_mtx);
  cnd_destroy(&cb->cb_cond);
}

static void
ffi_submit_cb(struct engine *eng, struct ffi_cb *cb)
{
  ffi_submit_cb_ex(eng, cb, false);
}

/* Tell the other OS threads whether the evaluator runs the scheduler, see ffi_submit_cb(). */
static void
ffi_set_scheduling(struct engine *eng, bool on)
{
  if (!eng->ffi_active)
    return;
  mtx_lock(&eng->ffi_mtx);
  if (on)
    eng->ffi_evaluator = thrd_current();
  eng->ffi_scheduling = on;
  mtx_unlock(&eng->ffi_mtx);
}

/* Queue hs_free_stable_ptr() from a non-evaluator OS thread.
 * When unlock_runtime is true, runtime_mtx is held on entry and released once
 * eng->ffi_mtx is acquired (preventing teardown of eng in between). */
static void
ffi_submit_free_sp_ex(struct engine *eng, uvalue_t sp, bool unlock_runtime)
{
  struct ffi_free_sp *f = malloc(sizeof *f);
  if (!f) {
    if (unlock_runtime)
      mtx_unlock(&runtime_mtx);
    FATAL("ffi_submit_free_sp: malloc");
  }
  f->fs_sp = sp;
  mtx_lock(&eng->ffi_mtx);
  if (unlock_runtime)
    mtx_unlock(&runtime_mtx);
  if (eng->ffi_stopping) {
    mtx_unlock(&eng->ffi_mtx);
    free(f);
    return;
  }
  f->fs_next = eng->ffi_free_sp_head;
  eng->ffi_free_sp_head = f;
  mtx_unlock(&eng->ffi_mtx);
}

static void
ffi_submit_free_sp(struct engine *eng, uvalue_t sp)
{
  ffi_submit_free_sp_ex(eng, sp, false);
}

/* Process finished foreign calls, pending callbacks, and deferred StablePtr frees. */
static void
check_ffi(struct engine *eng)
{
  struct ffi_job *job, *jnext;
  struct ffi_cb *cb, *cnext;
  struct ffi_free_sp *fsp, *fnext;

  mtx_lock(&eng->ffi_mtx);
  job = eng->ffi_done.fq_head;
  eng->ffi_done.fq_head = eng->ffi_done.fq_tail = 0;
  cb = eng->ffi_cb_queue.cq_head;
  eng->ffi_cb_queue.cq_head = eng->ffi_cb_queue.cq_tail = 0;
  fsp = eng->ffi_free_sp_head;
  eng->ffi_free_sp_head = 0;
  mtx_unlock(&eng->ffi_mtx);

  for (; fsp; fsp = fnext) {
    fnext = fsp->fs_next;
    free_stableptr(eng, fsp->fs_sp);
    free(fsp);
  }

  for (; job; job = jnext) {
    struct mthread *mt = job->fj_thread;
    jnext = job->fj_next;
    mt->mt_ffi = job;           /* mhs_ffi_call() takes the result from it */
    eng->ffi_num_waiting--;
    add_runq_tail(eng, mt);
#if THREAD_DEBUG
    if (thread_trace)
      printf("check_ffi: %d done\n", (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
  }

  for (; cb; cb = cnext) {
    cnext = cb->cb_next;
    if (cb->cb_kind == CB_GC) {
      gc(eng);
      mtx_lock(&eng->ffi_mtx);
      eng->ffi_num_cb_pending--;
      cb->cb_done = true;
      (void)cnd_signal(&cb->cb_cond);
      mtx_unlock(&eng->ffi_mtx);
      continue;
    }
    NODEPTR root = ffe_build_cb(eng, cb);
    struct mthread *ct = new_thread(eng, root);
    ct->mt_cb = cb;
#if WANT_ERRNO
    ct->mt_errno = cb->cb_errno;
#endif
    if (cb->cb_from_pool)
      eng->ffi_num_in_cb++;
#if THREAD_DEBUG
    if (thread_trace)
      printf("check_ffi: spawned callback thread %d\n", (int)ct->mt_id);
#endif  /* THREAD_DEBUG */
  }
}

#if WANT_IO_POLL
/* The evaluator is going to sleep in poll().  Returns false if a call or callback
 * is ready already.  Otherwise the next one writes a byte to eng->ffi_wake. */
static bool
ffi_sleep(struct engine *eng)
{
  bool r;

  if (!eng->ffi_wake_open) {
    if (pipe(eng->ffi_wake) < 0)
      ERR("ffi_sleep: pipe");
    for (int i = 0; i < 2; i++)
      (void)fcntl(eng->ffi_wake[i], F_SETFD, FD_CLOEXEC); /* not for the processes we start */
    eng->ffi_wake_open = true;
  }
  mtx_lock(&eng->ffi_mtx);
  r = !eng->ffi_done.fq_head && !eng->ffi_cb_queue.cq_head;
  eng->ffi_sleeping = r;
  mtx_unlock(&eng->ffi_mtx);
  return r;
}

/* The evaluator is back from the poll() that followed ffi_sleep(). */
static void
ffi_awake(struct engine *eng)
{
  bool woken;

  mtx_lock(&eng->ffi_mtx);
  woken = !eng->ffi_sleeping;   /* a worker/caller cleared it, and wrote the byte before unlocking */
  eng->ffi_sleeping = false;
  mtx_unlock(&eng->ffi_mtx);
  if (woken) {
    char c;
    ssize_t r;
    do {
      r = read(eng->ffi_wake[0], &c, 1);
    } while (r < 0 && errno == EINTR);
    if (r != 1)
      FATAL("ffi_awake: read");
  }
}
#else  /* WANT_IO_POLL */
/* The evaluator sleeps until a foreign call or callback arrives, or until usecs
 * microseconds have passed if usecs is not negative.  It can also wake up early. */
static void
ffi_wait(struct engine *eng, int64_t usecs)
{
  mtx_lock(&eng->ffi_mtx);
  if (!eng->ffi_done.fq_head && !eng->ffi_cb_queue.cq_head && usecs != 0) {
    eng->ffi_sleeping = true;
    if (usecs < 0) {
      (void)cnd_wait(&eng->ffi_wake, &eng->ffi_mtx);
    } else {
      if (usecs > 86400LL * 1000000)
        usecs = 86400LL * 1000000; /* avoid time_t overflow; caller loops on wakeup */
      struct timespec ts;
      (void)timespec_get(&ts, TIME_UTC);
      ts.tv_sec += (time_t)(usecs / 1000000);
      ts.tv_nsec += (long)(usecs % 1000000) * 1000;
      if (ts.tv_nsec >= 1000000000) {
        ts.tv_sec++;
        ts.tv_nsec -= 1000000000;
      }
      (void)cnd_timedwait(&eng->ffi_wake, &eng->ffi_mtx, &ts);
    }
    eng->ffi_sleeping = false;
  }
  mtx_unlock(&eng->ffi_mtx);
}
#endif  /* WANT_IO_POLL */

/* Is the calling OS thread different from eng's evaluator thread? */
static bool
ffi_on_other_thread(struct engine *eng)
{
  if (!eng->ffi_active)
    return false;
  mtx_lock(&eng->ffi_mtx);
  bool other = !thrd_equal(thrd_current(), eng->ffi_evaluator);
  mtx_unlock(&eng->ffi_mtx);
  return other;
}

/* Code that needs the evaluator checks that it is not on another OS thread. */
static void
ffi_check_evaluator(struct engine *eng)
{
  if (ffi_on_other_thread(eng))
    FATAL("a foreign import that is not marked unsafe called an evaluator-only entry point from another OS thread");
}

/* Can no other Haskell thread run while mt, the running thread, makes a foreign call?
 * Then the call can be made on this OS thread, provided C cannot call back into
 * Haskell (if exports or StablePtrs exist, run on a pool thread so callbacks can
 * freely block, forkIO, and re-enter C without a C frame on the evaluator stack). */
static bool
ffi_alone(struct engine *eng, struct mthread *mt)
{
  if (mt->mt_queue || eng->timeq.mq_head || eng->pollq.mq_head || eng->ffi_num_waiting || ffi_can_callback(eng))
    return false;
#if WANT_SIGINT
  if (eng->is_glob_engine && mt->mt_id != MAIN_THREAD)
    return false;
#endif
  return true;
}

/* Make a foreign call, see mhsffi.h. */
void
mhs_ffi_call(struct engine *eng, void (*run)(union mhs_ffi_val *), union mhs_ffi_val *vals, int nargs)
{
  struct mthread *mt = eng->runq.mq_head; /* the running thread */
  size_t size = (size_t)nargs * sizeof *vals;
  struct ffi_job *job;

  if (mt && mt->mt_ffi) {
    /* An exception that was thrown to the thread during the call is raised now
     * that the call has returned, unless it is masked.  It drops the result. */
    check_thrown(eng, false);
    /* A call made for this thread is done, and normally this is the second
     * execution of that call.  The thread can also have got here another way,
     * e.g., when a thread that shares the redex has reduced it in the meantime;
     * then the finished call is of no use.  So the result belongs to this call
     * if the function and the arguments are the same.  The node of the redex
     * does not identify the call, some primitives make a new one when they are
     * executed again. */
    job = mt->mt_ffi;
    mt->mt_ffi = 0;
    bool same = job->fj_run == run && job->fj_nargs == nargs && memcmp(job->fj_vals, vals, size) == 0;
    if (same)
      vals[nargs] = job->fj_vals[nargs];
#if WANT_ERRNO
    int call_errno = same ? job->fj_errno : errno;
#endif
    FREE(job);
#if WANT_ERRNO
    errno = call_errno;         /* what the call left, or our own errno before FREE() */
#endif
    if (same)
      return;
  }

  if (!mt || eng->in_raise || eng->in_direct_callback || ffi_alone(eng, mt)) {
    run(vals);
    return;
  }

#if WANT_ERRNO
  int saved_errno = errno;      /* the thread's errno, which the work below must not change */
#endif
  if (!eng->ffi_active)
    ffi_init(eng);
  job = mmalloc(sizeof *job + size + sizeof *vals);
  job->fj_thread = mt;
  job->fj_run = run;
  job->fj_nargs = nargs;
#if WANT_ERRNO
  job->fj_errno = saved_errno;
#endif
  memcpy(job->fj_vals, vals, size);
  job->fj_vals[nargs].u = 0;    /* the result, if run does not store one */
  if (!ffi_submit(eng, job)) {
    FREE(job);
#if WANT_ERRNO
    errno = saved_errno;
#endif
    run(vals);
    return;
  }
  COUNT(eng->num_ffi_thread);
#if THREAD_DEBUG
  if (thread_trace)
    printf("mhs_ffi_call: thread=%d waits\n", (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
  (void)remove_q_head(&eng->runq);
  eng->ffi_num_waiting++;
#if WANT_ERRNO
  errno = saved_errno;          /* resched() saves it for the thread */
#endif
  resched(eng, mt, ts_wait_ffi); /* the thread executes the call again when it is done */
}
#endif  /* WANT_THREADS */

/* Check if its time to wake up some threads waiting for a time. */
void
check_timeq(struct engine *eng)
{
#if defined(CLOCK_INIT)
  CLOCK_T now = CLOCK_GET();
  while (eng->timeq.mq_head && eng->timeq.mq_head->mt_at <= now) {
    struct mthread *mt = remove_q_head(&eng->timeq);
    add_runq_tail(eng, mt);
    mt->mt_at = -1;             /* indicate that the delay has expired */
#if THREAD_DEBUG
    if (thread_trace)
      printf("check_timeq: %d done\n", (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
  }
#if THREAD_DEBUG
  if (thread_trace) {
    printf("check_timeq: exit\n");
    dump_q("runq", eng->runq);
  }
#endif  /* THREAD_DEBUG */
#endif
}

void
check_pollq(struct engine *eng, int timeout)
{
#if WANT_IO_POLL
#define MAX_POLL_FDS 100
  struct pollfd fds[MAX_POLL_FDS + 2]; /* extra slots for ffi_wake and mailbox ee_wake */
  int nfds = 0;
  for(struct mthread *mt = eng->pollq.mq_head; mt; mt = mt->mt_queue) {
    if (nfds >= MAX_POLL_FDS)
      ERR("check_pollq: too many FDs");
    fds[nfds].fd = mt->mt_fd;
    fds[nfds].events = mt->mt_events;
    nfds++;
  }
#if THREAD_DEBUG
  if (thread_trace)
    printf("check_pollq: enter poll(_, %d, %d)\n", nfds, timeout);
#endif  /* THREAD_DEBUG */
#if WANT_THREADS
  /* When we are going to wait, also wait for a foreign call, callback, or mailbox message. */
  bool wake_ffi = false;
#if WANT_ENGINES
  bool wake_mbox = false;
#endif
  int poll_nfds = nfds;
  if (timeout != 0 && eng->ffi_active && (eng->ffi_num_waiting > eng->ffi_num_in_cb || ffi_can_callback(eng))) {
    if (ffi_sleep(eng)) {
      fds[poll_nfds].fd = eng->ffi_wake[0];
      fds[poll_nfds].events = POLLIN;
      poll_nfds++;
      wake_ffi = true;
    } else {
      timeout = 0;              /* a call or callback is ready already */
    }
  }
#if WANT_ENGINES
  if (timeout != 0 && mbox_has_waiters(eng)) {
    if (mbox_sleep(eng)) {
      fds[poll_nfds].fd = eng->entry->ee_wake[0];
      fds[poll_nfds].events = POLLIN;
      poll_nfds++;
      wake_mbox = true;
    } else {
      timeout = 0;              /* a message is ready already */
    }
  }
#endif
  int r = poll(fds, poll_nfds, timeout);
#if WANT_ENGINES
  if (wake_mbox)
    mbox_awake(eng);
#endif
  if (wake_ffi)
    ffi_awake(eng);
#else  /* WANT_THREADS */
  int r = poll(fds, nfds, timeout);
#endif  /* WANT_THREADS */
  if (r < 0)
    return;                     /* silently ignore errors */
  nfds = 0;
  struct mthread *next;
  for(struct mthread *mt = eng->pollq.mq_head; mt; mt = next) {
    next = mt->mt_queue;
    if (fds[nfds].revents & (mt->mt_events | POLLHUP | POLLERR | POLLNVAL)) {
      /* Some event has happened, move the thread back to the runq. */
      find_and_unlink(&eng->pollq, mt); /* remove from I/O queue */
      add_runq_tail(eng, mt);
#if THREAD_DEBUG
    if (thread_trace)
      printf("check_pollq: FD=%d thread=%d done\n", mt->mt_fd, (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
      mt->mt_fd = IO_POLL_EVENT_HAS_HAPPENED;
    }
    nfds++;
  }
#if THREAD_DEBUG
  if (thread_trace) {
    printf("check_pollq: exit\n");
    dump_q("runq", eng->runq);
  }
#endif  /* THREAD_DEBUG */
#endif  /* WANT_IO_POLL */
}

/* Wake every thread that is blocked in throwTo waiting for mt to take its
 * exception.  Called when mt takes one, and when mt finishes or dies. */
void
wake_throwto(struct engine *eng, struct mthread *mt)
{
  for (struct mthread *k; (k = remove_q_head(&mt->mt_exn->mv_read)); ) {
#if THREAD_DEBUG
    if (thread_trace)
      printf("wake_throwto: wake %d, which threw to %d\n", (int)k->mt_id, (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
    /* The exception has been delivered, so the thrower continues next: at
     * the tail of the run queue it would first wait for a slice of every
     * other runnable thread, which made a loop of killThread quadratic. */
    k->mt_throwdone = true;
    if (eng->runq.mq_head == mt)
      add_runq_after(eng, mt, k);    /* mt is the running thread (check_thrown): k goes right after it */
    else
      add_runq_head(eng, k);
  }
}

/* Take a pending exception from an exception MVar and wake any queued throwers.
 * Wake all queued throwers rather than one: if the first woken thrower is itself
 * killed before running, remaining throwers must still proceed. */
static NODEPTR
take_exn(struct engine *eng, struct mvar *mv)
{
  NODEPTR exn = mv->mv_data;
  if (!is_NIL(exn)) {
    mv->mv_data = NIL_NODEPTR;
    for (struct mthread *k; (k = remove_q_head(&mv->mv_put)); )
      add_runq_tail(eng, k);
  }
  return exn;
}

/* mt has finished or died, so it takes no more exceptions.  Release everyone
 * blocked in throwTo to it: the thrower whose exception is in mt's exception
 * MVar waits on its read queue, and further throwers wait in its put queue
 * because the MVar is full.  Each of them runs throwTo again, finds mt gone,
 * and returns. */
void
release_throwto(struct engine *eng, struct mthread *mt)
{
  wake_throwto(eng, mt);
  mt->mt_exn->mv_data = NIL_NODEPTR; /* an exception that was never taken */
  for (struct mthread *k; (k = remove_q_head(&mt->mt_exn->mv_put)); ) {
#if THREAD_DEBUG
    if (thread_trace)
      printf("release_throwto: wake %d, which threw to %d\n", (int)k->mt_id, (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
    add_runq_tail(eng, k);
  }
}

void
throwto(struct engine *eng, struct mthread *mt, NODEPTR exn)
{
#if THREAD_DEBUG
  if (thread_trace) {
    printf("throwto: id=%d\n", (int)mt->mt_id);
  }
#endif  /* THREAD_DEBUG */
  struct mthread *me = eng->runq.mq_head;

  if (mt == me) {
    /* Throwing to ourselves: if unmasked, check_thrown(false) raises immediately
     * (matching GHC).  If masked, queue the exception for the next interruption
     * point / unmask. */
    if (!is_NIL(mt->mt_exn->mv_data)) {
      me = remove_q_head(&eng->runq);
      add_q_tail(&mt->mt_exn->mv_put, me);
      resched(eng, me, ts_wait_mvar);        /* never returns */
    }
    mt->mt_exn->mv_data = exn;
    check_thrown(eng, false);
    return;
  }
  if (me->mt_throwto == mt) {
    /* We handed the exception over in an earlier execution of this throwTo and
     * blocked; being back here means the target has taken it, or has died. */
#if THREAD_DEBUG
    if (thread_trace)
      printf("throwto: id=%d delivered\n", (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
    me->mt_throwto = 0;
    return;
  }
  thread_intr(eng, mt);
  if (mt->mt_state == ts_died || mt->mt_state == ts_finished)
    return;                     /* there is nothing left to interrupt */
#if THREAD_DEBUG
  if (thread_trace) {
    printf("throwto: id=%d put exn\n", (int)mt->mt_id);
  }
#endif  /* THREAD_DEBUG */
#if defined(__EMSCRIPTEN__)
  if (eng->in_js_callback) {    /* a callback must not block, see js_throwto */
    js_throwto(eng, mt, exn);
    return;
  }
#endif  /* __EMSCRIPTEN__ */
  if (!is_NIL(mt->mt_exn->mv_data)) {
    /* Another exception is already pending on mt; wait until mt takes it or exits. */
    me = remove_q_head(&eng->runq);
    add_q_tail(&mt->mt_exn->mv_put, me);
    resched(eng, me, ts_wait_mvar);          /* never returns */
  }
  mt->mt_exn->mv_data = exn;
  /* GHC's throwTo does not return until the exception has been raised in the
   * target thread, so wait for the target to take it.  Without this the target
   * stays runnable with an exception pending, and can still run a stretch of
   * code -- and consume shared state -- before it is interrupted.
   * We wait on the read queue of the target's exception MVar: check_thrown and
   * a finishing thread wake it, and thread_intr searches it, so the wait is
   * itself interruptible. */
  me = remove_q_head(&eng->runq);
  me->mt_throwto = mt;
  me->mt_throwdone = false;
  add_q_tail(&mt->mt_exn->mv_read, me);
  /* Let the target run next.  If it is somewhere down the run queue (it was
   * runnable, or thread_intr has just put it at the tail) it would otherwise
   * take the exception only after every thread ahead of it has had a slice,
   * so killing n runnable threads cost n passes over the run queue. */
  if (mt->mt_state == ts_runnable && find_and_unlink(&eng->runq, mt))
    add_runq_head(eng, mt);
  resched(eng, me, ts_wait_mvar);     /* never returns */
}

/* mt is interrupted while it waits in throwTo.  As in GHC, an interrupted throwTo
 * has no effect: if the target has not taken mt's exception yet, take it back.
 * (It is the one in the target's exception MVar, since mt waits on its read queue
 * until the target takes it.)  The next thrower waiting to put one may then go on. */
void
revoke_throwto(struct engine *eng, struct mthread *mt)
{
  struct mthread *target = mt->mt_throwto;
  if (target && !mt->mt_throwdone) {
#if THREAD_DEBUG
    if (thread_trace)
      printf("revoke_throwto: %d revokes its exception to %d\n", (int)mt->mt_id, (int)target->mt_id);
#endif  /* THREAD_DEBUG */
    /* Take our exception back; a thread waiting to throw to target may then put its own.
     * The MVar holds our exception, so this does not block. */
    (void)take_exn(eng, target->mt_exn);
  }
  mt->mt_throwto = 0;
  mt->mt_throwdone = false;
}

void
check_thrown(struct engine *eng, bool intr)
{
  if (eng->in_raise)
    return;
  struct mthread *me = eng->runq.mq_head;
  if (me->mt_mask == mask_uninterruptible ||
      (!intr && me->mt_mask == mask_interruptible)) {
    /* interrupts are masked, so don't throw */
    return;
  }
  NODEPTR exn = take_exn(eng, me->mt_exn); /* get the exception */
  if (is_NIL(exn))
    return;            /* no thrown exception */
  /* the current thread has an async exception */
  wake_throwto(eng, me);    /* the throwTo that sent it may now return */
  revoke_throwto(eng, me);  /* we are unwinding; drop any throwTo of our own */
  /* Clear any pending resume state so a caught exception cannot leak it. */
  me->mt_mval = NIL_NODEPTR;
  me->mt_mvdone = false;
#if defined(CLOCK_INIT)
  me->mt_at = 0;
#endif
#if WANT_IO_POLL
  me->mt_fd = IO_POLL_WAITING_FOR_NONE;
#endif
#if WANT_THREADS
  /* The exception came during a foreign call.  Drop the result, so a later
   * call of the same function with the same arguments does not get it. */
  ffi_drop(me);
#endif
#if THREAD_DEBUG
  if (thread_trace)
    printf("check_thrown: exn for %d\n", (int)me->mt_id);
#endif  /* THREAD_DEBUG */

  raise_exn(eng, exn);
}

void
check_sigint(struct engine *eng)
{
#if WANT_SIGINT
  if (eng->is_glob_engine && has_sigint) {
    /* We have a signal, so send an async exception to the main thread */
    has_sigint = 0;
    for(struct mthread *mt = eng->all_threads; mt; mt = mt->mt_next) {
      if (mt->mt_id == MAIN_THREAD) {
#if THREAD_DEBUG
        if (thread_trace)
          printf("sending signal to main\n");
#endif  /* THREAD_DEBUG */
        async_throwto(eng, mt, mkInt(eng, exn_userinterrupt));
        break;
      }
    }
  }
#endif
}


/* Inlining makes very little difference */
/*static INLINE*/ void
yield(struct engine *eng)
{
  if (eng->in_raise)                 /* don't context switch when we are dying */
    return;
#if WANT_SAMPLE
  eng->sample_ticks = 0;             /* a new time slice */
#endif
  if (eng->in_direct_callback) {     /* cannot yield across an unsafe C stack frame */
    eng->glob_slice = SLICE_LEN;
    eng->num_reductions += eng->glob_slice - 1;
    return;
  }
#if WANT_ERRNO
  int saved_errno = errno;
#endif
  COUNT(eng->num_yield);
  eng->runq.mq_head->mt_num_slices++;
  // XXX should check mt_thrown here

  YIELD_EXTRA;                  /* platform specific extra stuff */

  if (eng->timeq.mq_head)
    check_timeq(eng);
#if WANT_ERRNO
  errno = saved_errno;          /* preserve errno if check_thrown() unwinds to a handler */
#endif
  check_thrown(eng, false);
  check_sigint(eng);

  if (eng->pollq.mq_head) {
    /* Check if any threads blocked on IO can be scheduled. Since we pass in a delay of 0, checking
     * for the events will not block. */
    check_pollq(eng, 0);
  }
#if WANT_THREADS
  if (eng->ffi_active && (eng->ffi_num_waiting || ffi_can_callback(eng)))
    check_ffi(eng);             /* finished foreign calls and callbacks from other OS threads */
#endif
#if WANT_ENGINES
  check_mailbox(eng);
#endif
#if WANT_ERRNO
  errno = saved_errno;
#endif

// printf("yield %p %d\n", runq, (int)stack_ptr);
#if defined(__EMSCRIPTEN__)
  if (eng->in_js_callback) {    /* a callback runs to completion, see js_yield */
    js_yield(eng);
    return;
  }
#endif  /* __EMSCRIPTEN__ */
  /* if there is nothing after in the runq then there is no need to reschedule */
  if (!eng->runq.mq_head->mt_queue && !eng->must_resched) {
#if THREAD_DEBUG
    if (thread_trace) {
      printf("yield: %d no other threads\n", (int)eng->runq.mq_head->mt_id);
      dump_q("runq", eng->runq);
    }
#endif  /* THREAD_DEBUG */
    eng->glob_slice = SLICE_LEN;
    eng->num_reductions += eng->glob_slice - 1;
    return;
  }

  eng->must_resched = false;
  /* Unlink from runq */
  struct mthread *mt = remove_q_head(&eng->runq);
  /* link into back of runq */
  add_runq_tail(eng, mt);
#if THREAD_DEBUG
  if (thread_trace) {
    printf("yield: resched %d\n", (int)mt->mt_id);
    dump_q("runq", eng->runq);
  }
#endif  /* THREAD_DEBUG */
  resched(eng, mt, ts_runnable);
}

#if WANT_SAMPLE
static void sample_node(struct engine *eng, NODEPTR n);

/* The number of reductions to the next sample: the interval, give or take a
 * quarter of it.  With a fixed interval the samples can be in step with a
 * loop of the program, and then they only ever see a few points of it: a
 * loop of 75 reductions is seen at 3 points with an interval of 1000.
 * The numbers are the same in every run. */
static INLINE int
sample_next(struct engine *eng)
{
  uint32_t span = (uint32_t)(sample_interval / 2);
  if (span == 0)
    return (int)sample_interval;
  eng->sample_rand = eng->sample_rand * 1664525u + 1013904223u;
  return (int)(sample_interval - span / 2 + (eng->sample_rand >> 16) % span);
}
#endif

/* The count down of glob_slice reached 0 while evaluating n, or in compiled
 * code, and then n is NIL.  The evaluator calls this with stack_ptr saved.
 * Without sampling this is the end of the time slice.  With sampling it is
 * time for a sample, and the time slice ends when its reductions are used up.
 * Returns the (possibly GC-updated) n. */
ASM_EXTERN NODEPTR
slice_end(struct engine *eng, NODEPTR n)
{
  /* The count down can be below 0, see T_IO_ATOMIC; count those reductions too. */
  eng->num_reductions -= eng->glob_slice;
  eng->glob_slice = 0;
#if WANT_SAMPLE
  if (sample_interval && !eng->in_raise) {
    if (!is_NIL(n)) {
#if WANT_ERRNO
      int saved_errno = errno;
#endif
      sample_node(eng, n);
#if WANT_ERRNO
      errno = saved_errno;
#endif
    }
    if (++eng->sample_ticks * sample_interval < slice && !eng->must_resched) {
      /* yield() counts one reduction less than the count down, so this makes
       * the number of reductions the same as without sampling. */
      eng->glob_slice = sample_next(eng);
      eng->num_reductions += eng->glob_slice;
      return n;
    }
    eng->sample_ticks = 0;
  }
#endif
  if (!is_NIL(n)) {
    PUSH(n);                    /* root n across any GC in yield() (e.g. check_ffi/check_mailbox) */
    yield(eng);
    return POPTOP();
  }
  yield(eng);
  return NIL_NODEPTR;
}

struct mthread*
new_thread(struct engine *eng, NODEPTR root)
{
  struct mthread *mt = mmalloc(sizeof(struct mthread));

#if THREAD_DEBUG
  if (thread_trace) {
    printf("new_thread: mt=%p root=%p\n", mt, root.node_ptr);
  }
#endif  /* THREAD_DEBUG */
  mt->mt_mask = mask_unmasked;
  mt->mt_root = root;
  mt->mt_exn = new_mvar(eng);
  mt->mt_throwto = 0;
  mt->mt_throwdone = false;
  mt->mt_mval = NIL_NODEPTR;
  mt->mt_mvdone = false;
  mt->mt_slice = 0;
  mt->mt_mark = false;
  mt->mt_callback = false;
  mt->mt_num_slices = 0;
  mt->mt_id = eng->num_thread_create++;
#if WANT_IO_POLL
  mt->mt_fd = IO_POLL_WAITING_FOR_NONE;
  mt->mt_events = 0;
#endif
#if defined(CLOCK_INIT)
  mt->mt_at = 0;                /* delay has not expired */
#endif
#if WANT_THREADS
  mt->mt_ffi = 0;
#endif
  mt->mt_cb = 0;
#if WANT_ERRNO
  mt->mt_errno = 0;
#endif

  /* add to all_threads */
  mt->mt_next = eng->all_threads;
  eng->all_threads = mt;

  /* add to tail of runq */
  add_runq_tail(eng, mt);            /* sets runnable */
#if THREAD_DEBUG
  if (thread_trace) {
    printf("new_thread: add %d to runq tail\n", (int)mt->mt_id);
    dump_q("runq", eng->runq);
  }
#endif  /* THREAD_DEBUG */
  return mt;
}

struct mvar*
new_mvar(struct engine *eng)
{
  COUNT(eng->num_mvar_alloc);
  struct mvar *mv = mmalloc(sizeof(struct mvar));

  mv->mv_data = NIL_NODEPTR;
  mv->mv_take.mq_head = 0;
  mv->mv_take.mq_tail = 0;
  mv->mv_put.mq_head = 0;
  mv->mv_put.mq_tail = 0;
  mv->mv_read.mq_head = 0;
  mv->mv_read.mq_tail = 0;

  /* add to all_mvars */
  mv->mv_next = eng->all_mvars;
  mv->mv_mark = false;
  eng->all_mvars = mv;

#if THREAD_DEBUG
  if (thread_trace)
    printf("new_mvar: mvar=%p\n", mv);
#endif  /* THREAD_DEBUG */
  return mv;
}

NODEPTR
take_mvar(struct engine *eng, bool try, struct mvar *mv)
{
#if THREAD_DEBUG
  if (thread_trace) {
    printf("take_mvar: start mvar=%p\n", mv);
    dump_q("take", mv->mv_take);
    dump_q("put", mv->mv_put);
  }
#endif  /* THREAD_DEBUG */
  NODEPTR n;
  if (!is_NIL(n = mv->mv_data)) {
    /* The mvar is full. */
#if THREAD_DEBUG
    if (thread_trace)
      printf("take_mvar: mvar=%p full\n", mv);
#endif  /* THREAD_DEBUG */

    /* If a putter is waiting, move its value directly into the mvar and
     * wake it as finished; otherwise the mvar becomes empty. */
    struct mthread *mt;
    if ((mt = remove_q_head(&mv->mv_put))) {
#if THREAD_DEBUG
      if (thread_trace) {
        printf("take_mvar: mvar=%p wake putter %d\n", mv, (int)mt->mt_id);
      }
#endif  /* THREAD_DEBUG */
      if (is_NIL(mt->mt_mval))
        FATAL("take_mvar: mt_mval == NIL");
      mv->mv_data = mt->mt_mval;
      mt->mt_mval = NIL_NODEPTR;
      mt->mt_mvdone = true;
      add_runq_tail(eng, mt);
#if THREAD_DEBUG
      if (thread_trace) {
        dump_q("runq", eng->runq);
      }
#endif  /* THREAD_DEBUG */
    } else {
      mv->mv_data = NIL_NODEPTR;           /* now empty */
    }
#if THREAD_DEBUG
    if (thread_trace) {
      printf("take_mvar: end mvar=%p return %p\n", mv, n.node_ptr);
    }
#endif  /* THREAD_DEBUG */
    return n;                   /* return the data */
  } else {
    /* The mvar is empty. */
#if THREAD_DEBUG
    if (thread_trace)
      printf("take_mvar: mvar=%p empty\n", mv);
#endif  /* THREAD_DEBUG */
    if (try)
      return NIL_NODEPTR;
    check_thrown(eng, true);         /* blocking takeMVar is interruptible */
    struct mthread *mt = remove_q_head(&eng->runq);
    add_q_tail(&mv->mv_take, mt);
#if THREAD_DEBUG
    if (thread_trace) {
      printf("take_mvar: end mvar=%p suspend %d\n", mv, (int)mt->mt_id);
      dump_q("runq", eng->runq);
      dump_q("take", mv->mv_take);
    }
#endif  /* THREAD_DEBUG */
    /* Unlink from runq */
    resched(eng, mt, ts_wait_mvar);    /* never returns */
    NOTREACHED;
  }
}

NODEPTR
read_mvar(struct engine *eng, bool try, struct mvar *mv)
{
  NODEPTR n;
  if (!is_NIL(n = mv->mv_data)) {
    /* mvar is full */
    return n;                   /* return the data */
  } else {
    /* mvar is empty */
    if (try)
      return NIL_NODEPTR;
    check_thrown(eng, true);         /* blocking readMVar is interruptible */
#if THREAD_DEBUG
    if (thread_trace) {
      printf("read_mvar: suspend %d\n", (int)eng->runq.mq_head->mt_id);
      dump_q("runq", eng->runq);
    }
#endif  /* THREAD_DEBUG */
    struct mthread *mt = remove_q_head(&eng->runq);
    add_q_tail(&mv->mv_read, mt);
    resched(eng, mt, ts_wait_mvar);                /* never returns */
    NOTREACHED;
  }
}

int
put_mvar(struct engine *eng, bool try, struct mvar *mv, NODEPTR v)
{
#if THREAD_DEBUG
  if (thread_trace) {
    printf("put_mvar: mvar=%p\n", mv);
    dump_q("take", mv->mv_take);
    dump_q("put", mv->mv_put);
    dump_q("read", mv->mv_read);
  }
#endif  /* THREAD_DEBUG */
  if (!is_NIL(mv->mv_data)) {
    /* The mvar is full. */
#if THREAD_DEBUG
    if (thread_trace)
      printf("put_mvar: mvar=%p full\n", mv);
#endif  /* THREAD_DEBUG */
    if (try)
      return 0;
    check_thrown(eng, true);         /* blocking putMVar is interruptible */
    struct mthread *mt = remove_q_head(&eng->runq);
    if (!is_NIL(mt->mt_mval))
      FATAL("put_mvar: mt_mval != NIL");
    mt->mt_mval = v;            /* stash value for direct handoff in take_mvar */
    add_q_tail(&mv->mv_put, mt); /* put on mvar put queue */
#if THREAD_DEBUG
    if (thread_trace) {
      printf("put_mvar: suspend %d\n", (int)mt->mt_id);
      dump_q("runq", eng->runq);
      dump_q("put", mv->mv_put);
    }
#endif  /* THREAD_DEBUG */
    resched(eng, mt, ts_wait_mvar);                  /* never returns */
  } else {
    /* The mvar is empty. */
#if THREAD_DEBUG
    if (thread_trace)
      printf("put_mvar: mvar=%p empty\n", mv);
#endif  /* THREAD_DEBUG */
    struct mthread *mt;
    /* Wake up all waiting readers with this value. */
    while ((mt = remove_q_head(&mv->mv_read))) {
#if THREAD_DEBUG
      if (thread_trace)
        printf("put_mvar: wake-read %d\n", (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
      if (!is_NIL(mt->mt_mval))
        FATAL("put_mvar: read mt_mval != NIL");
      mt->mt_mval = v;                 /* value for restarted read */
      add_runq_tail(eng, mt);               /* and schedule for execution later */
    }
    /* If a taker is waiting, hand the value directly to it and leave the mvar empty;
     * otherwise store the value in the mvar. */
    if ((mt = remove_q_head(&mv->mv_take))) {
#if THREAD_DEBUG
      if (thread_trace)
        printf("put_mvar: wake-take %d\n", (int)mt->mt_id);
#endif  /* THREAD_DEBUG */
      if (!is_NIL(mt->mt_mval))
        FATAL("put_mvar: take mt_mval != NIL");
      mt->mt_mval = v;                 /* value for restarted take */
      add_runq_tail(eng, mt);               /* and schedule for execution later */
    } else {
#if THREAD_DEBUG
      if (thread_trace) {
        printf("put_mvar: mvar=%p no takers\n", mv);
      }
#endif  /* THREAD_DEBUG */
      mv->mv_data = v;
    }
#if THREAD_DEBUG
    if (thread_trace) {
      printf("put_mvar: end\n");
      dump_q("runq", eng->runq);
    }
#endif  /* THREAD_DEBUG */
  }
  return 1;
}

NORETURN void
thread_delay(struct engine *eng, uvalue_t usecs)
{
#if !defined(CLOCK_INIT)
  ERR("thread_delay: no clock");
#else
#if WANT_ERRNO
  int saved_errno = errno;
#endif
  /* XXX should check if there is already a throw exn */
  struct mthread *mt = remove_q_head(&eng->runq);
  mt->mt_at = CLOCK_GET() + usecs; /* wakeup time */
#if THREAD_DEBUG
  if (thread_trace)
    printf("thread_delay: id=%d usecs=%ld\n", (int)mt->mt_id, (long)usecs);
#endif  /* THREAD_DEBUG */
  /* insert in delayq which is kept sorted in time order */
  struct mthread **tq;
  for (tq = &eng->timeq.mq_head; *tq; tq = &(*tq)->mt_queue) {
    if (mt->mt_at <= (*tq)->mt_at)
      break;
  }
  mt->mt_queue = *tq;           /* forward link */
  *tq = mt;                     /* and put mt in place */
  if (!mt->mt_queue)            /* no forward link */
    eng->timeq.mq_tail = mt;
#if WANT_ERRNO
  errno = saved_errno;
#endif
  resched(eng, mt, ts_wait_time);
#endif
}

/* Global deadlock: no runnable threads, no timers, no I/O waiters.
 * Send BlockedIndefinitelyOnMVar to all interruptible threads blocked on an MVar
 * so they can catch it (e.g. fixIO) or terminate cleanly via die_exn. */
static bool
wake_deadlocked(struct engine *eng)
{
  bool woke = false;
  for (struct mthread *mt = eng->all_threads; mt; mt = mt->mt_next) {
    if (mt->mt_state == ts_wait_mvar &&
        mt->mt_mask != mask_uninterruptible &&
        is_NIL(mt->mt_exn->mv_data) &&
        !mt->mt_throwto) {
      async_throwto(eng, mt, mkInt(eng, exn_blockedmvar));
      woke = true;
    }
  }
  return woke;
}

/* Pause execution if something might still happen */
void
pause_exec(struct engine *eng)
{
/*
 * We end up here if the run queue is empty. If there is no thread waiting for
 * a delay to expire, we will never resume operation and we are deadlocked. However, if
 * we compile with WANT_IO_POLL there might be threads waiting for IO events, so in
 * that case we check for them as well. If there is no thread waiting for a delay or an
 * IO event, we are deadlocked.
 */
#if WANT_THREADS
  if (eng->ffi_active) {
    check_ffi(eng);
    if (eng->runq.mq_head)
      return;
  }
#endif
#if WANT_ENGINES
  check_mailbox(eng);
  if (eng->runq.mq_head)
    return;
#endif
#if WANT_IO_POLL
  /* Check for deadlock situation */
  if (!eng->pollq.mq_head
#if defined(CLOCK_INIT)
     && !eng->timeq.mq_head
#endif
#if WANT_THREADS
     && eng->ffi_num_waiting <= eng->ffi_num_in_cb /* no pool thread is running C code */
#endif
#if WANT_ENGINES
     && !mbox_has_waiters(eng)
#endif
    ) {
    if (wake_deadlocked(eng))
      return;
    ERR("deadlock");
  }

  /* Loop until at least one thread is runnable.*/
  while (!eng->runq.mq_head) {
    int timeout_ms = -1; /* block indefinitely if only io_waiters or mailbox waiters */
#if defined(CLOCK_INIT)
    /* If there are threads blocked on delays, compute the timeout_ms to account for that. */
    if (eng->timeq.mq_head) {
      CLOCK_T dly = eng->timeq.mq_head->mt_at - CLOCK_GET();
      if (dly > 0) {
        /* poll() can be unreliable, so sleep shorter than the delay */
        dly /= 1100;            /* 1.1=sleep shorter, 1000=convert us to ms */
        timeout_ms = dly == 0 ? 1 : dly; /* sleep at least 1ms to avoid busy wait */
      } else {
        timeout_ms = 0;         /* delay has already expired */
      }
    }
    check_timeq(eng);
    if (eng->runq.mq_head)
      break;
#endif  /* defined(CLOCK_INIT) */
    check_pollq(eng, timeout_ms);
#if WANT_THREADS
    if (eng->ffi_active && (eng->ffi_num_waiting || ffi_can_callback(eng)))
      check_ffi(eng);
#endif
#if WANT_ENGINES
    check_mailbox(eng);
#endif
    check_sigint(eng);		/* if there is a SIGINT, this will put a thread on the runq */
  }

#else /* !WANT_IO_POLL */

#if WANT_THREADS
  /* Wait for foreign calls that other OS threads make, and for timers/messages meanwhile. */
  while (!eng->runq.mq_head && eng->ffi_num_waiting > eng->ffi_num_in_cb) {
    int64_t usecs = -1;         /* no timer: wait until a call or callback arrives */
#if defined(CLOCK_INIT)
    if (eng->timeq.mq_head) {
      usecs = (int64_t)(eng->timeq.mq_head->mt_at - CLOCK_GET());
      if (usecs < 0)
        usecs = 0;
    }
#endif  /* defined(CLOCK_INIT) */
#if WANT_ENGINES
    /* Also wake promptly if a thread is waiting on the mailbox. */
    if (mbox_has_waiters(eng) && (usecs < 0 || usecs > 5000))
      usecs = 5000;
#endif
    ffi_wait(eng, usecs);
    check_ffi(eng);
#if WANT_ENGINES
    check_mailbox(eng);
#endif
    check_timeq(eng);
    check_sigint(eng);
  }
  if (eng->runq.mq_head)
    return;
#endif  /* WANT_THREADS */

#if WANT_ENGINES
  /* Wait for incoming mailbox messages, and for timers/callbacks meanwhile. */
  while (!eng->runq.mq_head && mbox_has_waiters(eng)) {
    int64_t usecs = -1;
#if defined(CLOCK_INIT)
    if (eng->timeq.mq_head) {
      usecs = (int64_t)(eng->timeq.mq_head->mt_at - CLOCK_GET());
      if (usecs < 0)
        usecs = 0;
    }
#endif  /* defined(CLOCK_INIT) */
    if (eng->ffi_active && ffi_can_callback(eng) && (usecs < 0 || usecs > 5000))
      usecs = 5000;
    mbox_wait(eng, usecs);
    check_mailbox(eng);
    if (eng->ffi_active && (eng->ffi_num_waiting || ffi_can_callback(eng)))
      check_ffi(eng);
    check_timeq(eng);
    check_sigint(eng);
  }
  if (eng->runq.mq_head)
    return;
#endif  /* WANT_ENGINES */

#if defined(CLOCK_INIT)
  if (eng->timeq.mq_head) {
    struct mthread *mt;
    while (!eng->runq.mq_head && (mt = eng->timeq.mq_head)) {
      /* We are waiting for a delay to expire, so sleep a while */
      CLOCK_T dly = mt->mt_at - CLOCK_GET();
      if (dly > 0) {
#if WANT_THREADS
        if (eng->ffi_active && ffi_can_callback(eng)) {
          ffi_wait(eng, (int64_t)dly);
          check_ffi(eng);
        } else
#endif
        {
          /* usleep() can be unreliable, so sleep shorter than the delay */
          dly /= 4;
          if (dly < 50) dly = 50;
          CLOCK_SLEEP((useconds_t)dly);
        }
      }
      check_timeq(eng);
      check_sigint(eng);
    }
  } else {
    if (wake_deadlocked(eng))
      return;
#if THREAD_DEBUG
    if (0) {
      dump_q("runq", eng->runq);
      dump_q("timeq", eng->timeq);
      if (0) {
        for(struct mvar *mv = eng->all_mvars; mv; mv = mv->mv_next) {
          printf("mvar %p, data=%p\n", mv, mv->mv_data.node_ptr);
          dump_q("take", mv->mv_take);
          dump_q("put", mv->mv_put);
          dump_q("read", mv->mv_read);
        }
      }
      for(struct mthread *mt = eng->all_threads; mt; mt = mt->mt_next) {
        if (!is_NIL(mt->mt_exn->mv_data)) {
          printf("### bad thread ThreadId#%d mask=%d state=%d\n", (int)mt->mt_id, mt->mt_mask, mt->mt_state);
        }
      }
    }
#endif               /* THREAD_DEBUG */
    ERR("deadlock");            /* XXX throw async to main thread */
  }
#else  /* CLOCK_INIT */
  ERR("no clock");
#endif  /* CLOCK_INIT */
#endif /* !WANT_IO_POLL */
}

/* Interrupt a sleeping thread in a throwTo/threadDelay */
void
thread_intr(struct engine *eng, struct mthread *mt)
{
#if THREAD_DEBUG
  if (thread_trace)
    printf("thread_intr: id=%d state=%d\n", (int)mt->mt_id, mt->mt_state);
#endif  /* THREAD_DEBUG */
  switch(mt->mt_state) {
  case ts_runnable:
    break;                      /* already on runq */
  case ts_wait_mvar:
    if (mt->mt_mask == mask_uninterruptible) /* uninterruptible */
      break;
    /* we don't know which mvar we are waiting on, so look at all of them */
    /* XXX should add a pointer in mthread to the mvar */
    for (struct mvar *mv = eng->all_mvars; mv; mv = mv->mv_next) {
      if (find_and_unlink(&mv->mv_take, mt))
          goto found;
      if (find_and_unlink(&mv->mv_put, mt))
          goto found;
      if (find_and_unlink(&mv->mv_read, mt))
          goto found;
    }
    FATAL("thread_intr: mvar");
  found:
    mt->mt_mval = NIL_NODEPTR;          /* no longer waiting on the mvar */
    mt->mt_mvdone = false;
    add_runq_tail(eng, mt);
    break;
  case ts_wait_time:
#if THREAD_DEBUG
    if (thread_trace) {
      printf("thread_intr: ts_wait_time mask=%d\n", (int)mt->mt_mask);
    }
#endif  /* THREAD_DEBUG */
    if (mt->mt_mask == mask_uninterruptible) /* uninterruptible */
      break;
    /* find thread in timeq */
    if (!find_and_unlink(&eng->timeq, mt))
      FATAL("thread_intr: timeq");
    /* XXX should adjust mq_tail */
    add_runq_tail(eng, mt);
    break;
  case ts_wait_io:
#if THREAD_DEBUG
    if (thread_trace) {
      printf("thread_intr: ts_wait_io mask=%d\n", (int)mt->mt_mask);
    }
#endif  /* THREAD_DEBUG */
    if (mt->mt_mask == mask_uninterruptible) /* uninterruptible */
      break;
    /* find thread in pollq */
    if (!find_and_unlink(&eng->pollq, mt))
      FATAL("thread_intr: pollq");
#if WANT_IO_POLL
    mt->mt_fd = IO_POLL_WAITING_FOR_NONE;
#endif
    add_runq_tail(eng, mt);
    break;
#if WANT_THREADS
  case ts_wait_ffi:
    /* A foreign call cannot be interrupted.  The exception stays pending,
     * and is raised when the call has returned. */
    break;
#endif
  case ts_finished:
  case ts_died:
#if THREAD_DEBUG
    if (thread_trace) {
      printf("thread_intr: finished/died\n");
    }
#endif  /* THREAD_DEBUG */
    break;
  default:
    FATAL("thread_intr");
  }
#if THREAD_DEBUG
  if (thread_trace) {
    printf("thread_intr: done\n");
    dump_q("runq", eng->runq);
  }
#endif  /* THREAD_DEBUG */
}

NORETURN static void
rnf_abort(struct engine *eng)
{
#if WANT_JIT
  if (eng->jit_frame_top && eng->jit_frame_top != eng->rnf_jf)
    jit_restore_self_loops(eng, eng->rnf_jf);
#endif
  MHS_LONGJMP(eng->rnf_skip, 1);
}

NORETURN void
raise_exn(struct engine *eng, NODEPTR exn)
{
#if WANT_THREADS
  ffi_drop(eng->runq.mq_head);
#endif
  if (eng->doing_rnf)
    rnf_abort(eng);
  /* Free bitmaps of any rnf() calls we are unwinding past. */
  while (eng->cur_rnf && eng->cur_rnf->rs_hdl == eng->cur_handler) {
    FREE_SZ(eng->cur_rnf->rs_done, eng->free_map_nwords * sizeof(bits_t));
    eng->cur_rnf = eng->cur_rnf->rs_old;
  }
#if WANT_JIT
  {
    struct jit_frame *stop = eng->cur_handler ? eng->cur_handler->hdl_jf : NULL;
    if (eng->jit_frame_top && eng->jit_frame_top != stop) {
      PUSH(exn);
      jit_restore_self_loops(eng, stop);
      exn = POPTOP();
    }
  }
#endif
#if THREAD_DEBUG
  if (thread_trace) {
    printf("raise_exn: %p\n", exn.node_ptr);
    dump_q("runq", eng->runq);
  }
#endif  /* THREAD_DEBUG */

  if (eng->cur_handler) {
    /* Pass the exception to the handler */
    eng->cur_handler->hdl_exn = exn;
    MHS_LONGJMP(eng->cur_handler->hdl_buf, 1);
  } else {
    /* No exception handler, jump to the scheduler */
    eng->jit_frame_top = NULL;
    eng->the_exn = exn;
    MHS_LONGJMP(eng->sched, mt_raise);
  }
}

/* Raise a RTS exception identified by a number rather than an exception value */
NORETURN void
raise_rts(struct engine *eng, enum rts_exn exn) {
  raise_exn(eng, mkInt(eng, exn));
}

/***************** GC ******************/

/* Test if FREE bit is 0 */
static INLINE int is_marked_used(struct engine *eng, NODEPTR n)
{
  struct node *p = get_node_ptr(n);
  if (!p)
    return 1;
  heapoffs_t i = p - eng->cells;
  if (i < eng->heap_start)
    return 1;
#if SANITY
  if (i >= eng->free_map_nwords * BITS_PER_WORD)
    FATAL("is_marked_used");
#endif
  return (eng->free_map[i / BITS_PER_WORD] & (1ULL << (i % BITS_PER_WORD))) == 0;
}

#if WANT_SAMPLE
/*
 * Sampling profiler, to find hot function nodes, for a JIT.
 * About every sample_interval reductions (+RTS -S[N] -RTS, see sample_next)
 * look at the spine of the node that is being evaluated.  Evaluation
 * continues after a reduction with the spine partly unwound, so the outer
 * part of the spine may already be on the stack.  The application nodes
 * strictly inside the outermost one are the candidates: partial
 * applications, i.e., function values, and their parts.  The outermost
 * node is not a candidate, since it is the redex (or an application of
 * it), which is updated in place, e.g., by every iteration of a loop.
 * Each candidate is counted in a hash table by its address.  A node that
 * is built for one call never recurs, so only shared nodes get counts.
 * The table is not a GC root; entries for freed nodes are dropped after
 * every GC.
 * The recurring nodes are live, so how many there can be depends on the
 * size of the heap.  The table has an entry per SAMPLE_CELLS cells, rounded
 * up to a power of 2, which is 2^18 entries for the default heap of 50M
 * cells.  With 2^14 entries about 10% of the recurring nodes in the
 * compiler were lost to collisions.
 *
 * Sampling costs nothing per reduction: the evaluator already counts down
 * the reductions of a time slice, glob_slice.  With sampling the count down
 * is a sample interval instead, and a slice is as many of them as fit in
 * it, see slice_end.
 */
#define SAMPLE_CELLS      256   /* cells per entry of the table */
#define SAMPLE_MIN_BITS   10    /* the smallest table */
#define SAMPLE_MAX_DEPTH  32    /* how far down a spine to look */
#define SAMPLE_REPORT     30    /* number of entries to report */
#define SAMPLE_DUMP       10    /* number of entries to write to files */

struct sample_entry {
  NODEPTR   node;               /* NIL when empty */
  counter_t count;              /* +1 on a hit, -1 on a miss; replaced at 0 */
  counter_t hits;               /* number of hits since the node got the entry */
  counter_t outer;              /* number of hits where it was the outermost hit in its spine */
};
#define SAMPLE_TABLE_SIZE(eng) ((size_t)1 << (eng)->sample_table_bits)
counter_t sample_threshold = SAMPLE_THRESHOLD;

static int arity_virt(struct engine *eng, NODEPTR h);
static NODEPTR jx_skip_ind(NODEPTR p);

static INLINE uint32_t
sample_hash(struct engine *eng, NODEPTR n)
{
  /* The index of the node, not its address, so a run can be repeated. */
  return (uint32_t)(LABEL(n) * 2654435761u) >> (32 - eng->sample_table_bits);
}

/* Count one candidate, return its entry if it was already in the table. */
static struct sample_entry *
sample_count(struct engine *eng, NODEPTR p)
{
  struct sample_entry *e = &eng->sample_table[sample_hash(eng, p)];
  if (e->node.node_bits == p.node_bits) {
    e->count++;
    e->hits++;
    return e;
  }
  /* A different node.  Decrement, and take over the entry when the count
   * reaches 0, so the entry goes to the node that is hit most often. */
  if (e->count > 0)
    e->count--;
  if (e->count == 0) {
    e->node = p;
    e->count = 1;
    e->hits = 1;
    e->outer = 0;
  }
  return 0;
}

#if WANT_JIT
static void jit_hot(struct engine *eng, struct sample_entry *e);
static void jit_report(struct engine *eng);
#endif  /* WANT_JIT */

/* The node of the entry just got hot: it has been the function, i.e., the
 * outermost recurring candidate, in sample_threshold samples.
 * With +RTS -j it is compiled. */
static void
sample_hot(struct engine *eng, struct sample_entry *e)
{
  eng->num_samples_hot++;
#if WANT_JIT
  if (jit_auto)
    jit_hot(eng, e);
#else
  (void)e;
#endif  /* WANT_JIT */
}

/* Take a sample: n is the node that is being evaluated, and stack_ptr is valid. */
static void
sample_node(struct engine *eng, NODEPTR n)
{
  eng->num_samples++;
  if (!eng->sample_table) {
    /* Allocated here, when the size of the heap is known. */
    for (eng->sample_table_bits = SAMPLE_MIN_BITS; eng->sample_table_bits < 30 &&
           ((heapoffs_t)1 << eng->sample_table_bits) * SAMPLE_CELLS < eng->params.heap_size;
         eng->sample_table_bits++)
      ;
    eng->sample_table = mcalloc(SAMPLE_TABLE_SIZE(eng), sizeof(struct sample_entry));
  }

  /* Walk down from n to the head first, keeping up to SAMPLE_MAX_DEPTH
   * application nodes. */
  NODEPTR down[SAMPLE_MAX_DEPTH];
  int nd = 0;
  NODEPTR p = n;
  while (nd < SAMPLE_MAX_DEPTH && !is_VIRT(p)) {
    NODEPTR f = FUN(p);
    if (!is_AP(f)) {
      if (f.node_bits == MK_DATA_TAG(D_IND)) {
        p = ARG(p);
        continue;
      }
      break;                    /* a value */
    }
    down[nd++] = p;
    p = f;
  }

  /* Arity of the head p (-1 for constructors/values that are never redexes;
   * 0 if p is still an AP or BADDYN). */
  int head_arity;
  if (is_VIRT(p)) {
    head_arity = arity_virt(eng, p);
  } else if (is_AP(FUN(p))) {
    head_arity = 0;
  } else if (is_COMPACT2_fun(FUN(p))) {
    head_arity = -1;
  } else {
    switch (get_DATA_TAG(FUN(p))) {
    case D_IO_CCALL: head_arity = FFI_IX(GETVALUE(p)).ffi_arity; break;
    case D_TICK:     head_arity = 1; break;
    case D_JIT:      head_arity = (int)JIT(p)->jd_arity; break;
    case D_BADDYN:   head_arity = 0; break;
    default:         head_arity = 1; break;
    }
  }

  /* The part of the spine on the stack, bounded to what can be non-redexes
   * (at least 2 total nodes so ns <= 1 vs miss-head stats stay accurate).
   * Capping the walk prevents deep CPS IO continuation spines from hiding
   * the inner function or doing O(depth) work per sample. */
  int need = head_arity < 0 ? SAMPLE_MAX_DEPTH : head_arity;
  if (need < 2)
    need = 2;
  if (need > SAMPLE_MAX_DEPTH)
    need = SAMPLE_MAX_DEPTH;
  stackptr_t kmax = need > nd ? (stackptr_t)(need - nd) : 0;
  if (kmax > eng->stack_bot - eng->stack_ptr)
    kmax = eng->stack_bot - eng->stack_ptr;
  stackptr_t k = 0;
  NODEPTR below = jx_skip_ind(n);
  while (k < kmax) {
    NODEPTR s = TOP(k);
    if (is_VIRT(s) || !is_AP(FUN(s)) || jx_skip_ind(FUN(s)).node_bits != below.node_bits)
      break;
    below = s;
    k++;
  }

  /* Innermost spine, outermost node first. */
  NODEPTR spine[SAMPLE_MAX_DEPTH];
  int ns = 0;
  for (stackptr_t j = k; j > 0; j--)
    spine[ns++] = TOP(j - 1);
  for (int j = 0; j < nd; j++)
    spine[ns++] = down[j];

  /* The outermost candidate that recurs is presumably the function.  A
   * candidate that is a redex is not: spine[j] has ns - j arguments above p. */
  bool hit = false;
  for (int j = 1; j < ns; j++) {
    if (head_arity >= 0 && ns - j >= head_arity)
      continue;
    struct sample_entry *e = sample_count(eng, spine[j]);
    if (e && !hit) {
      e->outer++;
      hit = true;
      if (e->outer == sample_threshold)
        sample_hot(eng, e);     /* it just got hot */
    }
  }
  if (ns <= 1) {
    eng->num_samples_none++;
  } else if (hit) {
    eng->num_samples_hit++;
  } else {
    /* Record the head, p, to see what these samples are. */
    enum node_tag t = get_XTAG(p);
    if (t <= T_LAST_TAG)
      eng->sample_miss_heads[t]++;
  }
}

/* Drop the entries for nodes that were not marked by the GC. */
static void
sample_gc(struct engine *eng)
{
  if (!eng->sample_table)
    return;
  size_t sz = SAMPLE_TABLE_SIZE(eng);
  for (size_t i = 0; i < sz; i++) {
    struct sample_entry *e = &eng->sample_table[i];
    if (!is_NIL(e->node) && !is_marked_used(eng, e->node)) {
      e->node = NIL_NODEPTR;
      e->count = 0;
      e->hits = 0;
      e->outer = 0;
    }
  }
}
#endif  /* WANT_SAMPLE */

/*
 * Bump allocation inside a run of free cells (BUMP_ALLOC, default on).
 *
 * The free map is scanned first-fit in address order, so consecutive
 * allocations almost always come from consecutive cells anyway.  Finding the
 * cell one at a time costs a word load, FFS, a bit clear and a store to
 * next_scan_index per allocation, and the store-forwarding chain through
 * free_map[i] and next_scan_index serialises back-to-back allocations.
 * Instead bump_refill() claims a whole run of free cells at once (clearing
 * their map bits eagerly) and alloc_node just bumps a pointer through it.
 * Runs average a few dozen cells on the self-compile, so the refill is cold.
 *
 * Invariants: num_free counts the cells not yet claimed, and num_alloc the
 * cells claimed, so neither changes per allocation.  The claimed-but-unused
 * tail of the run (at most a map word) is counted as allocated: gc_check may
 * collect that much early, and NUM_ALLOC subtracts the tail, which a GC
 * abandons (mark_all_free).  The map overstates "used" by that tail, which is
 * harmless because the map is only read by the GC, and gc() rebuilds it from
 * scratch.
 * bump_ptr/bump_end are engine fields.  evali keeps them in locals, and writes
 * them back (EV_SAVE) before anything that can GC or longjmp (T_CATCHR, resched).
 */
#if BUMP_ALLOC
#define NUM_ALLOC (eng->num_alloc - (counter_t)(REG(bump_end) - REG(bump_ptr))) /* cells allocated */
#else
#define NUM_ALLOC eng->num_alloc
#endif

static INLINE void mark_all_free(struct engine *eng)
{
  memset(eng->free_map, ~0, eng->free_map_nwords * sizeof(bits_t));
  eng->next_scan_index = eng->heap_start;
#if BUMP_ALLOC
  /* The map is about to be rebuilt by the marker (or is fresh at init), so a
   * run claimed from the old map is stale: its cells may now be live.
   * The unused tail of the run was never allocated. */
  eng->num_alloc -= (counter_t)(eng->bump_end - eng->bump_ptr);
  eng->bump_ptr = eng->bump_end = 0;
#endif
}

#if BUMP_ALLOC
#if !defined(BUMP_MAX_WORDS)
#define BUMP_MAX_WORDS 16       /* max extra bitmap words claimed per refill; rebuild eval_asm_defs_<arch>.h with `make gen-asm-defs` if changed */
#endif
/* Claim the next run of free cells into bump_ptr..bump_end. */
static ALWAYS_INLINE void
bump_refill_body(struct engine *eng)
{
  counter_t nf = eng->num_free;
  heapoffs_t i = eng->next_scan_index / BITS_PER_WORD;
  heapoffs_t nwords = eng->free_map_nwords;
  heapoffs_t h_size = eng->params.heap_size;
  bits_t *fmap = eng->free_map;
  heapoffs_t pos;
  bits_t word, inv, mask;
  int k, run;

  /* This can happen if we run out of memory when parsing.
   * It also guarantees that the map has a free cell. */
  if (UNLIKELY(nf == 0))
    ERR("alloc_node");
  for(;;) {
    /* Not just under SANITY: an inconsistent num_free must not turn into a
     * read past the map. */
    if (UNLIKELY(i >= nwords))
      FATAL("bump_refill: free_map");
    word = fmap[i];
    if (word)
      break;
    i++;
  }
  k = FFS(word) - 1;            /* bit index of the first free cell */
  /* Run length = number of consecutive 1 bits starting at k.  Bit 0 of
   * word >> k is set, so inv is 0 only for k == 0 with every bit set; that
   * case is handled explicitly because CTZ(0) is not portable. */
  inv = ~(word >> k);
  run = inv ? (int)CTZ(inv) : (int)(BITS_PER_WORD - k);
  pos = i * BITS_PER_WORD + k;
  /* The last map word has bits past heap_size when heap_size is not a
   * multiple of the word size; those bits are set but the cells do not exist. */
  if (pos + run > h_size)
    run = (int)(h_size - pos);
  mask = (run == (int)BITS_PER_WORD ? ~(bits_t)0 : (((bits_t)1 << run) - 1)) << k;
  fmap[i] = word & ~mask;       /* claim the whole run now */
  /* If the run reached the end of this bitmap word and there is plenty of
   * headroom before GC, extend across consecutive free bits in following words. */
  if (k + run == (int)BITS_PER_WORD && nf >= 2 * (BUMP_MAX_WORDS + 1) * BITS_PER_WORD) {
    heapoffs_t j = i + 1;
    heapoffs_t full_words = h_size / BITS_PER_WORD;
    heapoffs_t j_end = j + BUMP_MAX_WORDS;
    if (j_end > full_words)
      j_end = full_words;
    while (j < j_end && fmap[j] == ~(bits_t)0) {
      fmap[j++] = 0;
      run += (int)BITS_PER_WORD;
    }
    if (j < j_end) {
      bits_t w2 = fmap[j];
      if (w2 & 1) {
        int r2 = (int)CTZ(~w2);
        fmap[j] = w2 & ~(((bits_t)1 << r2) - 1);
        run += r2;
      }
    }
  }
  eng->num_free = nf - run;
  eng->num_alloc += run;
  eng->next_scan_index = pos + run;
  eng->bump_ptr = HEAPREF(pos);
  eng->bump_end = eng->bump_ptr + run;
}

static NOINLINE void
bump_refill(struct engine *eng)
{
  bump_refill_body(eng);
}
#endif  /* BUMP_ALLOC */

/* Allocate a new node */
static INLINE struct node*
alloc_node_ptr(struct engine *eng)
{
  struct node *n;

#if BUMP_ALLOC
  if (eng->bump_ptr == eng->bump_end)
    bump_refill(eng);
  n = eng->bump_ptr++;
#else  /* BUMP_ALLOC */
  /* This can happen if we run out of memory when parsing. */
  if (eng->num_free <= 0)
    ERR("alloc_node");

  heapoffs_t i = eng->next_scan_index / BITS_PER_WORD;
  int k;                        /* will contain bit pos + 1 */
  heapoffs_t pos;
  heapoffs_t word;

  for(;;) {
    word = eng->free_map[i];
    if (word)
      break;
    i++;
#if SANITY
    if (i >= eng->free_map_nwords) {
#if 0
      fprintf(stderr, "wordsize=%u, num_free=%u next_scan_index=%u i=%u free_map_nwords=%u\n", (uint)BITS_PER_WORD,
              (uint)eng->num_free, (uint)eng->next_scan_index, (uint)i, (uint)eng->free_map_nwords);
#endif
      FATAL("alloc_node: free_map");
    }
#endif
  }
  k = FFS(word);
  pos = i * BITS_PER_WORD + k - 1; /* first free node */
  n = HEAPREF(pos);
  // mark_used(n); // equivalent to:
  eng->free_map[i] = word & (word-1);
  eng->next_scan_index = pos;
  COUNT(eng->num_alloc);
  eng->num_free--;
#endif  /* BUMP_ALLOC */

  return n;
}

/* Create a NODEPTR from a tag.  Either a real node or an inline tag */
static INLINE NODEPTR
alloc_node(struct engine *eng, enum node_tag t)
{
  XASSERT(t < V_CONSTR || t > T_FIRST_REAL_TAG); /* V_ tags need extra info, use mk_CON/mk_CASE */
  if (t > T_FIRST_REAL_TAG)
    return mk_TAG(t);
  else {
    struct node *p = alloc_node_ptr(eng);
    NODEPTR n;
    n.node_ptr = p;
    FUN(n) = mk_DATA_TAG(t);
    /* ARG slot uninitialized */
    return n;
  }
}

/* Create a new application node */
static INLINE NODEPTR
new_ap(struct engine *eng, NODEPTR f, NODEPTR a)
{
  struct node *p = alloc_node_ptr(eng);
  NODEPTR n;
  n.node_ptr = p;
  FUN(n) = f;
  ARG(n) = a;
  return n;
}

/* Create a new compact C_0_2 / C_1_2 cell */
static INLINE NODEPTR
new_compact2(struct engine *eng, int k, NODEPTR e0, NODEPTR e1)
{
  struct node *p = alloc_node_ptr(eng);
  NODEPTR n;
  n.node_ptr = p;
  set_COMPACT2(n, k, e0, e1);
  return n;
}

#if WANT_JIT
/* Find the call site that the frame f returns to, and its function.
 * A compiled function keeps its own node in one of its slots, so the function
 * is on the node stack, at most as many entries from where the frame's call
 * was made as the function has pushed.  Its node is the first one of a
 * compiled function that has the return address in its code; the search ends
 * where the call of the frame outside f was made, so all the frames together
 * look at each stack entry once. */
static const struct jit_site *
jit_find_site(struct engine *eng, const struct jit_frame *f, struct jit_desc **out_jd)
{
  uintptr_t pc = (uintptr_t)f->jf_ret_pc;
  NODEPTR *end = f->jf_prev ? f->jf_prev->jf_stk : eng->stack_bot;
  for (NODEPTR *p = f->jf_stk; p < end; p++) {
    NODEPTR n = *p;
    if (is_VIRT(n) || FUN(n).node_bits != MK_DATA_TAG(D_JIT))
      continue;
    struct jit_desc *jd = JIT(n);
    uintptr_t base = (uintptr_t)jd->jd_code;
    if (jd->jd_size == 0 || !jd->jd_aux || pc <= base || pc > base + jd->jd_size)
      continue;
    uint32_t off = (uint32_t)(pc - base);
    const struct jit_site *sites = (const struct jit_site *)jd->jd_aux;
    uint32_t nsites = jd->jd_aux1;
    for (uint32_t i = 0; i < nsites; i++) {
      if (sites[i].js_ret_off == off) {
        *out_jd = jd;
        return &sites[i];
      }
    }
    return NULL;
  }
  return NULL;
}

/* Reconstruct the redex of a JIT self-loop frame as `self x_0 ... x_{arity-1}`.
 * Used for JSF_YIELD in resched() and for all unwound self-loop frames on
 * exception / rnf_abort unwinding (since JB_SELF_LOOP_PROLOGUE blackholed
 * redex on entry). */
static void
jit_restore_self_loop_frame(struct engine *eng, const struct jit_frame *f,
                            const struct jit_desc *jd, const struct jit_site *site)
{
  uint32_t arity = jd->jd_arity;
  uint16_t depth = site->js_depth;
  if (arity > 1)
    eng_gc_check(eng, (size_t)(arity - 1));
  NODEPTR *stk = f->jf_stk;
  NODEPTR fn = stk[depth - 2];
  for (uint32_t i = 0; i < arity - 1; i++)
    fn = new_ap(eng, fn, stk[depth - 3 - i]);
  NODEPTR redex = stk[depth - 1];
  FUN(redex) = fn;
  ARG(redex) = stk[depth - 2 - arity];
}

/* Restore the blackholed redex of every self-loop frame in [eng->jit_frame_top, stop)
 * before unwinding via longjmp (raise_exn / rnf_abort). */
static void
jit_restore_self_loops(struct engine *eng, struct jit_frame *stop)
{
  for (struct jit_frame *f = eng->jit_frame_top; f && f != stop; f = f->jf_prev) {
    struct jit_desc *jd = NULL;
    const struct jit_site *site = jit_find_site(eng, f, &jd);
    if (!site || !(site->js_flags & JSF_SELF_LOOP))
      continue;
    jit_restore_self_loop_frame(eng, f, jd, site);
  }
}

/* Materialize all active JIT frames in eng->jit_frame_top into their heap redexes
 * (innermost to outermost) right before resched() discards both stacks. */
static void
jit_checkpoint_frames(struct engine *eng)
{
  for (struct jit_frame *f = eng->jit_frame_top; f; f = f->jf_prev) {
    struct jit_desc *jd = NULL;
    const struct jit_site *site = jit_find_site(eng, f, &jd);
    if (!site)
      continue;
    uint32_t arity = jd->jd_arity;
    if (site->js_flags & JSF_YIELD) {
      jit_restore_self_loop_frame(eng, f, jd, site);
      continue;
    }
    bool self_loop = (site->js_flags & JSF_SELF_LOOP) != 0;
    uint16_t depth = site->js_depth;
    uint8_t ncpush = site->js_cpush;
    /* A function that is not a loop has its arguments in the spine cells that
     * are on the stack below its own slots, the redex last.  Its continuation
     * takes the arguments again, after c: the redex becomes k c a_1 ... a_n,
     * so the evaluator pushes a spine with the arguments when it enters k.
     * The applications are new cells (all but the last, the redex): the old
     * spine cells can be shared, and one that gets hot while this thread waits
     * is made an indirection to its code (see jit_hot). */
    bool spine_args = (arity >= 1 && !self_loop);
    uint16_t n_slots = spine_args ? depth : (uint16_t)(depth - 1);
    eng_gc_check(eng, (size_t)(arity + 2 + ncpush));

    NODEPTR *stk = f->jf_stk;
    NODEPTR c = f->jf_arg;
    size_t bh_off = self_loop ? 1u : 0u;
    size_t nrefs = bh_off + (size_t)n_slots + (size_t)ncpush;
    struct jit_desc *kjd = mmalloc(sizeof(struct jit_desc) + nrefs * sizeof(NODEPTR));
    kjd->jd_code = (void *)L_jit_resume;
    kjd->jd_size = 0;
    kjd->jd_marked = 0;
    kjd->jd_arity = spine_args ? arity + 1u : 1u;
    kjd->jd_nrefs = (uint32_t)nrefs;
    kjd->jd_orig = NIL_NODEPTR;
    kjd->jd_aux = (char *)jd->jd_code + site->js_resume_off;
    kjd->jd_aux1 = (uint32_t)jd->jd_aux2 + arity + 1u;
    kjd->jd_aux2 = n_slots;
    kjd->jd_aux3 = (uint16_t)ncpush | (self_loop ? 0x8000u : 0u);

    if (self_loop)
      kjd->jd_refs[0] = rts_exn_int(eng, exn_nontermination);
    NODEPTR redex;
    if (spine_args) {
      for (uint16_t j = 0; j < depth; j++)
        kjd->jd_refs[j] = stk[depth - 1 - j];
      redex = stk[depth + arity - 1];
    } else {
      redex = stk[depth - 1];
      for (uint16_t j = 0; j < depth - 1; j++)
        kjd->jd_refs[bh_off + j] = stk[depth - 2 - j];
      if (arity == 0 && kjd->jd_refs[0].node_bits == redex.node_bits) {
        NODEPTR sc = alloc_node(eng, D_JIT);
        JIT(sc) = jd;
        kjd->jd_refs[0] = sc;
      }
    }
    uint64_t *csp = (uint64_t *)((char *)f + sizeof(struct jit_frame) +
                                 ((site->js_flags & JSF_SAVED_STK) ? 16 : 0));
    for (uint8_t i = 0; i < ncpush; i++) {
      NODEPTR bn = alloc_node(eng, D_INT64);
      SETINT64VALUE(bn, (int64_t)csp[2 * (ncpush - 1 - i)]);
      kjd->jd_refs[bh_off + n_slots + i] = bn;
    }

    kjd->jd_next = eng->all_jits;
    eng->all_jits = kjd;
    NODEPTR knode = alloc_node(eng, D_JIT);
    JIT(knode) = kjd;
    if (spine_args) {
      NODEPTR fn = new_ap(eng, knode, c);
      for (uint32_t i = 0; i + 1 < arity; i++)
        fn = new_ap(eng, fn, ARG(stk[depth + i]));
      FUN(redex) = fn;              /* ARG(redex) is a_n already */
    } else {
      FUN(redex) = knode;
      ARG(redex) = c;
    }
  }
  eng->jit_frame_top = NULL;
}
#endif

NODEPTR evali(struct engine *eng, NODEPTR n);


static void run_threads(struct engine *eng);
static void main_finish(struct engine *eng);

void
start_exec(struct engine *eng, NODEPTR root)
{
  struct mthread *mt;

  mt = new_thread(eng, new_ap(eng, root, eng->combWorld)); /* main thread */
  mt->mt_id = MAIN_THREAD;                  /* make it the main thread in case this is foreign export calling */
  eng->main_thread = mt;
  run_threads(eng);
}

/* Run threads until the main thread is done.  Under emscripten it also returns
 * when every thread is blocked (js_suspend), to be resumed from the JavaScript event
 * loop (mhs_js_run_threads), and it keeps running the other threads after the main
 * thread is done while JavaScript callbacks keep the program alive. */
static void
run_threads(struct engine *eng)
{
  struct mthread *mt;
  struct engine * const prev_eng = get_this_engine();
  set_this_engine(eng);

  switch(MHS_SETJMP(eng->sched)) {
  case mt_main:
    break;
  case mt_resched:
    COUNT(eng->num_resched);
    break;
  case mt_raise:
    /* We have an uncaught exception.
     * If it's the main thread, this kills the program.
     * Otherwise, it just kills the thread.
     */
    if (eng->in_raise)
      ERR("exception while trying to die");
#if defined(__EMSCRIPTEN__)
    if (eng->runq.mq_head->mt_callback && eng->runq.mq_head->mt_id != MAIN_THREAD)
      report_callback_exn(eng, eng->the_exn); /* the callback had been left blocked: no JavaScript caller */
#endif
    /* Keep mt at the head of runq while formatting the uncaught exception:
     * displayException may run unsafePerformIO (e.g. errnoToIOError ->
     * allocaBytes -> mask -> getMaskingState) which expects runq.mq_head. */
    mt = eng->runq.mq_head;
    mt->mt_mval = NIL_NODEPTR;
    mt->mt_mvdone = false;
#if WANT_THREADS
    ffi_drop(mt);
#endif
    if (mt->mt_id == MAIN_THREAD || mt->mt_cb) {
      die_exn(eng, eng->the_exn);
    } else {
#if THREAD_DEBUG
      if (thread_trace) {
        printf("start_exec: mt=%p id=%d died from exn\n", mt, (int)mt->mt_id);
      }
#endif  /* THREAD_DEBUG */
      /* Child threads from forkIO wrap actions in childHandler, so only
       * unguarded RTS-spawned threads (e.g. weak finalizers) reach here.
       * A JavaScript callback's thread was reported above. */
      if (!mt->mt_callback &&
          !(get_XTAG(eng->the_exn) == D_INT &&
            (GETVALUE(eng->the_exn) == exn_threadkilled ||
             GETVALUE(eng->the_exn) == exn_blockedmvar ||
             GETVALUE(eng->the_exn) == exn_blockedstm))) {
        bool is_rts = get_XTAG(eng->the_exn) == D_INT;
        bool saved_in_raise = eng->in_raise;
        eng->in_raise = true;
        const char *msg = exn_msg(eng, eng->the_exn);
        eng->in_raise = saved_in_raise;
#if WANT_STDIO
        fprintf(stderr, "Uncaught child exception: %s\n", msg);
#else
        (void)msg;
#endif
        if (!is_rts)
          FREE((void *)msg);
      }
      (void)remove_q_head(&eng->runq);
      mt->mt_state = ts_died;
      mt->mt_root = NIL_NODEPTR;
      release_throwto(eng, mt);      /* release anyone blocked in throwTo to it */
    }
  }
#if THREAD_DEBUG
  if (thread_trace) {
    printf("start_exec:\n");
    dump_q("runq", eng->runq);
  }
#endif  /* THREAD_DEBUG */
  for(;;) {
#if defined(__EMSCRIPTEN__)
    if (eng->main_finished && !eng->js_keep_alive) {
      /* the last callback that kept the program alive after main has been freed: it's all over */
      eng->main_thread = 0;
      set_this_engine(prev_eng);
      return;
    }
    if (!eng->runq.mq_head && js_suspend(eng)) { /* all threads are blocked: return to the JavaScript event loop */
      set_this_engine(prev_eng);
      return;
    }
#endif  /* __EMSCRIPTEN__ */
#if WANT_ENGINES
    check_mailbox(eng);
#endif
    if (!eng->runq.mq_head)
      pause_exec(eng);
    mt = eng->runq.mq_head;          /* front thread */
    if (!mt)                    /* this should never happen */
      FATAL("no threads");

    eng->glob_slice = mt->mt_slice + SLICE_LEN;
#if THREAD_DEBUG
    if (thread_trace)
      printf("start_exec: start %d, slice=%d\n", (int)mt->mt_id, (int)eng->glob_slice);
#endif  /* THREAD_DEBUG */
    eng->num_reductions += eng->glob_slice-1;
#if WANT_ERRNO
    errno = mt->mt_errno;
#endif
    NODEPTR res = evali(eng, mt->mt_root); /* run it */
    eng->num_reductions -= eng->glob_slice;
    /* when evali() returns the thread is done */
    (void)remove_q_head(&eng->runq);                      /* remove front thread */
    if (mt->mt_cb)
      ffe_complete_cb(eng, mt, res);

#if THREAD_DEBUG
    if (thread_trace) {
      printf("start_exec: mt=%p id=%d finished\n", mt, (int)mt->mt_id);
    }
#endif  /* THREAD_DEBUG */
    mt->mt_state = ts_finished;
    mt->mt_root = NIL_NODEPTR;
    mt->mt_mval = NIL_NODEPTR;
    mt->mt_mvdone = false;
#if WANT_THREADS
    ffi_drop(mt);
#endif
    release_throwto(eng, mt);        /* release anyone blocked in throwTo to it */

    if (mt->mt_id == MAIN_THREAD) {
#if THREAD_DEBUG
      if (thread_trace) {
        printf("start_exec: main thread done\n");
      }
#endif  /* THREAD_DEBUG */
#if defined(__EMSCRIPTEN__)
      eng->main_finished = 1;        /* only main is the main thread here: see ffe_eval */
      if (eng->js_keep_alive)        /* JavaScript callbacks exist: the program is not over */
        continue;
#endif  /* __EMSCRIPTEN__ */
      eng->main_thread = 0;
      set_this_engine(prev_eng);
      return;                   /* when the main thread dies it's all over */
    }
  }
}

/* One node of each kind for primitives, these are never GCd. */
/* We use linear search in this, because almost all lookups
 * are among the combinators.
 */
static const
struct {
  const char *name;
  const enum node_tag tag;
  const uint8_t arity;                /* the number of arguments it needs to reduce, see arity_virt */
  const enum node_tag flipped;        /* What should (C op) reduce to? defaults to T_FREE */
  //  NODEPTR node;
} primops[] = {
  /* combinators */
  { "B", T_B, 3 },
  { "O", T_O, 4 },
  { "K", T_K, 2, T_A },
  { "C'", T_CC, 4 },
  { "C", T_C, 3 },
  { "A", T_A, 2, T_K },
  { "S'", T_SS, 4 },
  { "P", T_P, 3 },
  { "R", T_R, 3 },
  { "I", T_I, 1 },
  { "S", T_S, 3 },
  { "U", T_U, 2 },
  { "Y", T_Y, 1 },
  { "B'", T_BB, 4 },
  { "Z", T_Z, 3 },
  { "K2", T_K2, 3 },
  { "C'B", T_CCB, 4 },
/* primops */
  { "+", T_ADD, 2, T_ADD },
  { "-", T_SUB, 2, T_SUBR },
  { "*", T_MUL, 2, T_MUL },
  { "quot", T_QUOT, 2 },
  { "rem", T_REM, 2 },
  { "u+", T_UADD, 2, T_UADD },
  { "u-", T_USUB, 2, T_USUBR },
  { "u*", T_UMUL, 2, T_UMUL },
  { "uquot", T_UQUOT, 2 },
  { "urem", T_UREM, 2 },
  { "subtract", T_SUBR, 2, T_SUB },
  { "usubtract", T_USUBR, 2, T_USUB },
  { "neg", T_NEG, 1 },
  { "uneg", T_UNEG, 1 },
  { "and", T_AND, 2, T_AND },
  { "or", T_OR, 2, T_OR },
  { "xor", T_XOR, 2, T_XOR },
  { "inv", T_INV, 1 },
  { "shl", T_SHL, 2 },
  { "shr", T_SHR, 2 },
  { "ashr", T_ASHR, 2 },
  { "popcount", T_POPCOUNT, 1 },
  { "clz", T_CLZ, 1 },
  { "ctz", T_CTZ, 1 },
#if WANT_FLOAT64
  { "d+", T_DADD, 2, T_DADD },
  { "d-", T_DSUB, 2 },
  { "d*", T_DMUL, 2, T_DMUL },
  { "d/", T_DDIV, 2 },
  { "dneg", T_DNEG, 1 },
  { "dtrunc", T_DTRUNC, 1 },
  { "dfloor", T_DFLOOR, 1 },
  { "dceil", T_DCEIL, 1 },
  { "drint", T_DRINT, 1 },
  { "itod", T_ITOD, 1 },
  { "Itod", T_I64TOD, 1 },
#if WANT_INT64
  { "Utod", T_U64TOD, 1 },
  { "dtoI", T_DTOI64, 1 },
#endif
  { "utod", T_UTOD, 1 },
  { "dtoi", T_DTOI, 1 },
  { "d==", T_DEQ, 2, T_DEQ },
  { "d/=", T_DNE, 2, T_DNE },
  { "d<", T_DLT, 2, T_DGT },
  { "d<=", T_DLE, 2, T_DGE },
  { "d>", T_DGT, 2, T_DLT },
  { "d>=", T_DGE, 2, T_DLE },
#endif  /* WANT_FLOAT64 */
#if WANT_FLOAT64 && WANT_FLOAT32
  { "dtof", T_DTOF, 1 },
  { "ftod", T_FTOD, 1 },
#endif  /* WANT_FLOAT64 && WANT_FLOAT32 */
#if WANT_FLOAT32
  { "f+", T_FADD, 2, T_FADD },
  { "f-", T_FSUB, 2 },
  { "f*", T_FMUL, 2, T_FMUL },
  { "f/", T_FDIV, 2 },
  { "fneg", T_FNEG, 1 },
  { "ftrunc", T_FTRUNC, 1 },
  { "ffloor", T_FFLOOR, 1 },
  { "fceil", T_FCEIL, 1 },
  { "frint", T_FRINT, 1 },
  { "Itof", T_I64TOF, 1 },
#if WANT_INT64
  { "Utof", T_U64TOF, 1 },
  { "ftoI", T_FTOI64, 1 },
#endif
  { "itof", T_ITOF, 1 },
  { "utof", T_UTOF, 1 },
  { "ftoi", T_FTOI, 1 },
  { "f==", T_FEQ, 2, T_FEQ },
  { "f/=", T_FNE, 2, T_FNE },
  { "f<", T_FLT, 2, T_FGT },
  { "f<=", T_FLE, 2, T_FGE },
  { "f>", T_FGT, 2, T_FLT },
  { "f>=", T_FGE, 2, T_FLE },
#endif  /* WANT_FLOAT32 */

  { "bs++", T_BSAPPEND, 2 },
  { "bs++.", T_BSAPPENDDOT, 2 },
  { "bs==", T_BSEQ, 2, T_BSEQ },
  { "bs/=", T_BSNE, 2, T_BSNE },
  { "bs<", T_BSLT, 2, T_BSGT },
  { "bs<=", T_BSLE, 2, T_BSGE },
  { "bs>", T_BSGT, 2, T_BSLT },
  { "bs>=", T_BSGE, 2, T_BSLE },
  { "bscmp", T_BSCMP, 2 },
  { "bsunpack", T_BSUNPACK, 1 },
  { "bsreplicate", T_BSREPLICATE, 2 },
  { "bslength", T_BSLENGTH, 1 },
  { "bssubstr", T_BSSUBSTR, 3 },
  { "bsindex", T_BSINDEX, 2 },
  { "bsnew", T_BSNEW, 3 },
  { "bsread", T_BSREAD, 3 },
  { "bswrite", T_BSWRITE, 4 },
  { "BS.read", T_BS_READ, 4 },
  { "BS.write", T_BS_WRITE, 5 },
  { "bsfreeze", T_BSFREEZE, 2 },
  { "bsappbyte", T_BSAPPBYTE, 3 },
  { "bsappchar", T_BSAPPCHAR, 3 },

  { "ord", T_I, 1 },
  { "chr", T_I, 1 },
  { "==", T_EQ, 2, T_EQ },
  { "/=", T_NE, 2, T_NE },
  { "<", T_LT, 2, T_GT },
  { "u<", T_ULT, 2, T_UGT },
  { "u<=", T_ULE, 2, T_UGE },
  { "u>", T_UGT, 2, T_ULT },
  { "u>=", T_UGE, 2, T_ULE },
  { "<=", T_LE, 2, T_GE },
  { ">", T_GT, 2, T_LT },
  { ">=", T_GE, 2, T_LE },
  { "fp+", T_FPADD, 2 },
  { "fp2p", T_FP2P, 1 },
  { "fpnew", T_FPNEW, 2 },
  { "fpfin", T_FPFIN, 3 },
  { "fpfinenv", T_FPFINENV, 4 },
  { "fpfinalize", T_FPFINALIZE, 2 },
  //  { "fpstr", T_FPSTR },
  { "fp2bs", T_FP2BS, 2 },
  { "bs2fp", T_BS2FP, 1 },
  { "seq", T_SEQ, 2 },
  { "icmp", T_ICMP, 2 },
  { "ucmp", T_UCMP, 2 },
  { "rnf", T_RNF, 2 },
  { "fromUTF8", T_BSFROMUTF8, 1 },
  { "headUTF8", T_BSHEADUTF8, 1 },
  { "tailUTF8", T_BSTAILUTF8, 1 },
  /* Data.Text helpers: lengths and offsets are in code points and bytes */
  { "utf8length", T_UTF8LENGTH, 1 },
  { "utf8offset", T_UTF8OFFSET, 2 },
  { "utf8offsetend", T_UTF8OFFSETEND, 2 },
  { "utf8offsetfrom", T_UTF8OFFSETFROM, 3 },
  { "utf8offsetendbefore", T_UTF8OFFSETENDBEFORE, 3 },
  { "utf8decode", T_UTF8DECODE, 2 },
  { "utf8decodeend", T_UTF8DECODEEND, 2 },
  { "utf8reverse", T_UTF8REVERSE, 1 },
  { "utf8skipspace", T_UTF8SKIPSPACE, 2 },
  { "utf8skipnonspace", T_UTF8SKIPNONSPACE, 2 },
  { "utf8trimspaceend", T_UTF8TRIMSPACEEND, 1 },
  { "bsfind", T_BSFIND, 3 },
  { "bsrfind", T_BSRFIND, 2 },
  { "bsasciicase", T_BSASCIICASE, 2 },
  { "bsisascii", T_BSISASCII, 1 },
  { "bsconcat", T_BSCONCAT, 1 },
  /* IO primops */
  { "IO.>>=", T_IO_BIND, 3 },
  { "IO.>>", T_IO_THEN, 3 },
  { "IO.return", T_IO_RETURN, 3 },
  { "IO.serialize", T_IO_SERIALIZE, 3 },
  { "IO.print", T_IO_PRINT, 3 },
  { "IO.deserialize", T_IO_DESERIALIZE, 2 },
  { "IO.stdin", T_IO_STDIN, 0 },
  { "IO.stdout", T_IO_STDOUT, 0 },
  { "IO.stderr", T_IO_STDERR, 0 },
  { "IO.getArgRef", T_IO_GETARGREF, 1 },
  { "IO.performIO", T_IO_PERFORMIO, 1 },
  { "IO.atomic", T_IO_ATOMIC, 2 },
  { "IO.gc", T_IO_GC, 2 },
  { "IO.touch", T_IO_TOUCH, 2 },
  { "IO.stats", T_IO_STATS, 1 },
  { "IO.pp", T_IO_PP, 2 },
  { "nodeAddr", T_NODEADDR, 1 },
  { "IO.rtsinfo", T_IO_RTSINFO, 1 },
  { "IO.lazyBind", T_IO_LAZYBIND, 3 },
  { "IO.lazyBindST", T_IO_LAZYBINDST, 3 },
  { "IO.strict", T_IO_STRICT, 2 },
  { "raise", T_RAISE, 1 },
  { "catch", T_CATCH, 3 },
  { "catchr", T_CATCHR, 4 },
  { "A.alloc", T_ARR_ALLOC, 3 },
  { "A.copy", T_ARR_COPY, 2 },
  { "A.size", T_ARR_SIZE, 2 },
  { "A.read", T_ARR_READ, 3 },
  { "A.write", T_ARR_WRITE, 4 },
  { "A.trunc", T_ARR_TRUNC, 3 },
  { "A.==", T_ARR_EQ, 2 },
  { "IO.fork", T_IO_FORK, 2 },
  { "IO.thid", T_IO_THID, 1 },
  { "thnum", T_THNUM, 1 },
  { "IO.throwto", T_IO_THROWTO, 3 },
  { "IO.yield", T_IO_YIELD, 1 },
  { "IO.newmvar", T_IO_NEWMVAR, 1 },
  { "IO.takemvar", T_IO_TAKEMVAR, 2 },
  { "IO.jsawait", T_IO_JSAWAIT, 3 },
  { "IO.putmvar", T_IO_PUTMVAR, 3 },
  { "IO.readmvar", T_IO_READMVAR, 2 },
  { "IO.trytakemvar", T_IO_TRYTAKEMVAR, 2 },
  { "IO.tryputmvar", T_IO_TRYPUTMVAR, 3 },
  { "IO.tryreadmvar", T_IO_TRYREADMVAR, 2 },
  { "IO.threaddelay", T_IO_THREADDELAY, 2 },
  { "IO.threadstatus", T_IO_THREADSTATUS, 2 },
  { "IO.getmaskingstate", T_IO_GETMASKINGSTATE, 1 },
  { "IO.setmaskingstate", T_IO_SETMASKINGSTATE, 2 },
  { "packCString", T_PACKCSTRING, 2 },
  { "packCStringLen", T_PACKCSTRINGLEN, 3 },
  { "bsgrab", T_BSGRAB, 2 },
  { "bsgrablen", T_BSGRABLEN, 3 },
  { "toPtr", T_TOPTR, 1 },
  { "toInt", T_TOINT, 1 },
  { "toDbl", T_TODBL, 1 },
  { "toFlt", T_TOFLT, 1 },
  { "fromDbl", T_FROMDBL, 1 },
  { "fromFlt", T_FROMFLT, 1 },
  { "toFunPtr", T_TOFUNPTR, 1 },
  { "IO.ccall", D_IO_CCALL, 0 },
  { "isint", T_ISINT, 1 },
  { "SPnew", T_SPNEW, 2 },
  { "SPderef", T_SPDEREF, 2 },
  { "SPfree", T_SPFREE, 2 },
  { "Wknew", T_WKNEW, 3 },
  { "Wknewfin", T_WKNEWFIN, 4 },
  { "Wkderef", T_WKDEREF, 2 },
  { "Wkfinal", T_WKFINAL, 2 },
  { "binint2", T_BININT2, 0 },
  { "binint1", T_BININT1, 0 },
  { "bindbl2", T_BINDBL2, 0 },
  { "bindbl1", T_BINDBL1, 0 },
  { "binbs2", T_BINBS2, 0 },
  { "binbs1", T_BINBS1, 0 },
  { "unint1", T_UNINT1, 0 },
  { "undbl1", T_UNDBL1, 0 },
  { "IO.waitrdfd", T_IO_WAITRDFD, 2 },
  { "IO.waitwrfd", T_IO_WAITWRFD, 2 },
  { "IO.mkjit", T_IO_MKJIT, 6 },
  { "IO.jithelpers", T_IO_JITHELPERS, 1 },
  { "IO.numtags", T_IO_NUMTAGS, 1 },
  { "IO.mkjitstub", T_IO_MKJITSTUB, 3 },
  { "IO.setjitref", T_IO_SETJITREF, 3 },
  { "IO.ffinode", T_IO_FFINODE, 2 },
  { "IO.ptrtonode", T_IO_PTRTONODE, 2 },
  { "compile", T_COMPILE, 2 },
  { "IO.engineid", T_IO_ENGINEID, 1 },
  { "IO.newengine", T_IO_NEWENGINE, 5 },
  { "IO.sendengine", T_IO_SENDENGINE, 3 },
  { "IO.mailbox", T_IO_MAILBOX, 1 },
  { "IO.stdmvar", T_IO_STDMVAR, 3 },
  { "IO.getContents", T_IO_GETCONTENTS, 3 },
#if WANT_INT64
  { "I+", T_ADD64, 2, T_ADD64 },
  { "I-", T_SUB64, 2, T_SUBR64 },
  { "I*", T_MUL64, 2, T_MUL64 },
  { "Iquot", T_QUOT64, 2 },
  { "Irem", T_REM64, 2 },
  { "Iu+", T_UADD64, 2, T_UADD64 },
  { "Iu-", T_USUB64, 2, T_USUBR64 },
  { "Iu*", T_UMUL64, 2, T_UMUL64 },
  { "Iuquot", T_UQUOT64, 2 },
  { "Iurem", T_UREM64, 2 },
  { "Isubtract", T_SUBR64, 2, T_SUB64 },
  { "Iusubtract", T_USUBR64, 2, T_USUB64 },
  { "Ineg", T_NEG64, 1 },
  { "Iuneg", T_UNEG64, 1 },
  { "Iand", T_AND64, 2, T_AND64 },
  { "Ior", T_OR64, 2, T_OR64 },
  { "Ixor", T_XOR64, 2, T_XOR64 },
  { "Iinv", T_INV64, 1 },
  { "Ishl", T_SHL64, 2 },
  { "Ishr", T_SHR64, 2 },
  { "Iashr", T_ASHR64, 2 },
  { "Ipopcount", T_POPCOUNT64, 1 },
  { "Iclz", T_CLZ64, 1 },
  { "Ictz", T_CTZ64, 1 },
  { "I==", T_EQ64, 2, T_EQ64 },
  { "I/=", T_NE64, 2, T_NE64 },
  { "I<", T_LT64, 2, T_GT64 },
  { "Iu<", T_ULT64, 2, T_UGT64 },
  { "Iu<=", T_ULE64, 2, T_UGE64 },
  { "Iu>", T_UGT64, 2, T_ULT64 },
  { "Iu>=", T_UGE64, 2, T_ULE64 },
  { "I<=", T_LE64, 2, T_GE64 },
  { "I>", T_GT64, 2, T_LT64 },
  { "I>=", T_GE64, 2, T_LE64 },
  { "Iicmp", T_ICMP64, 2 },
  { "Iucmp", T_UCMP64, 2 },
  { "itoI", T_ITOI64, 1 },
  { "Itoi", T_I64TOI, 1 },
  { "utoU", T_UTOU64, 1 },
  { "Utou", T_U64TOU, 1 },
#endif  /* WANT_INT64 */
#if WANT_GMP || WANT_IMATH
  { "z+", T_ZADD, 2, T_ZADD },
  { "z-", T_ZSUB, 2, T_ZSUBR },
  { "z*", T_ZMUL, 2, T_ZMUL },
  { "zsubtract", T_ZSUBR, 2, T_ZSUB },
  { "zquot", T_ZQUOT, 2 },
  { "zrem", T_ZREM, 2 },
  { "zdiv", T_ZDIV, 2 },
  { "zmod", T_ZMOD, 2 },
  { "zquotRem", T_ZQUOTREM, 2 },
  { "zdivMod", T_ZDIVMOD, 2 },
  { "zgcd", T_ZGCD, 2, T_ZGCD },
  { "zand", T_ZAND, 2, T_ZAND },
  { "zor", T_ZOR, 2, T_ZOR },
  { "zxor", T_ZXOR, 2, T_ZXOR },
  { "z==", T_ZEQ, 2, T_ZEQ },
  { "z/=", T_ZNE, 2, T_ZNE },
  { "z<", T_ZLT, 2, T_ZGT },
  { "z<=", T_ZLE, 2, T_ZGE },
  { "z>", T_ZGT, 2, T_ZLT },
  { "z>=", T_ZGE, 2, T_ZLE },
  { "zcmp", T_ZCMP, 2 },
  { "zshl", T_ZSHL, 2 },
  { "zshr", T_ZSHR, 2 },
  { "ztstbit", T_ZTSTBIT, 2 },
  { "zneg", T_ZNEG, 1 },
  { "zabs", T_ZABS, 1 },
  { "zpopcount", T_ZPOPCOUNT, 1 },
  { "zlog2", T_ZLOG2, 1 },
  { "ztoi", T_ZTOI, 1 },
  { "itoz", T_ITOZ, 1 },
  { "utoz", T_UTOZ, 1 },
#if WANT_INT64
  { "ztoI", T_ZTOI64, 1 },
  { "Itoz", T_I64TOZ, 1 },
  { "Utoz", T_U64TOZ, 1 },
#endif  /* WANT_INT64 */
#if WANT_FLOAT32
  { "ztof", T_ZTOF, 1 },
  { "ftoz", T_FTOZ, 1 },
#endif  /* WANT_FLOAT32 */
#if WANT_FLOAT64
  { "ztod", T_ZTOD, 1 },
  { "dtoz", T_DTOZ, 1 },
#endif  /* WANT_FLOAT64 */
  { "binz2", T_BINZ2, 0 },
  { "binz1", T_BINZ1, 0 },
  { "unz1", T_UNZ1, 0 },
#endif  /* WANT_GMP || WANT_IMATH */
  { "tick", D_TICK, 1 },           /* fake op */
  { "D_", V_CASED, 0 },
  { "L_", V_LOOKD, 0 },
  { "E_", V_CASES, 0 },
  { "M_", V_LOOKS, 0 },
  { "C_", V_CONSTR, 0 },
};

#if GCRED
static enum node_tag flip_ops[T_LAST_TAG+1];
#endif

#if GCRED || WANT_JIT
/* Simplify unary primop composition f . g (and f (g x)) to a single primop
 * (or T_I when it is the identity on the representation), avoiding intermediate
 * Integer allocations and redundant conversions. */
static INLINE enum node_tag
compose_prim(enum node_tag f, enum node_tag g)
{
  (void)g;
  switch (f) {
#if WANT_GMP || WANT_IMATH
  case T_ZTOI:
    switch (g) {
    case T_ITOZ:   case T_UTOZ:   return T_I;
#if WANT_INT64
    case T_I64TOZ:                return T_I64TOI;
    case T_U64TOZ:                return T_U64TOU;
#endif
#if WANT_FLOAT32
    case T_FTOZ:                  return T_FTOI;
#endif
#if WANT_FLOAT64
    case T_DTOZ:                  return T_DTOI;
#endif
    default:                      return D_NONE;
    }
#if WANT_INT64
  case T_ZTOI64:
    switch (g) {
    case T_ITOZ:                  return T_ITOI64;
    case T_UTOZ:                  return T_UTOU64;
    case T_I64TOZ: case T_U64TOZ: return T_I;
#if WANT_FLOAT32
    case T_FTOZ:                  return T_FTOI64;
#endif
#if WANT_FLOAT64
    case T_DTOZ:                  return T_DTOI64;
#endif
    default:                      return D_NONE;
    }
#endif
#if WANT_FLOAT32
  case T_ZTOF:
    switch (g) {
    case T_ITOZ:                  return T_ITOF;
    case T_UTOZ:                  return T_UTOF;
#if WANT_INT64
    case T_I64TOZ:                return T_I64TOF;
    case T_U64TOZ:                return T_U64TOF;
#endif
    default:                      return D_NONE;
    }
#endif
#if WANT_FLOAT64
  case T_ZTOD:
    switch (g) {
    case T_ITOZ:                  return T_ITOD;
    case T_UTOZ:                  return T_UTOD;
#if WANT_INT64
    case T_I64TOZ:                return T_I64TOD;
    case T_U64TOZ:                return T_U64TOD;
#endif
    default:                      return D_NONE;
    }
#endif
#if WANT_INT64
  case T_I64TOZ:
    return g == T_ITOI64 ? T_ITOZ : D_NONE;
  case T_U64TOZ:
    return g == T_UTOU64 ? T_UTOZ : D_NONE;
#endif
#if WANT_FLOAT32
  case T_FTOZ:
    return g == T_FTRUNC ? T_FTOZ : D_NONE;
#endif
#if WANT_FLOAT64
  case T_DTOZ:
    if (g == T_DTRUNC) return T_DTOZ;
#if WANT_FLOAT32
    if (g == T_FTOD) return T_FTOZ;
#endif
    return D_NONE;
#endif
#endif  /* WANT_GMP || WANT_IMATH */
#if WANT_FLOAT64
  case T_DTOI:
    if (g == T_DTRUNC) return T_DTOI;
#if WANT_FLOAT32
    if (g == T_FTOD) return T_FTOI;
#endif
    return D_NONE;
#if WANT_INT64
  case T_DTOI64:
    if (g == T_DTRUNC) return T_DTOI64;
#if WANT_FLOAT32
    if (g == T_FTOD) return T_FTOI64;
#endif
    return D_NONE;
#endif
#endif  /* WANT_FLOAT64 */
#if WANT_FLOAT32
  case T_FTOI:
    return g == T_FTRUNC ? T_FTOI : D_NONE;
#if WANT_INT64
  case T_FTOI64:
    return g == T_FTRUNC ? T_FTOI64 : D_NONE;
#endif
#endif  /* WANT_FLOAT32 */
#if WANT_INT64
  case T_I64TOI:
  case T_U64TOU:
    return (g == T_ITOI64 || g == T_UTOU64) ? T_I : D_NONE;
#if WANT_FLOAT64
  case T_I64TOD:
    return g == T_ITOI64 ? T_ITOD : D_NONE;
  case T_U64TOD:
    return g == T_UTOU64 ? T_UTOD : D_NONE;
#endif
#if WANT_FLOAT32
  case T_I64TOF:
    return g == T_ITOI64 ? T_ITOF : D_NONE;
  case T_U64TOF:
    return g == T_UTOU64 ? T_UTOF : D_NONE;
#endif
#endif  /* WANT_INT64 */
  default:
    return D_NONE;
  }
}
#endif  /* GCRED || WANT_JIT */

/*
 * Use a hash table with open linear probing for the lookup of primpo names.
 * Make the hash table twice the size of the number of primops so we get a load factor of 0.5.
 */
#define PRIMOP_HASH_SIZE (2 * sizeof primops / sizeof primops[0] + 5)
/*
 * Without the + 5 above the time on my MacBook more that doubles!
 * It's a mystery why.
 */
static struct {
  const char   *name;           /* NULL marks an empty slot */
  enum node_tag tag;
} primop_hash[PRIMOP_HASH_SIZE];

/* FNV-1a hashing. It's simple and fast. */
static uint32_t
primop_hash_str(const char *s)
{
  uint32_t h = 2166136261;
  while (*s) {
    h ^= (uint8_t)*s++;
    h *= 16777619;
  }
  return h % PRIMOP_HASH_SIZE;
}

/* Build the initial table that maps a hash to a pair of a name and tag */
static void
init_primop_hash(void)
{
  size_t i;

  for (i = 0; i < sizeof primops / sizeof primops[0]; i++) {
    uint32_t k = primop_hash_str(primops[i].name);

    /* This slot is already occupied, so we progress to the next slot. */
    /* This must terminate, size the hash table is twice the size of the primops. */
    while (primop_hash[k].name) {
      k = (k + 1) % PRIMOP_HASH_SIZE;
    }
    primop_hash[k].name = primops[i].name;
    primop_hash[k].tag  = primops[i].tag;
  }
}

/* Return the tag for a primop name, or -1 if there is no such primop. */
static int
lookup_primop(const char *name)
{
  uint32_t k = primop_hash_str(name);

  while (primop_hash[k].name) {
    if (strcmp(primop_hash[k].name, name) == 0)
      return (int)primop_hash[k].tag;
    k = (k + 1) % PRIMOP_HASH_SIZE;
  }
  return -1;
}

/* Populate the immutable global lookup tables derived from primops[].
 * Called once via init_runtime_once(). */
static void
init_tables(void)
{
  size_t j;

  /* Initialize node name array.
   * Go backwards, so that the first name of a tag wins, e.g., I and not its aliases ord and chr. */
  for (j = sizeof primops / sizeof primops[0]; j-- > 0; ) {
    tag_names[primops[j].tag] = primops[j].name;
    tag_arity[primops[j].tag] = primops[j].arity;
#if GCRED
    flip_ops[primops[j].tag] = primops[j].flipped;
#endif
  }
  init_primop_hash();
}

#if WANT_STDIO
/* Create a dummy foreign pointer for the standard stdio handles. */
/* These handles are never gc():d. */
void
mk_std(NODEPTR n, FILE *f)
{
  struct final *fin = mcalloc(1, sizeof(struct final));
  struct forptr *fp = mcalloc(1, sizeof(struct forptr));
  BFILE *bf = add_utf8(add_FILE(f));
  FORPTR(n) = fp;
  fin->arg = bf;
  fin->back = fp;
  fp->payload.bs_array = bf;
  fp->finalizer = fin;
}

/* Free the wrappers allocated by mk_std without closing the underlying FILE*. */
static void
free_std(NODEPTR n)
{
  if (is_NIL(n))
    return;
  struct forptr *fp = FORPTR(n);
  if (!fp)
    return;
  struct BFILE_utf8 *u = (struct BFILE_utf8 *)fp->payload.bs_array;
  if (u) {
    FREE(u->bfile);
    FREE(u);
  }
  FREE(fp->finalizer);
  FREE(fp);
}
#endif

void
init_nodes(struct engine *eng)
{
  NODEPTR x;

  eng->cells = mmalloc(eng->params.heap_size * sizeof(node));
  eng->free_map_nwords = (eng->params.heap_size + BITS_PER_WORD - 1) / BITS_PER_WORD; /* bytes needed for free map */
  eng->free_map = mmalloc(eng->free_map_nwords * sizeof(bits_t));

  /* The permanent nodes are allocated from the start of the heap.
   * Afterwards heap_start is moved past them, so they are never GCed. */
  eng->heap_start = 0;
  mark_all_free(eng);
  eng->num_free = eng->params.heap_size;

  /* Set up permanent nodes */
#if INTTABLE
  /* Allocate permanent Int nodes */
  for (int i = LOW_INT; i < HIGH_INT; i++) {
    NODEPTR n = alloc_node(eng, D_INT);
    eng->intTable[i - LOW_INT] = n;
    SETVALUE(n, i);
  }
#elif WANT_JIT
  /* Permanent Int nodes for RTS exceptions embedded by the JIT. */
  for (int i = 0; i < exn_last; i++) {
    NODEPTR n = alloc_node(eng, D_INT);
    eng->intTable[i - LOW_INT] = n;
    SETVALUE(n, i);
  }
#endif

#if WANT_STDIO
  x = alloc_node(eng, D_FORPTR); FORPTR(x) = 0; mk_std(x, stdin);  eng->comb_stdin  = x;
  x = alloc_node(eng, D_FORPTR); FORPTR(x) = 0; mk_std(x, stdout); eng->comb_stdout = x;
  x = alloc_node(eng, D_FORPTR); FORPTR(x) = 0; mk_std(x, stderr); eng->comb_stderr = x;
#endif

  /* The displaySomeException compiles to (D_2 (U (K2 A))) */
  x = new_ap(eng, combK2, combA);                 /* (K2 A) */
  x = new_ap(eng, combU, x);                      /* (U (K2 A)) */
  {
    uint8_t arities[1] = { 2 };              /* SomeException has a dictionary and a value */
    eng->combShowExn = new_ap(eng, mk_CASE(V_CASED, find_case_arity(eng, 1, 0, arities)), x); /* (D_2 (U (K2 A))) */
  }

  /* The IO monad uses pairs implemented with Scott encoding, i.e., with P */
  eng->combPUnit = new_ap(eng, combP, combUnit);
  eng->combPFst  = new_ap(eng, combU, combK); /* fst for pairs constructed with P */
  eng->combPSnd  = new_ap(eng, combU, combA); /* snd for pairs constructed with P */
  eng->combWorld = mkInt(eng, 99999);

  eng->spare_node = alloc_node(eng, D_INT);

  /* The permanent nodes occupy [0 .. next_scan_index].
   * Round up heap_start to the next bitword boundary to avoid the permanent nodes. */
  eng->heap_start = (eng->next_scan_index + 1 + BITS_PER_WORD - 1) / BITS_PER_WORD * BITS_PER_WORD;
  if (eng->heap_start >= eng->params.heap_size)
    ERR("heap too small");
  mark_all_free(eng);              /* also sets next_scan_index = heap_start */

  eng->num_free = eng->params.heap_size - eng->heap_start;
  gc_update_free_floor(eng);
}

//counter_t mark_depth;
//counter_t max_mark_depth = 0;

void mark(struct engine *eng, NODEPTR *np);
void mark_mvar(struct engine *eng, struct mvar *mv);
void mark_thread(struct engine *eng, struct mthread *mt);
void mark_parse(struct engine *eng);

/* Follow indirections */
static INLINE NODEPTR
indir(NODEPTR *np)
{
  NODEPTR n = *np;
  NODEPTR p = get_IND(n);
  if (is_NIL(p))
    return n;
  do {
    n = p;
    p = get_IND(n);
  } while (!is_NIL(p));
  *np = n;
  return n;
}

/***** weak pointers *****/

struct weak_ptr {
  struct weak_ptr *next;        /* list of all weak pointers. */
  int marked;                   /* seen by GC */
  NODEPTR key;                  /* key, this is the weak pointer */
  NODEPTR value;                /* associated value */
  NODEPTR finalize;             /* maybe finalizer */
};

/* Is the key of a weak pointer live?  For ForeignPtr keys, any live alias
 * produced by plusForeignPtr shares the same struct final and keeps the weak
 * pointer (and its Haskell finalizers) alive until all aliases are dead. */
static INLINE bool
weak_key_alive(struct engine *eng, NODEPTR k)
{
  if (is_marked_used(eng, k))
    return true;
  return !is_VIRT(k) && get_XTAG(k) == D_FORPTR && FORPTR(k)->finalizer->marked;
}

/* After GC mark phase, deal with weak pointers */
void
sweep_weaks(struct engine *eng)
{
  /* Fixed-point mark: while any live weak pointer has a marked key,
   * mark its value and finalizer, which may in turn mark other keys. */
  bool changed;
  do {
    changed = false;
    for (struct weak_ptr *wp = eng->allweaks; wp; wp = wp->next) {
      if (is_NIL(wp->value))
        continue;                 /* the weak pointer is already dead */
      (void)indir(&wp->key);
      if (weak_key_alive(eng, wp->key)) {
        /* The key is used, so mark the key cell (if kept alive via a ForeignPtr
         * alias) and the value/finalizer. */
        if (!is_marked_used(eng, wp->key) ||
            !is_marked_used(eng, wp->value) ||
            (!is_NIL(wp->finalize) && !is_marked_used(eng, wp->finalize))) {
          /* Not already marked */
          if (!is_marked_used(eng, wp->key))
            mark(eng, &wp->key);
          mark(eng, &wp->value);
          if (!is_NIL(wp->finalize))
            mark(eng, &wp->finalize);
          /* This marking might have marked other keys, so scan again */
          changed = true;
        }
      }
    }
  } while (changed);

  /* Kill all weak pointers whose keys remained unmarked.
   * Done before marking finalizers so finalizers cannot resurrect keys. */
  for (struct weak_ptr *wp = eng->allweaks; wp; wp = wp->next) {
    if (!is_NIL(wp->value) && !weak_key_alive(eng, wp->key)) {
      wp->value = NIL_NODEPTR;
      wp->key = NIL_NODEPTR;            /* not needed, but for sanity */
    }
  }

  /* Create finalizers for all weak pointers that just died */
  for (struct weak_ptr *wp = eng->allweaks; wp; wp = wp->next) {
    if (is_NIL(wp->value) && !is_NIL(wp->finalize)) {
      struct mthread *mt = new_thread(eng, wp->finalize);
      mark_thread(eng, mt);        /* mark it, since overall thread marking has already run */
      wp->finalize = NIL_NODEPTR;
      /* Marking the finalizer does not resurrect keys */
    }
  }

  /* If a weak pointer object is unreferenced and it has been finalized,
   * then it can be garbage collected. */
  for (struct weak_ptr **wpp = &eng->allweaks; *wpp; ) {
    struct weak_ptr *wp = *wpp;
    if (!wp->marked && is_NIL(wp->value)) {
      /* not marked, so unlink and free */
      *wpp = wp->next;
      COUNT(eng->num_gc_weak);
      FREE(wp);
    } else {
      wp->marked = 0;           /* reset for next GC */
      /* point to the next weak_ptr */
      wpp = &wp->next;
    }
  }
}

NODEPTR
new_weak_ptr(struct engine *eng, NODEPTR key, NODEPTR value, NODEPTR finalize)
{
  struct weak_ptr *wp = mmalloc(sizeof(struct weak_ptr));
  wp->next = eng->allweaks;
  eng->allweaks = wp;
  wp->marked = 0;
  wp->key = key;
  wp->value = value;
  if (!is_NIL(finalize)) {
    wp->finalize = new_ap(eng, finalize, eng->combWorld);
  } else {
    wp->finalize = NIL_NODEPTR;
  }

  COUNT(eng->num_new_weak);
  NODEPTR n = alloc_node(eng, D_WEAK);
  WEAK(n) = wp;
  return n;
}

NODEPTR
deref_weak_ptr(struct engine *eng, struct weak_ptr *wp)
{
  if (is_NIL(wp->value))
    return combNothing;
  return new_ap(eng, combJust, wp->value);
}

/**********************************************************/

/* Throwing, e.g., a UserInterrupt exception, to the main thread
 * can happen from any thread (the one that happens to poll).
 * Throwing an exception can block, so we can't throw it from
 * the current thread.  Instead, we spawn a new thread, whose
 * only job it is to throw the exception.
 */
void
async_throwto(struct engine *eng, struct mthread *mt, NODEPTR exn)
{
  GCCHECKSAVE(exn, 4);
  NODEPTR thid = alloc_node(eng, D_THID);
  THR(thid) = mt;		/* thread ID for mt */
  NODEPTR root = new_ap(eng, new_ap(eng, new_ap(eng, combTHROWTO, thid), exn), eng->combWorld); /* root = throwTo thid exn */
  (void)new_thread(eng, root);       /* spawn and put on runq, i.e., forkIO root */
}

void
mark_thread(struct engine *eng, struct mthread *mt)
{
  if (mt->mt_mark)
    return;                     /* already marked */
  mt->mt_mark = true;
  if (!is_NIL(mt->mt_root))
    mark(eng, &mt->mt_root);
  mark_mvar(eng, mt->mt_exn);
  if (mt->mt_throwto)
    mark_thread(eng, mt->mt_throwto);
  if (!is_NIL(mt->mt_mval))
    mark(eng, &mt->mt_mval);
}

void
mark_mvar(struct engine *eng, struct mvar *mv)
{
  if (mv->mv_mark)
    return;
  mv->mv_mark = true;
  if (!is_NIL(mv->mv_data))
    mark(eng, &mv->mv_data);
  for (struct mthread *mt = mv->mv_take.mq_head; mt; mt = mt->mt_queue)
    mark_thread(eng, mt);
  for (struct mthread *mt = mv->mv_put.mq_head; mt; mt = mt->mt_queue)
    mark_thread(eng, mt);
  for (struct mthread *mt = mv->mv_read.mq_head; mt; mt = mt->mt_queue)
    mark_thread(eng, mt);
}

static INLINE NODEPTR
gc_skip_ind(NODEPTR n)
{
  while (n.node_bits && !is_VIRT(n) && FUN(n).node_bits == MK_DATA_TAG(D_IND))
    n = ARG(n);
  return n;
}

#if GCRED
static INLINE void
gc_post_enqueue(struct engine *eng, NODEPTR n)
{
  eng->gc_post_seen++;
  if (eng->gc_post_len < GC_POST_MAX)
    eng->gc_post_buf[eng->gc_post_len++] = n;
  else
    eng->gc_post_overflow++;
}

#define GC_SEL_MAX_FIELDS 16
#define GC_SEL_MAX_ARMS   16
#define GC_SEL_MAX_STEPS  8

#if WANT_JIT
static INLINE NODEPTR
gc_skip_jit(NODEPTR p)
{
  for (int i = 0; i < 4 && p.node_bits && !is_VIRT(p) &&
                  FUN(p).node_bits == MK_DATA_TAG(D_JIT) &&
                  JIT(p)->jd_arity > 0 && !is_NIL(JIT(p)->jd_orig); i++)
    p = gc_skip_ind(JIT(p)->jd_orig);
  return p;
}
#endif

/* Unpack a saturated constructor (virtual C_k_0, COMPACT2 C_0_2/C_1_2, or AP
 * spine headed by V_CONSTR with exact arity <= max_fields).  Read-only. */
static bool
gc_unpack_constr(NODEPTR s, int *kp, int *np, NODEPTR *fields, int max_fields)
{
  if (is_NIL(s))
    return false;
  if (is_VIRT(s)) {
    if (get_VIRT_TAG(s) != V_CONSTR)
      return false;
    int k, nn;
    get_CON_info(s, &k, &nn);
    if (nn != 0)
      return false;
    *kp = k;
    *np = 0;
    return true;
  }
  NODEPTR f = FUN(s);
  if (!is_AP(f)) {
    if (!is_COMPACT2_fun(f))
      return false;
    *kp = compact2_tag(s);
    *np = 2;
    fields[0] = compact2_e0(s);
    fields[1] = compact2_e1(s);
    return true;
  }
  NODEPTR rev[GC_SEL_MAX_FIELDS];
  int d = 0;
  NODEPTR p = s;
  while (p.node_bits && !is_VIRT(p) && is_AP(FUN(p))) {
    if (d >= max_fields)
      return false;
    rev[d++] = ARG(p);
    p = gc_skip_ind(FUN(p));
  }
  if (!is_VIRT(p) || get_VIRT_TAG(p) != V_CONSTR)
    return false;
  int k, nn;
  get_CON_info(p, &k, &nn);
  if (d != nn)
    return false;
  for (int i = 0; i < nn; i++)
    fields[i] = rev[nn - 1 - i];
  *kp = k;
  *np = nn;
  return true;
}

/* Evaluate a pure selector or constant case arm applied to nn constructor
 * fields args[0..nn-1] without allocating (handles I, K, A, K2, Z, and 0-field
 * arms).  Returns the resulting NODEPTR or NIL_NODEPTR. */
static NODEPTR
gc_eval_selector_arm(NODEPTR arm, NODEPTR *args, int nn)
{
  for (int fuel = 0; fuel < 32; fuel++) {
    arm = gc_skip_ind(arm);
    if (nn == 0)
      return arm;
    enum node_tag t = get_XTAG(arm);
    switch (t) {
    case T_I:
      return nn == 1 ? gc_skip_ind(args[0]) : NIL_NODEPTR;
    case T_K:
      return nn == 2 ? gc_skip_ind(args[0]) : NIL_NODEPTR;
    case T_A:
      return nn == 2 ? gc_skip_ind(args[1]) : NIL_NODEPTR;
    case T_K2:
      return nn == 3 ? gc_skip_ind(args[0]) : NIL_NODEPTR;
    case X_AP: {
      NODEPTR f = gc_skip_ind(FUN(arm));
      NODEPTR a = ARG(arm);
      switch (get_XTAG(f)) {
      case T_I:
        arm = a;
        continue;
      case T_K:
        /* K a x0 x1.. = a x1.. */
        arm = a;
        args++;
        nn--;
        continue;
      case T_K2:
        /* K2 a x0 x1 x2.. = a x2.. */
        if (nn < 2)
          return NIL_NODEPTR;
        arm = a;
        args += 2;
        nn -= 2;
        continue;
      case T_Z:
        /* Z a x0 x1 x2.. = a x0 x2.. */
        if (nn < 2)
          return NIL_NODEPTR;
        arm = a;
        args[1] = args[0];
        args++;
        nn--;
        continue;
      case T_A:
        /* A a x0 = x0 */
        return nn == 1 ? gc_skip_ind(args[0]) : NIL_NODEPTR;
      default:
        return NIL_NODEPTR;
      }
    }
    default:
      return NIL_NODEPTR;
    }
  }
  return NIL_NODEPTR;
}

/* Try to reduce a case selector (D_... f0..f{m-1} scrut, or E_... d f1..fm scrut)
 * without allocating.  Read-only on scrut (so safe even if scrut is on the stack)
 * and follows nested selectors up to GC_SEL_MAX_STEPS. */
static NODEPTR
gc_reduce_case(struct engine *eng, NODEPTR f, NODEPTR scrut, int *steps)
{
  NODEPTR rev_arms[GC_SEL_MAX_ARMS + 1];
  int na = 0;
  NODEPTR p = f;
  while (p.node_bits && !is_VIRT(p) && is_AP(FUN(p))) {
    if (na > GC_SEL_MAX_ARMS)
      return NIL_NODEPTR;
    rev_arms[na++] = ARG(p);
    p = gc_skip_ind(FUN(p));
  }
  if (!is_VIRT(p))
    return NIL_NODEPTR;
  enum node_tag ht = get_VIRT_TAG(p);
  if (ht != V_CASED && ht != V_CASES)
    return NIL_NODEPTR;
  struct case_arity *ca = get_case_arity(eng, p);
  int expected = (ht == V_CASED) ? (int)ca->m : (int)ca->m + 1;
  if (na != expected)
    return NIL_NODEPTR;

  NODEPTR s = gc_skip_ind(scrut);
  int k, nn;
  NODEPTR fields[GC_SEL_MAX_FIELDS];
  while (!gc_unpack_constr(s, &k, &nn, fields, GC_SEL_MAX_FIELDS)) {
    if (*steps >= GC_SEL_MAX_STEPS || is_NIL(s) || is_VIRT(s) || !is_AP(FUN(s)))
      return NIL_NODEPTR;
    (*steps)++;
    NODEPTR sf = gc_skip_ind(FUN(s));
#if WANT_JIT
    sf = gc_skip_jit(sf);
#endif
    NODEPTR sr = gc_reduce_case(eng, sf, ARG(s), steps);
    if (is_NIL(sr))
      return NIL_NODEPTR;
    s = gc_skip_ind(sr);
  }

  NODEPTR arm;
  if (ht == V_CASED) {
    if (k < 0 || k >= (int)ca->m || nn != (int)ca->arities[k])
      return NIL_NODEPTR;
    arm = rev_arms[na - 1 - k];
  } else {
    int lo = 0, hi = (int)ca->m;
    int found = -1;
    while (lo < hi) {
      int mid = (lo + hi) / 2;
      int ki = ca->tags[mid];
      if (ki == k) {
        found = mid;
        break;
      } else if (ki < k) {
        lo = mid + 1;
      } else {
        hi = mid;
      }
    }
    if (found < 0)
      return gc_skip_ind(rev_arms[na - 1]); /* default arm takes 0 args */
    if (nn != (int)ca->arities[found])
      return NIL_NODEPTR;
    arm = rev_arms[na - 2 - found];
  }
  return gc_eval_selector_arm(arm, fields, nn);
}

/* Try to reduce B bf sel arg --> bf (sel arg) in place when sel arg is a case
 * selector redex (bracket abstraction fuses g (fst/snd p) into B g (D_2 K/A) p).
 * If reduced, increments red_sel and returns true; sets *ind_out to the target
 * when bf == I (caller must redirect n), or NIL_NODEPTR when updated in place. */
static bool
gc_reduce_b_sel(struct engine *eng, NODEPTR n, NODEPTR fun, NODEPTR funfun, NODEPTR arg, NODEPTR *ind_out)
{
  NODEPTR sel = indir(&ARG(fun));
  enum node_tag selt = get_XTAG(sel);
#if WANT_JIT
  if (selt != X_AP && selt != D_JIT)
    return false;
  NODEPTR sf = gc_skip_jit(sel);
#else
  if (selt != X_AP)
    return false;
  NODEPTR sf = sel;
#endif
  int steps = 0;
  NODEPTR sr = gc_reduce_case(eng, sf, arg, &steps);
  if (is_NIL(sr))
    return false;
  NODEPTR bf = indir(&ARG(funfun));
  if (!is_AP(bf))
    return false;
  sr = gc_skip_ind(sr);
  COUNT(eng->red_sel);
  if (get_XTAG(bf) == T_I) {
    *ind_out = sr;
    return true;
  }
  FUN(n) = bf;
  ARG(n) = sr;
  *ind_out = NIL_NODEPTR;
  return true;
}

/* Lightweight selector-only GC reduction for non-pow2 GCs.
 * Avoids dereferencing ARG(n) unless FUN(n) looks like a case selector,
 * D_JIT selector, or B f sel application, preserving MARK_PFQ throughput. */
static NOINLINE NODEPTR
gc_reduce_sel(struct engine *eng, NODEPTR n)
{
  NODEPTR f = FUN(n);
  if (is_VIRT(f))
    return NIL_NODEPTR;
  if (FUN(f).node_bits == MK_DATA_TAG(D_IND))
    f = indir(&FUN(n));
  if (is_VIRT(f))
    return NIL_NODEPTR;
  NODEPTR ff = FUN(f);
  NODEPTR r = NIL_NODEPTR;
  if (!is_AP(ff)) {
#if WANT_JIT
    if (ff.node_bits == MK_DATA_TAG(D_JIT) && JIT(f)->jd_arity > 0 && !is_NIL(JIT(f)->jd_orig)) {
      int steps = 0;
      r = gc_reduce_case(eng, gc_skip_jit(f), indir(&ARG(n)), &steps);
    }
#endif
  } else if (is_VIRT(ff)) {
    if (get_VIRT_TAG(ff) == V_CASED) {
      int steps = 0;
      r = gc_reduce_case(eng, f, indir(&ARG(n)), &steps);
    }
  } else {
    NODEPTR funfun = gc_skip_ind(ff);
    if (!is_VIRT(funfun) && is_AP(FUN(funfun))) {
      NODEPTR fffn = gc_skip_ind(FUN(funfun));
      if (is_VIRT(fffn)) {
        enum node_tag fff = get_VIRT_TAG(fffn);
        if (fff == V_CASED || fff == V_CASES) {
          int steps = 0;
          r = gc_reduce_case(eng, f, indir(&ARG(n)), &steps);
        } else if (fff == T_B) {
          NODEPTR arg = indir(&ARG(n));
          enum node_tag argt = get_XTAG(arg);
          if (argt == V_CONSTR || argt == X_AP) {
            NODEPTR ind;
            if (gc_reduce_b_sel(eng, n, f, funfun, arg, &ind)) {
              if (!is_NIL(ind)) {
                r = ind;
                goto red_counted;
              }
              return NIL_NODEPTR;
            }
          }
        }
      } else if (is_AP(FUN(fffn))) {
        NODEPTR arg = indir(&ARG(n));
        enum node_tag argt = get_XTAG(arg);
        if (argt == V_CONSTR || (argt == X_AP && get_XTAG(gc_skip_ind(FUN(arg))) == V_CONSTR)) {
          int steps = 0;
          r = gc_reduce_case(eng, f, arg, &steps);
        }
      }
    }
  }
  if (is_NIL(r))
    return NIL_NODEPTR;
  COUNT(eng->red_sel);
 red_counted:
  r = gc_skip_ind(r);
  if (r.node_bits == n.node_bits)
    return NIL_NODEPTR;
  set_IND(n, r);
  return r;
}

/*
 * Try to do a reduction of the application node n during GC.
 * If one applies, n is turned into an indirection to the result, and the result is returned.
 * Otherwise NIL is returned.
 * Most reductions select an existing node or rewrite n in place with no allocation;
 * under-applied B' x y, Z x y, R x y, and C'B x y z (which allocate 1-2 cells)
 * are queued in gc_post_buf and rewritten after marking completes.
 */
static NOINLINE NODEPTR
gc_reduce(struct engine *eng, NODEPTR n)
{
  NODEPTR fun = indir(&FUN(n));
  NODEPTR arg = indir(&ARG(n));
  enum node_tag funt = get_XTAG(fun);
  enum node_tag argt = get_XTAG(arg);
  NODEPTR funfun = funt == X_AP ? indir(&FUN(fun)) : NIL_NODEPTR;
  enum node_tag funfunt = funt == X_AP ? get_XTAG(funfun) : D_NONE;
  enum node_tag funargt = argt == X_AP ? get_XTAG(indir(&FUN(arg))) : D_NONE;
  NODEPTR r;

  switch (funfunt) {
  case T_A:
    /* A x y --> y.  This is really only fruitful just after parsing. */
    r = arg;
    COUNT(eng->red_a);
    goto red;
  case T_K:
    /* K x y --> x */
    r = indir(&ARG(fun));
    COUNT(eng->red_k);
    goto red;
  case T_K2: {
    /* K2 x y --> K x (in place, no allocation, drops y); K2 I y --> A */
    NODEPTR x = indir(&ARG(fun));
    COUNT(eng->red_gck2);
    if (get_XTAG(x) == T_I) {
      r = combA;
      goto red;
    }
    FUN(n) = combK;
    ARG(n) = x;
    return NIL_NODEPTR;
  }
  case T_BB: {
    NODEPTR x = indir(&ARG(fun));
    if (get_XTAG(x) == T_I) {
      /* B' I y --> B y (in place, no allocation) */
      FUN(n) = combB;
      ARG(n) = arg;
      COUNT(eng->red_bbi);
      return NIL_NODEPTR;
    }
    /* B' x y --> B (x y) (deferred post-mark; needs 1 cell). */
    gc_post_enqueue(eng, n);
    break;
  }
  case T_Z: {
    NODEPTR x = indir(&ARG(fun));
    enum node_tag xt = get_XTAG(x);
    if (xt == T_I) {
      /* Z I y --> K y (in place, no allocation) */
      FUN(n) = combK;
      ARG(n) = arg;
      COUNT(eng->red_zi);
      return NIL_NODEPTR;
    }
    if (xt == T_K) {
      /* Z K y --> K2 y (in place, no allocation) */
      FUN(n) = combK2;
      ARG(n) = arg;
      COUNT(eng->red_zk);
      return NIL_NODEPTR;
    }
    /* Z x y --> K (x y) (deferred post-mark; needs 1 cell). */
    gc_post_enqueue(eng, n);
    break;
  }
  case T_R: {
    /* R x y = C y x */
    NODEPTR x = indir(&ARG(fun));
    if (argt == T_I) {
      /* R x I --> U x (in place, no allocation) */
      FUN(n) = combU;
      ARG(n) = x;
      COUNT(eng->red_gcr);
      return NIL_NODEPTR;
    }
    if (argt == T_C) {
      /* R x C = C C x --> R x */
      r = fun;
      COUNT(eng->red_gcr);
      goto red;
    }
    if (funargt == T_C) {
      /* R x (C z) = C (C z) x --> z x (in place, no allocation) */
      NODEPTR z = indir(&ARG(arg));
      if (get_XTAG(z) == T_I) {
        r = x;
        COUNT(eng->red_gcr);
        goto red;
      }
      if (is_AP(z)) {
        FUN(n) = z;
        ARG(n) = x;
        COUNT(eng->red_gcr);
        return NIL_NODEPTR;
      }
    }
    if (flip_ops[argt] != D_NONE) {
      /* R x op = C op x --> (flipped op) x (in place, no allocation) */
      FUN(n) = mk_TAG(flip_ops[argt]);
      ARG(n) = x;
      COUNT(eng->red_gcr);
      return NIL_NODEPTR;
    }
    /* R x y --> C y x (deferred post-mark; needs 1 cell). */
    gc_post_enqueue(eng, n);
    break;
  }
  case T_B: {
    NODEPTR x = indir(&ARG(fun));
    if (argt == T_I) {
      /* B x I --> x */
      r = x;
      COUNT(eng->red_bxi);
      goto red;
    }
    enum node_tag xt = get_XTAG(x);
    enum node_tag c = compose_prim(xt, argt);
    if (c != D_NONE) {
      /* B f g --> c */
      r = mk_TAG(c);
      COUNT(eng->red_prim);
      goto red;
    }
    if (xt == X_AP) {
      NODEPTR xfun = indir(&FUN(x));
      if (get_XTAG(xfun) == X_AP && get_XTAG(indir(&FUN(xfun))) == T_B) {
        c = compose_prim(get_XTAG(indir(&ARG(x))), argt);
        if (c != D_NONE) {
          /* B (B h f) g --> h (if c == I) or B h c (in place, no allocation) */
          COUNT(eng->red_prim);
          if (c == T_I) {
            r = indir(&ARG(xfun));
            goto red;
          }
          FUN(n) = xfun;
          ARG(n) = mk_TAG(c);
          return NIL_NODEPTR;
        }
      }
    }
    if (argt == X_AP && funargt == X_AP) {
      NODEPTR afun = indir(&FUN(arg));
      if (get_XTAG(indir(&FUN(afun))) == T_B) {
        c = compose_prim(xt, get_XTAG(indir(&ARG(afun))));
        if (c != D_NONE) {
          if (c == T_I) {
            /* B f (B g h) --> h (since f . g == I) */
            r = indir(&ARG(arg));
            COUNT(eng->red_prim);
            goto red;
          }
          /* B f (B g h) --> B c h (deferred post-mark; needs 1 cell). */
          gc_post_enqueue(eng, n);
        }
      }
    }
    break;
  }
  case T_CCB:
    if (argt == T_I) {
      /* C'B x I --> x */
      r = indir(&ARG(fun));
      COUNT(eng->red_ccbi);
      goto red;
    }
    break;
  case V_CASED: {
    /* 1-arm case selector: D_n arm scrut (tuples, single-constructor records) */
    int steps = 0;
    r = gc_reduce_case(eng, fun, arg, &steps);
    if (!is_NIL(r)) {
      COUNT(eng->red_sel);
      goto red;
    }
    break;
  }
  case X_AP: {
    enum node_tag fff = get_XTAG(indir(&FUN(funfun)));
    if (fff == T_K2) {
      /* K2 x y z --> x */
      r = indir(&ARG(funfun));
      COUNT(eng->red_gck2);
      goto red;
    }
    if (fff == T_Z) {
      /* Z x y z --> x y (in place, no allocation, drops z) */
      NODEPTR x = indir(&ARG(funfun));
      if (get_XTAG(x) == T_I) {
        r = indir(&ARG(fun));
        COUNT(eng->red_gcz);
        goto red;
      }
      if (is_AP(x)) {
        FUN(n) = x;
        ARG(n) = indir(&ARG(fun));
        COUNT(eng->red_gcz);
        return NIL_NODEPTR;
      }
    }
    /* C'B x y z --> B (x z) y (deferred post-mark; needs 2 cells).
     * Skip y == I, since C'B x I --> x reduces fun directly. */
    if (fff == T_CCB && get_XTAG(indir(&ARG(fun))) != T_I)
      gc_post_enqueue(eng, n);
    /* C' (C'B x) y z --> B (B (x z)) y (deferred post-mark; needs 3 cells). */
    if (fff == T_CC) {
      NODEPTR ffa = indir(&ARG(funfun));
      if (get_XTAG(ffa) == X_AP && get_XTAG(indir(&FUN(ffa))) == T_CCB)
        gc_post_enqueue(eng, n);
    }
    if (fff == T_B && (argt == V_CONSTR || argt == X_AP)) {
      NODEPTR ind;
      if (gc_reduce_b_sel(eng, n, fun, funfun, arg, &ind)) {
        if (!is_NIL(ind)) {
          r = ind;
          goto red;
        }
        return NIL_NODEPTR;
      }
    }
    /* 2-arm dense case, 1-arm sparse case, or multi-arm case on a WHNF constructor */
    if (fff == V_CASED || fff == V_CASES ||
        (fff == X_AP && (argt == V_CONSTR || funargt == V_CONSTR))) {
      int steps = 0;
      r = gc_reduce_case(eng, fun, arg, &steps);
      if (!is_NIL(r)) {
        COUNT(eng->red_sel);
        goto red;
      }
    }
    break;
  }
  default:
    break;
  }

  switch (funt) {
  case T_I:
    /* I x --> x */
    r = arg;
    COUNT(eng->red_i);
    goto red;
#if WANT_JIT
  case D_JIT:
    /* Selector function that was JIT-compiled: look through jd_orig. */
    if (JIT(fun)->jd_arity > 0 && !is_NIL(JIT(fun)->jd_orig)) {
      int steps = 0;
      r = gc_reduce_case(eng, gc_skip_jit(fun), arg, &steps);
      if (!is_NIL(r)) {
        COUNT(eng->red_sel);
        goto red;
      }
    }
    break;
#endif
  case T_CC:
    if (argt == T_I) {
      /* C' I --> C */
      r = combC;
      COUNT(eng->red_cci);
      goto red;
    }
    {
#if WANT_JIT
      NODEPTR a = gc_skip_jit(arg);
      if (get_XTAG(a) == X_AP && get_XTAG(indir(&FUN(a))) == T_C) {
#else
      NODEPTR a = arg;
      if (funargt == T_C) {
#endif
        /* C' (C x) --> C'B x (in place, no allocation) */
        FUN(n) = combCCB;
        ARG(n) = indir(&ARG(a));
        COUNT(eng->red_cc);
        return NIL_NODEPTR;
      }
    }
    break;
  case T_CCB:
    if (argt == X_AP && get_XTAG(indir(&ARG(arg))) == T_P) {
      NODEPTR funarg = indir(&FUN(arg));
      if (get_XTAG(funarg) == X_AP &&
          get_XTAG(indir(&FUN(funarg))) == T_B &&
          get_XTAG(indir(&ARG(funarg))) == T_C) {
        /* C'B ((B C) P) --> C */
        r = combC;
        COUNT(eng->red_ccbbcp);
        goto red;
      }
    }
    break;
  case T_SS:
    if (argt == T_I) {
      /* S' I --> S */
      r = combS;
      COUNT(eng->red_ssi);
      goto red;
    }
    break;
  case T_BB:
    if (argt == T_I) {
      /* B' I --> B */
      r = combB;
      COUNT(eng->red_bbi);
      goto red;
    }
    break;
  case T_Z:
    if (argt == T_I) {
      /* Z I --> K */
      r = combK;
      COUNT(eng->red_zi);
      goto red;
    }
    if (argt == T_K) {
      /* Z K --> K2 */
      r = combK2;
      COUNT(eng->red_zk);
      goto red;
    }
    break;
  case T_K:
    if (argt == T_I) {
      /* K I --> A */
      r = combA;
      COUNT(eng->red_ki);
      goto red;
    }
    break;
  case T_B:
    if (argt == T_I) {
      /* B I --> I */
      r = combI;
      COUNT(eng->red_bi);
      goto red;
    }
    if (argt == T_K) {
      /* B K --> Z */
      r = combZ;
      COUNT(eng->red_bk);
      goto red;
    }
    if (argt == T_B) {
      /* B B --> B' */
      r = combBB;
      COUNT(eng->red_b_b);
      goto red;
    }
    break;
  case T_C:
    if (argt == T_I) {
      /* C I --> U */
      r = combU;
      COUNT(eng->red_ci);
      goto red;
    }
    if (argt == T_C) {
      /* C C --> R */
      r = combR;
      COUNT(eng->red_c_c);
      goto red;
    }
    {
#if WANT_JIT
      NODEPTR a = gc_skip_jit(arg);
      if (get_XTAG(a) == X_AP && get_XTAG(indir(&FUN(a))) == T_C) {
#else
      NODEPTR a = arg;
      if (funargt == T_C) {
#endif
        /* C (C x) --> x */
        r = indir(&ARG(a));
        COUNT(eng->red_cc);
        goto red;
      }
    }
    if (flip_ops[argt] != D_NONE) {
      /* C op --> flipped op */
      r = mk_TAG(flip_ops[argt]);
      COUNT(eng->red_flip);
      goto red;
    }
    break;
  default:
    if (argt == X_AP) {
      enum node_tag c = compose_prim(funt, funargt);
      if (c != D_NONE) {
        NODEPTR x = indir(&ARG(arg));
        COUNT(eng->red_prim);
        if (c == T_I) {
          /* f (g x) --> x */
          r = x;
          goto red;
        }
        /* f (g x) --> c x (in place, no allocation) */
        FUN(n) = mk_TAG(c);
        ARG(n) = x;
        return NIL_NODEPTR;
      }
    }
    break;
  }
  return NIL_NODEPTR;

 red:
  /* Follow indirections so we never create a multi-node indirection cycle. */
  r = gc_skip_ind(r);
  /* Don't create an indirection loop, e.g., for x = I x */
  if (r.node_bits == n.node_bits)
    return NIL_NODEPTR;
  set_IND(n, r);
  return r;
}
#endif  /* GCRED */

/*
 * Marking is a DRAM-latency bound pointer chase: a cell is visited once per
 * GC and almost never in cache, so each visit costs a full miss.
 * The work stack lets us know the next MARK_PFQ cells in advance, so we
 * prefetch them and keep that many misses in flight (a FIFO prefetch queue
 * as in Cher et al., "Software prefetching for mark-sweep GC").
 * On an Apple M1 this cut mark time by about 3x; 16 entries was the knee.
 * Set -DMARK_PFQ=0 to get the plain stack-driven loop (e.g. embedded targets).
 */
#if !defined(MARK_PFQ)
#define MARK_PFQ 16
#endif
#if defined(__has_builtin)
#if __has_builtin(__builtin_prefetch)
#define MARK_PREFETCH(p) __builtin_prefetch(p)
#endif
#elif defined(__GNUC__)
#define MARK_PREFETCH(p) __builtin_prefetch(p)
#endif
#if !defined(MARK_PREFETCH)
/* No prefetch available, so the ring would be pure overhead. */
#undef MARK_PFQ
#define MARK_PFQ 0
#endif
#if MARK_PFQ > 0 && !defined(MARK_PFQ_MAXDEPTH)
/*
 * The ring reorders the depth-first walk: it always refills from the newest
 * work-stack entries and consumes one entry per visit, so on a long spine
 * whose visits push more entries than they consume (a list of records,
 * a string read from a handle, ...) the older entries are stranded on the
 * stack and it grows linearly with the length of the list instead of staying
 * at the depth of the structure.  Above this much growth within one mark()
 * call the plain depth-first step is used until the stack has drained again,
 * which bounds the extra stack to this limit plus the structure's depth.
 * The self-compile peaks around 20K slots, well below the default.
 */
#define MARK_PFQ_MAXDEPTH ((stackptr_t)(eng->params.stack_size / 8))
#endif

static INLINE int
is_marked_used_fast(NODEPTR n, struct node *h_cells, struct node *h_end, heapoffs_t h_start, bits_t *h_fmap)
{
  struct node *p = get_node_ptr(n);
  if (!p)
    return 1;
#if SANITY
  if (p < h_cells || p >= h_end)
    FATAL("is_marked_used");
#else
  (void)h_end;
#endif
  heapoffs_t i = (heapoffs_t)(p - h_cells);
  if (i < h_start)
    return 1;
  return (h_fmap[i / BITS_PER_WORD] & ((bits_t)1 << (i % BITS_PER_WORD))) == 0;
}

/* Push a pointer to a NODEPTR slot on the stack, for the mark phase. */
#if MAXSTACKDEPTH
#define MARK_MAXSTACK if (STACK_INDEX(sp) > eng->max_stack_depth) eng->max_stack_depth = STACK_INDEX(sp)
#else
#define MARK_MAXSTACK
#endif
#if STACKOVL
#define MARK_PUSH_SLOT(s) do { if (sp <= sp_limit) stackerr(); (*--sp).node_pptr = (s); MARK_MAXSTACK; } while(0)
#else
#define MARK_PUSH_SLOT(s) do { (*--sp).node_pptr = (s); MARK_MAXSTACK; } while(0)
#endif

/* Mark all used nodes reachable from *np, updating *np. */
void
mark(struct engine *eng, NODEPTR *np)
{
  NODEPTR * const stk = eng->stack_ptr;
  NODEPTR *sp = stk;
#if STACKOVL
  NODEPTR * const sp_limit = eng->stack_limit;
#endif
  struct node * const h_cells = eng->cells;
  struct node * const h_end = h_cells + eng->params.heap_size;
  const heapoffs_t h_start = eng->heap_start;
  bits_t * const h_fmap = eng->free_map;
#if GCRED
  const int h_gc_red = eng->do_gc_red;
#endif
  counter_t marked = 0;
  NODEPTR n;
  struct node *p;
#if MARK_PFQ > 0
  /* Ring of pending slots whose cells have been prefetched.
   * Every (possibly nested) mark() call owns its own ring and drains it
   * before returning, so recursion for integer leaves and the
   * thread/mvar side structures is unaffected. */
  NODEPTR *pfq[MARK_PFQ];
  unsigned pfq_head = 0, pfq_tail = 0, pfq_n = 0;
  NODEPTR * const pfq_floor = stk - eng->stack_limit > MARK_PFQ_MAXDEPTH ? stk - MARK_PFQ_MAXDEPTH : eng->stack_limit;
#endif

  //  mark_depth++;
  //  if (mark_depth % 10000 == 0)
  //    PRINT("mark depth %"PRIcounter"\n", mark_depth);
 top: ;
  tag_t slot_bit = np->node_bits & 1;
  n.node_bits = np->node_bits & ~(tag_t)1;
  {
    NODEPTR p_ind = get_IND(n);
    if (!is_NIL(p_ind)) {
      do {
        n = p_ind;
        p_ind = get_IND(n);
      } while (!is_NIL(p_ind));
      np->node_bits = n.node_bits | slot_bit;
    }
  }
  p = get_node_ptr(n);
  if (!p)
    goto fin;                   /* not a real pointer, but there may be more pending work */

  /* n/p points to a real node */
  if (p < h_cells || p >= h_end)
    FATAL("bad n");
  heapoffs_t idx = (heapoffs_t)(p - h_cells);
  if (idx < h_start)
    goto fin;
  bits_t *fp = &h_fmap[idx / BITS_PER_WORD];
  bits_t mask = (bits_t)1 << (idx % BITS_PER_WORD);
  bits_t word = *fp;
  if ((word & mask) == 0)
    goto fin;
  *fp = word & ~mask;
  marked++;

  NODEPTR f = FUN(n);
  if (is_AP(f)) {
#if GCRED
    if (h_gc_red) {
      NODEPTR r = (h_gc_red > 1) ? gc_reduce(eng, n) : (!is_VIRT(f) ? gc_reduce_sel(eng, n) : NIL_NODEPTR);
      if (!is_NIL(r)) {
        /* n is now an indirection to r.  Redirect this reference and mark r;
         * other references to n will be redirected when they are marked. */
        np->node_bits = r.node_bits | slot_bit;
        goto top;
      }
      f = FUN(n);               /* gc_reduce may have redirected FUN(n) */
    }
#endif  /* GCRED */
#if MARK_PFQ > 0
    if (sp >= pfq_floor) {
      /* The probe keeps already-marked (shared) nodes, and virtual pointers,
       * off the work stack; it only touches the bitmap, not the cell.
       * The cell itself is not read until the ring has prefetched it, which is
       * why the mark-integer-leaves shortcut of the plain step below (it needs
       * the cell's tag) is not used. */
      NODEPTR a = ARG(n);
      if (!is_marked_used_fast(a, h_cells, h_end, h_start, h_fmap))
        MARK_PUSH_SLOT(&ARG(n));
      /* FUN becomes a work item too, so the ring can prefetch it.
       * It is pushed last so that the spine is still walked first. */
      if (!is_marked_used_fast(f, h_cells, h_end, h_start, h_fmap))
        MARK_PUSH_SLOT(&FUN(n));
      goto fin;
    }
    /* Stack has grown too much (see MARK_PFQ_MAXDEPTH): plain step. */
#endif  /* MARK_PFQ */
    /* Mark integer leaves immediately instead of deferring them while walking
     * the other branch.  In particular, a string can contain a distinct integer
     * node (behind an indirection) for every character read from a handle.
     */
    if (get_XTAG(indir(&ARG(n))) == D_INT) {
      eng->stack_ptr = sp;
      mark(eng, &ARG(n));
      sp = eng->stack_ptr;
    } else if (!is_marked_used_fast(ARG(n), h_cells, h_end, h_start, h_fmap)) {
      /* The probe keeps already-marked (shared) nodes off the work stack. */
      PREFETCH_READ(ARG(n).node_ptr);   /* won't be popped and dereferenced until later */
      MARK_PUSH_SLOT(&ARG(n));
    }
    /* Iterate straight down the spine; keeps the work stack shallow. */
    np = &FUN(n);
    goto top;
  }

  if (f.node_bits > MK_DATA_TAG(D_JIT)) {
    /* Compact 1-cell C_0_2 / C_1_2: ufun = e0 | 1, uarg = e1 | k. */
    NODEPTR e0 = { .node_bits = f.node_bits & ~(tag_t)1 };
    NODEPTR e1 = { .node_bits = ARG(n).node_bits & ~(tag_t)1 };
#if MARK_PFQ > 0
    if (sp >= pfq_floor) {
      /* Push tail (e1) first, head (e0) last so lists drain head before tail
       * and stay O(1) stack depth. */
      if (!is_marked_used_fast(e1, h_cells, h_end, h_start, h_fmap))
        MARK_PUSH_SLOT(&ARG(n));
      if (!is_marked_used_fast(e0, h_cells, h_end, h_start, h_fmap))
        MARK_PUSH_SLOT(&FUN(n));
      goto fin;
    }
#endif  /* MARK_PFQ */
    if (is_marked_used_fast(e0, h_cells, h_end, h_start, h_fmap)) {
      np = &ARG(n);
      goto top;
    }
    /* Plain step: mark a leaf second field (e.g., Int/Double/ByteString/Integer
     * in a left-nested pair) inline, otherwise push tail (e1) and iterate into
     * head (e0) so right-nested lists drain head before tail in O(1) stack depth. */
    if (!is_marked_used_fast(e1, h_cells, h_end, h_start, h_fmap)) {
      NODEPTR e1r = gc_skip_ind(e1);
      enum node_tag t1 = e1r.node_bits ? get_XTAG(e1r) : D_NONE;
      if (t1 >= D_INT && t1 <= D_FORPTR) {
        eng->stack_ptr = sp;
        mark(eng, &ARG(n));
        sp = eng->stack_ptr;
      } else {
        PREFETCH_READ(e1.node_ptr);
        MARK_PUSH_SLOT(&ARG(n));
      }
    }
    np = &FUN(n);
    goto top;
  }

  switch (get_DATA_TAG(f)) {
#if GCRED && INTTABLE
  case D_INT:
    {
      /* Replace a small INT by the shared permanent node */
      value_t val = GETVALUE(n);
      if (LOW_INT <= val && val < HIGH_INT) {
        NODEPTR i = eng->intTable[val - LOW_INT];
        set_IND(n, i);          /* other references will be redirected later */
        np->node_bits = i.node_bits | slot_bit; /* redirect this reference */
        COUNT(eng->red_int);
      }
      goto fin;
    }
#endif  /* GCRED && INTTABLE */
  case D_ARR:
    {
      struct ioarray *arr = ARR(n);

      // arr->marked records marking progress through arr.
      if (arr->marked >= arr->size) {
        // An empty array has nothing to scan, but the sweep must keep it.
        if (arr->size == 0)
          arr->marked = 1;
        goto fin;
      }
      // We unmark the array as a whole and push it as long
      // as there's more entries to scan.
      *fp |= mask;
      marked--;
      MARK_PUSH_SLOT(np);
      if (!is_marked_used_fast(arr->array[arr->marked], h_cells, h_end, h_start, h_fmap))
        MARK_PUSH_SLOT(&arr->array[arr->marked]);
      arr->marked++;
      goto fin;
    }

  case D_FORPTR:
    FORPTR(n)->finalizer->marked = 1;
    goto fin;

  case D_THID:
    eng->stack_ptr = sp;
    mark_thread(eng, THR(n));
    sp = eng->stack_ptr;
    goto fin;

  case D_MVAR:
    eng->stack_ptr = sp;
    mark_mvar(eng, MVAR(n));
    sp = eng->stack_ptr;
    goto fin;

  case D_WEAK:
    WEAK(n)->marked = 1;
    goto fin;

  case D_JIT:
    {
      struct jit_desc *jd = JIT(n);
      uint32_t total = jd->jd_nrefs + (is_NIL(jd->jd_orig) ? 0 : 1);
      if (jd->jd_marked >= total) {
        if (total == 0)
          jd->jd_marked = 1;
        goto fin;
      }
      *fp |= mask;
      marked--;
      MARK_PUSH_SLOT(np);
      NODEPTR *slot = (jd->jd_marked < jd->jd_nrefs) ? &jd->jd_refs[jd->jd_marked] : &jd->jd_orig;
      if (!is_marked_used_fast(*slot, h_cells, h_end, h_start, h_fmap))
        MARK_PUSH_SLOT(slot);
      jd->jd_marked++;
      goto fin;
    }

  default:
    goto fin;
  }

 fin:
#if MARK_PFQ > 0
  if (sp >= pfq_floor) {
    /* Top up the ring from the work stack, issuing a prefetch for each
     * pending cell, then process the oldest entry: by now its cell has had
     * MARK_PFQ-1 other visits worth of time to arrive in cache. */
    while (pfq_n < MARK_PFQ && sp < stk) {
      NODEPTR *slot = (*sp++).node_pptr;
      MARK_PREFETCH((struct node *)(slot->node_bits & ~(tag_t)1));
      pfq[pfq_tail] = slot;
      pfq_tail = (pfq_tail + 1) % MARK_PFQ;
      pfq_n++;
    }
    if (pfq_n > 0) {
      np = pfq[pfq_head];
      pfq_head = (pfq_head + 1) % MARK_PFQ;
      pfq_n--;
      goto top;
    }
    /* Ring empty here means the loop above found the stack empty. */
    eng->stack_ptr = sp;
    eng->num_marked += marked;
    return;
  }
  /* Too deep (see MARK_PFQ_MAXDEPTH): plain depth-first pops until the
   * stack has drained; the ring's pending entries wait, they are picked up
   * again when the ring is resumed. */
#endif  /* MARK_PFQ */
  if (sp < stk) {
    np = (*sp++).node_pptr;
    goto top;
  }
  eng->stack_ptr = sp;
  eng->num_marked += marked;
}

static void
clear_c_finalizers(struct final *fin)
{
  struct cfinal *cf = fin->extra_finals;
  fin->extra_finals = 0;
  fin->final = 0;
  while (cf) {
    struct cfinal *next = cf->next;
    FREE(cf);
    cf = next;
  }
}

static void
add_c_finalizer(struct final *fin, HsFunPtr f, void *env, bool has_env)
{
  if (!has_env && fin->final == 0 && fin->extra_finals == 0) {
    fin->final = f;
  } else {
    struct cfinal *cf = mmalloc(sizeof(struct cfinal));
    cf->next = fin->extra_finals;
    cf->final = f;
    cf->env = env;
    cf->has_env = has_env;
    fin->extra_finals = cf;
  }
}

static void
run_c_finalizers(struct final *fin)
{
  struct cfinal *cf = fin->extra_finals;
  HsFunPtr f0 = fin->final;
  fin->extra_finals = 0;
  fin->final = 0;
  while (cf) {
    struct cfinal *next = cf->next;
    if (cf->final) {
      if (cf->has_env) {
        void (*fe)(void *, void *) = (void (*)(void *, void *))cf->final;
        (*fe)(cf->env, fin->arg);
      } else {
        void (*f)(void *) = (void (*)(void *))cf->final;
        (*f)(fin->arg);
      }
    }
    FREE(cf);
    cf = next;
  }
  if (f0) {
    void (*f)(void *) = (void (*)(void *))f0;
    (*f)(fin->arg);
  }
}

/* Perform a garbage collection:
   - Mark nodes from the stack
   - Mark permanent arrays
   - Mark threads that have a root
   - Scan and free arrays
   - Scan and free foreign pointers and run finalizers
   - Scan and free threads
   - Scan and free mvars
*/
#if GCRED
/* Allocate a single free cell directly from free_map during post-mark GC,
 * leaving bump_ptr == bump_end == 0 as callers of gc_for() expect. */
static INLINE struct node *
gc_alloc_node_ptr(struct engine *eng)
{
  heapoffs_t i = eng->next_scan_index / BITS_PER_WORD;
  bits_t word;
  for (;;) {
    if (UNLIKELY(i >= eng->free_map_nwords))
      FATAL("gc_alloc_node_ptr: free_map");
    word = eng->free_map[i];
    if (word)
      break;
    i++;
  }
  int k = FFS(word) - 1;
  heapoffs_t pos = i * BITS_PER_WORD + k;
  if (UNLIKELY(pos >= eng->params.heap_size))
    FATAL("gc_alloc_node_ptr: heap_size");
  eng->free_map[i] = word & (word - 1);
  eng->next_scan_index = pos + 1;
  eng->num_marked++;
  eng->num_free--;
  COUNT(eng->num_alloc);
  return HEAPREF(pos);
}

static INLINE NODEPTR
gc_new_ap(struct engine *eng, NODEPTR f, NODEPTR a)
{
  NODEPTR n;
  n.node_ptr = gc_alloc_node_ptr(eng);
  FUN(n) = f;
  ARG(n) = a;
  return n;
}
#endif  /* GCRED */

void
gc(struct engine *eng)
{
  stackptr_t i;
  NODEPTR *sp;
#if WANT_ERRNO
  int saved_errno = errno;
#endif
  eng->gc_depth++;
  /* Suppress soft-limit GC triggers (including in assembly slow paths, which
   * check num_free < gc_free_floor directly) while a collection is running. */
  eng->gc_free_floor = 0;
  //printf("****** GC ********\n");

  // gc_tot += stack_ptr+1;

  eng->num_gc++;
  eng->num_marked = 0;
#if WANT_STDIO
  if (eng->params.verbose > 1)
    PRINT("gc mark\n");
#endif
  eng->gc_mark_time -= GETTIMEMILLI();
  mark_all_free(eng);
#if GCRED
  eng->gc_post_len = 0;
  eng->gc_post_seen = 0;
  if (eng->cur_parse_ctx) {
    eng->do_gc_red = 0;
  } else {
    switch (eng->want_gc_red) {
    case gc_red_never:   eng->do_gc_red = 0; break;
    case gc_red_startup: eng->do_gc_red = 0; break;
    case gc_red_pow2:    eng->do_gc_red = ((eng->num_gc & (eng->num_gc - 1)) == 0) ? 2 : 1; break;
    case gc_red_always:  eng->do_gc_red = 2; break;
    }
  }
  if (eng->do_gc_red) {
    /*
     * Pre-mark all AP nodes on the evaluation stack so that mark() will
     * never visit or gc_reduce() them (even if reached from elsewhere in
     * the heap).  Any node on the evaluation stack may belong to an active
     * reduction spine (including outer frames waiting on nested evali/strict
     * ops); turning it into an indirection would corrupt that frame.
     */
    for (sp = eng->stack_bot; sp > eng->stack_ptr; ) {
      NODEPTR n = indir(--sp);
      struct node *p = get_node_ptr(n);
      if (p) {
        if (p < eng->cells || p >= eng->cells + eng->params.heap_size)
          FATAL("bad n");
        heapoffs_t idx = (heapoffs_t)(p - eng->cells);
        if (idx >= eng->heap_start && is_AP(FUN(n))) {
          bits_t *fp = &eng->free_map[idx / BITS_PER_WORD];
          bits_t mask = (bits_t)1 << (idx % BITS_PER_WORD);
          if (*fp & mask) {
            *fp &= ~mask;
            eng->num_marked++;
          }
        }
      }
    }
    /* Mark children of pre-marked stack APs, and mark non-AP stack slots normally. */
    for (sp = eng->stack_bot; sp > eng->stack_ptr; ) {
      NODEPTR *slot = --sp;
      NODEPTR n = *slot;
      struct node *p = get_node_ptr(n);
      if (p && (heapoffs_t)(p - eng->cells) >= eng->heap_start && is_AP(FUN(n))) {
        mark(eng, &FUN(n));
        mark(eng, &ARG(n));
      } else {
        mark(eng, slot);
      }
    }
  } else
#endif
  /* Mark everything reachable from the stack */
  for (sp = eng->stack_bot; sp > eng->stack_ptr; )
    mark(eng, --sp);

  /* Mark the program, if it has not been run */
  if (!is_NIL(eng->prog))
    mark(eng, &eng->prog);

  /* Mark the labelled nodes of a parse in progress */
  mark_parse(eng);

  /* Mark everything reachable from permanent array nodes */
  for (struct ioarray *arr = eng->array_root; arr; arr = arr->next) {
    if (arr->permanent) {
      for (i = 0; i < arr->size; i++)
        mark(eng, &arr->array[i]);
    }
  }

  /* Mark all FFI exports, they belong to the first engine */
  if (eng->is_glob_engine && xffe_table) {
    for(struct ffe_entry *f = xffe_table; f->ffe_name; f++) {
      mark(eng, (NODEPTR*)&f->ffe_value);
    }
  }

  /* Mark the per-engine mailbox and std handle MVars if created */
  if (eng->mailbox)
    mark_mvar(eng, eng->mailbox);
  for (int i = 0; i < 3; i++) {
    if (eng->std_mvar[i]) {
      mark_mvar(eng, eng->std_mvar[i]);
      mark(eng, &eng->std_mvar_init[i]);
    }
  }

  /* Mark used stable pointers */
  for (size_t i = 0; i < eng->sp_capacity; i++) {
    if (!is_NIL(eng->sp_table[i]))
      mark(eng, &eng->sp_table[i]);
  }

  /* Mark everything reachable from the threads.
   * Note, zombie threads have no root so they are not marked.
   */
  for (struct mthread *mt = eng->all_threads; mt; mt = mt->mt_next) {
    if (!is_NIL(mt->mt_root))
      mark_thread(eng, mt);
  }

#if WANT_JIT
  for (struct jit_frame *jf = eng->jit_frame_top; jf; jf = jf->jf_prev) {
    if (!is_NIL(jf->jf_arg))
      mark(eng, &jf->jf_arg);
  }
#endif

  /* check for unmarked weak pointers */
  sweep_weaks(eng);

#if WANT_SAMPLE
  sample_gc(eng);
#endif

  eng->gc_mark_time += GETTIMEMILLI();
#if defined(__EMSCRIPTEN__)
  eng->num_jsval_alloc = 0;
#endif

  if (eng->num_marked > eng->max_num_marked)
    eng->max_num_marked = eng->num_marked;
  eng->num_free = eng->params.heap_size - eng->heap_start - eng->num_marked;
  if (eng->num_free < eng->params.heap_size / 50)
    ERR("heap exhausted");

  eng->gc_scan_time -= GETTIMEMILLI();
#if GCRED
  if (eng->gc_post_seen > eng->gc_post_max_depth)
    eng->gc_post_max_depth = eng->gc_post_seen;
  if (eng->gc_post_len > 0) {
    /* Post-mark reductions that allocate 1-2 cells:
     *   B' x y      --> B (x y)    (1 cell)
     *   Z x y       --> K (x y)    (1 cell)
     *   R x y       --> C y x      (1 cell)
     *   B f (B g h) --> B c h      (1 cell, where c = compose_prim(f, g))
     *   C'B x y z   --> B (x z) y  (2 cells)
     */
    counter_t min_free = eng->params.heap_size / 25 + 64;
    for (size_t j = 0; j < eng->gc_post_len && eng->num_free > min_free; j++) {
      NODEPTR n = eng->gc_post_buf[j];
      if (get_XTAG(n) != X_AP)
        continue;
      NODEPTR fun = indir(&FUN(n));
      if (get_XTAG(fun) != X_AP)
        continue;
      NODEPTR funfun = indir(&FUN(fun));
      enum node_tag funfunt = get_XTAG(funfun);
      if (funfunt == T_BB) {
        NODEPTR x = indir(&ARG(fun));
        if (get_XTAG(x) == T_I)
          continue;
        NODEPTR y = indir(&ARG(n));
        NODEPTR xy = gc_new_ap(eng, x, y);
        FUN(n) = combB;
        ARG(n) = xy;
        COUNT(eng->red_gcbb);
      } else if (funfunt == T_Z) {
        NODEPTR x = indir(&ARG(fun));
        enum node_tag xt = get_XTAG(x);
        if (xt == T_I || xt == T_K)
          continue;
        NODEPTR y = indir(&ARG(n));
        NODEPTR xy = gc_new_ap(eng, x, y);
        FUN(n) = combK;
        ARG(n) = xy;
        COUNT(eng->red_gcz);
      } else if (funfunt == T_R) {
        NODEPTR y = indir(&ARG(n));
        enum node_tag yt = get_XTAG(y);
        if (yt == T_I || yt == T_C || flip_ops[yt] != D_NONE)
          continue;
        NODEPTR x = indir(&ARG(fun));
        NODEPTR cy = gc_new_ap(eng, combC, y);
        FUN(n) = cy;
        ARG(n) = x;
        COUNT(eng->red_gcr);
      } else if (funfunt == T_B) {
        NODEPTR arg = indir(&ARG(n));
        if (get_XTAG(arg) != X_AP)
          continue;
        NODEPTR afun = indir(&FUN(arg));
        if (get_XTAG(afun) != X_AP || get_XTAG(indir(&FUN(afun))) != T_B)
          continue;
        enum node_tag c = compose_prim(get_XTAG(indir(&ARG(fun))), get_XTAG(indir(&ARG(afun))));
        if (c == D_NONE || c == T_I)
          continue;
        NODEPTR h = indir(&ARG(arg));
        NODEPTR bc = gc_new_ap(eng, combB, mk_TAG(c));
        FUN(n) = bc;
        ARG(n) = h;
        COUNT(eng->red_prim);
      } else if (funfunt == X_AP && get_XTAG(indir(&FUN(funfun))) == T_CCB) {
        NODEPTR y = indir(&ARG(fun));
        if (get_XTAG(y) == T_I)
          continue;
        NODEPTR x = indir(&ARG(funfun));
        NODEPTR z = indir(&ARG(n));
        NODEPTR xz = gc_new_ap(eng, x, z);
        NODEPTR bxz = gc_new_ap(eng, combB, xz);
        FUN(n) = bxz;
        ARG(n) = y;
        COUNT(eng->red_ccb3);
      } else if (funfunt == X_AP && get_XTAG(indir(&FUN(funfun))) == T_CC) {
        NODEPTR ffa = indir(&ARG(funfun));
        if (get_XTAG(ffa) != X_AP || get_XTAG(indir(&FUN(ffa))) != T_CCB)
          continue;
        NODEPTR x = indir(&ARG(ffa));
        NODEPTR y = indir(&ARG(fun));
        NODEPTR z = indir(&ARG(n));
        NODEPTR xz = gc_new_ap(eng, x, z);
        NODEPTR bxz = gc_new_ap(eng, combB, xz);
        NODEPTR bbxz = gc_new_ap(eng, combB, bxz);
        FUN(n) = bbxz;
        ARG(n) = y;
        COUNT(eng->red_ccb3);
      }
    }
    eng->gc_post_len = 0;
    if (eng->num_marked > eng->max_num_marked)
      eng->max_num_marked = eng->num_marked;
  }
#endif
  /* Free unused arrays */
  for (struct ioarray **arrp = &eng->array_root; *arrp; ) {
    struct ioarray *arr = *arrp;
    if (arr->marked || arr->permanent) {
      arr->marked = 0;
      arrp = &arr->next;
    } else {
      struct ioarray *next = arr->next;
      *arrp = next;             /* unlink */
      if (next)
        next->prev = arrp;
      eng->num_arr_free++;
      FREE(arr);                /* and FREE */
    }
  }

  /* Free unused JIT code descriptors */
  for (struct jit_desc **jdp = &eng->all_jits; *jdp; ) {
    struct jit_desc *jd = *jdp;
    if (jd->jd_marked) {
      jd->jd_marked = 0;
      jdp = &jd->jd_next;
    } else {
      *jdp = jd->jd_next;
      if (jd->jd_size > 0) {
#if HAS_ASM
        jit_code_free(eng, jd->jd_code);
#endif
        FREE(jd->jd_aux);
      }
      FREE(jd);
    }
  }

  /* Run finalizers on unused foreign pointers. */
  for (struct final **finp = &eng->final_root; *finp; ) {
    struct final *fin = *finp;
    if (fin->marked) {
      fin->marked = 0;
      finp = &fin->next;
    } else {
      /* Unused, run finalizer and free all associated memory */
      if (fin->size == NOSIZE) {
        eng->num_fin_free++;
      } else {
        eng->num_bs_free++;
        eng->num_bs_inuse -= fin->size;
        if (eng->num_bs_alloc - eng->num_bs_free > eng->num_bs_alloc_max)
          eng->num_bs_alloc_max = eng->num_bs_alloc - eng->num_bs_free;
      }
      run_c_finalizers(fin);
      for (struct forptr *p = fin->back; p; ) {
        struct forptr *q = p->next;
        //printf("free fp=%p\n", p);
        //printf(" p=%p desc=%s", p, p->desc ? p->desc : "NONE");
        //fflush(stdout);
        FREE(p);
        //memset(p, 0x55, sizeof *p);
        p = q;
      }
      //printf("\n");
      *finp = fin->next;
      //printf("free fin=%p\n", fin);
      FREE(fin);
      //memset(fin, 0x77, sizeof *fin);
    }
  }

  /* Remove unreferenced zombie threads */
  for (struct mthread **mtp = &eng->all_threads; *mtp; ) {
    struct mthread *mt = *mtp;
    if ((mt->mt_state == ts_died || mt->mt_state == ts_finished) && !mt->mt_mark) {
      COUNT(eng->num_thread_reap);
      *mtp = mt->mt_next;
#if WANT_THREADS
      if (mt->mt_ffi)
        FREE(mt->mt_ffi);       /* a foreign call whose result the thread never took */
#endif
      FREE(mt);
    } else {
      mt->mt_mark = false;
      mtp = &mt->mt_next;
    }
  }

  /* Remove unreferences mvars */
  for (struct mvar **mvp = &eng->all_mvars; *mvp; ) {
    struct mvar *mv = *mvp;
    if (!mv->mv_mark) {
      COUNT(eng->num_mvar_free);
      *mvp = mv->mv_next;
      FREE(mv);
    } else {
      mv->mv_mark = false;
      mvp = &mv->mv_next;
    }
  }

  eng->gc_scan_time += GETTIMEMILLI();

#if WANT_STDIO
  if (eng->params.verbose > 1) {
    PRINT("gc done, %"PRIcounter" free\n", eng->num_free);
    /*PRINT(" GC reductions A=%"PRIcounter", K=%"PRIcounter", I=%"PRIcounter", int=%"PRIcounter" flip=%"PRIcounter"\n",
      red_a, red_k, red_i, red_int, red_flip);*/
  }
  if (eng->params.gcbell) {
    fputc('\007', stderr);      /* ring the bell */
    fflush(stderr);
  }
#endif  /* !WANT_STDIO */

#if WANT_ERRNO
  errno = saved_errno;
#endif

#if 0
  /* For debugging only: mark all free cells */
  for(int n = 0; n < eng->params.heap_size; n++) {
    NODEPTR p;
    p.node_ptr = HEAPREF(n);
    if (!is_marked_used(eng, p)) {
      set_DATA_TAG(p, D_NONE);
    }
  }
#endif
#if 0
  {
    BFILE *err = add_fd(2);
    putsb("GC ", err); putdecb(eng->num_free, err); putsb(" free\r\n", err);
    closeb(err);
  }
#endif
  eng->gc_depth--;
  if (!eng->gc_depth)
    gc_update_free_floor(eng);
}

static INLINE
value_t
peekWord(value_t *p)
{
  return *p;
}

static INLINE
void
pokeWord(value_t *p, value_t w)
{
  *p = w;
}

static INLINE
void *
peekPtr(void **p)
{
  return *p;
}

static INLINE
void
pokePtr(void **p, void *w)
{
  *p = w;
}

static INLINE
uvalue_t
peek_uint8(uint8_t *p)
{
  return *p;
}

static INLINE
void
poke_uint8(uint8_t *p, value_t w)
{
  *p = (uint8_t)w;
}

static INLINE
uvalue_t
peek_uint16(uint16_t *p)
{
  return *p;
}

static INLINE
void
poke_uint16(uint16_t *p, value_t w)
{
  *p = (uint16_t)w;
}

static INLINE
uvalue_t
peek_uint32(uint32_t *p)
{
  return *p;
}

static INLINE
void
poke_uint32(uint32_t *p, value_t w)
{
  *p = (uint32_t)w;
}

#if WANT_INT64
static INLINE
uint64_t
peek_uint64(uint64_t *p)
{
  return *p;
}

static INLINE
void
poke_uint64(uint64_t *p, uint64_t w)
{
  *p = w;
}
#endif  /* WANT_INT64 */

static INLINE
value_t
peek_int8(int8_t *p)
{
  return *p;
}

static INLINE
void
poke_int8(int8_t *p, value_t w)
{
  *p = (int8_t)w;
}

static INLINE
value_t
peek_int16(int16_t *p)
{
  return *p;
}

static INLINE
void
poke_int16(int16_t *p, value_t w)
{
  *p = (int16_t)w;
}

static INLINE
value_t
peek_int32(int32_t *p)
{
  return *p;
}

static INLINE
void
poke_int32(int32_t *p, value_t w)
{
  *p = (int32_t)w;
}

#if WANT_INT64
static INLINE
int64_t
peek_int64(int64_t *p)
{
  return *p;
}

static INLINE
void
poke_int64(int64_t *p, int64_t w)
{
  *p = w;
}
#endif  /* WANT_INT64 */

static INLINE
value_t
peek_int(int *p)
{
  return *p;
}

static INLINE
void
poke_int(int *p, value_t w)
{
  *p = (int)w;
}

static INLINE
value_t
peek_uint(unsigned int *p)
{
  return *p;
}

static INLINE
void
poke_uint(unsigned int *p, value_t w)
{
  *p = (unsigned int)w;
}

static INLINE
value_t
peek_char(char *p)
{
  return *p;
}

static INLINE
void
poke_char(char *p, value_t w)
{
  *p = (char)w;
}

static INLINE
value_t
peek_schar(signed char *p)
{
  return *p;
}

static INLINE
void
poke_schar(signed char *p, value_t w)
{
  *p = (signed char)w;
}

static INLINE
value_t
peek_uchar(unsigned char *p)
{
  return *p;
}

static INLINE
void
poke_uchar(unsigned char *p, value_t w)
{
  *p = (unsigned char)w;
}

static INLINE
value_t
peek_short(short *p)
{
  return *p;
}

static INLINE
void
poke_short(short *p, value_t w)
{
  *p = (short)w;
}

static INLINE
value_t
peek_ushort(unsigned short *p)
{
  return *p;
}

static INLINE
void
poke_ushort(unsigned short *p, value_t w)
{
  *p = (unsigned short)w;
}

static INLINE
value_t
peek_long(long *p)
{
  return *p;
}

static INLINE
void
poke_long(long *p, value_t w)
{
  *p = (long)w;
}

static INLINE
value_t
peek_ulong(unsigned long *p)
{
  return *p;
}

static INLINE
void
poke_ulong(unsigned long *p, value_t w)
{
  *p = (unsigned long)w;
}

/* A long long can be bigger than a value_t, so it is passed as itself. */
static INLINE
long long
peek_llong(long long *p)
{
  return *p;
}

static INLINE
void
poke_llong(long long *p, long long w)
{
  *p = w;
}

static INLINE
unsigned long long
peek_ullong(unsigned long long *p)
{
  return *p;
}

static INLINE
void
poke_ullong(unsigned long long *p, unsigned long long w)
{
  *p = w;
}

static INLINE
value_t
peek_size_t(size_t *p)
{
  return *p;
}

static INLINE
void
poke_size_t(size_t *p, value_t w)
{
  *p = (size_t)w;
}

static INLINE
value_t
peek_wchar(wchar_t *p)
{
  return (value_t)*p;
}

static INLINE
void
poke_wchar(wchar_t *p, value_t w)
{
  *p = (wchar_t)w;
}

#if !defined(_WIN32) && defined(WANT_TIME) && WANT_TIME
typedef useconds_t mhs_useconds_t;
typedef suseconds_t mhs_suseconds_t;
#else
typedef unsigned int mhs_useconds_t;
typedef long mhs_suseconds_t;
#endif

static INLINE
uvalue_t
peek_useconds(mhs_useconds_t *p)
{
  return (uvalue_t)*p;
}

static INLINE
void
poke_useconds(mhs_useconds_t *p, uvalue_t w)
{
  *p = (mhs_useconds_t)w;
}

static INLINE
value_t
peek_suseconds(mhs_suseconds_t *p)
{
  return (value_t)*p;
}

static INLINE
void
poke_suseconds(mhs_suseconds_t *p, value_t w)
{
  *p = (mhs_suseconds_t)w;
}

#if WANT_FLOAT32
static INLINE
flt32_t
peek_flt32(flt32_t *p)
{
  return *p;
}

static INLINE
void
poke_flt32(flt32_t *p, flt32_t w)
{
  *p = w;
}
#endif  /* WANT_FLOAT32 */

#if WANT_FLOAT64
static INLINE
flt64_t
peek_flt64(flt64_t *p)
{
  return *p;
}

static INLINE
void
poke_flt64(flt64_t *p, flt64_t w)
{
  *p = w;
}
#endif  /* WANT_FLOAT64 */

/* Look up an FFI function by name */
value_t
lookupFFIname(const char *name)
{
  size_t i;

  for(i = 0; ffi_table[i].ffi_name; i++)
    if (strcmp(ffi_table[i].ffi_name, name) == 0)
      return (value_t)i;
  if (xffi_table) {
    for(i = 0; xffi_table[i].ffi_name; i++)
      if (strcmp(xffi_table[i].ffi_name, name) == 0)
        return (value_t)(i + num_ffi);
  }
  /* An import that is not marked unsafe has the name @f, and a function of its own,
   * which can make the call on another OS thread (see mhs_ffi_call()).
   * Without such a function, the ordinary one for f will do. */
  if (name[0] == '@')
    return lookupFFIname(name + 1);
  return -1;
}

NODEPTR
ffiNode(struct engine *eng, const char *buf)
{
  NODEPTR r;
  value_t i = lookupFFIname(buf);
  char *fun;

  if (i < 0) {
    /* lookup failed, generate a node that will dynamically generate an error */
    r = alloc_node(eng, D_BADDYN);
    fun = mmalloc(strlen(buf) + 1);
    strcpy(fun, buf);
    CSTR(r) = fun;
  } else {
    r = alloc_node(eng, D_IO_CCALL);
    SETVALUE(r, i);
  }
  return r;
}

/* If the next input character is c, then consume it, else leave it alone. */
int
gobble(BFILE *f, int c)
{
  int d = getb(f);
  if (c == d) {
    return 1;
  } else {
    if (d >= 0)
      ungetb(d, f);
    return 0;
  }
}

value_t
parse_int(BFILE *f)
{
  // Parse using uvalue_t, which wraps on overflow.
  uvalue_t i = 0;
  uvalue_t neg = 1;
  int c = getb(f);
  if (c == '-') {
    neg = -1;
    c = getb(f);
  }
  for(;;) {
    i = i * 10 + (c - '0');
    c = getb(f);
    if (c < '0' || c > '9') {
      if (c >= 0)
        ungetb(c, f);
      break;
    }
  }
  // Multiply by neg without triggering undefined behavior.
  return (value_t)(neg * i);
}

#if WANT_INT64
int64_t
parse_int64(BFILE *f)
{
  // Parse using uint64_t, which wraps on overflow.
  uint64_t i = 0;
  uint64_t neg = 1;
  int c = getb(f);
  if (c == '-') {
    neg = -1;
    c = getb(f);
  }
  for(;;) {
    i = i * 10 + (c - '0');
    c = getb(f);
    if (c < '0' || c > '9') {
      if (c >= 0)
        ungetb(c, f);
      break;
    }
  }
  // Multiply by neg without triggering undefined behavior.
  return (int64_t)(neg * i);
}
#endif  /* WANT_INT64 */

struct forptr *mkForPtr(struct engine *eng, struct bytestring bs);
NODEPTR mkFunPtr(struct engine *eng, HsFunPtr p);

/* Create a forptr that has a free() finalizer. */
struct forptr *
mkForPtrFree(struct engine *eng, struct bytestring str)
{
  struct forptr *fp = mkForPtr(eng, str);         /* Create a foreign pointer */
  fp->finalizer->final = (HsFunPtr)FREE;     /* and set the finalizer to just free it */
  return fp;
}

/* Create a ByteString node.  It's a foreign pointer tagged with FP_BSTR. */
NODEPTR
mkStrNode(struct engine *eng, struct bytestring str)
{
  NODEPTR n = alloc_node(eng, D_FORPTR);
  struct forptr *fp = mkForPtrFree(eng, str);
  FORPTR(n) = fp;
  fp->finalizer->fptype = FP_BSTR;
  //printf("mkForPtr n=%p fp=%p %d %s payload.string=%p\n", n, fp, (int)FORPTR(n)->payload.size, (char*)FORPTR(n)->payload.string, FORPTR(n)->payload.string);
  return n;
}

/* Table of labelled nodes for sharing during parsing. */
struct shared_entry {
  heapoffs_t label;
  NODEPTR node;                 /* NIL indicates unused */
};

/* The memory allocated here is never freed.
 * This could be fixed by using a forptr and a
 * finalizer for read UTF-8 strings.
 * Fix this if there is a lot of deserialization.
 */
struct bytestring
parse_string(BFILE *f)
{
  size_t sz = 20;
  uint8_t *buffer = mmalloc(sz);
  size_t i;
  int c;

  for(i = 0;;) {
    c = getb(f);
    if (c < 0) {
      FREE_SZ(buffer, sz);
      ERR("parse string EOF");
    }
    if (c == '"')
      break;
    if (i >= sz - 1) {
      size_t old_sz = sz;
      sz *= 2;
      buffer = mrealloc_sz(buffer, old_sz, sz);
    }
#if 0
    if (c == '\\') {
      buffer[i++] = (uint8_t)parse_int(f);
      if (!gobble(f, '&'))
        ERR("parse string");
    } else {
      buffer[i++] = c;
    }
#else
    /* See src/MicroHs/ExpPrint.hs for how strings are encoded. */
    switch (c) {
    case '\\':
      c = getb(f);
      if (c == '?')
        c = 0x7f;
      else if (c == '_')
        c = 0xff;
      break;
    case '^':
      c = getb(f);
      if (c < 0x40)
        c &= 0x1f;
      else
        c = (c & 0x1f) | 0x80;
      break;
    case '|':
      c = getb(f);
      c |= 0x80;
      break;
    default:
      /* Unencoded */
      ;
    }
    buffer[i++] = c;
#endif
  }
  buffer[i] = 0;    /* add a trailing 0 in case we need a C string, not counted in size */
  buffer = mrealloc_sz(buffer, sz, i + 1);
  //printf("parse_string %d %s\n", (int)bs.size, (char*)bs.string);
  return mk_ro_bytestring(i, buffer);
}

#if WANT_GMP || WANT_IMATH
void free_mpz(void *p);
struct forptr *new_mpz(struct engine *eng);
#endif

struct parse_ctx {
  struct shared_entry *shared_table;
  heapoffs_t shared_table_size;
  jmp_buf deser_err;
  const char *message;
};

/* The labelled nodes are GC roots while parsing.
 * They are usually reachable from the stack as well, but the GC can
 * redirect all those references, e.g., past an indirection made for a
 * forward reference, or to a permanent Int node.  The table would then
 * refer to a freed node.  Marking the table redirects its entries too.
 * An undefined forward reference is an indirection to NIL; the marking
 * stops there, so the entry stays and can be filled in later.
 */
void
mark_parse(struct engine *eng)
{
  struct parse_ctx *pc = eng->cur_parse_ctx;
  if (!pc)
    return;
  for (heapoffs_t i = 0; i < pc->shared_table_size; i++) {
    if (!is_NIL(pc->shared_table[i].node))
      mark(eng, &pc->shared_table[i].node);
  }
}

/* Look for the label in the table.
 * If it's found, return the node.
 * If not found, return the first empty entry.
*/
NODEPTR *
find_label(struct parse_ctx *pc, heapoffs_t label)
{
  heapoffs_t i;

  for(i = label; ; i++) {
    i %= pc->shared_table_size;
    if (is_NIL(pc->shared_table[i].node)) {
      /* The slot is empty, so claim and return it */
      pc->shared_table[i].label = label;
      return &pc->shared_table[i].node;
    } else if (pc->shared_table[i].label == label) {
      /* Found the label, so return it. */
      return &pc->shared_table[i].node;
    }
    /* Not empty and not found, try next. */
  }
}

#define DESER_ERR(s) do { pc->message = (s); MHS_LONGJMP(pc->deser_err, 1); } while(0)

/* Read a token terminated by ' ' or '\n' into buf[j..size-1], NUL-terminated. */
static void
parse_token(struct parse_ctx *pc, BFILE *f, char *buf, size_t j, size_t size)
{
  for (;;) {
    int c = getb(f);
    if (c < 0)
      DESER_ERR("parse EOF");
    if (c == ' ' || c == '\n') {
      buf[j] = 0;
      return;
    }
    if (c == 0 || j >= size - 1)
      DESER_ERR("bad input");
    buf[j++] = (char)c;
  }
}

NODEPTR
parse(struct engine *eng, struct parse_ctx *pc, BFILE *f)
{
  NODEPTR *stk = eng->stack_ptr;
  NODEPTR r, x, y;
  NODEPTR *nodep;
  heapoffs_t l;
  int c;
  char buf[80];                 /* store names of primitives. */

  for(;;) {
    c = getb(f);
    if (c < 0) DESER_ERR("parse EOF");
    switch (c) {
    case ' ':
    case '\n':
      continue;
    }
    GCCHECK(1);                 /* each step allocates at most one node */
    if (eng->num_free <= 1)
      DESER_ERR("out of heap reading code");
    switch(c) {
    case '@':
      if (STACK_ABOVE(stk) < 2)
        DESER_ERR("parse: stack");
      x = TOP(0);
      y = TOP(1);
      POP(2);
      PUSH(new_ap(eng, y, x));
      break;
    case '}':
      if (STACK_ABOVE(stk) != 1)
        DESER_ERR("parse: stack");
      x = TOP(0);
      POP(1);
      return x;
#if WANT_GMP || WANT_IMATH
    case '%':
      {
        struct bytestring bs = parse_string(f); /* get all the digits, terminated by " */
        struct forptr *fp = new_mpz(eng);          /* a new mpz */
        mpz_ptr op = fp->payload.bs_array;      /* get actual pointer */
        mpz_set_str(op, bs.bs_array, 10);       /* convert to an mpz */
        FREE(bs.bs_array);
        r = alloc_node(eng, D_FORPTR);
        FORPTR(r) = fp;
        PUSH(r);
        break;
      }
#endif
    case '&':
      {
        int is32 = gobble(f, '&');
        parse_token(pc, f, buf, 0, sizeof buf);
        if (is32) {
#if WANT_FLOAT32
          r = mkFlt32(eng, strtof(buf, NULL));
#else
          r = alloc_node(eng, D_FLT32);
          SETVALUE(r, 0);
#endif
        } else {
#if WANT_FLOAT64
          r = mkFlt64(eng, strtod(buf, NULL));
#else
          r = alloc_node(eng, D_DBL);
          SETVALUE(r, 0);
#endif
        }
        PUSH(r);
        break;
      }
    case '#':
      if (gobble(f, '#')) {
#if WANT_INT64
        r = mkInt64(eng, parse_int64(f));
#else
        DESER_ERR("no Int64");
#endif /* WANT_INT64 */
      } else {
        r = mkInt(eng, parse_int(f));
      }
      PUSH(r);
      break;
    case '[':
      {
        value_t vsz;
        size_t sz;
        struct ioarray *arr;
        size_t i;
        vsz = parse_int(f);
        if (!gobble(f, ']'))
          DESER_ERR("parse arr 1");
        if (vsz < 0 || vsz > STACK_ABOVE(stk))
          DESER_ERR("parse: stack");
        sz = (size_t)vsz;
        arr = arr_alloc(eng, sz, NIL_NODEPTR);
        for (i = 0; i < sz; i++) {
          arr->array[i] = TOP(sz - i - 1);
        }
        r = alloc_node(eng, D_ARR);
        ARR(r) = arr;
        POP(sz);
        PUSH(r);
        break;
      }
    case '_':
      /* Reference to a shared value: _label */
      l = parse_int(f);  /* The label */
      nodep = find_label(pc, l);
      if (is_NIL(*nodep)) {
        /* Not yet defined, so make it an indirection */
        *nodep = alloc_node(eng, D_NONE);
        set_IND(*nodep, NIL_NODEPTR);
      }
      PUSH(*nodep);
      break;
    case ':':
      /* Define a shared expression: :label e */
      l = parse_int(f);  /* The label */
      if (!gobble(f, ' '))
        DESER_ERR("parse ' '");
      if (STACK_ABOVE(stk) < 1)
        DESER_ERR("parse: stack");
      nodep = find_label(pc, l);
      x = TOP(0);
      if (is_NIL(*nodep)) {
        /* not referenced yet, so add a direct reference */
        *nodep = x;
      } else {
#if 0
        /* Sanity check */
        NODEPTR q = get_IND(*nodep);
        if (!q || is_NIL(q))
          FATAL("shared != NIL");
#endif
        set_IND(*nodep, x);
      }
      break;
    case '"':
      /* Everything up to the next " is a string.
       * Special characters are encoded as \NNN&,
       * where NNN is the decimal value of the character */
      PUSH(mkStrNode(eng, parse_string(f)));
      break;
    case '$':
      {
        struct bytestring bs = mk_ro_bytestring(parse_int(f), NULL);
        if (!gobble(f, ' ')) {
          FREE(bs.bs_array);
          DESER_ERR("bytestring parse error");
        }
        for(size_t i = 0; i < bs.bs_size; i++) {
          ((uint8_t*)bs.bs_array)[i] = getb(f);
        }
        PUSH(mkStrNode(eng, bs));
        break;
      }

#if WANT_TICK
    case '!':
      if (!gobble(f, '"'))
        DESER_ERR("parse !");
      r = alloc_node(eng, D_TICK);
      SETVALUE(r, (value_t)add_tick_table(eng, parse_string(f)));
      PUSH(r);
      break;
#endif
    case '^':
      /* An FFI name */
      parse_token(pc, f, buf, 0, sizeof buf);
      r = ffiNode(eng, buf);
      PUSH(r);
      break;
    case ';':
      /* <name is a C function pointer to name */
      parse_token(pc, f, buf, 0, sizeof buf);
      if (strcmp(buf, "0") == 0) {
        PUSH(mkFunPtr(eng, (HsFunPtr)0));
      } else if (strcmp(buf, "closeb") == 0) {
        PUSH(mkFunPtr(eng, (HsFunPtr)closeb));
      } else {
        DESER_ERR("unknown funptr");
      }
      break;
    case 'C':
      if (gobble(f, '_')) {
        value_t k = parse_int(f);
        if (!gobble(f, '_'))
          DESER_ERR("parse C");
        value_t n = parse_int(f);
        if (k < 0 || k > PTR_TAG_NCON_MASK || n < 0 || n > PTR_TAG_NARG_MASK)
          DESER_ERR("parse C");
        r = mk_CON(V_CONSTR, (int)k, (int)n);
        PUSH(r);
        break;
      } else {
        goto def;
      }
    case 'D':
      if (gobble(f, '_')) {
        /* D_a0_..._a{m-1}, m is at most 2047 since the LOOKD marker holds m in 11 bits */
        uint8_t arities[PTR_TAG_NCON_MASK];
        uint32_t m = 0;
        do {
          value_t a = parse_int(f);
          if (m >= PTR_TAG_NCON_MASK || a < 0 || a > PTR_TAG_NARG_MASK)
            DESER_ERR("parse D");
          arities[m++] = (uint8_t)a;
        } while (gobble(f, '_'));
        r = mk_CASE(V_CASED, find_case_arity(eng, m, 0, arities));
        PUSH(r);
        break;
      } else {
        goto def;
      }      
    case 'L':
      if (gobble(f, '_')) {
        int m = parse_int(f);
        r = mk_CASE(V_LOOKD, m);
        PUSH(r);
        break;
      } else {
        goto def;
      }      
    case 'E':
    case 'M':
      if (gobble(f, '_')) {
        /* E_k1_n1_..._km_nm, the constructor numbers increasing (M_ is the same, for the marker) */
        uint16_t tags[PTR_TAG_NCON_MASK];
        uint8_t arities[PTR_TAG_NCON_MASK];
        uint32_t m = 0;
        do {
          value_t k = parse_int(f);
          if (!gobble(f, '_'))
            DESER_ERR("parse E");
          value_t a = parse_int(f);
          if (m >= PTR_TAG_NCON_MASK || k < 0 || k > PTR_TAG_NCON_MASK || (m > 0 && k <= tags[m-1]) ||
              a < 0 || a > PTR_TAG_NARG_MASK)
            DESER_ERR("parse E");
          tags[m] = (uint16_t)k;
          arities[m++] = (uint8_t)a;
        } while (gobble(f, '_'));
        r = mk_CASE(c == 'E' ? V_CASES : V_LOOKS, find_case_arity(eng, m, tags, arities));
        PUSH(r);
        break;
      } else {
        goto def;
      }
    def:
    default:
      if (c == 0)
        DESER_ERR("bad input");
      buf[0] = (char)c;
      /* A primitive, keep getting char's until end */
      parse_token(pc, f, buf, 1, sizeof buf);

      /* Look up the primop (O(1) hash lookup) and make a virtual pointer for it. */
      {
        int t = lookup_primop(buf);
        if (t < 0)
          DESER_ERR("unknown primop");
        switch (t) {
#if WANT_STDIO
        /* The standard handles are real (permanent) FORPTR nodes */
        case T_IO_STDIN:  r = eng->comb_stdin;  break;
        case T_IO_STDOUT: r = eng->comb_stdout; break;
        case T_IO_STDERR: r = eng->comb_stderr; break;
#endif  /* WANT_STDIO */
        default:          r = alloc_node(eng, t); break;
        }
      }
      PUSH(r);
      break;
    }
  }
}

void
checkversion(struct parse_ctx *pc, BFILE *f)
{
  char *p = VERSION;
  int c;

  while ((c = *p++)) {
    if (c != getb(f))
      DESER_ERR("version mismatch");
  }
  (void)gobble(f, '\r');                 /* allow extra CR */
}

/* Parse a file */
/* XXX We should not be using the ordinary stack here. */
NODEPTR
parse_top(struct engine *eng, BFILE *f, struct ffe_entry *ffe)
{
  heapoffs_t numLabels, i;
  NODEPTR n;
  NODEPTR *ostack = eng->stack_ptr;
  struct parse_ctx spc, *pc = &spc;

  pc->shared_table = 0;
  if (MHS_SETJMP(pc->deser_err)) {
    /* exception */
    eng->stack_ptr = ostack;
    eng->cur_parse_ctx = 0;
    if (pc->shared_table)
      FREE_SZ(pc->shared_table, pc->shared_table_size * sizeof(struct shared_entry));
    return NIL_NODEPTR;
  } else {
    checkversion(pc, f);
    numLabels = parse_int(f);
    if (!gobble(f, '\n'))
      DESER_ERR("size parse");
    gobble(f, '\r');                 /* allow extra CR */
    pc->shared_table_size = 3 * numLabels; /* sparsely populated hashtable */
    pc->shared_table = mmalloc(pc->shared_table_size * sizeof(struct shared_entry));
    for(i = 0; i < pc->shared_table_size; i++)
      pc->shared_table[i].node = NIL_NODEPTR;
    eng->cur_parse_ctx = pc;           /* the labels are GC roots */
    n = parse(eng, pc, f);
    if (ffe) {
      for(struct ffe_entry *f = ffe; f->ffe_name; f++) {
        heapoffs_t l = atoi(f->ffe_name+1); /* the name must be numerical */
        f->ffe_value = find_label(pc, l)->node_ptr;
      }
    }
    eng->cur_parse_ctx = 0;
    FREE_SZ(pc->shared_table, pc->shared_table_size * sizeof(struct shared_entry));
    return n;
  }
}

/* Two bits per node: marked, shared
 * 0, 0   -- not visited
 * 1, 0   -- visited once
 * 1, 1   -- visited more than once
 * 0, 1   -- printed
 */
struct print_bits {
  bits_t *marked_bits;
  bits_t *shared_bits;
  jmp_buf ser_err;
  const char *message;
};
/* Virtual NODEPTRs are never shared, so they have no bits. */
static INLINE void set_bit(struct engine *eng, bits_t *bits, NODEPTR n)
{
  if (is_VIRT(n))
    return;
  heapoffs_t i = LABEL(n);
  bits[i / BITS_PER_WORD] |= (1ULL << (i % BITS_PER_WORD));
}
#if WANT_STDIO
static INLINE void clear_bit(struct engine *eng, bits_t *bits, NODEPTR n)
{
  if (is_VIRT(n))
    return;
  heapoffs_t i = LABEL(n);
  bits[i / BITS_PER_WORD] &= ~(1ULL << (i % BITS_PER_WORD));
}
#endif
static INLINE int test_bit(struct engine *eng, bits_t *bits, NODEPTR n)
{
  if (is_VIRT(n))
    return 0;
  heapoffs_t i = LABEL(n);
  return (bits[i / BITS_PER_WORD] & (1ULL << (i % BITS_PER_WORD))) != 0;
}

size_t strNodes(size_t len);
NODEPTR mkStringC(struct engine *eng, char *str);

#if WANT_STDIO
void
convdbl(char *str, char *fmt, flt64_t x)
{
  (void)snprintf(str, 25, fmt, x);
  if (strcmp(str, "nan") != 0 && strcmp(str, "-nan") != 0 &&
      strcmp(str, "inf") != 0 && strcmp(str, "-inf") != 0 &&
      !strchr(str, '.') && !strchr(str, 'e') && !strchr(str, 'E')) {
    /* There is no decimal point and no exponent, so add a decimal point */
    strcat(str, ".0");
  }
}

/* The number must be the same when read back, which takes
 * 17 digits for a double and 9 for a float.
 */
void
putdblb(flt64_t x, char *fmt, BFILE *p)
{
  char str[30];
  convdbl(str, fmt, x);
  putsb(str, p);
}

void printrec(struct engine *eng, BFILE *f, struct print_bits *pb, NODEPTR n, bool prefix);

/* Is this the MVar of a standard handle?  Returns the index, or -1. */
static int
std_mvar_index(struct engine *eng, struct mvar *mv)
{
  for (int i = 0; i < 3; i++) {
    if (mv == eng->std_mvar[i])
      return i;
  }
  return -1;
}

/* Mark all reachable nodes, when a marked node is reached, mark it as shared. */
void
find_sharing(struct engine *eng, counter_t *num_sharedp, struct print_bits *pb, NODEPTR n)
{
 top:
  { NODEPTR np = n;
    n = indir(&np);
  }
  struct node *p = get_node_ptr(n);
  if (!p)
    return;
  if (p < eng->cells || p >= eng->cells + eng->params.heap_size) abort();

  //PRINT("find_sharing %p %llu ", n, LABEL(n));
  tag_t tag = get_XTAG(n);
  if (tag == X_AP || tag == D_ARR || tag == D_FORPTR || tag == D_JIT || is_COMPACT2(n)) {
    if (test_bit(eng, pb->shared_bits, n)) {
      /* Alread marked as shared */
      //PRINT("shared\n");
      ;
    } else if (test_bit(eng, pb->marked_bits, n)) {
      /* Already marked, so now mark as shared */
      //PRINT("marked\n");
      set_bit(eng, pb->shared_bits, n);
      (*num_sharedp)++;
    } else {
      /* Mark as visited, and recurse */
      //PRINT("unmarked\n");
      set_bit(eng, pb->marked_bits, n);
      if (is_COMPACT2(n)) {
        find_sharing(eng, num_sharedp, pb, compact2_e0(n));
        n = compact2_e1(n);
        goto top;
      }
      switch(tag) {
      case X_AP:
        find_sharing(eng, num_sharedp, pb, FUN(n));
        n = ARG(n);
        goto top;
      case D_ARR:
        for(size_t i = 0; i < ARR(n)->size; i++) {
          find_sharing(eng, num_sharedp, pb, ARR(n)->array[i]);
        }
        break;
      case D_JIT:
        if (!is_NIL(JIT(n)->jd_orig)) {
          n = JIT(n)->jd_orig;
          goto top;
        }
        break;
      case D_MVAR:
        {
          /* The MVar of a standard handle is serialized with its initial contents, see printrec(). */
          int i = std_mvar_index(eng, MVAR(n));
          if (i >= 0) {
            n = eng->std_mvar_init[i];
            goto top;
          }
        }
        break;
      default:
        break;
      }
    }
  } else {
    /* Not an sharable node, so do nothing */
    //PRINT("not T_AP\n");
    ;
  }
}

void
print_string(BFILE *f, struct bytestring bs)
{
  uint8_t *str = bs.bs_array;
  putb('"', f);
  for (size_t i = 0; i < bs.bs_size; i++) {
    int c = str[i];
#if 0
    if (c == '"' || c == '\\' || c < ' ' || c > '~') {
      putb('\\', f);
      putdecb(c, f);
      putb('&', f);
    } else {
      putb(c, f);
    }
#else
    if (c < 0 || c > 0xff)
      FATAL("print_string");
    if (c < 0x20) {
      putb('^', f); putb(c + 0x20, f);
    } else if (c == '"' || c == '^' || c == '|' || c == '\\') {
      putb('\\', f); putb(c, f);
    } else if (c < 0x7f) {
      putb(c, f);
    } else if (c == 0x7f) {
      putb('\\', f); putb('?', f);
    } else if (c < 0xa0) {
      putb('^', f); putb(c - 0x80 + 0x40, f);
    } else if (c < 0xff) {
      putb('|', f); putb(c - 0x80, f);
    } else {                    /* must be< c == 0xff */
      putb('\\', f); putb('_', f);
    }
#endif
  }
  putb('"', f);
}

#define SER_ERR(s) do { pb->message = (s); MHS_LONGJMP(pb->ser_err, 1); } while(0)
/*
 * Recursively print an expression.
 * This assumes that the shared nodes has been marked as such.
 * The prefix flag is used to get a readable dump.
 */
void
printrec(struct engine *eng, BFILE *f, struct print_bits *pb, NODEPTR n, bool prefix)
{
  NODEPTR n1;
  int share = 0;
  enum node_tag tag;
  char prbuf[30];

  for (;;) {
    n1 = get_IND(n);
    if (is_NIL(n1))
      break;
    /*putb('*', f);*/
    n = n1;
  }

  if (test_bit(eng, pb->shared_bits, n)) {
    /* The node is shared */
    if (test_bit(eng, pb->marked_bits, n)) {
      /* Not yet printed, so emit a label */
      if (prefix) {
        putb(':', f);
        putdecb((value_t)LABEL(n), f);
        putb(' ', f);
      } else {
        share = 1;
      }
      clear_bit(eng, pb->marked_bits, n);  /* mark as printed */
    } else {
      /* This node has already been printed, so just use a reference. */
      putb('_', f);
      putdecb((value_t)LABEL(n), f);
      if (!prefix)
        putb(' ', f);
      return;
    }
  }

  //if (n == atptr) putb('@', f);
  bool is_compact = is_COMPACT2(n);
  tag = is_compact ? X_AP : get_XTAG(n);
  if (is_compact) {
    NODEPTR con = mk_CON(V_CONSTR, compact2_tag(n), 2);
    NODEPTR e0 = compact2_e0(n);
    NODEPTR e1 = compact2_e1(n);
    if (prefix) {
      putb('(', f);
      putb('(', f);
      printrec(eng, f, pb, con, prefix);
      putb(' ', f);
      printrec(eng, f, pb, e0, prefix);
      putb(')', f);
      putb(' ', f);
      printrec(eng, f, pb, e1, prefix);
      putb(')', f);
    } else {
      printrec(eng, f, pb, con, prefix);
      printrec(eng, f, pb, e0, prefix);
      putb('@', f);
      printrec(eng, f, pb, e1, prefix);
      putb('@', f);
    }
  } else switch (tag) {
  case X_AP:
    if (prefix) {
      putb('(', f);
      printrec(eng, f, pb, FUN(n), prefix);
      putb(' ', f);
      printrec(eng, f, pb, ARG(n), prefix);
      putb(')', f);
    } else {
      printrec(eng, f, pb, FUN(n), prefix);
      printrec(eng, f, pb, ARG(n), prefix);
      putb('@', f);
    }
    break;
  case D_INT: putb('#', f); putdecb(GETVALUE(n), f); break;
#if WANT_INT64
  case D_INT64: putb('#', f); putb('#', f); putdecb64(GETINT64VALUE(n), f); break;
#endif  /* WANT_INT64 */
#if WANT_FLOAT64
  case D_DBL: putb('&', f); putdblb(GETDBLVALUE(n), "%.17g", f); break;
#endif
#if WANT_FLOAT32
  case D_FLT32: putb('&', f); putb('&', f); putdblb((double)GETFLTVALUE(n), "%.9g", f); break;
#endif
  case D_WEAK: SER_ERR("serialize WEAK unimplemented");
  case D_JIT:
    if (is_NIL(JIT(n)->jd_orig))
      SER_ERR("serialize JIT unimplemented");
    /* Code that was compiled from code is a stub for it (see jc_mkstub): just the code. */
    n1 = JIT(n)->jd_orig;
    while (!is_NIL(get_IND(n1)))
      n1 = get_IND(n1);
    if (get_XTAG(n1) == D_JIT) {
      printrec(eng, f, pb, n1, prefix);
      break;
    }
    if (prefix) {
      putsb("((compile #0) ", f);
      printrec(eng, f, pb, JIT(n)->jd_orig, prefix);
      putb(')', f);
    } else {
      putsb("compile #0 @", f);
      printrec(eng, f, pb, JIT(n)->jd_orig, prefix);
      putb('@', f);
    }
    break;
  case D_ARR:
    if (prefix) {
      /* Arrays serialize as '[sz] e_1 ... e_sz' */
      putb('[', f);
      putdecb((value_t)ARR(n)->size, f);
      putb(']', f);
      for(size_t i = 0; i < ARR(n)->size; i++) {
        putb(' ', f);
        printrec(eng, f, pb, ARR(n)->array[i], prefix);
      }
    } else {
      /* Arrays serialize as 'e_1 ... e_sz [sz]' */
      for(size_t i = 0; i < ARR(n)->size; i++) {
        printrec(eng, f, pb, ARR(n)->array[i], prefix);
      }
      putb('[', f);
      putdecb((value_t)ARR(n)->size, f);
      putb(']', f);
    }
    break;
  case D_MVAR:
    {
      /*
       * An MVar cannot be serialized in general, but the per-engine MVars of the
       * standard handles can.  They serialize as
       *   IO.performIO (IO.stdmvar #i init)
       * which evaluates to the corresponding MVar of the engine that evaluates it.
       */
      int i = std_mvar_index(eng, MVAR(n));
      if (i < 0)
        SER_ERR("cannot serialize MVAR");
      if (prefix) {
        putsb("(IO.performIO ((IO.stdmvar #", f);
        putdecb((value_t)i, f);
        putsb(") ", f);
        printrec(eng, f, pb, eng->std_mvar_init[i], prefix);
        putsb("))", f);
      } else {
        putsb("IO.performIO IO.stdmvar #", f);
        putdecb((value_t)i, f);
        putsb(" @", f);
        printrec(eng, f, pb, eng->std_mvar_init[i], prefix);
        putsb("@@", f);
      }
    }
    break;
  case D_PTR:
    if(PTR(n) == NULL) {
      if (prefix) {
        putsb("(toPtr #0)", f);
      } else {
        putsb("toPtr #0 @", f);
      }
    } else
#if WANT_STDIO
    /* The pointer can be a forptr comb_std* that has been dereferenced */
    if (PTR(n) == FORPTR(eng->comb_stdin)->payload.bs_array) {
      mk_AP(eng->spare_node, combFP2P, eng->comb_stdin);
      printrec(eng, f, pb, eng->spare_node, prefix);
    } else if (PTR(n) == FORPTR(eng->comb_stdout)->payload.bs_array) {
      mk_AP(eng->spare_node, combFP2P, eng->comb_stdout);
      printrec(eng, f, pb, eng->spare_node, prefix);
    } else if (PTR(n) == FORPTR(eng->comb_stderr)->payload.bs_array) {
      mk_AP(eng->spare_node, combFP2P, eng->comb_stderr);
      printrec(eng, f, pb, eng->spare_node, prefix);
    } else
#endif  /* WANT_STDIO */
    if (prefix) {
      snprintf(prbuf, sizeof prbuf, "PTR<%p>",PTR(n));
      putsb(prbuf, f);
    } else {
      SER_ERR("Cannot serialize pointers");
    }
    break;
  case D_FUNPTR:
    /* There are a few function pointers that happen without user FFI.
     * We need to be able to serialize these.
     * XXX Make a table if we need more.
     */
    if (FUNPTR(n) == 0) {
      putsb(";0 ", f);
    } else if (FUNPTR(n) == (HsFunPtr)closeb) {
      putsb(";closeb ", f);
    } else if (prefix) {
      snprintf(prbuf, sizeof prbuf, "FUNPTR<%p>", FUNPTR(n));
      putsb(prbuf, f);
    } else {
      SER_ERR("Cannot serialize function pointers");
    }
    break;
  case D_THID:
    if (prefix) {
      snprintf(prbuf, sizeof prbuf, "THID<%d>", (int)THR(n)->mt_id);
      putsb(prbuf, f);
    } else {
      SER_ERR("cannot serialize ThreadId yet");
    }
    break;
  case D_FORPTR:
#if WANT_STDIO
    if (eq_NODEPTR(n, eng->comb_stdin))
      putsb("IO.stdin", f);
    else if (eq_NODEPTR(n, eng->comb_stdout))
      putsb("IO.stdout", f);
    else if (eq_NODEPTR(n, eng->comb_stderr))
      putsb("IO.stderr", f);
    else
#endif  /* WANT_STDIO */
#if WANT_GMP || WANT_IMATH
    if (FORPTR(n)->finalizer->fptype == FP_MPZ) {
      /* Serialize as %99999" */
      mpz_ptr op = FORPTR(n)->payload.bs_array; /* get the mpz */
      int sz = mpz_sizeinbase(op, 10);        /* maximum length */
      char *s = mmalloc(sz + 2);
      (void)mpz_get_str(s, 10, op);           /* convert to a string */
      putsb("%", f);
      putsb(s, f);
      putsb("\"", f);                         /* so we can use parse_string */
      FREE(s);
    } else
#endif  /* WANT_GMP || WANT_IMATH */
    if (FORPTR(n)->finalizer->fptype == FP_BSTR) {
      struct bytestring bs = FORPTR(n)->payload;
      if (bs.bs_size > 100) {
        /* Encode large bytestrings with $len data */
        putb('$', f);
        putdecb(bs.bs_size, f);
        putb(' ', f);
        writeb(bs.bs_array, bs.bs_size, f);
      } else {
        print_string(f, bs);
      }
    } else if (prefix) {
      snprintf(prbuf, sizeof prbuf, "FORPTR<%p>",FORPTR(n));
      putsb(prbuf, f);
    } else {
      SER_ERR("Cannot serialize foreign pointers");
    }
    break;
  case D_IO_CCALL: putb('^', f); putsb(FFI_IX(GETVALUE(n)).ffi_name, f); break;
  case D_BADDYN: putb('^', f); putsb(CSTR(n), f); break;
#if WANT_TICK
  case D_TICK:
    putb('!', f);
    print_string(f, eng->tick_table[GETVALUE(n)].tick_name);
    break;
#endif
  case V_CASED:
    {
      struct case_arity *c = get_case_arity(eng, n);
      putb('D', f);
      for (uint32_t k = 0; k < c->m; k++) {
        putb('_', f);
        putdecb((value_t)c->arities[k], f);
      }
      break;
    }
  case V_CASES:
  case V_LOOKS:
    {
      struct case_arity *c = get_case_arity(eng, n);
      putb(tag == V_CASES ? 'E' : 'M', f);
      for (uint32_t j = 0; j < c->m; j++) {
        putb('_', f);
        putdecb((value_t)c->tags[j], f);
        putb('_', f);
        putdecb((value_t)c->arities[j], f);
      }
      break;
    }
  case V_LOOKD:
    putb('L', f);
    putb('_', f);
    putdecb((value_t)get_CASE_size(n), f);
    break;
  case V_CONSTR:
    {
      putb('C', f);
      putb('_', f);
      int k, nn;
      get_CON_info(n, &k, &nn);
      putdecb((value_t)k, f);
      putb('_', f);
      putdecb((value_t)nn, f);
      break;
    }
  default:
    if (0 <= tag && tag <= T_LAST_TAG) {
      if (tag_names[tag]) {
        putsb(tag_names[tag], f);
      } else {
        SER_ERR("TAG1");
      }
    } else {
      SER_ERR("TAG2");
    }
    break;
  }
  if (!prefix) {
    if (tag != X_AP && tag != D_JIT)
      putb(' ', f);
    if (share) {
      putb(':', f);
      putdecb((value_t)LABEL(n), f);
      putb(' ', f);
    }
  }
}

/* Serialize a graph to file. */
void
printb(struct engine *eng, BFILE *f, NODEPTR n, bool header)
{
  struct print_bits pb;
  counter_t num_shared = 0;

  pb.marked_bits = mcalloc(eng->free_map_nwords, sizeof(bits_t));
  pb.shared_bits = mcalloc(eng->free_map_nwords, sizeof(bits_t));
  find_sharing(eng, &num_shared, &pb, n);
  if (header) {
    putsb(VERSION, f);
    putdecb(num_shared, f);
    putb('\n', f);
  }
  if (MHS_SETJMP(pb.ser_err)) {
    /* exception */
    FREE_SZ(pb.marked_bits, eng->free_map_nwords * sizeof(bits_t));
    FREE_SZ(pb.shared_bits, eng->free_map_nwords * sizeof(bits_t));
    raise_rts(eng, exn_serialize);
  } else {
    printrec(eng, f, &pb, n, !header);
    if (header) {
      putb('}', f);
    }
    FREE_SZ(pb.marked_bits, eng->free_map_nwords * sizeof(bits_t));
    FREE_SZ(pb.shared_bits, eng->free_map_nwords * sizeof(bits_t));
  }
}

/* Show a graph. */
void
pps(struct engine *eng, NODEPTR n)
{
  pp(eng, stdout, n);
}

#if WANT_SAMPLE
static int
sample_cmp(const void *a, const void *b)
{
  counter_t x = ((const struct sample_entry *)a)->hits;
  counter_t y = ((const struct sample_entry *)b)->hits;
  return x < y ? 1 : x > y ? -1 : 0;
}

/* Serialize the graph of a node to a file, as printb does, but without
 * raising an exception if it cannot be serialized. */
static void
sample_dump(struct engine *eng, const char *name, NODEPTR n)
{
  FILE *f = fopen(name, "w");
  if (!f)
    return;
  BFILE *bf = add_FILE(f);
  struct print_bits pb;
  counter_t num_shared = 0;
  pb.marked_bits = mcalloc(eng->free_map_nwords, sizeof(bits_t));
  pb.shared_bits = mcalloc(eng->free_map_nwords, sizeof(bits_t));
  find_sharing(eng, &num_shared, &pb, n);
  putsb(VERSION, bf);
  putdecb(num_shared, bf);
  putb('\n', bf);
  if (MHS_SETJMP(pb.ser_err)) {
    putsb("\ncannot serialize: ", bf);
    putsb(pb.message, bf);
    putb('\n', bf);
  } else {
    printrec(eng, bf, &pb, n, false);
    putb('}', bf);
  }
  FREE_SZ(pb.marked_bits, eng->free_map_nwords * sizeof(bits_t));
  FREE_SZ(pb.shared_bits, eng->free_map_nwords * sizeof(bits_t));
  closeb(bf);
}

/* Report the hottest nodes, and write the hottest ones to files. */
void
sample_report(struct engine *eng)
{
  if (!sample_report_on || !eng->sample_table)
    return;
  size_t sz = SAMPLE_TABLE_SIZE(eng);
  struct sample_entry *es = mmalloc(sz * sizeof(struct sample_entry));
  size_t ne = 0;
  for (size_t i = 0; i < sz; i++)
    if (!is_NIL(eng->sample_table[i].node))
      es[ne++] = eng->sample_table[i];
  qsort(es, ne, sizeof(struct sample_entry), sample_cmp);
  fprintf(stderr, "sampling: %"PRIcounter" samples, about one per %"PRIcounter" reductions\n",
          eng->num_samples, sample_interval);
  fprintf(stderr, "  %5.1f%% with a recurring candidate, %5.1f%% without, %5.1f%% with no candidates\n",
          100.0 * eng->num_samples_hit / eng->num_samples,
          100.0 * (eng->num_samples - eng->num_samples_hit - eng->num_samples_none) / eng->num_samples,
          100.0 * eng->num_samples_none / eng->num_samples);
  fprintf(stderr, "  the heads of the samples without a recurring candidate:");
  for (int r = 0; r < 12; r++) {
    int best = -1;
    for (int t = 0; t <= T_LAST_TAG; t++)
      if (eng->sample_miss_heads[t] && (best < 0 || eng->sample_miss_heads[t] > eng->sample_miss_heads[best]))
        best = t;
    if (best < 0)
      break;
    fprintf(stderr, " %s %.1f%%", TAGNAME(best) ? TAGNAME(best) : "?", 100.0 * eng->sample_miss_heads[best] / eng->num_samples);
    eng->sample_miss_heads[best] = 0;
  }
  fprintf(stderr, "\n");
  fprintf(stderr, "  %"PRIcounter" nodes got hot, i.e., were the outermost recurring candidate in %"PRIcounter" samples\n",
          eng->num_samples_hot, sample_threshold);
  fprintf(stderr, "  rank       hits   share      outer  node                head\n");
  for (size_t k = 0; k < ne && k < SAMPLE_REPORT; k++) {
    /* Find the head of the node's spine, and the number of arguments it has. */
    NODEPTR h = es[k].node;
    int nargs = 0;
    while (!is_VIRT(h)) {
      NODEPTR f = FUN(h);
      if (is_AP(f)) {
        h = f;
        nargs++;
      } else if (f.node_bits == MK_DATA_TAG(D_IND)) {
        h = ARG(h);
      } else {
        break;
      }
    }
    const char *head = is_VIRT(h) && TAGNAME(get_VIRT_TAG(h)) ? TAGNAME(get_VIRT_TAG(h)) : "?";
    char name[32];
    name[0] = 0;
    if (k < SAMPLE_DUMP) {
      snprintf(name, sizeof name, "mhs-sample-%02d.comb", (int)k + 1);
      sample_dump(eng, name, es[k].node);
    }
    fprintf(stderr, "  %4d %10"PRIcounter" %6.2f%% %10"PRIcounter"  %-18p  %s with %d args  %s\n",
            (int)k + 1, es[k].hits, 100.0 * es[k].hits / eng->num_samples, es[k].outer,
            (void *)get_node_ptr(es[k].node), head, nargs, name);
  }
  FREE_SZ(es, sz * sizeof(struct sample_entry));
#if WANT_JIT
  if (jit_auto)
    jit_report(eng);
#endif  /* WANT_JIT */
}
#endif  /* WANT_SAMPLE */

void
pp(struct engine *eng, FILE *f, NODEPTR n)
{
  BFILE *bf = add_FILE(f);
  printb(eng, bf, n, false);
  putb('\n', bf);
  freeb_file(bf);
}

#if 0
NODEPTR *topnode;

void
ppmsg(struct engine *eng, const char *msg, NODEPTR n)
{
  printf("%s", msg);
  pp(eng, stdout, n);
  printf("\n");
}

void
dump(struct engine *eng, const char *msg, NODEPTR at)
{
  eng->atptr = at;
  printf("dump: %s\n", msg);
  pp(eng, stdout, *topnode);
}
#endif

#endif  /* WANT_STDIO */

NODEPTR
mkInt(struct engine *eng, value_t i)
{
#if INTTABLE
  if (LOW_INT <= i && i < HIGH_INT) {
    return eng->intTable[i - LOW_INT];
  }
#endif

  NODEPTR n;
  n = alloc_node(eng, D_INT);
  SETVALUE(n, i);
  return n;
}

#if WANT_INT64
NODEPTR
mkInt64(struct engine *eng, int64_t i)
{
  NODEPTR n;
  n = alloc_node(eng, D_INT64);
  SETINT64VALUE(n, i);
  return n;
}
#endif  /* WANT_INT64 */

#if WANT_FLOAT32
NODEPTR
mkFlt32(struct engine *eng, flt32_t d)
{
  NODEPTR n;
  n = alloc_node(eng, D_FLT32);
  SETFLTVALUE(n, d);
  return n;
}
#endif  /* WANT_FLOAT32 */

#if WANT_FLOAT64
NODEPTR
mkFlt64(struct engine *eng, flt64_t d)
{
  NODEPTR n;
  n = alloc_node(eng, D_DBL);
  SETDBLVALUE(n, d);
  return n;
}
#endif  /* WANT_FLOAT64 */

NODEPTR
mkPtr(struct engine *eng, void* p)
{
  NODEPTR n;
  n = alloc_node(eng, D_PTR);
  PTR(n) = p;
  return n;
}

NODEPTR
mkFunPtr(struct engine *eng, void (*p)(void))
{
  NODEPTR n;
  n = alloc_node(eng, D_FUNPTR);
  FUNPTR(n) = p;
  return n;
}

struct forptr*
mkForPtr(struct engine *eng, struct bytestring bs)
{
  struct final *fin = mcalloc(1, sizeof(struct final));
  struct forptr *fp = mcalloc(1, sizeof(struct forptr));
  if (bs.bs_size == NOSIZE) {
    eng->num_fin_alloc++;
  } else {
    eng->num_bs_alloc++;
    eng->num_bs_inuse += bs.bs_size;
    eng->num_bs_bytes += bs.bs_size;
    if (eng->num_bs_inuse > eng->num_bs_inuse_max)
      eng->num_bs_inuse_max = eng->num_bs_inuse;
  }
  //printf("mkForPtr p=%p fin=%p fp=%p\n", p, fin, fp);
  fin->next = eng->final_root;
  eng->final_root = fin;
  fin->final = 0;
  fin->arg = bs.bs_array;
  fin->size = bs.bs_size;          /* The size is not really needed */
  fin->back = fp;
  fin->marked = 0;
  fp->next = 0;
  fp->payload = bs;
  fp->finalizer = fin;
  //  fp->desc = 0;
  return fp;
}

struct forptr*
mkForPtrP(struct engine *eng, void *p)
{
  struct bytestring bs;
  bs.bs_size = NOSIZE;
  bs.bs_capacity = 0;
  bs.bs_array = p;
  return mkForPtr(eng, bs);
}

struct forptr*
addForPtr(struct forptr *ofp, value_t s)
{
  struct forptr *fp = mcalloc(1, sizeof(struct forptr));
  struct final *fin = ofp->finalizer;

  /* Only allowed for immutable bytestrings */
  if (ofp->payload.bs_capacity != 0) {
    ERR("addForPtr");
  }

  fp->next = fin->back;
  fin->back = fp;
  if (ofp->payload.bs_size != NOSIZE)
    fp->payload.bs_size = ofp->payload.bs_size - s;
  else
    fp->payload.bs_size = NOSIZE;
  fp->payload.bs_array = (uint8_t*)ofp->payload.bs_array + s;
  fp->finalizer = fin;
  return fp;
}

struct forptr*
bssubstr(struct forptr *fp, value_t offs, value_t len)
{
  struct forptr *res = addForPtr(fp, offs);
  res->payload.bs_size = len;
  return res;
}

/* The array might have moved, so update base pointer in the finalizer. */
void
adjforptr(struct forptr *fp)
{
  struct final *fin = fp->finalizer;
  if (fp->next || fin->back != fp) {
    /* We can only do this if fp is the only pointer to the allocated array.
       Sharing can only happen by adding to a forptr, and we don't do that
       to mutable BSTR pointers. */
    FATAL("adjforptr");
  }
  fin->arg = fp->payload.bs_array;
}
    
void
bsappbyte(struct forptr *fp, uint8_t b)
{
  struct bytestring *bsp = &fp->payload;
  if (bsp->bs_size >= bsp->bs_capacity) {
    size_t old_cap = bsp->bs_capacity;
    bsp->bs_capacity += bsp->bs_capacity / 2 + 2;
    bsp->bs_array = mrealloc_sz(bsp->bs_array, old_cap, bsp->bs_capacity);
    adjforptr(fp);
  }
  ((uint8_t*)bsp->bs_array)[bsp->bs_size++] = b;
}

static INLINE NODEPTR
mkNil(void)
{
  return combFalse;
}

static INLINE NODEPTR
mkCons(struct engine *eng, NODEPTR x, NODEPTR xs)
{
  return new_compact2(eng, 1, x, xs);
}

static INLINE bool
is_cons_cell(NODEPTR n, NODEPTR *hd, NODEPTR *tl)
{
  if (is_COMPACT2(n) && compact2_tag(n) == 1) {
    *hd = compact2_e0(n);
    *tl = compact2_e1(n);
    return true;
  }
  NODEPTR x;
  if (get_XTAG(n) == X_AP && get_XTAG(x = indir(&FUN(n))) == X_AP &&
      eq_NODEPTR(indir(&FUN(x)), combCons)) {
    *hd = ARG(x);
    *tl = ARG(n);
    return true;
  }
  return false;
}

size_t
strNodes(size_t len)
{
  /* Each character needs a CHAR node and a compact CONS node (1 cell). */
  len *= (1 + 1);
  /* And each string will need a NIL */
  len += 1;
  return len;
}

/* Turn a C string into a combinator string.
 * Does NOT do UTF decoding.
 */
NODEPTR
mkString(struct engine *eng, struct bytestring bs)
{
  NODEPTR n, nc;
  size_t i;
  const unsigned char *str = bs.bs_array; /* no sign bits, please */

  n = mkNil();
  for(i = bs.bs_size; i > 0; i--) {
    nc = mkInt(eng, str[i-1]);
    n = mkCons(eng, nc, n);
  }
  return n;
}

NODEPTR
mkStringC(struct engine *eng, char *str)
{
  return mkString(eng, mk_ro_bytestring(strlen(str), str));
}

NODEPTR
mkStringU(struct engine *eng, struct bytestring bs)
{
  BFILE *ubuf = add_utf8(openb_rd_mem(bs.bs_array, bs.bs_size));
  NODEPTR n = mkNil(), tail = NIL_NODEPTR, nc;

  for(;;) {
    int c = getb(ubuf);
    if (c < 0)
      break;
    nc = mkInt(eng, c);
    NODEPTR cell = mkCons(eng, nc, mkNil());
    if (is_NIL(tail))
      n = cell;
    else
      ARG(tail).node_bits = cell.node_bits | 1;
    tail = cell;
  }
  closeb(ubuf);
  return n;
}

NODEPTR
bsunpack(struct engine *eng, struct bytestring bs)
{
  NODEPTR n = mkNil(), nc;
  size_t i;

  for(i = bs.bs_size; i > 0; i--) {
    nc = mkInt(eng, ((uint8_t *)bs.bs_array)[i - 1]);
    n = mkCons(eng, nc, n);
  }
  return n;
}

/* XXX This should somehow be merged with other utf8 decoders */
/* Decode first character of a string and optionally return the rest of the string. */
/* Handles regular and modified UTF-8. */
value_t
headutf8(struct bytestring bs, void **ret)
{
  uint8_t *p = bs.bs_array;
  if (bs.bs_size == 0)
    ERR("headUTF8 0");
#if !WANT_UTF8
  if (ret)
    *ret = p + 1;
  return *p;
#else
  int c1 = *p++;
  if ((c1 & 0x80) == 0) {
    if (ret)
      *ret = p;
    return c1;
  }
  if ((c1 & 0xe0) == 0xc0 && bs.bs_size >= 2) {
    int c2 = p[0];
    if ((c2 & 0xc0) == 0x80) {
      int c = ((c1 & 0x1f) << 6) | (c2 & 0x3f);
      if (c == 0 || c >= 0x80) {
        if (ret)
          *ret = p + 1;
        return c;
      }
    }
  } else if ((c1 & 0xf0) == 0xe0 && bs.bs_size >= 3) {
    int c2 = p[0], c3 = p[1];
    if ((c2 & 0xc0) == 0x80 && (c3 & 0xc0) == 0x80) {
      int c = ((c1 & 0x0f) << 12) | ((c2 & 0x3f) << 6) | (c3 & 0x3f);
      if (c >= 0x800 && (c < 0xd800 || c > 0xdfff)) {
        if (ret)
          *ret = p + 2;
        return c;
      }
    }
  } else if ((c1 & 0xf8) == 0xf0 && bs.bs_size >= 4) {
    int c2 = p[0], c3 = p[1], c4 = p[2];
    if ((c2 & 0xc0) == 0x80 && (c3 & 0xc0) == 0x80 && (c4 & 0xc0) == 0x80) {
      int c = ((c1 & 0x07) << 18) | ((c2 & 0x3f) << 12) | ((c3 & 0x3f) << 6) | (c4 & 0x3f);
      if (c >= 0x10000 && c < 0x110000) {
        if (ret)
          *ret = p + 3;
        return c;
      }
    }
  }
  if (ret)
    *ret = p;
  return 0xdc00 | c1;
#endif  /* WANT_UTF8 */
}

/*
 * Helpers for Data.Text, whose Text is a (modified) UTF-8 ByteString.
 * Positions are byte offsets; counts are in characters.  A character
 * starts at every byte that is not a continuation byte (10xxxxxx).
 * Without WANT_UTF8 every byte is a character.
 */
#if WANT_UTF8
#define UTF8CONT(b) (((b) & 0xc0) == 0x80)
#else
#define UTF8CONT(b) ((void)(b), 0)
#endif

/* Number of characters. */
static value_t
utf8length(struct bytestring bs)
{
  const uint8_t *p = bs.bs_array;
  value_t n = 0;
  for (size_t i = 0; i < bs.bs_size; i++)
    n += !UTF8CONT(p[i]);
  return n;
}

/* Byte offset after the first k characters from byte offset i (clamped
 * to the string). */
static value_t
utf8offsetfrom(struct bytestring bs, value_t i0, value_t k)
{
  const uint8_t *p = bs.bs_array;
  size_t n = bs.bs_size;
  size_t i = i0 < 0 ? 0 : (size_t)i0 > n ? n : (size_t)i0;
  for (; k > 0 && i < n; k--) {
    i++;
    while (i < n && UTF8CONT(p[i]))
      i++;
  }
  return i;
}

/* Byte offset where the last k characters before byte offset i start
 * (clamped to the string). */
static value_t
utf8offsetendbefore(struct bytestring bs, value_t i0, value_t k)
{
  const uint8_t *p = bs.bs_array;
  size_t n = bs.bs_size;
  size_t i = i0 < 0 ? 0 : (size_t)i0 > n ? n : (size_t)i0;
  for (; k > 0 && i > 0; k--) {
    i--;
    while (i > 0 && UTF8CONT(p[i]))
      i--;
  }
  return i;
}

/* Byte offset after the first k characters (clamped to the string). */
static value_t
utf8offset(struct bytestring bs, value_t k)
{
  return utf8offsetfrom(bs, 0, k);
}

/* Byte offset where the last k characters start (clamped to the string). */
static value_t
utf8offsetend(struct bytestring bs, value_t k)
{
  return utf8offsetendbefore(bs, bs.bs_size, k);
}

/* Decode the character starting at byte offset i (which must be < size).
 * Returns (code point << 3) | (bytes used). */
static value_t
utf8decode(struct bytestring bs, value_t i)
{
  struct bytestring rest;
  void *out;
  value_t c;
  if (i < 0 || (size_t)i >= bs.bs_size)
    ERR("utf8decode");
  rest.bs_array = (uint8_t *)bs.bs_array + i;
  rest.bs_size = bs.bs_size - i;
  rest.bs_capacity = 0;
  c = headutf8(rest, &out);
  return (c << 3) | ((uint8_t *)out - (uint8_t *)rest.bs_array);
}

/* Decode the character that ends at byte offset e (which must be > 0).
 * Returns (code point << 3) | (bytes used). */
static value_t
utf8decodeend(struct bytestring bs, value_t e)
{
  const uint8_t *p = bs.bs_array;
  value_t lo, s;
  if (e <= 0 || (size_t)e > bs.bs_size)
    ERR("utf8decodeend");
  lo = e > 4 ? e - 4 : 0;
  for (s = e - 1; s > lo && UTF8CONT(p[s]); s--)
    ;
  return (utf8decode(bs, s) & ~(value_t)7) | (e - s);
}

/* Data.Char.isSpace: the ASCII spaces and the Unicode Space_Separator (Zs)
 * characters. */
static int
utf8isspace(value_t c)
{
  return c == ' ' || (c >= '\t' && c <= '\r') ||
         c == 0xa0 || c == 0x1680 || (c >= 0x2000 && c <= 0x200a) ||
         c == 0x202f || c == 0x205f || c == 0x3000;
}

/* First byte offset >= i whose character is (if want is 0: is not) a space. */
static value_t
utf8skip(struct bytestring bs, value_t i, int want)
{
  const uint8_t *p = bs.bs_array;
  value_t n = bs.bs_size;
  if (i < 0)
    i = 0;
  while (i < n) {
    if (p[i] < 0x80) {          /* ASCII fast path */
      if (utf8isspace(p[i]) == want)
        return i;
      i++;
    } else {
      value_t r = utf8decode(bs, i);
      if (utf8isspace(r >> 3) == want)
        return i;
      i += r & 7;
    }
  }
  return n;
}

/* Byte offset after the string with trailing spaces removed. */
static value_t
utf8trimspaceend(struct bytestring bs)
{
  const uint8_t *p = bs.bs_array;
  value_t e = bs.bs_size;
  while (e > 0) {
    if (p[e-1] < 0x80) {
      if (!utf8isspace(p[e-1]))
        break;
      e--;
    } else {
      value_t r = utf8decodeend(bs, e);
      if (!utf8isspace(r >> 3))
        break;
      e -= r & 7;
    }
  }
  return e;
}

/* The characters in reverse order. */
static struct bytestring
utf8reverse(struct bytestring bs)
{
  struct bytestring r = mk_ro_bytestring(bs.bs_size, NULL);
  const uint8_t *p = bs.bs_array;
  uint8_t *q = (uint8_t *)r.bs_array + bs.bs_size;
  size_t i = 0, n = bs.bs_size;
  while (i < n) {
    size_t s = i++;
    while (i < n && UTF8CONT(p[i]))
      i++;
    q -= i - s;
    memcpy(q, p + s, i - s);
  }
  return r;
}

/* Byte offset of the first occurrence of pat in str at or after i, or -1.
 * Since UTF-8 is self-synchronizing, a match of a valid encoding always
 * starts at a character boundary. */
static value_t
bsfind(struct bytestring pat, struct bytestring str, value_t i)
{
  const uint8_t *p = pat.bs_array, *s = str.bs_array;
  size_t m = pat.bs_size, n = str.bs_size;
  if (i < 0)
    i = 0;
  if ((size_t)i > n || m > n - i)
    return -1;
  if (m == 0)
    return i;
  for (const uint8_t *q = s + i, *end = s + (n - m); q <= end; q++) {
    q = memchr(q, p[0], end - q + 1);
    if (!q)
      return -1;
    if (memcmp(q + 1, p + 1, m - 1) == 0)
      return q - s;
  }
  return -1;
}

/* Byte offset of the last occurrence of pat in str, or -1.
 * An empty pattern occurs at the end. */
static value_t
bsrfind(struct bytestring pat, struct bytestring str)
{
  const uint8_t *p = pat.bs_array, *s = str.bs_array;
  size_t m = pat.bs_size, n = str.bs_size;
  if (m > n)
    return -1;
  if (m == 0)
    return n;
  for (size_t i = n - m + 1; i-- > 0; )
    if (s[i] == p[0] && memcmp(s + i + 1, p + 1, m - 1) == 0)
      return i;
  return -1;
}

/* 1 if every byte is ASCII, else 0. */
static value_t
bsisascii(struct bytestring bs)
{
  const uint8_t *p = bs.bs_array;
  for (size_t i = 0; i < bs.bs_size; i++)
    if (p[i] >= 0x80)
      return 0;
  return 1;
}

/* ASCII lower case (upper == 0) or upper case (upper != 0). */
static struct bytestring
bsasciicase(struct bytestring bs, value_t upper)
{
  struct bytestring r = mk_ro_bytestring(bs.bs_size, NULL);
  const uint8_t *p = bs.bs_array;
  uint8_t *q = r.bs_array;
  for (size_t i = 0; i < bs.bs_size; i++) {
    uint8_t c = p[i];
    if (upper ? (c >= 'a' && c <= 'z') : (c >= 'A' && c <= 'Z'))
      c ^= 0x20;
    q[i] = c;
  }
  return r;
}

/* Evaluate to a Bool */
static INLINE value_t
evalbool(struct engine *eng, NODEPTR n)
{
  return eq_NODEPTR(evali(eng, n), combTrue);
}

/* Evaluate to an INT */
static INLINE value_t
evalint(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_INT) {
    FATAL1("evalint, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return GETVALUE(n);
}

#if WANT_INT64
/* Evaluate to an INT64 */
static INLINE int64_t
evalint64(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_INT64) {
    FATAL1("evalint64, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return GETINT64VALUE(n);
}
#endif  /* WANT_INT64 */

#if WANT_FLOAT64
/* Evaluate to a flt64_t */
static INLINE flt64_t
evaldbl(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_DBL) {
    FATAL1("evaldbl, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return GETDBLVALUE(n);
}
#endif  /* WANT_FLOAT64 */

#if WANT_FLOAT32
/* Evaluate to a flt32_t */
static INLINE flt32_t
evalflt(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_FLT32) {
    FATAL1("evalflt, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return GETFLTVALUE(n);
}
#endif  /* WANT_FLOAT32 */

/* Evaluate to a T_PTR */
void *
evalptr(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_PTR) {
    FATAL1("evalptr, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return PTR(n);
}

/* Evaluate to a T_FUNPTR */
HsFunPtr
evalfunptr(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_FUNPTR) {
    FATAL1("evalfunptr, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return FUNPTR(n);
}

/* Evaluate to a T_FORPTR */
struct forptr *
evalforptr(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_FORPTR) {
    FATAL1("evalforptr, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return FORPTR(n);
}

/* Evaluate to a bytestring */
struct forptr *
evalbstr(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_FORPTR || FORPTR(n)->finalizer->fptype != FP_BSTR) {
    FATAL1("evalbstr, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return FORPTR(n);
}

/* Evaluate to a T_THID */
struct mthread *
evalthid(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_THID) {
    FATAL1("evalthid, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return THR(n);
}

/* Evaluate to a T_MVAR */
struct mvar *
evalmvar(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_MVAR) {
    FATAL1("evalmvar, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return MVAR(n);
}

/* Evaluate to a T_WEAK */
void *
evalweak(struct engine *eng, NODEPTR n)
{
  n = evali(eng, n);
#if SANITY
  if (get_XTAG(n) != D_WEAK) {
    FATAL1("evalweak, bad tag %s", TAGNAME(get_XTAG(n)));
  }
#endif
  return WEAK(n);
}

/* Evaluate a string, returns a newly allocated buffer.
 * XXX this is cheating, should use continuations.
 * XXX the malloc()ed string is leaked if we yield in here.
 * Caller is responsible to free().
 * Does modified UTF-8 encoding.
 * Only used to display an uncaught exception.
 * XXX Should remove from DYNSYM
 */
struct bytestring
evalstring(struct engine *eng, NODEPTR n)
{
  size_t sz = 100;
  char *buf = mmalloc(sz);
  size_t offs;
  uvalue_t c;
  NODEPTR x;

  for (offs = 0;;) {
    if (offs >= sz - 4) {
      size_t old_sz = sz;
      sz *= 2;
      buf = mrealloc_sz(buf, old_sz, sz);
    }
    PUSH(n);                    /* protect the list from GC */
    n = evali(eng, n);
    POP(1);
    if (eq_NODEPTR(n, combNil))
      break;
    else if (is_cons_cell(n, &x, &n)) { /* Cons: x = head, n = tail */
      PUSH(n);                  /* protect tail from GC */
      c = evalint(eng, x);
      n = POPTOP();
      if ((c & 0x1ff800) == 0xd800) {
        // c is a surrogate
        c = 0xfffd; // replacement character
      }
      if (0 < c && c < 0x80) {   /* exclude 0, since this is modified UTF-8 */
        buf[offs++] = (char)c;
      } else if (c < 0x800) {
        /* 0 encodes here, with an over-long representation */
        buf[offs++] = ((c >> 6 )       ) | 0xc0;
        buf[offs++] = ((c      ) & 0x3f) | 0x80;
      } else if (c < 0x10000) {
        buf[offs++] = ((c >> 12)       ) | 0xe0;
        buf[offs++] = ((c >> 6 ) & 0x3f) | 0x80;
        buf[offs++] = ((c      ) & 0x3f) | 0x80;
      } else if (c < 0x110000) {
        buf[offs++] = ((c >> 18)       ) | 0xf0;
        buf[offs++] = ((c >> 12) & 0x3f) | 0x80;
        buf[offs++] = ((c >> 6 ) & 0x3f) | 0x80;
        buf[offs++] = ((c      ) & 0x3f) | 0x80;
      } else {
	ERR("invalid char");
      }
    } else {
      FATAL("evalstring not Nil/Cons");
    }
  }
  buf[offs] = 0;                /* in case we use it as a C string */
  return mk_ro_bytestring(offs, buf);
}

/*
 * Concatenate a list of ByteStrings with a single copy.
 * The spine and the elements must already be evaluated (concatBS in
 * Data.ByteString.Internal does that): evaluating here could yield to
 * another thread, which restarts the primitive from the beginning.
 * Without evaluation there is no allocation of nodes, so no GC either.
 */
static NODEPTR
bsconcat_follow(NODEPTR n)
{
  return indir(&n);
}

struct bytestring
bsconcat(NODEPTR list)
{
  struct bytestring r;
  size_t size = 0;
  uint8_t *q = 0;
  int pass;

  for (pass = 0; pass < 2; pass++) {
    NODEPTR n = list, x, e;
    if (pass == 1) {
      r = mk_ro_bytestring(size, NULL);
      q = r.bs_array;
    }
    for (;;) {
      n = bsconcat_follow(n);
      if (eq_NODEPTR(n, combNil))
        break;
      NODEPTR tl;
      if (!is_cons_cell(n, &x, &tl))
        FATAL("bsconcat: list not evaluated");
      e = bsconcat_follow(x);
      if (get_XTAG(e) != D_FORPTR)
        FATAL("bsconcat: element not evaluated");
      struct bytestring bs = FORPTR(e)->payload;
      if (pass == 0) {
        size += bs.bs_size;
      } else {
        memcpy(q, bs.bs_array, bs.bs_size);
        q += bs.bs_size;
      }
      n = tl;
    }
  }
  return r;
}

struct bytestring
bsreplicate(size_t size, uint8_t value)
{
  struct bytestring bs = mk_ro_bytestring(size, NULL);
  memset(bs.bs_array, value, size);
  return bs;
}

struct bytestring
bsappend(struct bytestring p, struct bytestring q)
{
  struct bytestring r = mk_ro_bytestring(p.bs_size + q.bs_size, NULL);
  memcpy(r.bs_array, p.bs_array, p.bs_size);
  memcpy((uint8_t *)r.bs_array + p.bs_size, q.bs_array, q.bs_size);
  return r;
}

struct bytestring
bsappenddot(struct bytestring p, struct bytestring q)
{
  struct bytestring r = mk_ro_bytestring(p.bs_size + q.bs_size + 1, NULL);
  memcpy(r.bs_array, p.bs_array, p.bs_size);
  memcpy((uint8_t *)r.bs_array + p.bs_size, ".", 1);
  memcpy((uint8_t *)r.bs_array + p.bs_size + 1, q.bs_array, q.bs_size);
  return r;
}

/*
 * Compare bytestrings.
 */
int
bscompare(struct bytestring bsp, struct bytestring bsq)
{
  if (bsp.bs_array == bsq.bs_array && bsp.bs_size == bsq.bs_size)
    return 0;
  size_t len = bsp.bs_size < bsq.bs_size ? bsp.bs_size : bsq.bs_size;
  if (len) {
    int r = memcmp(bsp.bs_array, bsq.bs_array, len);
    if (r < 0)
      return -1;
    if (r > 0)
      return 1;
  }
  /* Got to the end of the shorter string. */
  /* The shorter string is considered smaller. */
  if (bsp.bs_size < bsq.bs_size)
    return -1;
  if (bsp.bs_size > bsq.bs_size)
    return 1;
  return 0;
}

#if !HAS_ASM
static INLINE bool
bsequal(struct bytestring bsp, struct bytestring bsq)
{
  return bsp.bs_size == bsq.bs_size &&
    (bsp.bs_array == bsq.bs_array || bsp.bs_size == 0 ||
     memcmp(bsp.bs_array, bsq.bs_array, bsp.bs_size) == 0);
}
#endif

void
rnf_rec(struct engine *eng, bits_t *done, NODEPTR n)
{
 top:
  if (test_bit(eng, done, n))
    return;
  set_bit(eng, done, n);
  if (eng->doing_rnf) {
    /* If evaluating n raises an exception or does IO, leave n unevaluated.
     * Returning a partly evaluated node instead (as before) would pass
     * a value of the wrong type to a primitive. */
    NODEPTR *stk = eng->stack_ptr;
    struct handler *ohdl = eng->cur_handler;
    struct jit_frame *ojf = eng->jit_frame_top;
    eng->rnf_jf = ojf;
    if (MHS_SETJMP(eng->rnf_skip)) {
      eng->stack_ptr = stk;
      eng->jit_frame_top = ojf;
      while (eng->cur_handler != ohdl) {
        struct handler *h = eng->cur_handler;
        eng->cur_handler = h->hdl_old;
        FREE(h);
      }
      return;
    }
  }
  n = evali(eng, n);
  if (is_COMPACT2(n)) {
    PUSH(compact2_e1(n));       /* protect from GC */
    rnf_rec(eng, done, compact2_e0(n));
    n = POPTOP();
    goto top;
  }
  if (get_XTAG(n) == X_AP) {
    PUSH(ARG(n));               /* protect from GC */
    rnf_rec(eng, done, FUN(n));
    n = POPTOP();
    goto top;
  }
}

void
rnf(struct engine *eng, value_t noerr, NODEPTR n)
{
  if (eng->doing_rnf)
    ERR("recursive rnf()");
  /* Mark visited nodes to avoid getting stuck in loops. */
  struct rnf_state rs;
  rs.rs_done = mcalloc(eng->free_map_nwords, sizeof(bits_t));
  rs.rs_hdl = eng->cur_handler;
  rs.rs_old = eng->cur_rnf;
  eng->cur_rnf = &rs;
  eng->doing_rnf = (bool)noerr;
  rnf_rec(eng, rs.rs_done, n);
  eng->doing_rnf = false;
  eng->cur_rnf = rs.rs_old;
  FREE_SZ(rs.rs_done, eng->free_map_nwords * sizeof(bits_t));
}

#if EXTRASANITY || WANT_EXTRACT
/* The number of arguments the virtual node h (the head of a spine: a
 * combinator, primitive, case, or constructor) needs before it reduces, or -1
 * if it never reduces (a constructor).  For the combinators that also reduce
 * with fewer arguments (e.g., B' x y = B (x y)) it is the smaller number. */
static INLINE int
arity_virt(struct engine *eng, NODEPTR h)
{
  enum node_tag t = get_VIRT_TAG(h);
  switch (t) {
  case V_CONSTR:
  case V_LOOKD:
  case V_LOOKS:
    return -1;
  case V_CASED:
    return get_case_arity(eng, h)->m + 1;
  case V_CASES:
    return get_case_arity(eng, h)->m + 2;
  default:
    return tag_arity[t];
  }
}
#endif  /* EXTRASANITY || WANT_EXTRACT */

#if WANT_EXTRACT
#include "extract.c"
#endif  /* WANT_EXTRACT */

#if WANT_JIT
#include "jit.c"
#endif  /* WANT_JIT */

#if WANT_JIT && WANT_SAMPLE
/*
 * The JIT: with +RTS -j the nodes that the sampler finds hot are compiled.
 */
_Static_assert(JX_CUT + 1 == JX_NKINDS, "JX_NKINDS");
#define JIT_WAIT    50          /* samples before a node that had to wait is tried again; each try looks through the stack */

static void
jit_not_compiled(struct engine *eng, const char *why)
{
  int i;
  for (i = 0; i < JIT_MAX_WHY - 1 && eng->jit_whys[i].why && strcmp(eng->jit_whys[i].why, why) != 0; i++)
    ;
  eng->jit_whys[i].why = why;
  eng->jit_whys[i].count++;
  eng->num_jit_failed++;
}

/* The node of the entry just got hot: compile it, and make the node an
 * indirection to the code, so everything that uses the function now uses
 * the code.  This is called from slice_end, i.e., at the start of an
 * evaluation, where a GC is not possible.
 *
 * The node can be on the stack, as a part of a spine that is being unwound,
 * e.g., below the evaluation of the scrutinee of its case.  Then it must
 * still be an application when its argument is fetched, so the running thread
 * is rescheduled, which drops its stack; it is built again from the graph
 * when the thread runs again, as after any yield.  (The other threads have
 * no stack.)  Nothing else keeps a function node and looks into it later:
 * the evaluator and the compiled code have their nodes on the stack over an
 * evaluation, and rnf_rec saves the argument before it evaluates the function.
 *
 * The interpreter loses nothing by a reschedule, but a compiled function
 * that is on the stack starts again from its entry, and what it had done is
 * lost: the iterations of a loop, and the evaluation so far of a thunk that
 * it built.  That is not just time: when the work that is done again makes a
 * new node that gets hot while it is on the stack, it never ends.  So a node
 * that is on the stack is not compiled while a compiled function is too.
 *
 * The code is serialized as compile applied to the original graph, so the
 * descriptor gets a copy of the node, as it was. */
static void
jit_hot(struct engine *eng, struct sample_entry *e)
{
  NODEPTR c = e->node;
  if (!is_AP(FUN(c))) {
    jit_not_compiled(eng, "not a function");
    return;
  }
  if (LABEL(c) < eng->heap_start) {
    /* The GC does not look at the permanent nodes, so they cannot point to the heap. */
    jit_not_compiled(eng, "a permanent node of the runtime");
    return;
  }
  if (JC_MAX_NODES + 1 >= eng->num_free) {
    /* No room for the nodes of a compilation.  Try again at its next sample. */
    e->outer = sample_threshold - 1;
    eng->num_jit_deferred++;
    return;
  }
  counter_t micros = eng->jit_micros;
  NODEPTR root = c;
  bool on_stack = false;
  bool waited = false;
  const char *why = 0;
  NODEPTR res = jit_compile_ex(eng, c, true, JC_MIN_WORK, true, 0, &root, &on_stack, &waited,
                               &why, eng->num_jit_kind);
  eng->jit_hot_micros += eng->jit_micros - micros;
  if (waited) {
    /* Wait until no compiled function is on the stack (or callback returns);
     * the node gets hot again after JIT_WAIT more samples.  (The count can
     * wrap around here; it is only compared for equality.) */
    e->outer = sample_threshold - JIT_WAIT;
    eng->num_jit_waited++;
    return;
  }
  if (res.node_bits == c.node_bits) {
    jit_not_compiled(eng, why ? why : "not a function");
    return;
  }
  NODEPTR orig = new_ap(eng, FUN(root), ARG(root));
  eng->num_jit_done++;
  JIT(res)->jd_orig = orig;
  set_IND(root, res);
  if (on_stack) {
    eng->must_resched = true;
    eng->num_jit_resched++;
  }
}

static void
jit_report(struct engine *eng)
{
  fprintf(stderr, "JIT: %"PRIcounter" hot nodes compiled, %"PRIcounter" of them with a reschedule; %"PRIcounter" not compiled\n",
          eng->num_jit_done, eng->num_jit_resched, eng->num_jit_failed);
  if (eng->num_jit_deferred)
    fprintf(stderr, "  %"PRIcounter" times a compilation was put off for lack of free cells\n", eng->num_jit_deferred);
  if (eng->num_jit_waited)
    fprintf(stderr, "  %"PRIcounter" times a compilation was put off since the node and a compiled function were on the stack\n", eng->num_jit_waited);
  for (int i = 0; i < JIT_MAX_WHY && eng->jit_whys[i].why; i++)
    fprintf(stderr, "  %6"PRIcounter" not compiled: %s\n", eng->jit_whys[i].count, eng->jit_whys[i].why);
  fprintf(stderr, "  %"PRIcounter" functions, %"PRIcounter" bytes of code in %"PRIcounter" bytes of memory\n",
          eng->num_jit_funs, eng->jit_code_bytes, eng->jit_code_alloc);
  fprintf(stderr, "  %.3fs compiling, %.0fus per hot node\n",
          (double)eng->jit_hot_micros / 1e6,
          eng->num_jit_done + eng->num_jit_failed ? (double)eng->jit_hot_micros / (double)(eng->num_jit_done + eng->num_jit_failed) : 0.0);
  if (eng->num_jit_done)
    fprintf(stderr, "  per compiled node: %.1f application nodes, and references to %.1f values, %.1f redexes, %.1f cycles, %.1f cut\n",
            (double)eng->num_jit_kind[JX_COPY] / (double)eng->num_jit_done, (double)eng->num_jit_kind[JX_DATA] / (double)eng->num_jit_done,
            (double)eng->num_jit_kind[JX_REDEX] / (double)eng->num_jit_done, (double)eng->num_jit_kind[JX_CYCLE] / (double)eng->num_jit_done,
            (double)eng->num_jit_kind[JX_CUT] / (double)eng->num_jit_done);
}
#endif  /* WANT_JIT && WANT_SAMPLE */

#if EXTRASANITY
/* Is n in weak head normal form, i.e., would evaluating it do no reduction?
 * It is if it is a value (an Int, a ByteString, ...), a constructor applied to
 * at most its fields, or a partial application.  So count the arguments down
 * the spine, and compare with the arity of the head. */
static INLINE bool
is_whnf(struct engine *eng, NODEPTR n)
{
  int d = 0;                    /* arguments so far */
  for (;;) {
    if (is_VIRT(n)) {
      int a = arity_virt(eng, n);
      return a < 0 || d < a;
    }
    NODEPTR f = FUN(n);
    if (is_AP(f)) {             /* an application */
      d++;
      n = f;
      continue;
    }
    if (f.node_bits > MK_DATA_TAG(D_JIT))
      return true;              /* compact C_0_2 / C_1_2 value */
    switch (get_DATA_TAG(f)) {
    case D_IND:      n = ARG(n); continue;
    case D_IO_CCALL: return d < FFI_IX(GETVALUE(n)).ffi_arity + 1;
    case D_TICK:     return d < 1;
    case D_BADDYN:   return false; /* evaluating it is an error */
    default:         return true;  /* a value */
    }
  }
}

/* A case checks for as many arguments as the arity in primops[].
 * The arity of the other tags is in the node, see arity_virt. */
static void
check_arity(enum node_tag tag, int k)
{
  if (tag <= T_FIRST_REAL_TAG || tag >= T_LAST_TAG || k == tag_arity[tag])
    return;
#if WANT_STDIO
  fprintf(stderr, "arity of %s: CHECK(%d), but primops[] says %d\n", TAGNAME(tag), k, (int)tag_arity[tag]);
#endif
  FATAL("check_arity");
}
#endif  /* EXTRASANITY */

/*
 * The interpreter is split in three functions:
 *  evali       the core: unwinding, combinators, case and constructors, the IO
 *              monad combinators, seq, and Int arithmetic.  It handles most
 *              reductions.
 *  evalprimop  every other primitive; evali calls it for a tag it does not handle.
 *  evalprimret the continuations of the strict primitives that are not on Int,
 *              i.e., what to do when an argument has been evaluated and there is
 *              a BININT64_1 (etc) marker on the stack.
 * evalprimop and evalprimret return the node to continue with, and whether
 * evali should evaluate it (PRIM_TOP, i.e., goto top) or return it as a value
 * (PRIM_RET, i.e., goto ret).
 * WARNING: Keep enum prim_next and struct prim_res layout in sync with
 * eval_asm_defs_<arch>.h (rebuild with `make gen-asm-defs`).
 */
enum prim_next { PRIM_TOP, PRIM_RET };
struct prim_res { NODEPTR n; enum prim_next next; };

/* Macros shared by evali, evalprimop, and evalprimret.  RET, GOTOP, CHECK,
 * and the GOxxx macros are defined separately for evali and for the other two. */
#define HASNARGS(k) (STACK_ABOVE(stk) >= (k))
/* Check that there are at least k arguments, return if not. */
#if EXTRASANITY
#define CHECK(k) do { check_arity(tag, (k)); if (!HASNARGS(k)) RET; } while(0)
#else
#define CHECK(k) do { if (!HASNARGS(k)) RET; } while(0)
#endif
#define SETIND(n, x) set_IND(n, x)
#define GOBOOL(b) do { GOIND(b ? combTrue : combFalse); } while(0)
/* CHKARGN checks that there are at least N arguments.
 * It also
 *  - sets n to the "top" node
 *  - set x, y, ... to the arguments
 *  - pops N stack elements
 * NOTE: No GC is allowed after these, since the stack has been popped.
 */
#define POPARG2 do { POP(2); n = TOP(-1); y = ARG(n); x = ARG(TOP(-2)); } while(0)
#define POPARG3 do { POP(3); n = TOP(-1); z = ARG(n); y = ARG(TOP(-2)); x = ARG(TOP(-3)); } while(0)
#define POPARG4 do { POP(4); n = TOP(-1); w = ARG(n); z = ARG(TOP(-2)); y = ARG(TOP(-3)); x = ARG(TOP(-4)); } while(0)
#define CHKARG0 do { } while(0)
#define CHKARG1 do { CHECK(1); POP(1); n = TOP(-1); x = ARG(n); } while(0)
#define CHKARG2 do { CHECK(2); POPARG2; } while(0)
#define CHKARG3 do { CHECK(3); POPARG3; } while(0)
#define CHKARG4 do { CHECK(4); POPARG4; } while(0)
#define CHKARG5 do { CHECK(5); POP(5); n = TOP(-1); /*v = ARG(n);*/ w = ARG(TOP(-2)); z = ARG(TOP(-3)); y = ARG(TOP(-4)); x = ARG(TOP(-5)); } while(0)
/* Read argument i (0-based) from the unpopped stack, and pop k entries setting n.
 * Use these instead of pre-loading arguments into locals across eval*() or GCCHECK(),
 * because GC may bypass and free a D_IND cell referenced by a stale local NODEPTR. */
#define STKARG(i) ARG(TOP(i))
#define POPN(k)   do { POP(k); n = TOP(-1); } while(0)

/* Alloc a possible GC action, e, between setting x and popping */
#define CHKARGEV1(e)   do { CHECK(1); x = ARG(TOP(0)); e; POP(1); n = TOP(-1); } while(0)

/* Overwrite the (real) node n with a data node */
#define SETINT(n,r)    do { set_DATA_TAG((n), D_INT); SETVALUE((n), (r)); } while(0)
#define SETINT64(n,r)  do { set_DATA_TAG((n), D_INT64); SETINT64VALUE((n), (r)); } while(0)
#define SETDBL(n,d)    do { set_DATA_TAG((n), D_DBL); SETDBLVALUE((n), (d)); } while(0)
#define SETFLT(n,d)    do { set_DATA_TAG((n), D_FLT32); SETFLTVALUE((n), (d)); } while(0)
#define SETPTR(n,r)    do { set_DATA_TAG((n), D_PTR); PTR(n) = (r); } while(0)
#define SETFUNPTR(n,r) do { set_DATA_TAG((n), D_FUNPTR); FUNPTR(n) = (r); } while(0)
#define SETFORPTR(n,r) do { set_DATA_TAG((n), D_FORPTR); FORPTR(n) = (r); } while(0)
#define SETBSTR(n,r)   do { set_DATA_TAG((n), D_FORPTR); FORPTR(n) = (r); FORPTR(n)->finalizer->fptype = FP_BSTR; } while(0)
#define OPINT1(e)      do { CHECK(1); xi = evalint(eng, ARG(TOP(0)));                            e; POP(1); n = TOP(-1); } while(0);
#define OPPTR2(e)      do { CHECK(2); xp = evalptr(eng, ARG(TOP(0))); yp = evalptr(eng, ARG(TOP(1))); e; POP(2); n = TOP(-1); } while(0);
#define CMPP(op)       do { OPPTR2(r = xp op yp); GOIND(r ? combTrue : combFalse); } while(0)


/* Control macros for evalprimop and evalprimret */
#define RET do { return (struct prim_res){ n, PRIM_RET }; } while(0)
#define GOTOP(x) do { return (struct prim_res){ (x), PRIM_TOP }; } while(0)
#define GOIND(x) do { NODEPTR _x = (x); SETIND(n, _x); GOTOP(_x); } while(0)
#define GOAP(f,a) do { FUN(n) = (f); ARG(n) = (a); GOTOP(n); } while(0)
#define GOAP2(f,a,b) do { FUN(n) = new_ap(eng, (f), (a)); ARG(n) = (b); GOTOP(n); } while(0)
#define GOPAIR(a) do { FUN(n) = new_ap(eng, combP, (a)); GOTOP(n); } while(0)
#define GOPAIRUNIT do { FUN(n) = eng->combPUnit; GOTOP(n); } while(0)

#if WANT_ENGINES
static engine_id_t start_new_engine(struct engine *creator, value_t heap_sz, value_t stack_sz,
                                    NODEPTR args_list, int argc, struct bytestring code_bs);
#endif

#if WANT_GMP || WANT_IMATH
void
free_mpz(void *p)
{
  /*  printf("free_mpz %p\n", p);*/
  mpz_clear(p);                 /* free any extra storage */
  FREE(p);                      /* and free the mpz itself */
}

static INLINE struct forptr *
new_mpz_raw(struct engine *eng, mpz_ptr p)
{
  struct forptr *fp = mkForPtrP(eng, p);
  fp->finalizer->final = (HsFunPtr)free_mpz;
  fp->finalizer->fptype = FP_MPZ;
  return fp;
}

/* Allocate and initialize a GMP/IMath integer (to 0) */
struct forptr *
new_mpz(struct engine *eng)
{
  mpz_ptr p = mmalloc(sizeof(*p));
  mpz_init(p);
  return new_mpz_raw(eng, p);
}

intptr_t
mpz_get_si_(mpz_t op)
{
  uintptr_t r = mpz_get_ui(op);
  if (mpz_sgn(op) < 0) {
    r = -r;
  }
  return (intptr_t)r;
}

#if WANT_INT64 && (WORD_SIZE < 64 || LONG_MAX < INT64_MAX)
/* GMP lacks 64 bit support on 32 bit platforms, and where long is 32 bits (LLP64) */
void
mpz_init_set_ui64(mpz_t rop, uint64_t op)
{
  mpz_init_set_ui(rop, op >> 32);
  mpz_mul_2exp(rop, rop, 32);
  mpz_add_ui(rop, rop, op & 0xffffffff);
}
void
mpz_init_set_si64(mpz_t rop, int64_t op)
{
  if (op >= 0) {
    mpz_init_set_ui64(rop, (uint64_t)op);
  } else {
    mpz_init_set_ui64(rop, -(uint64_t)op);
    mpz_neg(rop, rop);
  }
}
int64_t
mpz_get_si64(mpz_t op)
{
  mpz_t t;
  mpz_init_set(t, op);
  mpz_tdiv_q_2exp(t, t, 32);
  uint64_t hi = mpz_get_ui(t);
  uint64_t lo = mpz_get_ui(op);
  mpz_clear(t);
  uint64_t r = (hi << 32) | lo;
  if (mpz_sgn(op) < 0) {
    r = -r;
  }
  return r;
}
#endif  /* WANT_INT64 && (WORD_SIZE < 64 || LONG_MAX < INT64_MAX) */
#if WORD_SIZE == 64 && LONG_MAX >= INT64_MAX
#define mpz_init_set_ui64 mpz_init_set_ui
#define mpz_init_set_si64 mpz_init_set_si
#define mpz_get_si64 mpz_get_si_
#endif

#if WANT_INT64 || WANT_FLOAT64 || WANT_FLOAT32 || (WORD_SIZE == 64 && LONG_MAX < INT64_MAX)
static struct forptr *
new_mpz_ui64(struct engine *eng, uint64_t u)
{
  mpz_ptr p = mmalloc(sizeof(*p));
#if WORD_SIZE == 64 && LONG_MAX >= INT64_MAX
  mpz_init_set_ui(p, u);
#else
  mpz_init_set_ui(p, (unsigned long)(u >> 32));
  mpz_mul_2exp(p, p, 32);
  mpz_add_ui(p, p, (unsigned long)(u & 0xffffffffULL));
#endif
  return new_mpz_raw(eng, p);
}
#endif

#if WANT_INT64 || (WORD_SIZE == 64 && LONG_MAX < INT64_MAX)
static struct forptr *
new_mpz_si64(struct engine *eng, int64_t s)
{
  mpz_ptr p = mmalloc(sizeof(*p));
#if WORD_SIZE == 64 && LONG_MAX >= INT64_MAX
  mpz_init_set_si(p, s);
#else
  if (s >= 0) {
    mpz_init_set_ui(p, (unsigned long)((uint64_t)s >> 32));
    mpz_mul_2exp(p, p, 32);
    mpz_add_ui(p, p, (unsigned long)((uint64_t)s & 0xffffffffULL));
  } else {
    uint64_t mag = -(uint64_t)s;
    mpz_init_set_ui(p, (unsigned long)(mag >> 32));
    mpz_mul_2exp(p, p, 32);
    mpz_add_ui(p, p, (unsigned long)(mag & 0xffffffffULL));
    mpz_neg(p, p);
  }
#endif
  return new_mpz_raw(eng, p);
}
#endif

static struct forptr *
new_mpz_si(struct engine *eng, value_t s)
{
#if WORD_SIZE == 64 && LONG_MAX < INT64_MAX
  return new_mpz_si64(eng, (int64_t)s);
#else
  mpz_ptr p = mmalloc(sizeof(*p));
  mpz_init_set_si(p, (long)s);
  return new_mpz_raw(eng, p);
#endif
}

static struct forptr *
new_mpz_ui(struct engine *eng, uvalue_t u)
{
#if WORD_SIZE == 64 && LONG_MAX < INT64_MAX
  return new_mpz_ui64(eng, (uint64_t)u);
#else
  mpz_ptr p = mmalloc(sizeof(*p));
  mpz_init_set_ui(p, (unsigned long)u);
  return new_mpz_raw(eng, p);
#endif
}

static value_t
mpz_get_value(mpz_ptr a)
{
#if WANT_INT64 && WORD_SIZE == 64 && LONG_MAX < INT64_MAX
  return (value_t)mpz_get_si64(a);
#else
  return (value_t)mpz_get_si_(a);
#endif
}

static value_t
mpz_popcount_signed(mpz_ptr a)
{
  if (mpz_sgn(a) < 0) {
    mpz_t neg_a;
    mpz_init(neg_a);
    mpz_neg(neg_a, a);
    value_t r = -(value_t)mpz_popcount(neg_a);
    mpz_clear(neg_a);
    return r;
  }
  return (value_t)mpz_popcount(a);
}

#if WANT_FLOAT64 || WANT_FLOAT32
static INLINE double
ieee_inf(void)
{
  uint64_t bits = 0x7ff0000000000000ULL;
  double d;
  memcpy(&d, &bits, sizeof(d));
  return d;
}

/* Exact scaling d * 2^shift for positive normal double d (with 1 <= shift <= 971). */
static INLINE double
ieee_scale_pow2(double d, int shift)
{
  uint64_t bits;
  memcpy(&bits, &d, sizeof(bits));
  int exp = (int)((bits >> 52) & 0x7ff) + shift;
  if (exp >= 0x7ff)
    return ieee_inf();
  bits = (bits & 0x800fffffffffffffULL) | ((uint64_t)exp << 52);
  memcpy(&d, &bits, sizeof(d));
  return d;
}

/* GMP's mpz_get_d truncates toward zero and imath's (float)mpz_get_d
 * double-rounds via double; round directly to nearest-even per IEEE-754. */
static double
mpz_get_ieee(mpz_srcptr x, int prec, int max_bits)
{
  int sgn = mpz_sgn(x);
  if (sgn == 0)
    return 0.0;
  size_t bits = mpz_sizeinbase(x, 2);
  if (bits <= (size_t)prec)
    return mpz_get_d(x);
  if (bits > (size_t)max_bits)
    return sgn < 0 ? -ieee_inf() : ieee_inf();
  mp_bitcnt_t shift = bits - (size_t)prec;
  mpz_t q;
  mpz_init_set(q, x);
  if (sgn < 0)
    mpz_neg(q, q);
  int half = mpz_tstbit(q, shift - 1);
  int sticky = (shift > 1) && (mpz_scan1(q, 0) < shift - 1);
  mpz_tdiv_q_2exp(q, q, shift);
  int odd = mpz_tstbit(q, 0);
  double d = mpz_get_d(q);  /* exact: q has prec <= 53 bits */
  mpz_clear(q);
  if (half && (sticky || odd))
    d += 1.0;               /* exact: 2^(prec-1) <= d <= 2^prec */
  d = ieee_scale_pow2(d, (int)shift);
  return sgn < 0 ? -d : d;
}
#endif

#if WANT_FLOAT64
static flt64_t
mpz_get_flt64(mpz_ptr a)
{
  return mpz_get_ieee(a, 53, 1024);
}
#endif  /* WANT_FLOAT64 */

#if WANT_FLOAT32
static flt32_t
mpz_get_flt32(mpz_ptr a)
{
  return (flt32_t)mpz_get_ieee(a, 24, 128);
}
#endif  /* WANT_FLOAT32 */

#if WANT_FLOAT64 || WANT_FLOAT32
/* Exact truncation of a finite IEEE-754 double toward zero to an Integer. */
static struct forptr *
new_mpz_d(struct engine *eng, double d)
{
  uint64_t bits;
  memcpy(&bits, &d, sizeof(bits));
  int neg = (int)(bits >> 63);
  int exp = (int)((bits >> 52) & 0x7ff);
  if (exp == 0x7ff)
    raise_rts(eng, exn_overflow);
  if (exp < 1023)
    return new_mpz(eng);        /* |d| < 1.0 -> 0 */
  uint64_t mant = (bits & 0x000fffffffffffffULL) | 0x0010000000000000ULL;
  int shift = exp - 1023 - 52;
  if (shift < 0) {
    mant >>= -shift;
    shift = 0;
  }
  struct forptr *fp = new_mpz_ui64(eng, mant);
  mpz_ptr p = fp->payload.bs_array;
  if (shift > 0)
    mpz_mul_2exp(p, p, (mp_bitcnt_t)shift);
  if (neg)
    mpz_neg(p, p);
  return fp;
}
#endif  /* WANT_FLOAT64 || WANT_FLOAT32 */
#endif  /* WANT_GMP || WANT_IMATH */

#if WANT_FLOAT64 || WANT_FLOAT32
/* Exact truncation of a finite IEEE-754 double toward zero, wrapped mod 2^64
 * to match mpz_get_si64(new_mpz_d(eng, d)) without UB or Integer allocation.
 * Raises exn_overflow on NaN and +/-Inf. */
static INLINE int64_t
double_to_int64_exact(struct engine *eng, double d)
{
  if (UNLIKELY(!(d >= -9223372036854775808.0 && d < 9223372036854775808.0))) {
    uint64_t bits;
    memcpy(&bits, &d, sizeof(bits));
    int neg = (int)(bits >> 63);
    int exp = (int)((bits >> 52) & 0x7ff);
    if (exp == 0x7ff)
      raise_rts(eng, exn_overflow);
    uint64_t mant = (bits & 0x000fffffffffffffULL) | 0x0010000000000000ULL;
    int shift = exp - 1023 - 52;
    uint64_t u = (shift >= 64 || shift < 0) ? 0 : (mant << shift);
    return (int64_t)(neg ? -u : u);
  }
  return (int64_t)d;
}
#endif  /* WANT_FLOAT64 || WANT_FLOAT32 */

#if WANT_FLOAT64
static INLINE flt64_t mhs_dtrunc(flt64_t x) {
#if WANT_MATH
  return trunc(x);
#else
  if (!(x > -4503599627370496.0 && x < 4503599627370496.0))
    return x;
  int64_t n = (int64_t)x;
  return n == 0 ? x * 0.0 : (flt64_t)n;
#endif
}
static INLINE flt64_t mhs_dfloor(flt64_t x) {
#if WANT_MATH
  return floor(x);
#else
  if (!(x > -4503599627370496.0 && x < 4503599627370496.0))
    return x;
  int64_t n = (int64_t)x;
  if ((flt64_t)n > x) n--;
  return n == 0 ? x * 0.0 : (flt64_t)n;
#endif
}
static INLINE flt64_t mhs_dceil(flt64_t x) {
#if WANT_MATH
  return ceil(x);
#else
  if (!(x > -4503599627370496.0 && x < 4503599627370496.0))
    return x;
  int64_t n = (int64_t)x;
  if (x > (flt64_t)n) n++;
  return n == 0 ? x * 0.0 : (flt64_t)n;
#endif
}
static INLINE flt64_t mhs_drint(flt64_t x) {
#if WANT_MATH
  return rint(x);
#else
  if (!(x > -4503599627370496.0 && x < 4503599627370496.0))
    return x;
  int64_t n = (int64_t)x;
  flt64_t r = x - (flt64_t)n;
  if (r > 0.5 || (r == 0.5 && (n & 1))) n++;
  else if (r < -0.5 || (r == -0.5 && (n & 1))) n--;
  return n == 0 ? x * 0.0 : (flt64_t)n;
#endif
}
#endif  /* WANT_FLOAT64 */

#if WANT_FLOAT32
static INLINE flt32_t mhs_ftrunc(flt32_t x) {
#if WANT_MATH
  return truncf(x);
#else
  if (!(x > -8388608.0f && x < 8388608.0f))
    return x;
  int32_t n = (int32_t)x;
  return n == 0 ? x * 0.0f : (flt32_t)n;
#endif
}
static INLINE flt32_t mhs_ffloor(flt32_t x) {
#if WANT_MATH
  return floorf(x);
#else
  if (!(x > -8388608.0f && x < 8388608.0f))
    return x;
  int32_t n = (int32_t)x;
  if ((flt32_t)n > x) n--;
  return n == 0 ? x * 0.0f : (flt32_t)n;
#endif
}
static INLINE flt32_t mhs_fceil(flt32_t x) {
#if WANT_MATH
  return ceilf(x);
#else
  if (!(x > -8388608.0f && x < 8388608.0f))
    return x;
  int32_t n = (int32_t)x;
  if (x > (flt32_t)n) n++;
  return n == 0 ? x * 0.0f : (flt32_t)n;
#endif
}
static INLINE flt32_t mhs_frint(flt32_t x) {
#if WANT_MATH
  return rintf(x);
#else
  if (!(x > -8388608.0f && x < 8388608.0f))
    return x;
  int32_t n = (int32_t)x;
  flt32_t r = x - (flt32_t)n;
  if (r > 0.5f || (r == 0.5f && (n & 1))) n++;
  else if (r < -0.5f || (r == -0.5f && (n & 1))) n--;
  return n == 0 ? x * 0.0f : (flt32_t)n;
#endif
}
#endif  /* WANT_FLOAT32 */

/* Reduce the primitive tag, which is at the head of the spine (n).
 * stk is the stack base of the calling evali. */
ASM_EXTERN NOINLINE struct prim_res
evalprimop(struct engine *eng, NODEPTR n, enum node_tag tag, NODEPTR *stk)
{
  NODEPTR x, y, z, w;
  value_t xi, yi;
  struct forptr *xfp;
  struct ioarray *arr;
#if WANT_STDIO
  void *bfile;
  int hdr;
#endif  /* WANT_STDIO */

  switch (tag) {

#if WANT_FLOAT32
#if !HAS_ASM  /* else done in eval_asm.S */
  case T_FADD:
  case T_FSUB:
  case T_FMUL:
  case T_FDIV:
  case T_FEQ:
  case T_FNE:
  case T_FLT:
  case T_FLE:
  case T_FGT:
  case T_FGE:
    CHECK(2);
    n = ARG(TOP(1));
    PUSH(combBINFLT2);
    GOTOP(n);
  case T_FNEG:
    CHECK(1);
    n = ARG(TOP(0));
    PUSH(combUNFLT1);
    GOTOP(n);
#endif  /* !HAS_ASM */

  case T_I64TOF:
    {
#if WANT_INT64
    CHECK(1);
    flt32_t rf = (flt32_t)evalint64(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETFLT(n, rf);
    RET;
#else
    ERR("No Int64");
#endif
    }

#if WANT_INT64
  case T_U64TOF:
    {
    CHECK(1);
    flt32_t rf = (flt32_t)(uint64_t)evalint64(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETFLT(n, rf);
    RET;
    }

  case T_FTOI64:
    {
    CHECK(1);
    int64_t i = double_to_int64_exact(eng, (double)evalflt(eng, ARG(TOP(0))));
    POP(1);
    n = TOP(-1);
    SETINT64(n, i);
    RET;
    }
#endif

  case T_ITOF:
    {
    CHECK(1);
    flt32_t rf = (flt32_t)evalint(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETFLT(n, rf);
    RET;
    }

  case T_UTOF:
    {
    CHECK(1);
    flt32_t rf = (flt32_t)(uvalue_t)evalint(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETFLT(n, rf);
    RET;
    }

  case T_FTOI:
    {
    CHECK(1);
    value_t i = (value_t)(uvalue_t)(uint64_t)double_to_int64_exact(eng, (double)evalflt(eng, ARG(TOP(0))));
    POP(1);
    n = TOP(-1);
    SETINT(n, i);
    RET;
    }

  case T_FTRUNC:
  case T_FFLOOR:
  case T_FCEIL:
  case T_FRINT:
    {
    CHECK(1);
    flt32_t xf = evalflt(eng, ARG(TOP(0)));
    flt32_t rf = tag == T_FTRUNC ? mhs_ftrunc(xf) :
                 tag == T_FFLOOR ? mhs_ffloor(xf) :
                 tag == T_FCEIL  ? mhs_fceil(xf)  : mhs_frint(xf);
    POP(1);
    n = TOP(-1);
    SETFLT(n, rf);
    RET;
    }

#endif  /* WANT_FLOAT32 */

#if WANT_FLOAT64 && WANT_FLOAT32
  case T_DTOF:
    {
    CHECK(1);
    float xf = (float)evaldbl(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETFLT(n, xf);
    RET;
    }
  case T_FTOD:
    {
    CHECK(1);
    double xd = (double)evalflt(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETDBL(n, xd);
    RET;
    }
#endif  /* WANT_FLOAT64 && WANT_FLOAT32 */

#if WANT_FLOAT64
#if !HAS_ASM  /* else done in eval_asm.S */
  case T_DADD:
  case T_DSUB:
  case T_DMUL:
  case T_DDIV:
  case T_DEQ:
  case T_DNE:
  case T_DLT:
  case T_DLE:
  case T_DGT:
  case T_DGE:
    CHECK(2);
    n = ARG(TOP(1));
    PUSH(combBINDBL2);
    GOTOP(n);
  case T_DNEG:
    CHECK(1);
    n = ARG(TOP(0));
    PUSH(combUNDBL1);
    GOTOP(n);
#endif  /* !HAS_ASM */

#if WANT_INT64
  case T_I64TOD:
    {
    CHECK(1);
    flt64_t rd = (flt64_t)evalint64(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETDBL(n, rd);
    RET;
    }

  case T_U64TOD:
    {
    CHECK(1);
    flt64_t rd = (flt64_t)(uint64_t)evalint64(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETDBL(n, rd);
    RET;
    }

  case T_DTOI64:
    {
    CHECK(1);
    int64_t i = double_to_int64_exact(eng, evaldbl(eng, ARG(TOP(0))));
    POP(1);
    n = TOP(-1);
    SETINT64(n, i);
    RET;
    }
#endif

  case T_ITOD:
    {
    CHECK(1);
    flt64_t rd = (flt64_t)evalint(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETDBL(n, rd);
    RET;
    }

  case T_UTOD:
    {
    CHECK(1);
    flt64_t rd = (flt64_t)(uvalue_t)evalint(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETDBL(n, rd);
    RET;
    }

  case T_DTOI:
    {
    CHECK(1);
    value_t i = (value_t)(uvalue_t)(uint64_t)double_to_int64_exact(eng, evaldbl(eng, ARG(TOP(0))));
    POP(1);
    n = TOP(-1);
    SETINT(n, i);
    RET;
    }

  case T_DTRUNC:
  case T_DFLOOR:
  case T_DCEIL:
  case T_DRINT:
    {
    CHECK(1);
    flt64_t xd = evaldbl(eng, ARG(TOP(0)));
    flt64_t rd = tag == T_DTRUNC ? mhs_dtrunc(xd) :
                 tag == T_DFLOOR ? mhs_dfloor(xd) :
                 tag == T_DCEIL  ? mhs_dceil(xd)  : mhs_drint(xd);
    POP(1);
    n = TOP(-1);
    SETDBL(n, rd);
    RET;
    }

#endif  /* WANT_FLOAT64 */

  case T_ISINT:
    CHECK(1);
    x = evali(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETINT(n, get_XTAG(x) == D_INT ? GETVALUE(x) : -1);
    RET;

#if !HAS_ASM  /* else done in eval_asm.S */
  case T_BSAPPEND:
  case T_BSAPPENDDOT:
  case T_BSEQ:
  case T_BSNE:
  case T_BSLT:
  case T_BSLE:
  case T_BSGT:
  case T_BSGE:
  case T_BSCMP:
    CHECK(2);
    n = ARG(TOP(1));
    PUSH(combBINBS2);
    GOTOP(n);
#endif  /* !HAS_ASM */

#if WANT_INT64 && !HAS_ASM
  case T_ADD64:
  case T_SUB64:
  case T_MUL64:
  case T_QUOT64:
  case T_REM64:
  case T_SUBR64:
  case T_UADD64:
  case T_USUB64:
  case T_UMUL64:
  case T_UQUOT64:
  case T_UREM64:
  case T_USUBR64:
  case T_AND64:
  case T_OR64:
  case T_XOR64:
  case T_SHL64:
  case T_SHR64:
  case T_ASHR64:
  case T_EQ64:
  case T_NE64:
  case T_LT64:
  case T_LE64:
  case T_GT64:
  case T_GE64:
  case T_ICMP64:
  case T_ULT64:
  case T_ULE64:
  case T_UGT64:
  case T_UGE64:
  case T_UCMP64:
    CHECK(2);
    /*
    fprintf(stderr, "bin64 op=%s\n", TAGNAME(tag)); fflush(stderr);
    { NODEPTR x = evali(ARG(TOP(1)));
      fprintf(stderr, "x.tag=%s x.val=%lld\n", TAGNAME(get_XTAG(x)), GETINT64VALUE(x)); fflush(stderr);
      NODEPTR y = evali(ARG(TOP(0)));
      fprintf(stderr, "y.tag=%s y.val=%ld\n", TAGNAME(get_XTAG(y)), GETVALUE(y)); fflush(stderr);
    }
    */
    n = ARG(TOP(1));
    if (get_XTAG(n) == D_INT64) {
      //fprintf(stderr, "push combBININT64_1\n"); fflush(stderr);
      n = ARG(TOP(0));
      PUSH(combBININT64_1);
      if (get_XTAG(n) == D_INT64) {
        /* Both arguments are evaluated: the BININT64_1 continuation in
         * evalprimret does the operation. */
        RET;
      }
    } else {
      //fprintf(stderr, "push combBININT64_2\n"); fflush(stderr);
      PUSH(combBININT64_2);
    }
    GOTOP(n);
  case T_NEG64:
  case T_UNEG64:
  case T_INV64:
  case T_POPCOUNT64:
  case T_CLZ64:
  case T_CTZ64:
    CHECK(1);
    n = ARG(TOP(0));
    PUSH(combUNINT64_1);
    GOTOP(n);
#endif  /* WANT_INT64 && !HAS_ASM */

#if (WANT_GMP || WANT_IMATH) && !HAS_ASM
  case T_ZADD:
  case T_ZSUB:
  case T_ZMUL:
  case T_ZSUBR:
  case T_ZQUOT:
  case T_ZREM:
  case T_ZDIV:
  case T_ZMOD:
  case T_ZQUOTREM:
  case T_ZDIVMOD:
  case T_ZGCD:
  case T_ZAND:
  case T_ZOR:
  case T_ZXOR:
  case T_ZEQ:
  case T_ZNE:
  case T_ZLT:
  case T_ZLE:
  case T_ZGT:
  case T_ZGE:
  case T_ZCMP:
  case T_ZSHL:
  case T_ZSHR:
  case T_ZTSTBIT:
    CHECK(2);
    n = ARG(TOP(1));
    PUSH(combBINZ2);
    GOTOP(n);
  case T_ZNEG:
  case T_ZABS:
  case T_ZPOPCOUNT:
  case T_ZLOG2:
  case T_ZTOI:
  case T_ZTOI64:
  case T_ZTOF:
  case T_ZTOD:
    CHECK(1);
    n = ARG(TOP(0));
    PUSH(combUNZ1);
    GOTOP(n);
#endif  /* (WANT_GMP || WANT_IMATH) && !HAS_ASM */

#if WANT_GMP || WANT_IMATH
  case T_ITOZ:
    CHECK(1);
    xi = evalint(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETFORPTR(n, new_mpz_si(eng, xi));
    RET;
  case T_UTOZ:
    CHECK(1);
    xi = evalint(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETFORPTR(n, new_mpz_ui(eng, (uvalue_t)xi));
    RET;
#if WANT_INT64
  case T_I64TOZ:
    {
      CHECK(1);
      int64_t x64 = evalint64(eng, ARG(TOP(0)));
      POP(1);
      n = TOP(-1);
      SETFORPTR(n, new_mpz_si64(eng, x64));
      RET;
    }
  case T_U64TOZ:
    {
      CHECK(1);
      uint64_t u64 = (uint64_t)evalint64(eng, ARG(TOP(0)));
      POP(1);
      n = TOP(-1);
      SETFORPTR(n, new_mpz_ui64(eng, u64));
      RET;
    }
#endif  /* WANT_INT64 */
#if WANT_FLOAT32
  case T_FTOZ:
    {
      CHECK(1);
      double xd = (double)evalflt(eng, ARG(TOP(0)));
      xfp = new_mpz_d(eng, xd);
      POP(1);
      n = TOP(-1);
      SETFORPTR(n, xfp);
      RET;
    }
#endif  /* WANT_FLOAT32 */
#if WANT_FLOAT64
  case T_DTOZ:
    {
      CHECK(1);
      double xd = evaldbl(eng, ARG(TOP(0)));
      xfp = new_mpz_d(eng, xd);
      POP(1);
      n = TOP(-1);
      SETFORPTR(n, xfp);
      RET;
    }
#endif  /* WANT_FLOAT64 */
#endif  /* WANT_GMP || WANT_IMATH */


    /* Convert between different types. */
#define CONV(t, set, get) do { CHECK(1); x = evali(eng, ARG(TOP(0))); n = POPTOP(); set_DATA_TAG(n, t); set(n, get(x)); RET; } while(0)
#if WANT_INT64
  case T_TODBL:    CONV(D_DBL,    SETINT64VALUE, GETINT64VALUE); /* raw int64_t -> double */
  case T_FROMDBL:  CONV(D_INT64,  SETINT64VALUE, GETINT64VALUE); /* raw double -> int64_t */
  case T_ITOI64:   CONV(D_INT64,  SETINT64VALUE, GETVALUE);
  case T_UTOU64:   CONV(D_INT64,  SETINT64VALUE, (uint64_t)(uvalue_t)GETVALUE);
  case T_I64TOI:   CONV(D_INT,    SETVALUE,      GETINT64VALUE);
  case T_U64TOU:   CONV(D_INT,    SETVALUE,      GETINT64VALUE);
#endif  /* WANT_INT64 */
#if WANT_FLOAT32
  case T_TOFLT:    CONV(D_FLT32,  SETINT32VALUE, (uint32_t)GETVALUE);
  case T_FROMFLT:  CONV(D_INT,    SETVALUE,      GETINT32VALUE);
#endif  /* WANT_FLOAT32 */
  case T_TOINT:    CONV(D_INT,    SETVALUE,      GETVALUE);
  case T_TOPTR:    CONV(D_PTR,    SETVALUE,      GETVALUE);
  case T_TOFUNPTR: CONV(D_FUNPTR, SETVALUE,      GETVALUE);
#undef CONV

  case T_FPADD: CHECK(2); xfp = evalforptr(eng, ARG(TOP(0))); yi = evalint(eng, ARG(TOP(1))); POP(2); n = TOP(-1); SETFORPTR(n, addForPtr(xfp, yi)); RET;
  case T_FP2P:
    CHECK(1);
    xfp = evalforptr(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETPTR(n, xfp->payload.bs_array);
    RET;

  case T_FP2BS:
    CHECK(2);
    xfp = evalforptr(eng, ARG(TOP(0)));
    xi = evalint(eng, ARG(TOP(1)));
    POP(2);
    n = TOP(-1);
    xfp->payload.bs_size = xi;
    SETBSTR(n, xfp);
    RET;

  case T_BS2FP:
    CHECK(1);
    xfp = evalbstr(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETFORPTR(n, xfp);
    RET;

  case T_ARR_EQ:
    {
      CHECK(2);
      x = evali(eng, ARG(TOP(0)));
      arr = ARR(x);
      y = evali(eng, ARG(TOP(1)));
      POP(2);
      n = TOP(-1);
      GOBOOL(arr == ARR(y));
    }

  case T_BSHEADUTF8:
    CHECK(1);
    xfp = evalbstr(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETINT(n, headutf8(xfp->payload, (void**)0));
    RET;

  case T_BSTAILUTF8:
    CHECK(1);
    xfp = evalbstr(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    { void *out;
      (void)headutf8(xfp->payload, &out);             /* skip one UTF8 character */
      xi = (char*)out - (char*)xfp->payload.bs_array; /* offset */
      yi = xfp->payload.bs_size - xi;                 /* remaining length */
      SETBSTR(n, bssubstr(xfp, xi, yi));              /* make a substring */
    }
    RET;

    /* Data.Text helpers on one ByteString */
  case T_UTF8LENGTH:
  case T_UTF8TRIMSPACEEND:
  case T_UTF8REVERSE:
  case T_BSISASCII:
    CHECK(1);
    xfp = evalbstr(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    switch (tag) {
    case T_UTF8LENGTH:       SETINT(n, utf8length(xfp->payload)); break;
    case T_UTF8TRIMSPACEEND: SETINT(n, utf8trimspaceend(xfp->payload)); break;
    case T_BSISASCII:        SETINT(n, bsisascii(xfp->payload)); break;
    default:                 SETBSTR(n, mkForPtrFree(eng, utf8reverse(xfp->payload))); break;
    }
    RET;

    /* Data.Text helpers on a ByteString and an Int */
  case T_UTF8OFFSET:
  case T_UTF8OFFSETEND:
  case T_UTF8DECODE:
  case T_UTF8DECODEEND:
  case T_UTF8SKIPSPACE:
  case T_UTF8SKIPNONSPACE:
  case T_BSASCIICASE:
    CHECK(2);
    xfp = evalbstr(eng, ARG(TOP(0)));
    xi = evalint(eng, ARG(TOP(1)));
    POP(2);
    n = TOP(-1);
    switch (tag) {
    case T_UTF8OFFSET:       SETINT(n, utf8offset(xfp->payload, xi)); break;
    case T_UTF8OFFSETEND:    SETINT(n, utf8offsetend(xfp->payload, xi)); break;
    case T_UTF8DECODE:       SETINT(n, utf8decode(xfp->payload, xi)); break;
    case T_UTF8DECODEEND:    SETINT(n, utf8decodeend(xfp->payload, xi)); break;
    case T_UTF8SKIPSPACE:    SETINT(n, utf8skip(xfp->payload, xi, 0)); break;
    case T_UTF8SKIPNONSPACE: SETINT(n, utf8skip(xfp->payload, xi, 1)); break;
    default:                 SETBSTR(n, mkForPtrFree(eng, bsasciicase(xfp->payload, xi))); break;
    }
    RET;

  case T_UTF8OFFSETFROM:
  case T_UTF8OFFSETENDBEFORE:
    CHECK(3);
    {
      value_t xk;
      xfp = evalbstr(eng, ARG(TOP(0)));
      xi = evalint(eng, ARG(TOP(1)));
      xk = evalint(eng, ARG(TOP(2)));
      POP(3);
      n = TOP(-1);
      if (tag == T_UTF8OFFSETFROM)
        SETINT(n, utf8offsetfrom(xfp->payload, xi, xk));
      else
        SETINT(n, utf8offsetendbefore(xfp->payload, xi, xk));
    }
    RET;

  case T_BSFIND:
    CHECK(3);
    {
      struct forptr *pfp = evalbstr(eng, ARG(TOP(0)));
      struct forptr *sfp = evalbstr(eng, ARG(TOP(1)));
      xi = evalint(eng, ARG(TOP(2)));
      POP(3);
      n = TOP(-1);
      SETINT(n, bsfind(pfp->payload, sfp->payload, xi));
    }
    RET;

  case T_BSCONCAT:
    CHECK(1);
    {
      struct bytestring rb = bsconcat(ARG(TOP(0)));   /* evaluates nothing */
      POP(1);
      n = TOP(-1);
      SETBSTR(n, mkForPtrFree(eng, rb));
    }
    RET;

  case T_BSRFIND:
    CHECK(2);
    {
      struct forptr *pfp = evalbstr(eng, ARG(TOP(0)));
      struct forptr *sfp = evalbstr(eng, ARG(TOP(1)));
      POP(2);
      n = TOP(-1);
      SETINT(n, bsrfind(pfp->payload, sfp->payload));
    }
    RET;

  case T_BSFROMUTF8:
    if (eng->doing_rnf) rnf_abort(eng);
    CHECK(1);

    xfp = evalbstr(eng, ARG(TOP(0)));
    GCCHECK(strNodes(xfp->payload.bs_size));
    POP(1);
    n = TOP(-1);
    //printf("T_FROMUTF8 x = %p fp=%p payload.string=%p\n", x, x->uarg.uuforptr, x->uarg.uuforptr->payload.string);
    GOIND(mkStringU(eng, xfp->payload));

  case T_BSUNPACK:
    if (eng->doing_rnf) rnf_abort(eng);
    CHECK(1);
    struct forptr *xfp = evalbstr(eng, ARG(TOP(0)));
    GCCHECK(strNodes(xfp->payload.bs_size));
    POP(1);
    n = TOP(-1);
    GOIND(bsunpack(eng, xfp->payload));

  case T_BSREPLICATE:
    CHECK(2);
    xi = evalint(eng, ARG(TOP(0)));
    yi = evalint(eng, ARG(TOP(1)));
    POP(2);
    n = TOP(-1);
    SETBSTR(n, mkForPtrFree(eng, bsreplicate(xi, yi)));
    RET;

  case T_BSLENGTH:
    CHECK(1);
    xfp = evalbstr(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETINT(n, xfp->payload.bs_size);
    RET;

  case T_BSSUBSTR:
    CHECK(3);
    xfp = evalbstr(eng, ARG(TOP(0)));
    xi = evalint(eng, ARG(TOP(1)));
    yi = evalint(eng, ARG(TOP(2)));
    POP(3);
    n = TOP(-1);
    SETBSTR(n, bssubstr(xfp, xi, yi));
    RET;

  case T_BSINDEX:
    CHECK(2);
    xfp = evalbstr(eng, ARG(TOP(0)));
    xi = evalint(eng, ARG(TOP(1)));
    POP(2);
    n = TOP(-1);
    SETINT(n, ((uint8_t *)xfp->payload.bs_array)[xi]);
    RET;

  case T_BSNEW:
    {
    CHECK(3);
    struct bytestring bs;
    value_t sz = evalint(eng, STKARG(0));
    value_t cap = evalint(eng, STKARG(1));
    if (sz < 0 || cap < sz)
      ERR("BSNEW");
    bs.bs_size = (size_t)sz;
    bs.bs_capacity = (size_t)cap;
    GCCHECK(2);                 /* PAIR + StrNode */
    bs.bs_array = mmalloc(bs.bs_capacity);
    memset(bs.bs_array, 0, bs.bs_size);
    POPN(3);
    GOPAIR(mkStrNode(eng, bs));
    }

  case T_BSFREEZE:
    {
    CHECK(2);
    xfp = evalbstr(eng, STKARG(0));
    GCCHECK(1);                 /* PAIR */
    struct bytestring *bsp = &xfp->payload;
    if (bsp->bs_size != bsp->bs_capacity) {
      bsp->bs_array = mrealloc_sz(bsp->bs_array, bsp->bs_capacity, bsp->bs_size);
      adjforptr(xfp);           /* in case bs_array moved */
    }
    bsp->bs_capacity = 0;        /* mark as immutable */
    x = STKARG(0);
    POPN(2);
    GOPAIR(x);
    }

  case T_BSAPPBYTE:
    CHECK(3);
    xfp = evalbstr(eng, STKARG(0));
    xi = evalint(eng, STKARG(1));
    bsappbyte(xfp, xi);
    POPN(3);
    GOPAIRUNIT;
    
  case T_BSAPPCHAR:
    {
    CHECK(3);
    xfp = evalbstr(eng, STKARG(0));
    uvalue_t c = (uvalue_t)evalint(eng, STKARG(1));
    if (0xdc80 <= c && c <= 0xdcff) {
      /* Using dc80-dcff to roundtrip bad bytes */
      bsappbyte(xfp, c & 0xff);
    } else {
      if (0xd800 <= c && c <= 0xdfff) {
        /* c is a surrogate */
        c = 0xfffd; /* replacement character */
      }
      if (0 < c && c < 0x80) {   /* exclude 0, since this is modified UTF-8 */
        bsappbyte(xfp, c);
      } else if (c < 0x800) {
        /* 0 encodes here, with an over-long representation */
        bsappbyte(xfp, ((c >> 6 )       ) | 0xc0);
        bsappbyte(xfp, ((c      ) & 0x3f) | 0x80);
      } else if (c < 0x10000) {
        bsappbyte(xfp, ((c >> 12)       ) | 0xe0);
        bsappbyte(xfp, ((c >> 6 ) & 0x3f) | 0x80);
        bsappbyte(xfp, ((c      ) & 0x3f) | 0x80);
      } else if (c < 0x110000) {
        bsappbyte(xfp, ((c >> 18)       ) | 0xf0);
        bsappbyte(xfp, ((c >> 12) & 0x3f) | 0x80);
        bsappbyte(xfp, ((c >> 6 ) & 0x3f) | 0x80);
        bsappbyte(xfp, ((c      ) & 0x3f) | 0x80);
      } else {
        ERR("invalid char");
      }
    }
    POPN(3);
    GOPAIRUNIT;
    }

  case T_BSREAD:
    CHECK(3);
    xfp = evalbstr(eng, STKARG(0));
    xi = evalint(eng, STKARG(1));
    GCCHECK(2);                 /* PAIR + Int */
    POPN(3);
    yi = ((uint8_t *)xfp->payload.bs_array)[xi];
    GOPAIR(mkInt(eng, yi));

  case T_BSWRITE:
    CHECK(4);
    xfp = evalbstr(eng, STKARG(0));
    xi = evalint(eng, STKARG(1));
    yi = evalint(eng, STKARG(2));
    POPN(4);
    ((uint8_t *)xfp->payload.bs_array)[xi] = (uint8_t)yi;
    GOPAIRUNIT;

  case T_BS_READ:
    {
      CHECK(4);
      value_t kind = evalint(eng, STKARG(0));
      struct forptr *fp = evalbstr(eng, STKARG(1));
      value_t idx = evalint(eng, STKARG(2));
      size_t esz;
      switch (kind) {
      case BSK_WORD8:  case BSK_INT8:   esz = 1; break;
      case BSK_WORD16: case BSK_INT16:  esz = 2; break;
      case BSK_WORD32: case BSK_INT32:  esz = 4; break;
      case BSK_WORD:                    esz = sizeof(value_t); break;
      case BSK_INT64:                   esz = 8; break;
      case BSK_FLT32:                   esz = 4; break;
      case BSK_DBL:                     esz = 8; break;
      case BSK_PTR:                     esz = sizeof(void *); break;
      case BSK_FUNPTR:                  esz = sizeof(HsFunPtr); break;
      default: ERR("BS.read kind");
      }
      if (idx < 0 || (size_t)idx >= fp->payload.bs_size / esz)
        ERR("BS.read");
      GCCHECK(2);                /* PAIR + boxed result; fp rooted on STKARG(1) */
      uint8_t *p = (uint8_t *)fp->payload.bs_array + (size_t)idx * esz;
      NODEPTR res;
      switch (kind) {
      case BSK_WORD8:  { uint8_t  v; memcpy(&v, p, 1); res = mkInt(eng, (value_t)v); break; }
      case BSK_WORD16: { uint16_t v; memcpy(&v, p, 2); res = mkInt(eng, (value_t)v); break; }
      case BSK_WORD32: { uint32_t v; memcpy(&v, p, 4); res = mkInt(eng, (value_t)(uvalue_t)v); break; }
      case BSK_INT8:   { int8_t   v; memcpy(&v, p, 1); res = mkInt(eng, (value_t)v); break; }
      case BSK_INT16:  { int16_t  v; memcpy(&v, p, 2); res = mkInt(eng, (value_t)v); break; }
      case BSK_INT32:  { int32_t  v; memcpy(&v, p, 4); res = mkInt(eng, (value_t)v); break; }
      case BSK_WORD:   { value_t  v; memcpy(&v, p, sizeof(v)); res = mkInt(eng, v); break; }
#if WANT_INT64
      case BSK_INT64:  { int64_t  v; memcpy(&v, p, 8); res = mkInt64(eng, v); break; }
#endif
#if WANT_FLOAT32
      case BSK_FLT32:  { flt32_t  v; memcpy(&v, p, 4); res = mkFlt32(eng, v); break; }
#endif
#if WANT_FLOAT64
      case BSK_DBL:    { flt64_t  v; memcpy(&v, p, 8); res = mkFlt64(eng, v); break; }
#endif
      case BSK_PTR:    { void    *v; memcpy(&v, p, sizeof(v)); res = mkPtr(eng, v); break; }
      case BSK_FUNPTR: { HsFunPtr v; memcpy(&v, p, sizeof(v)); res = mkFunPtr(eng, v); break; }
      default: ERR("BS.read kind");
      }
      POPN(4);
      GOPAIR(res);
    }

  case T_BS_WRITE:
    {
      CHECK(5);
      value_t kind = evalint(eng, STKARG(0));
      struct forptr *fp = evalbstr(eng, STKARG(1));
      value_t idx = evalint(eng, STKARG(2));
      size_t esz;
      switch (kind) {
      case BSK_WORD8:  case BSK_INT8:   esz = 1; break;
      case BSK_WORD16: case BSK_INT16:  esz = 2; break;
      case BSK_WORD32: case BSK_INT32:  esz = 4; break;
      case BSK_WORD:                    esz = sizeof(value_t); break;
      case BSK_INT64:                   esz = 8; break;
      case BSK_FLT32:                   esz = 4; break;
      case BSK_DBL:                     esz = 8; break;
      case BSK_PTR:                     esz = sizeof(void *); break;
      case BSK_FUNPTR:                  esz = sizeof(HsFunPtr); break;
      default: ERR("BS.write kind");
      }
      if (idx < 0 || (size_t)idx >= fp->payload.bs_size / esz)
        ERR("BS.write");
      /* Evaluate value before computing p; fp stays rooted on STKARG(1). */
      switch (kind) {
      case BSK_WORD8:  { uint8_t  v = (uint8_t)evalint(eng, STKARG(3));  memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx, &v, 1); break; }
      case BSK_WORD16: { uint16_t v = (uint16_t)evalint(eng, STKARG(3)); memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * 2, &v, 2); break; }
      case BSK_WORD32: { uint32_t v = (uint32_t)evalint(eng, STKARG(3)); memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * 4, &v, 4); break; }
      case BSK_INT8:   { int8_t   v = (int8_t)evalint(eng, STKARG(3));   memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx, &v, 1); break; }
      case BSK_INT16:  { int16_t  v = (int16_t)evalint(eng, STKARG(3));  memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * 2, &v, 2); break; }
      case BSK_INT32:  { int32_t  v = (int32_t)evalint(eng, STKARG(3));  memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * 4, &v, 4); break; }
      case BSK_WORD:   { value_t  v = evalint(eng, STKARG(3));           memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * sizeof(v), &v, sizeof(v)); break; }
#if WANT_INT64
      case BSK_INT64:  { int64_t  v = evalint64(eng, STKARG(3));         memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * 8, &v, 8); break; }
#endif
#if WANT_FLOAT32
      case BSK_FLT32:  { flt32_t  v = evalflt(eng, STKARG(3));           memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * 4, &v, 4); break; }
#endif
#if WANT_FLOAT64
      case BSK_DBL:    { flt64_t  v = evaldbl(eng, STKARG(3));           memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * 8, &v, 8); break; }
#endif
      case BSK_PTR:    { void    *v = evalptr(eng, STKARG(3));           memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * sizeof(v), &v, sizeof(v)); break; }
      case BSK_FUNPTR: { HsFunPtr v = evalfunptr(eng, STKARG(3));        memcpy((uint8_t *)fp->payload.bs_array + (size_t)idx * sizeof(v), &v, sizeof(v)); break; }
      default: ERR("BS.write kind");
      }
      POPN(5);
      GOPAIRUNIT;
    }

  case T_RAISE:
    CHKARG1;
    raise_exn(eng, x);               /* never returns */

  case T_SPNEW:
    GCCHECK(2);                 /* PAIR + Int */
    CHKARG2;
    xi = new_stableptr(eng, x);
    GOPAIR(mkInt(eng, xi));
  case T_SPDEREF:
    CHECK(2);
    xi = evalint(eng, STKARG(0));
    GCCHECK(1);                 /* PAIR */
    POPN(2);
    GOPAIR(deref_stableptr(eng, xi));
  case T_SPFREE:
    CHECK(2);
    xi = evalint(eng, STKARG(0));
    free_stableptr(eng, xi);
    POPN(2);
    GOPAIRUNIT;

  case T_WKNEW:
    GCCHECK(2);                 /* PAIR + weak */
    CHKARG3;
    GOPAIR(new_weak_ptr(eng, x, y, NIL_NODEPTR));
  case T_WKNEWFIN:
    GCCHECK(3);                 /* PAIR + weak + finalizer */
    CHKARG4;
    GOPAIR(new_weak_ptr(eng, x, y, z));
  case T_WKDEREF:
    CHECK(2);
    {
      struct weak_ptr *wp = evalweak(eng, STKARG(0));
      GCCHECK(2);               /* Just + PAIR */
      x = deref_weak_ptr(eng, wp);
      POPN(2);
      GOPAIR(x);
    }
  case T_WKFINAL:
    {
      CHECK(2);
      struct weak_ptr *wp = evalweak(eng, STKARG(0));
      NODEPTR final = wp->finalize;
      wp->value = NIL_NODEPTR;
      wp->key = NIL_NODEPTR;
      wp->finalize = NIL_NODEPTR;
      POPN(2);
      if (is_NIL(final))
        GOPAIRUNIT;
      /* Tail-evaluate finalizer directly (no nested evali) so preemption/JIT/MVar
       * cannot discard the rest of the finalizer. */
      GOIND(final);
    }


  case T_RNF:
    if (eng->doing_rnf) rnf_abort(eng);
    CHECK(2);
    xi = evalint(eng, STKARG(0));
    rnf(eng, xi, STKARG(1)); POPN(2); GOIND(combUnit);

  case T_IO_PERFORMIO:
    if (eng->doing_rnf) rnf_abort(eng);
    GCCHECK(2);
    CHKARG1;
    /* Conjure up a new world and evaluate the io with that world, finally selecting the result */
    /* PERFORMIO io  -->  io World K */
#if 1
    GOAP2(x, eng->combWorld, combK);
#else
    {
      /* Don't count performio reductions. */
      /* Useful when Debug.Trace.trace should have zero cost */
      NODEPTR p1 = new_ap(eng, x, eng->combWorld);
      NODEPTR p2 = new_ap(eng, p1, combK);
      counter_t s = eng->glob_slice;
      eng->glob_slice = 1000000000;
      NODEPTR p3 = evali(eng, p2);
      eng->glob_slice = s;
      GOIND(p3);
    }
#endif

  case T_IO_ATOMIC:
    /* Perform an IO action "atomically".
     * It's not really atomic, but 10 uninterrupted slices.
     * This is good enough for atomicModifyIORef. */
    {
      CHECK(2);                      /* arg0=action, arg1=world */
      GCCHECK(2);
      NODEPTR p1 = new_ap(eng, STKARG(0), STKARG(1));
      NODEPTR p2 = new_ap(eng, p1, combK);
      eng->glob_slice += slice * 10;      /* give the current thread 10 extra slices
                                      * (Note: not undone if evali raises a caught exception) */
      NODEPTR p3 = evali(eng, p2);        /* this evaluation is guaranteed at least 10 uninterrupted slices */
      eng->glob_slice -= slice * 10;      /* and take them away again */
      GCCHECKSAVE(p3, 2);
      POPN(2);
      GOPAIR(p3);
    }
    break;
  case T_IO_LAZYBINDST:
    /* Lazy bind, used for the lazy ST monad.
     * DO NOT USE FOR IO, because effects are not guaranteed to happen.
     *   (x `lazyBind` y) z = let w = x z in y (fst w) (snd w)
     */
    GCCHECK(4);
    CHKARG3;
    w = new_ap(eng, x, z);
    GOAP2(y, new_ap(eng, eng->combPFst, w), new_ap(eng, eng->combPSnd, w));
  case T_IO_LAZYBIND:
    /* Lazy bind, used for unsafeInterleaveIO.
     *   (x `lazyBind` y) z = let w = x z in y (fst w) (snd w)
     * since the actual state token doesn't matter we use the more efficient
     *   (x `lazyBind` y) z = let w = x z in y (fst w) z
     */
    GCCHECK(4);
    CHKARG3;
    w = new_ap(eng, x, z);
    GOAP2(y, new_ap(eng, eng->combPFst, w), z);
  case T_IO_STRICT:
    /* Force the world argument before executing the IO.
     * IO.strict io World = seq World (io World)
     */
    CHECK(2);
    (void)evali(eng, STKARG(1));     /* evaluate the world */
    x = STKARG(0);
    y = STKARG(1);
    POPN(2);
    GOAP(x, y);                 /* and run IO computation */
#if WANT_STDIO
  case T_IO_PP:
    CHKARG2;
    pp(eng, stderr, x);
    GOPAIRUNIT;

  case T_NODEADDR:
    /* The NODEPTR of the argument, which is not evaluated, as an Int. */
    CHECK(1);
    x = ARG(TOP(0));
    n = POPTOP();
    SETINT(n, (value_t)x.node_bits);
    RET;

  case T_IO_RTSINFO:
    GCCHECK(2);
    CHKARG1;                    /* x = ST */
    GOPAIR(mkPtr(eng, &eng->rts_info));
  case T_IO_PRINT:
    hdr = false;
    goto ser;
  case T_IO_SERIALIZE:
    hdr = true;
  ser:
#if 0
    gc(eng);                     /* DUBIOUS: do a GC to get possible GC reductions */
#endif
    CHECK(3);
    bfile = (struct BFILE*)evalptr(eng, STKARG(0));
    printb(eng, bfile, evali(eng, STKARG(1)), hdr);
    putb('\n', bfile);
    POPN(3);
    GOPAIRUNIT;
  case T_IO_DESERIALIZE:
    CHECK(2);
    bfile = (struct BFILE*)evalptr(eng, STKARG(0));
    x = parse_top(eng, bfile, 0);
    if (is_NIL(x))
      raise_rts(eng, exn_deserialize);
    GCCHECKSAVE(x, 1);        /* PAIR */
    POPN(2);
    GOPAIR(x);
#endif
#if WANT_ARGS
  case T_IO_GETARGREF:
    GCCHECK(2);
    CHKARG1;
    x = alloc_node(eng, D_ARR);
    ARR(x) = eng->argarray;
    GOPAIR(x);
#endif
  case D_IO_CCALL:
    {
      int a = (int)GETVALUE(n);   /* function number */
      //printf("  %s\n", FFI_IX(a).ffi_name);
      int arity = FFI_IX(a).ffi_arity;
      CHECK(arity + 1);           /* arity C arguments plus the World token */
      if (eng->doing_rnf) rnf_abort(eng);   /* do not call C from rnf() without errors */
      GCCHECK(1);                 /* room for placeholder */
      funptr_t f = FFI_IX(a).ffi_fun;
      PUSH(mkPtr(eng, 0));             /* placeholder for result, protected from GC */
      int k = f(eng, (int)STACK_INDEX(stk)); /* call FFI function, return number of arguments */
      if (k != arity) {
#if WANT_STDIO
        fprintf(stderr, "ccall arity %s %d!=%d\n", FFI_IX(a).ffi_name, arity, k);
#endif
        FATAL("ccall arity");   /* temporary sanity check */
      }
      GCCHECK(1);                 /* room for pair */
      x = POPTOP();               /* pop actual result */
      POP(arity);                 /* pop the pushed arguments */
      if (eng->stack_ptr >= eng->stack_bot)
        FATAL("CCALL POP");
      n = POPTOP();               /* node to update */
      GOPAIR(x);                  /* and this is the result */
    }

  case T_PACKCSTRING:
    {
      CHECK(2);
      char *cstr = evalptr(eng, STKARG(0));
      GCCHECK(2);                 /* StrNode + PAIR */
      struct bytestring bs = mk_ro_bytestring(strlen(cstr), NULL);
      memcpy(bs.bs_array, cstr, bs.bs_size);
      NODEPTR res = mkStrNode(eng, bs);
      POPN(2);
      GOPAIR(res);
    }
  case T_PACKCSTRINGLEN:
    {
      CHECK(3);
      char *cstr = evalptr(eng, STKARG(0));
      size_t len = evalint(eng, STKARG(1));
      GCCHECK(2);                 /* StrNode + PAIR */
      struct bytestring bs = mk_ro_bytestring(len, NULL);
      memcpy(bs.bs_array, cstr, bs.bs_size);
      NODEPTR res = mkStrNode(eng, bs);
      POPN(3);
      GOPAIR(res);
    }
  case T_BSGRAB:
    {
      CHECK(2);
      char *p = evalptr(eng, STKARG(0));
      GCCHECK(2);                 /* StrNode + PAIR */
      struct bytestring bs = mk_ro_bytestring(strlen(p), p);
      NODEPTR res = mkStrNode(eng, bs);
      POPN(2);
      GOPAIR(res);
    }
  case T_BSGRABLEN:
    {
      CHECK(3);
      char *p = evalptr(eng, STKARG(0));
      size_t len = evalint(eng, STKARG(1));
      GCCHECK(2);                 /* StrNode + PAIR */
      struct bytestring bs = mk_ro_bytestring(len, p);
      NODEPTR res = mkStrNode(eng, bs);
      POPN(3);
      GOPAIR(res);
    }

  case T_ARR_ALLOC:
    {
      CHECK(3);
      value_t sz = evalint(eng, STKARG(0));
      if (sz < 0)
        ERR("ARR_ALLOC");
      GCCHECK(2);               /* before arr_alloc, a GC would free the unreferenced array */
      struct ioarray *arr = arr_alloc(eng, (size_t)sz, STKARG(1));
      NODEPTR res = alloc_node(eng, D_ARR);
      ARR(res) = arr;
      POPN(3);
      GOPAIR(res);
    }
  case T_ARR_COPY:
    {
      CHECK(2);
      NODEPTR a = evali(eng, STKARG(0));
      if (get_XTAG(a) != D_ARR)
        FATAL("T_ARR_COPY tag");
      GCCHECK(2);               /* before arr_copy, a GC would free the unreferenced array */
      struct ioarray *arr = arr_copy(eng, ARR(a));
      NODEPTR res = alloc_node(eng, D_ARR);
      ARR(res) = arr;
      POPN(2);
      GOPAIR(res);
    }
  case T_ARR_SIZE:
    {
      CHECK(2);
      NODEPTR a = evali(eng, STKARG(0));
      if (get_XTAG(a) != D_ARR)
        FATAL("bad ARR tag");
      size_t sz = ARR(a)->size;
      GCCHECK(2);
      NODEPTR res = mkInt(eng, sz);
      POPN(2);
      GOPAIR(res);
    }
  case T_ARR_READ:
    {
      CHECK(3);
      size_t i = evalint(eng, STKARG(1));
      NODEPTR a = evali(eng, STKARG(0));
      if (get_XTAG(a) != D_ARR)
        FATAL("bad ARR tag");
      if (i >= ARR(a)->size)
        ERR("ARR_READ");
      GCCHECK(1);
      NODEPTR res = ARR(a)->array[i];
      POPN(3);
      GOPAIR(res);
    }
  case T_ARR_WRITE:
    {
      CHECK(4);
      size_t i = evalint(eng, STKARG(1));
      NODEPTR a = evali(eng, STKARG(0));
      if (get_XTAG(a) != D_ARR)
        FATAL("bad ARR tag");
      if (i >= ARR(a)->size) {
        ERR("ARR_WRITE");
      }
      ARR(a)->array[i] = STKARG(2);
      POPN(4);
      GOPAIRUNIT;
    }

  case T_ARR_TRUNC:
    {
      CHECK(3);
      value_t vi = evalint(eng, STKARG(1));
      NODEPTR a = evali(eng, STKARG(0));
      if (get_XTAG(a) != D_ARR)
        FATAL("bad ARR tag");
      struct ioarray *aarr = ARR(a);
      if (vi < 0 || (size_t)vi > aarr->size) {
        ERR("ARR_TRUNC");
      }
      size_t i = (size_t)vi;
      if (i < aarr->size) {
        size_t old_sz = offsetof(struct ioarray, array) + aarr->size * sizeof(NODEPTR);
        aarr->size = i;
        if (!aarr->permanent) {
          size_t new_sz = offsetof(struct ioarray, array) + i * sizeof(NODEPTR);
          struct ioarray *naarr = mrealloc_sz(aarr, old_sz, new_sz);
          if (naarr != aarr) {
            ARR(a) = naarr;
            *naarr->prev = naarr;
            if (naarr->next)
              naarr->next->prev = &naarr->next;
          }
        }
      }
      POPN(3);
      GOPAIRUNIT;
    }

  case T_FPNEW:
    {
      CHECK(2);
      //printf("T_FPNEW\n");
      void *xp = evalptr(eng, STKARG(0));
      //printf("T_FPNEW xp=%p\n", xp);
      GCCHECK(2);
      NODEPTR res = alloc_node(eng, D_FORPTR);
      SETFORPTR(res, mkForPtrP(eng, xp));
      POPN(2);
      GOPAIR(res);
    }
  case T_FPFIN:
    {
      CHECK(3);
      //printf("T_FPFIN\n");
      struct forptr *xfp = evalforptr(eng, STKARG(1));
      //printf("T_FPFIN xfp=%p\n", xfp);
      HsFunPtr xp = evalfunptr(eng, STKARG(0));
      //printf("T_FPFIN yp=%p\n", yp);
      if (xp == 0) {
        clear_c_finalizers(xfp->finalizer);
      } else {
        add_c_finalizer(xfp->finalizer, xp, 0, false);
      }
      POPN(3);
      GOPAIRUNIT;
    }
  case T_FPFINENV:
    {
      CHECK(4);
      struct forptr *xfp = evalforptr(eng, STKARG(2));
      void *envp = evalptr(eng, STKARG(1));
      HsFunPtr xp = evalfunptr(eng, STKARG(0));
      if (xp != 0)
        add_c_finalizer(xfp->finalizer, xp, envp, true);
      POPN(4);
      GOPAIRUNIT;
    }
  case T_FPFINALIZE:
    {
      CHECK(2);
      (void)evalforptr(eng, STKARG(0));
      GCCHECK(3);
      NODEPTR fp_node = indir(&STKARG(0));
      struct final *fin = FORPTR(fp_node)->finalizer;
      for (struct weak_ptr *wp = eng->allweaks; wp; wp = wp->next) {
        if (is_NIL(wp->key))
          continue;
        NODEPTR k = indir(&wp->key);
        if (get_XTAG(k) == D_FORPTR && FORPTR(k)->finalizer == fin &&
            !is_NIL(wp->finalize)) {
          NODEPTR final = wp->finalize;
          wp->value = NIL_NODEPTR;
          wp->key = NIL_NODEPTR;
          wp->finalize = NIL_NODEPTR;
          /* Run finalizer directly in the evaluator (no nested evali) and then
           * re-enter T_FPFINALIZE for any remaining Haskell and C finalizers:
           *   final (K (T_FPFINALIZE fp_node))  -->  T_FPFINALIZE fp_node w */
          NODEPTR next = new_ap(eng, mk_TAG(T_FPFINALIZE), fp_node);
          NODEPTR cont = new_ap(eng, combK, next);
          POPN(2);
          GOAP(final, cont);
        }
      }
      run_c_finalizers(fin);
      POPN(2);
      GOPAIRUNIT;
    }
  case T_IO_GC:
    //printf("gc()\n");
    CHECK(2);
    {
      int red = evalint(eng, STKARG(0));
      enum gc_red oldred = eng->want_gc_red;
      eng->want_gc_red = red ? gc_red_always : gc_red_never;
      gc(eng);
      eng->want_gc_red = oldred;
    }
    POPN(2);
    GOPAIRUNIT;

  case T_IO_TOUCH:
    CHECK(2);
    (void)evali(eng, STKARG(0));
    POPN(2);
    GOPAIRUNIT;

  case T_IO_STATS:
    {
    GCCHECK(4);
    CHKARG1;
    NODEPTR res = new_compact2(eng, 0, mkInt(eng, (uvalue_t)NUM_ALLOC), mkInt(eng, (uvalue_t)(eng->num_reductions - eng->glob_slice)));
    GOPAIR(res);
    }

  case T_IO_FORK:
    {
      GCCHECK(3);
      CHKARG2;                /* set x=io, y=ST, n */
      struct mthread *mt = new_thread(eng, new_ap(eng, x, y)); /* copy the world */
      mt->mt_mask = eng->runq.mq_head->mt_mask; /* inherit masking state */
      NODEPTR res = alloc_node(eng, D_THID);
      THR(res) = mt;
      GOPAIR(res);
    }

  case T_IO_THID:
    {
      GCCHECK(2);
      CHKARG1;
      NODEPTR res = alloc_node(eng, D_THID);
      THR(res) = eng->runq.mq_head;            /* head of the run queue is the current thread */
      GOPAIR(res);
    }
  case T_IO_THROWTO:
    {
      CHECK(3);                 /* arg0=thid, arg1=exn, arg2=ST */
      check_thrown(eng, true);       /* check if we have a thrown exception */
      struct mthread *mt = evalthid(eng, STKARG(0));
      throwto(eng, mt, STKARG(1));
      POPN(3);
      GOPAIRUNIT;
    }
  case T_IO_YIELD:
    CHECK(1);
#if WANT_THREADS
    ffi_drop(eng->runq.mq_head);
#endif
    FUN(TOP(0)) = eng->combPUnit;    /* update before yield() in case it reschedules */
    yield(eng);
    POPN(1);
    GOTOP(n);

  case T_IO_NEWMVAR:
    {
      GCCHECK(2);
      CHKARG1;
      struct mvar *mv = new_mvar(eng);
      NODEPTR res = alloc_node(eng, D_MVAR);
      MVAR(res) = mv;
      GOPAIR(res);
    }
  case T_IO_TAKEMVAR:
    {
      CHECK(2);              /* arg0=mvar, arg1=ST */
      struct mthread *me = eng->runq.mq_head;
      NODEPTR res;
      if (!is_NIL(res = me->mt_mval)) {
        /* Already completed via direct handoff from put_mvar. */
        me->mt_mval = NIL_NODEPTR;
        check_thrown(eng, false); /* deliver async exception only if unmasked */
      } else {
        check_thrown(eng, false); /* blocking path checks check_thrown(true) */
        struct mvar *mv = evalmvar(eng, STKARG(0));
#if WANT_ENGINES
        if (mv == eng->mailbox && is_NIL(mv->mv_data))
          check_mailbox(eng);
#endif
        res = take_mvar(eng, false, mv); /* never returns if it blocks */
      }
      GCCHECKSAVE(res, 1);
      POPN(2);
      GOPAIR(res);
    }
  case T_IO_READMVAR:
    {
      CHECK(2);
      struct mthread *me = eng->runq.mq_head;
      NODEPTR res;
      if (!is_NIL(res = me->mt_mval)) {
        /* Already completed via direct handoff from put_mvar. */
        me->mt_mval = NIL_NODEPTR;
        check_thrown(eng, false); /* deliver async exception only if unmasked */
      } else {
        check_thrown(eng, false); /* blocking path checks check_thrown(true) */
        struct mvar *mv = evalmvar(eng, STKARG(0));
#if WANT_ENGINES
        if (mv == eng->mailbox && is_NIL(mv->mv_data))
          check_mailbox(eng);
#endif
        res = read_mvar(eng, false, mv); /* never returns if it blocks */
      }
      GCCHECKSAVE(res, 1);
      POPN(2);
      GOPAIR(res);
    }
  case T_IO_JSAWAIT:
    /* jsawait kind promise :: IO (Int, r)
     * Wait for a JavaScript Promise (an asynchronous import, see js_await in jsffi.c):
     *   jsawait kind promise st  -->  takeMVar mv st
     * where the JavaScript side fills mv with (err, value) when the Promise settles
     * (mhs_js_settle); Mhs.Wasm.Prim._jsAwaitResult returns the value or throws.
     * Like every IO primitive it does nothing until it gets the state, so the
     * action can be run again (and then waits for the Promise again). */
    {
#if defined(__EMSCRIPTEN__)
      CHECK(3);                 /* arg0 = kind, arg1 = promise, arg2 = ST */
      /* Evaluate the arguments while they are on the stack, one at a time (a GC can
       * free an indirection that only a local variable refers to).  The GCCHECK of
       * js_await covers the MVar node and the application below. */
      int kind = (int)evalint(eng, STKARG(0));
      int prom = (int)(intptr_t)evalforptr(eng, STKARG(1))->payload.bs_array;
      NODEPTR mvn = js_await(eng, kind, prom);
      NODEPTR st = STKARG(2);
      POPN(3);
      GOAP2(combTAKEMVAR, mvn, st);
#else
      ERR("jsawait: JavaScript imports need the emscripten target");
#endif
    }
  case T_IO_PUTMVAR:
    {
      CHECK(3);              /* arg0=mvar, arg1=value, arg2=ST */
      struct mthread *me = eng->runq.mq_head;
      if (me->mt_mvdone) {
        /* Already completed via direct handoff in take_mvar. */
        me->mt_mvdone = false;
        check_thrown(eng, false); /* deliver async exception only if unmasked */
      } else {
        check_thrown(eng, false); /* blocking path checks check_thrown(true) */
        struct mvar *mv = evalmvar(eng, STKARG(0));
        (void)put_mvar(eng, false, mv, STKARG(1)); /* never returns if it blocks */
      }
      POPN(3);
      GOPAIRUNIT;
    }
  case T_IO_TRYTAKEMVAR:
    {
      CHECK(2);
      struct mvar *mv = evalmvar(eng, STKARG(0));
#if WANT_ENGINES
      if (mv == eng->mailbox && is_NIL(mv->mv_data))
        check_mailbox(eng);
#endif
      NODEPTR res = take_mvar(eng, true, mv);
      GCCHECKSAVE(res, 2);
      if (!is_NIL(res))
        res = new_ap(eng, combJust, res);
      else
        res = combNothing;
      POPN(2);
      GOPAIR(res);
    }
  case T_IO_TRYREADMVAR:
    {
      CHECK(2);
      struct mvar *mv = evalmvar(eng, STKARG(0));
#if WANT_ENGINES
      if (mv == eng->mailbox && is_NIL(mv->mv_data))
        check_mailbox(eng);
#endif
      NODEPTR res = read_mvar(eng, true, mv);
      GCCHECKSAVE(res, 2);
      if (!is_NIL(res))
        res = new_ap(eng, combJust, res);
      else
        res = combNothing;
      POPN(2);
      GOPAIR(res);
    }
  case T_IO_TRYPUTMVAR:
    {
      CHECK(3);
      struct mvar *mv = evalmvar(eng, STKARG(0));
      NODEPTR res = put_mvar(eng, true, mv, STKARG(1)) ? combTrue : combFalse;
      GCCHECK(1);
      POPN(3);
      GOPAIR(res);
    }
  case T_IO_THREADDELAY:
    {
      CHECK(2);
#if defined(CLOCK_INIT)
      check_thrown(eng, true);      /* check if we have a thrown exception */
      if (eng->runq.mq_head->mt_at == -1) {
        /* delay has already expired, so just return */
        eng->runq.mq_head->mt_at = 0;
        POPN(2);
        GOPAIRUNIT;
      } else {
        value_t dly = evalint(eng, STKARG(0));
        if (dly <= 0) {
          POPN(2);
          GOPAIRUNIT;
        }
        thread_delay(eng, (uvalue_t)dly); /* never returns */
      }
#else
      ERR("threadDelay: no clock");
#endif
    }
  case T_IO_THREADSTATUS:
    {
      CHECK(2);
      struct mthread *mt = evalthid(eng, STKARG(0));
      GCCHECK(2);
      POPN(2);
      GOPAIR(mkInt(eng, mt->mt_state));
    }
  case T_IO_MKJIT:
    {
#if HAS_ASM
      CHECK(6);
      void *code = evalptr(eng, STKARG(0));
      value_t bytes = evalint(eng, STKARG(1));
      value_t arity = evalint(eng, STKARG(2));
      NODEPTR a = evali(eng, STKARG(3));
      if (get_XTAG(a) != D_ARR)
        ERR("mkjit: bad ARR tag");
      if (bytes < 0 || arity < 0)
        ERR("mkjit: negative size or arity");
      (void)evali(eng, STKARG(4));
      GCCHECK(2);                 /* D_JIT node + PAIR */
      a = indir(&STKARG(3));
      NODEPTR morig = indir(&STKARG(4));
      NODEPTR orig = (get_XTAG(morig) == X_AP) ? ARG(morig) : NIL_NODEPTR;
      struct jit_desc *jd = new_jit(eng, code, (size_t)bytes, (uint32_t)arity, ARR(a), orig);
      NODEPTR jn = alloc_node(eng, D_JIT);
      JIT(jn) = jd;
      POPN(6);
      GOPAIR(jn);
#else
      ERR("IO.mkjit: no ASM evaluator");
#endif
    }
  case T_IO_JITHELPERS:
    {
      CHECK(1);
      GCCHECK(2);                 /* D_PTR node + PAIR */
      POPN(1);
#if HAS_ASM
      GOPAIR(mkPtr(eng, (void *)evala_jit_helpers));
#else
      GOPAIR(mkPtr(eng, NULL));
#endif
    }
  case T_IO_NUMTAGS:
    {
      CHECK(1);
      GCCHECK(2);
      POPN(1);
      GOPAIR(mkInt(eng, T_LAST_TAG));
    }
  case T_IO_MKJITSTUB:
    {
#if HAS_ASM
      CHECK(3);
      void *code = evalptr(eng, STKARG(0));
      value_t bytes = evalint(eng, STKARG(1));
      if (bytes < 0)
        ERR("mkjitstub: negative size");
      GCCHECK(5);
      NODEPTR init = combI;
      struct jit_desc *jd = new_jit_raw(eng, code, (size_t)bytes, 0, 1, &init, NIL_NODEPTR);
      NODEPTR jn = alloc_node(eng, D_JIT);
      JIT(jn) = jd;
      NODEPTR pair = new_compact2(eng, 0, mkPtr(eng, jd), jn);
      POPN(3);
      GOPAIR(pair);
#else
      ERR("IO.mkjitstub: no ASM evaluator");
#endif
    }
  case T_IO_SETJITREF:
    {
#if HAS_ASM
      CHECK(3);
      GCCHECK(1);
      struct jit_desc *jd = (struct jit_desc *)evalptr(eng, STKARG(0));
      if (!jd || jd->jd_nrefs < 1)
        ERR("IO.setjitref: bad jit_desc");
      jd->jd_refs[0] = STKARG(1);
      POPN(3);
      GOPAIRUNIT;
#else
      ERR("IO.setjitref: no ASM evaluator");
#endif
    }
  case T_IO_FFINODE:
    {
      CHECK(2);
      const char *name = (const char *)evalptr(eng, STKARG(0));
      GCCHECK(3);
      NODEPTR fn = ffiNode(eng, name);
      POPN(2);
      GOPAIR(fn);
    }
  case T_IO_PTRTONODE:
    {
      CHECK(2);
      void *p = evalptr(eng, STKARG(0));
      GCCHECK(2);
      NODEPTR v;
      v.node_bits = (tag_t)(uintptr_t)p;
      POPN(2);
      GOPAIR(v);
    }
  case T_IO_WAITRDFD:
  case T_IO_WAITWRFD: {
#if WANT_IO_POLL
    CHECK(2); /* arg0 = filedescriptor, arg1 = RealWorld; no pop yet */
    GCCHECK(2);

    /*
     * When the thread wakes up again it will re-execute that last op.
     * check_pollq() sets mt_fd=IO_POLL_EVENT_HAS_HAPPENED when waking the thread.
     * If we did not do this check we would just sleep again.
     */
    if (eng->runq.mq_head->mt_fd == IO_POLL_EVENT_HAS_HAPPENED) {
      eng->runq.mq_head->mt_fd = IO_POLL_WAITING_FOR_NONE;
      POPN(2);
      GOPAIR(mkInt(eng, 0));
    }

    check_thrown(eng, true);      /* check if we have a thrown exception */

    int fd = evalint(eng, STKARG(0));
    int events = tag == T_IO_WAITRDFD ? POLLIN : POLLOUT;

    /* Set up the waiting thread's state, preparing it to leave the run queue
     * until an event is ready for it.
     */
    struct mthread *mt = remove_q_head(&eng->runq);
    mt->mt_fd     = fd;
    mt->mt_events = events;
    add_q_tail(&eng->pollq, mt);     /* put it on the q of I/O waiters */
#if THREAD_DEBUG
      if (thread_trace) {
        printf("T_IO_WAITxxFD: wait for FD=%d, events=%x, thread=%d\n", fd, events, (int)mt->mt_id);
      }
#endif  /* THREAD_DEBUG */

    POP(2);
    resched(eng, mt, ts_wait_io);    /* set the thread state and reschedule */
#else /* WANT_IO_POLL */
    CHECK(2);
#if WANT_ERRNO
    errno = EINVAL;
#endif
    GCCHECK(2);
    POPN(2);
    GOPAIR(mkInt(eng, -1));          /* cannot poll */
#endif /* WANT_IO_POLL */
  }
  case T_IO_GETMASKINGSTATE:
    GCCHECK(2);
    CHKARG1;                    /* x = ST */
    GOPAIR(mkInt(eng, eng->runq.mq_head->mt_mask));

  case T_IO_ENGINEID:
    GCCHECK(2);
    CHKARG1;                    /* x = ST */
    GOPAIR(mkInt(eng, eng->id));

  case T_IO_NEWENGINE:
    {
      CHECK(5);                 /* arg0=heap, arg1=stack, arg2=args :: [ByteString], arg3=code :: ByteString, arg4=ST */
#if WANT_ENGINES
      value_t heap_sz = evalint(eng, STKARG(0));
      value_t stack_sz = evalint(eng, STKARG(1));
      /* Force args spine and ByteString elements before any C allocation (yield/GC safe). */
      int argc = 0;
      {
        NODEPTR cur = STKARG(2);
        for (;;) {
          PUSH(cur);
          cur = evali(eng, cur);
          POP(1);
          if (eq_NODEPTR(cur, combNil))
            break;
          NODEPTR tl;
          if (!is_cons_cell(cur, &x, &tl))
            FATAL("IO.newengine: args not Nil/Cons");
          PUSH(tl);
          (void)evalbstr(eng, x);
          cur = POPTOP();
          argc++;
        }
      }
      (void)evalbstr(eng, STKARG(3));
      GCCHECK(2);               /* room for mkInt + GOPAIR before starting the thread */
      struct forptr *code_fp = FORPTR(bsconcat_follow(STKARG(3)));
      engine_id_t eid = start_new_engine(eng, heap_sz, stack_sz, STKARG(2), argc, code_fp->payload);
      POPN(5);
      GOPAIR(mkInt(eng, eid));
#else  /* WANT_ENGINES */
      GCCHECK(2);
      POPN(5);
      GOPAIR(mkInt(eng, -1));   /* concurrent engines not supported */
#endif  /* WANT_ENGINES */
    }

  case T_IO_SENDENGINE:
    {
      CHECK(3);                 /* arg0=engineId, arg1=msg :: ByteString, arg2=ST */
#if WANT_ENGINES
      value_t target_id = evalint(eng, STKARG(0));
      (void)evalbstr(eng, STKARG(1));
      GCCHECK(2);               /* room for mkInt + GOPAIR before queuing the message */
      struct forptr *msg_fp = FORPTR(bsconcat_follow(STKARG(1)));
      value_t rc = send_engine_msg((engine_id_t)target_id, msg_fp->payload);
      POPN(3);
      GOPAIR(mkInt(eng, rc));
#else  /* WANT_ENGINES */
      GCCHECK(2);
      POPN(3);
      GOPAIR(mkInt(eng, -1));   /* concurrent engines not supported */
#endif  /* WANT_ENGINES */
    }

  case T_IO_MAILBOX:
    {
      GCCHECK(2);
      CHKARG1;                  /* x = ST */
      if (!eng->mailbox)
        eng->mailbox = new_mvar(eng);
      NODEPTR res = alloc_node(eng, D_MVAR);
      MVAR(res) = eng->mailbox;
      GOPAIR(res);
    }

  case T_IO_STDMVAR:
    {
      CHECK(3);                 /* arg0=idx (0..2), arg1=initVal, arg2=ST */
      value_t idx = evalint(eng, STKARG(0));
      if (idx < 0 || idx >= 3)
        ERR("IO.stdmvar: bad index");
      GCCHECK(2);
      if (!eng->std_mvar[idx]) {
        struct mvar *mv = new_mvar(eng);
        mv->mv_data = STKARG(1);
        eng->std_mvar[idx] = mv;
        eng->std_mvar_init[idx] = STKARG(1);
      }
      NODEPTR res = alloc_node(eng, D_MVAR);
      MVAR(res) = eng->std_mvar[idx];
      POPN(3);
      GOPAIR(res);
    }

  case T_IO_GETCONTENTS:
    {
      /* Assumes arg0 (ForeignPtr BFILE) is already evaluated (seq'd in Haskell). */
      if (eng->doing_rnf) rnf_abort(eng);
      CHECK(3);                 /* arg0 = ForeignPtr BFILE, arg1 = onEof, arg2 = onSurr */
      NODEPTR a0 = indir(&STKARG(0));
#if SANITY
      if (get_XTAG(a0) != D_FORPTR)
        FATAL1("IO.getContents: arg0 not FORPTR (%s)", TAGNAME(get_XTAG(a0)));
#endif
      struct forptr *xfp = FORPTR(a0);
      GCCHECK(2);
      int c = getb((BFILE *)xfp->payload.bs_array);
      POPARG3;                  /* n = TOP(-1), z = onSurr, y = onEof, x = bfp */
      if (c < 0)
        GOIND(y);
      if ((c & 0x1ff800) == 0xd800)
        GOIND(z);
      NODEPTR fn = TOP(-2);     /* (T_IO_GETCONTENTS bfp) onEof */
      NODEPTR ch = mkInt(eng, c);
      NODEPTR tail = new_ap(eng, fn, z);
      set_COMPACT2(n, 1, ch, tail);
      GOTOP(n);                 /* top: dispatches waiting V_LOOKD/V_LOOKS in !HAS_ASM */
    }

  case T_IO_SETMASKINGSTATE:
    CHECK(2);                   /* arg0 = level, arg1 = ST */
    eng->runq.mq_head->mt_mask = evalint(eng, STKARG(0));
    POPN(2);
    FUN(n) = eng->combPUnit;         /* complete redex before check_thrown may unwind */
    check_thrown(eng, false);
    GOTOP(n);

  case T_CATCH:
    /* CATCH x y z --> CATCHR m (x z) y z
     * where m is the current masking state, which the handler restores.
     * It is kept in the graph rather than taken when CATCHR runs, because
     * a rescheduled thread starts over from its root and runs CATCHR again,
     * maybe with another masking state, e.g., inside a mask in the io. */
    GCCHECK(5);
    CHKARG3;                    /* x=io, y=hdl, z=ST */
    GOAP(new_ap(eng, new_ap(eng, new_ap(eng, combCATCHR, mkInt(eng, eng->runq.mq_head->mt_mask)), new_ap(eng, x, z)), y), z);
  case T_CATCHR:
    {
      CHECK(4);                 /* arg0 = mask, arg1 = (io st), arg2 = hdl, arg3 = st */
      struct handler *h = mmalloc(sizeof *h);
      h->hdl_old = eng->cur_handler;
      h->hdl_jf = eng->jit_frame_top;
      eng->cur_handler = h;
      NODEPTR *ostack = eng->stack_ptr;      /* old stack pointer */
      if (MHS_SETJMP(h->hdl_buf)) {
        /* An exception occurred: */
        eng->stack_ptr = ostack;
        eng->jit_frame_top = h->hdl_jf;
        NODEPTR exn = h->hdl_exn;       /* exception value */
        eng->cur_handler = h->hdl_old;       /* reset handler */
        FREE(h);
        GCCHECKSAVE(exn, 7);
        x = STKARG(0);
        eng->runq.mq_head->mt_mask =
          GETVALUE(x) == mask_uninterruptible ? mask_uninterruptible : mask_interruptible;
        z = STKARG(2);
        w = STKARG(3);
        POPN(4);
        /*
         * Run:
         *  hdl exn `primBind` \ r ->
         *  primSetMaskingState m `primThen`
         *  primReturn r
         * i.e.,
         *  primBind (hdl exn) (B' primThen (primSetMaskingState m) primReturn)
         */
        NODEPTR p = new_ap(eng, combIOBIND, new_ap(eng, z, exn));
        NODEPTR q = new_ap(eng, new_ap(eng, new_ap(eng, combBB, combIOTHEN), new_ap(eng, combSETMASKINGSTATE, x)), combIORETURN);
        GOAP2(p, q, w);
      } else {
        /* Normal execution: */
        y = evali(eng, STKARG(1));     /* execute the io */
        /* No exception occurred */
        eng->cur_handler = h->hdl_old; /* restore old handler */
        FREE(h);
        POPN(4);
        GOIND(y);
      }
    }

  case T_THNUM:
    {
    CHECK(1);
    struct mthread *mt = evalthid(eng, ARG(TOP(0)));
    POP(1);
    n = TOP(-1);
    SETINT(n, (uvalue_t)mt->mt_id);
    RET;
    }

#if WANT_TICK
  case D_TICK:
    xi = GETVALUE(n);
    CHKARG1;
    // fprintf(stderr, "tick=%s\n", (char*)tick_table[xi].tick_name.string); fflush(stderr);
    dotick(eng, xi);
    GOIND(x);
#endif

  case T_COMPILE:
#if WANT_JIT
    {
      /* compile dbg f: f compiled to machine code, or just f if it cannot be compiled. */
      CHECK(2);
      int dbg = (int)evalint(eng, STKARG(0));
      (void)evali(eng, STKARG(1));
      /* There must be no GC during the compilation, so make sure there is
       * room for the nodes it allocates. */
      if (JC_MAX_NODES >= eng->num_free)
        gc(eng);
      x = STKARG(1);
      if (JC_MAX_NODES < eng->num_free)
        x = jit_compile(eng, x, dbg);
      POPN(2);
      GOIND(x);
    }
#else  /* WANT_JIT */
    CHKARG2;
    GOIND(y);
#endif  /* WANT_JIT */

  default:
    FATAL1("eval tag %s", TAGNAME(get_XTAG(n)));
  }
  RET;
}

#if WANT_GMP || WANT_IMATH
/* Shared Integer primop execution for both HAS_ASM (evala_*) and !HAS_ASM (evalprimret).
 * TOP(0)..TOP(npop-1) are still on eng->stack_ptr on entry so any GCCHECK(2) for
 * quotRem/divMod roots x, y, and the redex n. */
static struct prim_res
do_binz(struct engine *eng, enum node_tag op, struct forptr *xfp, struct forptr *yfp, int npop)
{
#if SANITY
  if (xfp->finalizer->fptype != FP_MPZ)
    FATAL("BINZ 0");
  if (yfp->finalizer->fptype != FP_MPZ)
    FATAL("BINZ 1");
#endif
  mpz_ptr x = xfp->payload.bs_array;
  mpz_ptr y = yfp->payload.bs_array;
  NODEPTR n;

  if (op == T_ZQUOTREM || op == T_ZDIVMOD) {
    if (mpz_sgn(y) == 0)
      raise_rts(eng, exn_dividebyzero);
    GCCHECK(2);                 /* qnode + rnode; x, y, and redex remain rooted on stack */
    POP(npop);
    n = TOP(-1);
    struct forptr *qfp = new_mpz(eng);
    struct forptr *rfp = new_mpz(eng);
    if (op == T_ZQUOTREM)
      mpz_tdiv_qr(qfp->payload.bs_array, rfp->payload.bs_array, x, y);
    else
      mpz_fdiv_qr(qfp->payload.bs_array, rfp->payload.bs_array, x, y);
    NODEPTR qnode = alloc_node(eng, D_FORPTR);
    FORPTR(qnode) = qfp;
    NODEPTR rnode = alloc_node(eng, D_FORPTR);
    FORPTR(rnode) = rfp;
    set_COMPACT2(n, 0, qnode, rnode);
    GOTOP(n);
  }

  POP(npop);
  n = TOP(-1);
  switch (op) {
  case T_ZEQ:  GOBOOL(mpz_cmp(x, y) == 0);
  case T_ZNE:  GOBOOL(mpz_cmp(x, y) != 0);
  case T_ZLT:  GOBOOL(mpz_cmp(x, y) <  0);
  case T_ZLE:  GOBOOL(mpz_cmp(x, y) <= 0);
  case T_ZGT:  GOBOOL(mpz_cmp(x, y) >  0);
  case T_ZGE:  GOBOOL(mpz_cmp(x, y) >= 0);
  case T_ZCMP: { int c = mpz_cmp(x, y); GOIND(c < 0 ? combLT : c > 0 ? combGT : combEQ); }
  case T_ZQUOT:
  case T_ZREM:
  case T_ZDIV:
  case T_ZMOD:
    if (mpz_sgn(y) == 0)
      raise_rts(eng, exn_dividebyzero);
    break;
  default:
    break;
  }

  struct forptr *rfp = new_mpz(eng);
  mpz_ptr r = rfp->payload.bs_array;
  switch (op) {
  case T_ZADD:  mpz_add(r, x, y); break;
  case T_ZSUB:  mpz_sub(r, x, y); break;
  case T_ZMUL:  mpz_mul(r, x, y); break;
  case T_ZSUBR: mpz_sub(r, y, x); break;
  case T_ZQUOT: mpz_tdiv_q(r, x, y); break;
  case T_ZREM:  mpz_tdiv_r(r, x, y); break;
  case T_ZDIV:  mpz_fdiv_q(r, x, y); break;
  case T_ZMOD:  mpz_fdiv_r(r, x, y); break;
  case T_ZGCD:  mpz_gcd(r, x, y); break;
  case T_ZAND:  mpz_and(r, x, y); break;
  case T_ZOR:   mpz_ior(r, x, y); break;
  case T_ZXOR:  mpz_xor(r, x, y); break;
  default:
    FATAL("BINZ");
  }
  SETFORPTR(n, rfp);
  RET;
}

static struct prim_res
do_shz(struct engine *eng, enum node_tag op, struct forptr *xfp, value_t yi, int npop)
{
#if SANITY
  if (xfp->finalizer->fptype != FP_MPZ)
    FATAL("SHZ 0");
#endif
  mpz_ptr x = xfp->payload.bs_array;
  POP(npop);
  NODEPTR n = TOP(-1);
  if (op == T_ZTSTBIT)
    GOBOOL(yi >= 0 && mpz_tstbit(x, (mp_bitcnt_t)yi) != 0);

  struct forptr *rfp = new_mpz(eng);
  mpz_ptr r = rfp->payload.bs_array;
  switch (op) {
  case T_ZSHL: mpz_mul_2exp(r, x, (mp_bitcnt_t)yi); break;
  case T_ZSHR: mpz_fdiv_q_2exp(r, x, (mp_bitcnt_t)yi); break;
  default:
    FATAL("SHZ");
  }
  SETFORPTR(n, rfp);
  RET;
}

static struct prim_res
do_unz(struct engine *eng, enum node_tag op, struct forptr *xfp, int npop)
{
#if SANITY
  if (xfp->finalizer->fptype != FP_MPZ)
    FATAL("UNZ 0");
#endif
  mpz_ptr x = xfp->payload.bs_array;
  POP(npop);
  NODEPTR n = TOP(-1);
  switch (op) {
  case T_ZNEG:
    { struct forptr *rfp = new_mpz(eng); mpz_neg(rfp->payload.bs_array, x); SETFORPTR(n, rfp); RET; }
  case T_ZABS:
    { struct forptr *rfp = new_mpz(eng); mpz_abs(rfp->payload.bs_array, x); SETFORPTR(n, rfp); RET; }
  case T_ZPOPCOUNT:
    SETINT(n, mpz_popcount_signed(x)); RET;
  case T_ZLOG2:
    SETINT(n, (value_t)(mpz_sizeinbase(x, 2) - 1)); RET;
  case T_ZTOI:
    SETINT(n, mpz_get_value(x)); RET;
#if WANT_INT64
  case T_ZTOI64:
    SETINT64(n, mpz_get_si64(x)); RET;
#endif
#if WANT_FLOAT32
  case T_ZTOF:
    SETFLT(n, mpz_get_flt32(x)); RET;
#endif
#if WANT_FLOAT64
  case T_ZTOD:
    SETDBL(n, mpz_get_flt64(x)); RET;
#endif
  default:
    FATAL("UNZ");
  }
}
#endif  /* WANT_GMP || WANT_IMATH */

#if HAS_ASM
/* bs++ and bs++. for eval_asm.S; the arguments are evaluated and popped. */
ASM_EXTERN NOINLINE NODEPTR
evala_bsappend(struct engine *eng, NODEPTR n, size_t xlen, size_t ylen, void *x, void *y)
{
  struct bytestring xbs = { xlen, 0, x }, ybs = { ylen, 0, y };
  SETBSTR(n, mkForPtrFree(eng, bsappend(xbs, ybs)));
  return n;
}

ASM_EXTERN NOINLINE NODEPTR
evala_bsappenddot(struct engine *eng, NODEPTR n, size_t xlen, size_t ylen, void *x, void *y)
{
  struct bytestring xbs = { xlen, 0, x }, ybs = { ylen, 0, y };
  SETBSTR(n, mkForPtrFree(eng, bsappenddot(xbs, ybs)));
  return n;
}

/* Strict Integer primitives for eval_asm.S; arguments are evaluated in assembly
 * and TOP(0)..TOP(k-1) remain on the stack so GC in quotRem/divMod roots them. */
ASM_EXTERN NOINLINE NODEPTR
evala_binz(struct engine *eng, struct forptr *xfp, struct forptr *yfp)
{
#if WANT_GMP || WANT_IMATH
  NODEPTR p = FUN(TOP(0));
  while (get_XTAG(p) == D_IND)
    p = get_IND(p);
  return do_binz(eng, get_XTAG(p), xfp, yfp, 2).n;
#else
  (void)eng; (void)xfp; (void)yfp;
  FATAL("evala_binz: no GMP/IMath");
#endif
}

ASM_EXTERN NOINLINE NODEPTR
evala_shz(struct engine *eng, struct forptr *xfp, value_t yi)
{
#if WANT_GMP || WANT_IMATH
  NODEPTR p = FUN(TOP(0));
  while (get_XTAG(p) == D_IND)
    p = get_IND(p);
  return do_shz(eng, get_XTAG(p), xfp, yi, 2).n;
#else
  (void)eng; (void)xfp; (void)yi;
  FATAL("evala_shz: no GMP/IMath");
#endif
}

ASM_EXTERN NOINLINE NODEPTR
evala_unz(struct engine *eng, struct forptr *xfp)
{
#if WANT_GMP || WANT_IMATH
  NODEPTR p = FUN(TOP(0));
  while (get_XTAG(p) == D_IND)
    p = get_IND(p);
  return do_unz(eng, get_XTAG(p), xfp, 1).n;
#else
  (void)eng; (void)xfp;
  FATAL("evala_unz: no GMP/IMath");
#endif
}
#else  /* HAS_ASM */

/* n has been evaluated, and the marker tag is on top of the stack. */
static NOINLINE struct prim_res
evalprimret(struct engine *eng, NODEPTR n, enum node_tag tag)
{
#if WANT_INT64
  uvalue_t yu = 0, ru;
  uint64_t x64u, y64u = 0, r64u;
#endif  /* WANT_INT64 */
#if WANT_FLOAT32
  flt32_t xf, yf, rf;
#endif  /* WANT_FLOAT32 */
#if WANT_FLOAT64
  flt64_t xd, yd, rd;
#endif  /* WANT_FLOAT64 */
  struct bytestring xbs, ybs, rbs;
  value_t r;
  NODEPTR p, y;

  switch (tag) {

#if WANT_INT64
    case T_BININT64_2:
      n = ARG(TOP(1));
      TOP(0) = combBININT64_1;
      GOTOP(n);

    case T_BININT64_1:
      /* First argument */
#if SANITY
      if (get_XTAG(n) != D_INT64) {
        //fprintf(stderr, "tag=%s\n", TAGNAME(get_XTAG(n))); fflush(stderr);
        FATAL("BININT64 0");
      }
#endif  /* SANITY */
      x64u = (uint64_t)GETINT64VALUE(n);
      /* Second argument */
      y = ARG(TOP(2));
      while (get_XTAG(y) == D_IND)
        y = get_IND(y);
      /* The second argument to the shift ops is an int, so use a hack for that */
      if (get_XTAG(y) == D_INT64)
        y64u = (uint64_t)GETINT64VALUE(y);
      else if (get_XTAG(y) == D_INT)
        yu = (uvalue_t)GETVALUE(y);
      else
        FATAL("BININT64 1");
      p = FUN(TOP(1));
      POP(3);
      n = TOP(-1);
    binint64:
      switch (get_XTAG(p)) {
      case D_IND:   p = get_IND(p); goto binint64;
#define PR_RAISE(e) raise_rts(eng, (e))
      case T_ADD64: ADD_OVERFLOW(int64_t, r64u, x64u, y64u, PR_RAISE); break;
      case T_SUB64: SUB_OVERFLOW(int64_t, r64u, x64u, y64u, PR_RAISE); break;
      case T_MUL64: MUL_OVERFLOW(int64_t, r64u, x64u, y64u, PR_RAISE); break;
      case T_SUBR64:SUB_OVERFLOW(int64_t, r64u, y64u, x64u, PR_RAISE); break;
#undef PR_RAISE
      case T_QUOT64:if (y64u == 0)
                      raise_rts(eng, exn_dividebyzero);
                    else if ((int64_t)x64u == INT64_MIN && (int64_t)y64u == -1)
                      raise_rts(eng, exn_overflow);
                    else
                      r64u = (uint64_t)((int64_t)x64u / (int64_t)y64u);
                    break;
      case T_REM64: if (y64u == 0)
                      raise_rts(eng, exn_dividebyzero);
                    else if ((int64_t)y64u == -1) /* MIN % -1 traps on x86 */
                      r64u = 0;
                    else
                      r64u = (uint64_t)((int64_t)x64u % (int64_t)y64u);
                    break;
      case T_UADD64:r64u = x64u + y64u; break;
      case T_USUB64:r64u = x64u - y64u; break;
      case T_UMUL64:r64u = x64u * y64u; break;
      case T_USUBR64:r64u = y64u - x64u; break;
      case T_UQUOT64:if (y64u == 0)
                      raise_rts(eng, exn_dividebyzero);
                    else
                      r64u = x64u / y64u;
                    break;
      case T_UREM64:if (y64u == 0)
                      raise_rts(eng, exn_dividebyzero);
                    else
                      r64u = x64u % y64u;
                    break;
      case T_AND64: r64u = x64u & y64u; break;
      case T_OR64:  r64u = x64u | y64u; break;
      case T_XOR64: r64u = x64u ^ y64u; break;
      case T_SHL64: r64u = x64u << yu; break;
      case T_SHR64: r64u = x64u >> yu; break;
      case T_ASHR64:r64u = (uint64_t)((int64_t)x64u >> yu); break;

      case T_EQ64:  GOBOOL(x64u == y64u);
      case T_NE64:  GOBOOL(x64u != y64u);
      case T_ULT64: GOBOOL(x64u <  y64u);
      case T_ULE64: GOBOOL(x64u <= y64u);
      case T_UGT64: GOBOOL(x64u >  y64u);
      case T_UGE64: GOBOOL(x64u >= y64u);
      case T_UCMP64:GOIND(x64u <  y64u ? combLT   : x64u > y64u ? combGT : combEQ);
      case T_LT64:  GOBOOL((int64_t)x64u <  (int64_t)y64u);
      case T_LE64:  GOBOOL((int64_t)x64u <= (int64_t)y64u);
      case T_GT64:  GOBOOL((int64_t)x64u >  (int64_t)y64u);
      case T_GE64:  GOBOOL((int64_t)x64u >= (int64_t)y64u);
      case T_ICMP64:GOIND((int64_t)x64u <  (int64_t)y64u ? combLT   : (int64_t)x64u > (int64_t)y64u ? combGT : combEQ);

      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("BININT64");
      }
      SETINT64(n, (int64_t)r64u);
      RET;

    case T_UNINT64_1:
      /* The argument */
#if SANITY
      if (get_XTAG(n) != D_INT64)
        FATAL("UNINT64 0");
#endif
      x64u = (uint64_t)GETINT64VALUE(n);
      p = FUN(TOP(1));
      POP(2);
      n = TOP(-1);
    unint64:
      switch (get_XTAG(p)) {
      case D_IND:        p = get_IND(p); goto unint64;
      case T_NEG64:
#if WANT_OVERFLOW
                       if ((int64_t)x64u == INT64_MIN) raise_rts(eng, exn_overflow);
#endif
                       r64u = -x64u; break;
      case T_UNEG64:     r64u = -x64u; break;
      case T_INV64:      r64u = ~x64u; break;
      case T_POPCOUNT64: ru = POPCOUNT64(x64u); SETINT(n, (value_t)ru); RET;
      case T_CLZ64:      ru = CLZ64(x64u); SETINT(n, (value_t)ru); RET;
      case T_CTZ64:      ru = CTZ64(x64u); SETINT(n, (value_t)ru); RET;
      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("UNINT64");
      }
      SETINT64(n, (int64_t)r64u);
      RET;
#endif  /* WANT_INT64 */

#if WANT_FLOAT32
    case T_BINFLT2:
      n = ARG(TOP(1));
      TOP(0) = combBINFLT1;
      GOTOP(n);

    case T_BINFLT1:
      /* First argument */
#if SANITY
      if (get_XTAG(n) != D_FLT32)
        FATAL("BINFLT 0");
#endif  /* SANITY */
      xf = GETFLTVALUE(n);
      /* Second argument */
      y = ARG(TOP(2));
      while (get_XTAG(y) == D_IND)
        y = get_IND(y);
#if SANITY
      if (get_XTAG(y) != D_FLT32)
        FATAL("BINFLT 1");
#endif  /* SANITY */
      yf = GETFLTVALUE(y);
      p = FUN(TOP(1));
      POP(3);
      n = TOP(-1);
    binflt:
      switch (get_XTAG(p)) {
      case D_IND:   p = get_IND(p); goto binflt;
      case T_FADD:  rf = xf + yf; break;
      case T_FSUB:  rf = xf - yf; break;
      case T_FMUL:  rf = xf * yf; break;
      case T_FDIV:  rf = xf / yf; break;

      case T_FEQ:   GOBOOL(xf == yf);
      case T_FNE:   GOBOOL(xf != yf);
      case T_FLT:   GOBOOL(xf <  yf);
      case T_FLE:   GOBOOL(xf <= yf);
      case T_FGT:   GOBOOL(xf >  yf);
      case T_FGE:   GOBOOL(xf >= yf);

      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("BINFLT");
      }
      SETFLT(n, rf);
      RET;

    case T_UNFLT1:
      /* The argument */
#if SANITY
      if (get_XTAG(n) != D_FLT32)
        FATAL("UNFLT 0");
#endif
      xf = GETFLTVALUE(n);
      p = FUN(TOP(1));
      POP(2);
      n = TOP(-1);
    unflt:
      switch (get_XTAG(p)) {
      case D_IND:   p = get_IND(p); goto unflt;
      case T_FNEG:  rf = -xf; break;
      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("UNFLT");
      }
      SETFLT(n, rf);
      RET;
#endif  /* WANT_FLOAT32 */

#if WANT_FLOAT64
    case T_BINDBL2:
      n = ARG(TOP(1));
      TOP(0) = combBINDBL1;
      GOTOP(n);

    case T_BINDBL1:
      /* First argument */
#if SANITY
      if (get_XTAG(n) != D_DBL)
        FATAL("BINDBL 0");
#endif  /* SANITY */
      xd = GETDBLVALUE(n);
      /* Second argument */
      y = ARG(TOP(2));
      while (get_XTAG(y) == D_IND)
        y = get_IND(y);
#if SANITY
      if (get_XTAG(y) != D_DBL)
        FATAL("BINDBL 1");
#endif  /* SANITY */
      yd = GETDBLVALUE(y);
      p = FUN(TOP(1));
      POP(3);
      n = TOP(-1);
    bindbl:
      switch (get_XTAG(p)) {
      case D_IND:   p = get_IND(p); goto bindbl;
      case T_DADD:  rd = xd + yd; break;
      case T_DSUB:  rd = xd - yd; break;
      case T_DMUL:  rd = xd * yd; break;
      case T_DDIV:  rd = xd / yd; break;

      case T_DEQ:   GOBOOL(xd == yd);
      case T_DNE:   GOBOOL(xd != yd);
      case T_DLT:   GOBOOL(xd <  yd);
      case T_DLE:   GOBOOL(xd <= yd);
      case T_DGT:   GOBOOL(xd >  yd);
      case T_DGE:   GOBOOL(xd >= yd);

      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("BINDBL");
      }
      SETDBL(n, rd);
      RET;

    case T_UNDBL1:
      /* The argument */
#if SANITY
      if (get_XTAG(n) != D_DBL)
        FATAL("UNDBL 0");
#endif
      xd = GETDBLVALUE(n);
      p = FUN(TOP(1));
      POP(2);
      n = TOP(-1);
    undbl:
      switch (get_XTAG(p)) {
      case D_IND:   p = get_IND(p); goto undbl;
      case T_DNEG:  rd = -xd; break;
      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("UNDBL");
      }
      SETDBL(n, rd);
      RET;
#endif  /* WANT_FLOAT64 */

    case T_BINBS2:
      n = ARG(TOP(1));
      TOP(0) = combBINBS1;
      GOTOP(n);

    case T_BINBS1:
      /* First argument */
#if SANITY
      if (get_XTAG(n) != D_FORPTR || FORPTR(n)->finalizer->fptype != FP_BSTR)
        FATAL("BINBS 0");
#endif  /* SANITY */
      xbs = BSTR(n);
      /* Second argument */
      y = ARG(TOP(2));
      while (get_XTAG(y) == D_IND)
        y = get_IND(y);
#if SANITY
      if (get_XTAG(y) != D_FORPTR || FORPTR(y)->finalizer->fptype != FP_BSTR)
        FATAL("BINBS 1");
#endif  /* SANITY */
      ybs = BSTR(y);
      p = FUN(TOP(1));
      POP(3);
      n = TOP(-1);
    binbs:
      switch (get_XTAG(p)) {
      case D_IND:    p = get_IND(p); goto binbs;

      case T_BSAPPEND: rbs = bsappend(xbs, ybs); break;
      case T_BSAPPENDDOT: rbs = bsappenddot(xbs, ybs); break;
      case T_BSEQ:   GOBOOL(bsequal(xbs, ybs));
      case T_BSNE:   GOBOOL(!bsequal(xbs, ybs));
      case T_BSLT:   GOBOOL(bscompare(xbs, ybs) <  0);
      case T_BSLE:   GOBOOL(bscompare(xbs, ybs) <= 0);
      case T_BSGT:   GOBOOL(bscompare(xbs, ybs) >  0);
      case T_BSGE:   GOBOOL(bscompare(xbs, ybs) >= 0);
      case T_BSCMP:  r = bscompare(xbs, ybs); GOIND(r < 0 ? combLT : r > 0 ? combGT : combEQ);

      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("BINBS");
      }
      SETBSTR(n, mkForPtrFree(eng, rbs));
      RET;

#if WANT_GMP || WANT_IMATH
    case T_BINZ2:
      n = ARG(TOP(1));
      TOP(0) = combBINZ1;
      GOTOP(n);

    case T_BINZ1:
      /* First argument */
#if SANITY
      if (get_XTAG(n) != D_FORPTR || FORPTR(n)->finalizer->fptype != FP_MPZ)
        FATAL("BINZ 0");
#endif  /* SANITY */
      {
        struct forptr *xfp = FORPTR(n);
        /* Second argument */
        y = ARG(TOP(2));
        while (get_XTAG(y) == D_IND)
          y = get_IND(y);
        p = FUN(TOP(1));
        while (get_XTAG(p) == D_IND)
          p = get_IND(p);
        enum node_tag op = get_XTAG(p);
        if (op == T_ZSHL || op == T_ZSHR || op == T_ZTSTBIT) {
#if SANITY
          if (get_XTAG(y) != D_INT)
            FATAL("SHZ 1");
#endif  /* SANITY */
          return do_shz(eng, op, xfp, GETVALUE(y), 3);
        }
#if SANITY
        if (get_XTAG(y) != D_FORPTR || FORPTR(y)->finalizer->fptype != FP_MPZ)
          FATAL("BINZ 1");
#endif  /* SANITY */
        return do_binz(eng, op, xfp, FORPTR(y), 3);
      }

    case T_UNZ1:
#if SANITY
      if (get_XTAG(n) != D_FORPTR || FORPTR(n)->finalizer->fptype != FP_MPZ)
        FATAL("UNZ 0");
#endif  /* SANITY */
      {
        struct forptr *xfp = FORPTR(n);
        p = FUN(TOP(1));
        while (get_XTAG(p) == D_IND)
          p = get_IND(p);
        return do_unz(eng, get_XTAG(p), xfp, 2);
      }
#endif  /* WANT_GMP || WANT_IMATH */

  default:
    FATAL1("evalprimret %s", TAGNAME(tag));
  }
}
#endif  /* HAS_ASM */

#undef RET
#undef GOTOP
#undef GOIND
#undef GOAP
#undef GOAP2
#undef GOPAIR
#undef GOPAIRUNIT

/*
 * evali keeps the hot engine fields in locals of the same name, so the C compiler
 * can keep them in registers: stack_ptr, glob_slice, bump_ptr, and bump_end,
 * and stack_limit (read-only).  Inside evali REG(f) is the local f,
 * so PUSH, TOP, CHKARGn, etc. use them.
 * EV_SAVE writes the locals back to the engine, and EV_LOAD reads them again.
 * The engine must be current whenever other code runs, so evali does EV_SAVE
 * before every call that can look at them, allocate, GC, or longjmp (an
 * exception or a thread switch), and EV_LOAD after the calls that return.
 * With BUMP_ALLOC, a single check on (bump_end - bump_ptr) guards both GC and
 * bump refill: whenever k cells remain in the current run they are already
 * claimed and free, so num_free is not needed in evali at all.
 */
static ALWAYS_INLINE NODEPTR
mk_ap_node(struct node *p, NODEPTR f, NODEPTR a)
{
  NODEPTR n;
  n.node_ptr = p;
  FUN(n) = f;
  ARG(n) = a;
  return n;
}

#if BUMP_ALLOC
ASM_EXTERN NOINLINE NODEPTR
ev_constr_alloc(struct engine *eng, NODEPTR *sp, struct node *bp, struct node *be, int fidx, int nn)
{
  if (UNLIKELY((size_t)(nn - 1) >= eng->num_free + (counter_t)(be - bp) || (!eng->gc_depth && eng->num_free < eng->gc_free_floor))) {
    eng->stack_ptr = sp;
    eng->bump_ptr = bp;
    eng->bump_end = be;
    gc_for(eng, nn - 1);
    bp = be = 0;
  }
  eng->bump_ptr = bp;
  eng->bump_end = be;
  NODEPTR fk = ARG(sp[fidx]);
  for (int i = 0; i < nn - 1; i++)
    fk = mk_ap_node(alloc_node_ptr(eng), fk, ARG(sp[i]));
  return fk;
}
#endif  /* BUMP_ALLOC */

#if HAS_ASM
/* Verify generated assembly constants stay strictly in sync with C definitions.
 * If any assert fails, regenerate src/runtime/eval_asm_defs_<arch>.h with `make gen-asm-defs`. */
_Static_assert(PTR_TAG_BITS == ASM_PTR_TAG_BITS, "PTR_TAG_BITS (run make gen-asm-defs)");
_Static_assert(PTR_TAG_TAG == ASM_PTR_TAG_TAG, "PTR_TAG_TAG (run make gen-asm-defs)");
_Static_assert(PTR_TAG_DATA == ASM_PTR_TAG_DATA, "PTR_TAG_DATA (run make gen-asm-defs)");
_Static_assert(PTR_TAG_TAG_BITS == ASM_PTR_TAG_TAG_BITS, "PTR_TAG_TAG_BITS (run make gen-asm-defs)");
_Static_assert(PTR_TAG_NCON_BITS == ASM_PTR_TAG_NCON_BITS, "PTR_TAG_NCON_BITS (run make gen-asm-defs)");
_Static_assert(PTR_TAG_NARG_BITS == ASM_PTR_TAG_NARG_BITS, "PTR_TAG_NARG_BITS (run make gen-asm-defs)");
_Static_assert(ASM_CONSTR_NCON_SHIFT == PTR_TAG_BITS + PTR_TAG_TAG_BITS, "ASM_CONSTR_NCON_SHIFT");
_Static_assert((MK_CON(V_CONSTR, 0, 2) >> 14) == 0x800 &&
               (MK_CON(V_CONSTR, 1, 2) >> 14) == 0x800 &&
               (MK_CON(V_CONSTR, 2, 2) >> 14) != 0x800 &&
               (MK_CON(V_CONSTR, 0, 1) >> 14) != 0x800 &&
               MK_DATA_TAG(D_JIT) < MK_TAG(V_CONSTR), "compact C_0_2/C_1_2 encoding");
_Static_assert(ASM_CONSTR_NARG_SHIFT == PTR_TAG_BITS + PTR_TAG_TAG_BITS + PTR_TAG_NCON_BITS, "ASM_CONSTR_NARG_SHIFT");
_Static_assert((uint32_t)ASM_CONSTR_MASK == ~(uint32_t)(PTR_TAG_NCON_MASK << (PTR_TAG_BITS + PTR_TAG_TAG_BITS)), "ASM_CONSTR_MASK");
_Static_assert(D_NONE == TAG_D_NONE && X_AP == TAG_X_AP && D_IND == TAG_D_IND && D_INT == TAG_D_INT, "D_ tags (run make gen-asm-defs)");
_Static_assert(D_WEAK == TAG_D_WEAK && D_BADDYN == TAG_D_BADDYN && D_JIT == TAG_D_JIT, "D_BADDYN/D_JIT (run make gen-asm-defs)");
_Static_assert(V_CONSTR == TAG_V_CONSTR && V_CASED == TAG_V_CASED && V_CASES == TAG_V_CASES, "V_ tags (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, stack_ptr) == ASM_ENG_STACK_PTR, "ASM_ENG_STACK_PTR (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, bump_ptr) == ASM_ENG_BUMP_PTR, "ASM_ENG_BUMP_PTR (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, bump_end) == ASM_ENG_BUMP_END, "ASM_ENG_BUMP_END (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, case_arities) == ASM_ENG_CASE_ARITIES, "ASM_ENG_CASE_ARITIES (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, jit_frame_top) == ASM_ENG_JIT_FRAME_TOP, "ASM_ENG_JIT_FRAME_TOP (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, stack_limit) == ASM_ENG_STACK_LIMIT, "ASM_ENG_STACK_LIMIT (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, glob_slice) == ASM_ENG_GLOB_SLICE, "ASM_ENG_GLOB_SLICE (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, num_free) == ASM_ENG_NUM_FREE, "ASM_ENG_NUM_FREE (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, gc_free_floor) == ASM_ENG_GC_FREE_FLOOR, "ASM_ENG_GC_FREE_FLOOR (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, cells) == ASM_ENG_CELLS, "ASM_ENG_CELLS (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, free_map) == ASM_ENG_FREE_MAP, "ASM_ENG_FREE_MAP (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, free_map_nwords) == ASM_ENG_FREE_MAP_NWORDS, "ASM_ENG_FREE_MAP_NWORDS (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, next_scan_index) == ASM_ENG_NEXT_SCAN_INDEX, "ASM_ENG_NEXT_SCAN_INDEX (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, num_alloc) == ASM_ENG_NUM_ALLOC, "ASM_ENG_NUM_ALLOC (run make gen-asm-defs)");
_Static_assert(offsetof(struct engine, heap_size) == ASM_ENG_HEAP_SIZE, "ASM_ENG_HEAP_SIZE (run make gen-asm-defs)");
_Static_assert(offsetof(struct jit_desc, jd_code) == ASM_JIT_DESC_CODE, "JIT_DESC_CODE (run make gen-asm-defs)");
_Static_assert(offsetof(struct jit_desc, jd_arity) == ASM_JIT_DESC_ARITY, "JIT_DESC_ARITY (run make gen-asm-defs)");
_Static_assert(offsetof(struct jit_desc, jd_aux) == ASM_JIT_DESC_AUX, "JIT_DESC_AUX (run make gen-asm-defs)");
_Static_assert(offsetof(struct jit_desc, jd_aux1) == ASM_JIT_DESC_AUX1, "JIT_DESC_AUX1 (run make gen-asm-defs)");
_Static_assert(offsetof(struct jit_desc, jd_aux2) == ASM_JIT_DESC_AUX2, "JIT_DESC_AUX2 (run make gen-asm-defs)");
_Static_assert(offsetof(struct jit_desc, jd_aux3) == ASM_JIT_DESC_AUX3, "JIT_DESC_AUX3 (run make gen-asm-defs)");
_Static_assert(offsetof(struct jit_desc, jd_refs) == ASM_JIT_DESC_REFS, "JIT_DESC_REFS (run make gen-asm-defs)");
_Static_assert(offsetof(struct jit_frame, jf_saved_rstk) == 0 &&
               offsetof(struct jit_frame, jf_ret_pc) == 8 &&
               offsetof(struct jit_frame, jf_prev) == 16 &&
               offsetof(struct jit_frame, jf_top_addr) == 24 &&
               offsetof(struct jit_frame, jf_stk) == 32 &&
               offsetof(struct jit_frame, jf_arg) == 40 &&
               sizeof(struct jit_frame) == 48, "struct jit_frame layout");
_Static_assert(T_S == TAG_T_S && T_CCB == TAG_T_CCB && T_ADD == TAG_T_ADD && T_UCMP == TAG_T_UCMP, "T_ tags 1 (run make gen-asm-defs)");
_Static_assert(T_NEG == TAG_T_NEG && T_CTZ == TAG_T_CTZ && T_SEQ == TAG_T_SEQ && T_IO_RETURN == TAG_T_IO_RETURN, "T_ tags 2 (run make gen-asm-defs)");
_Static_assert(T_BSEQ == TAG_T_BSEQ && T_BSNE == TAG_T_BSNE && T_BSLT == TAG_T_BSLT && T_BSLE == TAG_T_BSLE && T_BSGT == TAG_T_BSGT && T_BSGE == TAG_T_BSGE && T_BSCMP == TAG_T_BSCMP, "T_BS tags (run make gen-asm-defs)");
_Static_assert(T_ADD64 == TAG_T_ADD64 && T_UCMP64 == TAG_T_UCMP64 && T_FADD == TAG_T_FADD && T_FGE == TAG_T_FGE, "T_ tags 3 (run make gen-asm-defs)");
_Static_assert(T_DADD == TAG_T_DADD && T_DGE == TAG_T_DGE && T_BSAPPEND == TAG_T_BSAPPEND && T_BSAPPENDDOT == TAG_T_BSAPPENDDOT, "T_ tags 4 (run make gen-asm-defs)");
_Static_assert(T_ZADD == TAG_T_ZADD && T_ZCMP == TAG_T_ZCMP && T_ZSHL == TAG_T_ZSHL && T_ZTSTBIT == TAG_T_ZTSTBIT && T_ZNEG == TAG_T_ZNEG && T_ZTOD == TAG_T_ZTOD, "T_Z tags (run make gen-asm-defs)");
_Static_assert(D_INT64 == TAG_D_INT64 && D_DBL == TAG_D_DBL && D_FLT32 == TAG_D_FLT32, "D_ tags 2 (run make gen-asm-defs)");
_Static_assert(offsetof(struct forptr, finalizer) == ASM_FORPTR_FINALIZER, "FORPTR_FINALIZER (run make gen-asm-defs)");
_Static_assert(offsetof(struct forptr, payload) + offsetof(struct bytestring, bs_size) == ASM_FORPTR_BS_SIZE, "FORPTR_BS_SIZE (run make gen-asm-defs)");
_Static_assert(offsetof(struct forptr, payload) + offsetof(struct bytestring, bs_array) == ASM_FORPTR_BS_ARRAY, "FORPTR_BS_ARRAY (run make gen-asm-defs)");
_Static_assert(offsetof(struct final, fptype) == ASM_FINAL_FPTYPE && sizeof(enum fptype) == 4 && FP_BSTR == ASM_FP_BSTR, "FINAL_FPTYPE (run make gen-asm-defs)");
_Static_assert(sizeof(struct node) == ASM_NODE_SIZE, "NODE_SIZE (run make gen-asm-defs)");
_Static_assert(offsetof(struct node, ufun) == ASM_NODE_FUN && offsetof(struct node, uarg) == ASM_NODE_ARG, "NODE offsets (run make gen-asm-defs)");
_Static_assert(sizeof(struct case_arity) == ASM_CASE_ARITY_SIZE, "CASE_ARITY_SIZE (run make gen-asm-defs)");
_Static_assert(offsetof(struct case_arity, m) == ASM_CASE_ARITY_M && offsetof(struct case_arity, tags) == ASM_CASE_ARITY_TAGS, "CASE_ARITY offsets (run make gen-asm-defs)");
_Static_assert(sizeof(struct prim_res) == 16 && offsetof(struct prim_res, next) == 8, "prim_res layout");
_Static_assert(exn_dividebyzero == ASM_EXN_DIVIDEBYZERO && exn_overflow == ASM_EXN_OVERFLOW, "rts_exn (run make gen-asm-defs)");
_Static_assert((((tag_t)T_RAISE << PTR_TAG_BITS) | PTR_TAG_TAG) == ASM_MK_TAG_T_RAISE, "ASM_MK_TAG_T_RAISE (run make gen-asm-defs)");
_Static_assert(PRIM_TOP == ASM_PRIM_TOP && PRIM_RET == ASM_PRIM_RET, "prim_next (run make gen-asm-defs)");
_Static_assert(BUMP_MAX_WORDS == ASM_BUMP_MAX_WORDS && BITS_PER_WORD == ASM_BITS_PER_WORD, "bump constants (run make gen-asm-defs)");
_Static_assert(sizeof(heapoffs_t) == 8 && sizeof(counter_t) == 8 && sizeof(bits_t) == 8 && sizeof(int) == 4, "64-bit widths");

extern NODEPTR evali(struct engine *eng, NODEPTR an);
#else  /* !HAS_ASM */

#if BUMP_ALLOC
#define EV_SAVE_BUMP() do { eng->bump_ptr = REG(bump_ptr); eng->bump_end = REG(bump_end); } while(0)
#define EV_LOAD_BUMP() do { REG(bump_ptr) = eng->bump_ptr; REG(bump_end) = eng->bump_end; } while(0)

struct node2 { struct node *p0, *p1; };
struct node3 { struct node *p0, *p1, *p2; };

/* Cold slow-path allocators for evali: called only when bump_end - bump_ptr < k.
 * They save stack_ptr and bump state, GC if needed, and allocate k cells
 * (handling fragmented runs cleanly without wasting the tail of the current run).
 * Neither modifies stack_ptr or glob_slice on return, so evali only reloads bump_ptr/bump_end. */
static NOINLINE struct node *
ev_alloc1(struct engine *eng, NODEPTR *sp)
{
  if (UNLIKELY(eng->num_free <= 1 || (!eng->gc_depth && eng->num_free < eng->gc_free_floor))) {
    eng->stack_ptr = sp;
    eng->bump_ptr = eng->bump_end = 0;
    gc_for(eng, 1);
  }
  bump_refill_body(eng);
  return eng->bump_ptr++;
}

static NOINLINE struct node2
ev_alloc2(struct engine *eng, NODEPTR *sp, struct node *bp, struct node *be)
{
  struct node2 r;
  if (UNLIKELY(2 >= eng->num_free + (counter_t)(be - bp) || (!eng->gc_depth && eng->num_free < eng->gc_free_floor))) {
    eng->stack_ptr = sp;
    eng->bump_ptr = bp;
    eng->bump_end = be;
    gc_for(eng, 2);
    bp = be = 0;
  }
  if (bp < be) {
    r.p0 = bp++;
  } else {
    bump_refill_body(eng);
    bp = eng->bump_ptr;
    be = eng->bump_end;
    r.p0 = bp++;
  }
  if (bp < be) {
    r.p1 = bp++;
  } else {
    bump_refill_body(eng);
    bp = eng->bump_ptr;
    be = eng->bump_end;
    r.p1 = bp++;
  }
  eng->bump_ptr = bp;
  eng->bump_end = be;
  return r;
}

static NOINLINE struct node3
ev_alloc3(struct engine *eng, NODEPTR *sp, struct node *bp, struct node *be)
{
  struct node3 r;
  if (UNLIKELY(3 >= eng->num_free + (counter_t)(be - bp) || (!eng->gc_depth && eng->num_free < eng->gc_free_floor))) {
    eng->stack_ptr = sp;
    eng->bump_ptr = bp;
    eng->bump_end = be;
    gc_for(eng, 3);
    bp = be = 0;
  }
  eng->bump_ptr = bp;
  eng->bump_end = be;
  r.p0 = alloc_node_ptr(eng);
  r.p1 = alloc_node_ptr(eng);
  r.p2 = alloc_node_ptr(eng);
  return r;
}
#else  /* BUMP_ALLOC */
#define EV_SAVE_BUMP() do { } while(0)
#define EV_LOAD_BUMP() do { } while(0)
#endif  /* BUMP_ALLOC */
#define EV_SAVE() do { eng->stack_ptr = REG(stack_ptr); eng->glob_slice = REG(glob_slice); EV_SAVE_BUMP(); } while(0)
#define EV_LOAD() do { REG(stack_ptr) = eng->stack_ptr; REG(glob_slice) = eng->glob_slice; EV_LOAD_BUMP(); } while(0)

#undef GCCHECK
#define GCCHECK(k) do { if (!((k) < eng->num_free) || (!eng->gc_depth && eng->num_free < eng->gc_free_floor)) { EV_SAVE(); gc_for(eng, (k)); EV_LOAD(); } } while(0)
#define EV_RAISE(e) do { EV_SAVE(); raise_rts(eng, e); } while(0)

#if defined(__EMSCRIPTEN__)
/* With -sWASM=0 (JavaScript only) binaryen inlines evalprimop and evalprimret,
 * which have a single caller each, into evali in spite of NOINLINE.  V8 does not
 * optimize the result ("Function is too big to be optimized"), so all of evali
 * runs slowly.  A call through a volatile pointer cannot be inlined. */
static struct prim_res (* const volatile evalprimop_p)(struct engine *, NODEPTR, enum node_tag, NODEPTR *) = evalprimop;
static struct prim_res (* const volatile evalprimret_p)(struct engine *, NODEPTR, enum node_tag) = evalprimret;
#define EVALPRIMOP evalprimop_p
#define EVALPRIMRET evalprimret_p
#else
#define EVALPRIMOP evalprimop
#define EVALPRIMRET evalprimret
#endif

/* Inside evali the cached fields are locals */
#undef REG
#define REG(f) f

/* Evaluate a node, returns when the node is in WHNF. */
NODEPTR
evali(struct engine *eng, NODEPTR an)
{
  /* The cached engine fields, see above. */
  NODEPTR *stack_ptr = eng->stack_ptr;
  int glob_slice = eng->glob_slice;
#if STACKOVL
  NODEPTR * const stack_limit = eng->stack_limit;
#endif  /* STACKOVL */
#if BUMP_ALLOC
  struct node *bump_ptr = eng->bump_ptr;
  struct node *bump_end = eng->bump_end;
#endif  /* BUMP_ALLOC */
  NODEPTR n = an;
  NODEPTR *stk = stack_ptr;
  NODEPTR x, y, z, w;
  enum node_tag tag;

  //fprintf(stderr, "evali enter stk=%d\n", (int)stk);

#if MAXSTACKDEPTH
  counter_t old_cur_c_stack = eng->cur_c_stack;
  if (++eng->cur_c_stack > eng->max_c_stack)
    eng->max_c_stack = eng->cur_c_stack;
#endif

/* Control macros for evali.
 * GOAP and GOAP2_P run right after popping k >= 1 (or k >= 2) spine entries
 * with n = TOP(-1), so n is already in place on the stack and net stack growth
 * is <= 0 (no STACKOVL check, no rewriting n, no reloading FUN(n)/FUN(m)).
 */
#define RET do { goto ret; } while(0)
#define GOIND(x) do { NODEPTR _x = (x); SETIND(n, _x); n = _x; goto top; } while(0)
#define GOAP(f,a) do { \
    NODEPTR _f = (f), _a = (a); \
    FUN(n) = _f; ARG(n) = _a; \
    --REG(stack_ptr); \
    XASSERT(STACK_ABOVE(stk) >= 1 && eq_NODEPTR(TOP(0), n)); \
    n = _f; \
    goto top; \
  } while(0)
#define GOAP2_P(p,f,a,b) do { \
    NODEPTR _f = (f), _a = (a), _b = (b); \
    NODEPTR _m = mk_ap_node((p), _f, _a); \
    FUN(n) = _m; ARG(n) = _b; \
    REG(stack_ptr) -= 2; \
    XASSERT(STACK_ABOVE(stk) >= 2 && eq_NODEPTR(TOP(1), n)); \
    TOP(0) = _m; \
    n = _f; \
    goto top; \
  } while(0)
#if BUMP_ALLOC
#define ALLOC1(p0) do { \
    if (UNLIKELY(REG(bump_ptr) == REG(bump_end))) { (p0) = ev_alloc1(eng, REG(stack_ptr)); EV_LOAD_BUMP(); } \
    else { (p0) = REG(bump_ptr)++; } \
  } while(0)
#define ALLOC2(p0, p1) do { \
    if (UNLIKELY(REG(bump_end) - REG(bump_ptr) < 2)) { struct node2 _r = ev_alloc2(eng, REG(stack_ptr), REG(bump_ptr), REG(bump_end)); EV_LOAD_BUMP(); (p0) = _r.p0; (p1) = _r.p1; } \
    else { (p0) = REG(bump_ptr); (p1) = REG(bump_ptr) + 1; REG(bump_ptr) += 2; } \
  } while(0)
#define ALLOC3(p0, p1, p2) do { \
    if (UNLIKELY(REG(bump_end) - REG(bump_ptr) < 3)) { struct node3 _r = ev_alloc3(eng, REG(stack_ptr), REG(bump_ptr), REG(bump_end)); EV_LOAD_BUMP(); (p0) = _r.p0; (p1) = _r.p1; (p2) = _r.p2; } \
    else { (p0) = REG(bump_ptr); (p1) = REG(bump_ptr) + 1; (p2) = REG(bump_ptr) + 2; REG(bump_ptr) += 3; } \
  } while(0)
#else
#define ALLOC1(p0)         do { GCCHECK(1); (p0) = alloc_node_ptr(eng); } while(0)
#define ALLOC2(p0, p1)     do { GCCHECK(2); (p0) = alloc_node_ptr(eng); (p1) = alloc_node_ptr(eng); } while(0)
#define ALLOC3(p0, p1, p2) do { GCCHECK(3); (p0) = alloc_node_ptr(eng); (p1) = alloc_node_ptr(eng); (p2) = alloc_node_ptr(eng); } while(0)
#endif

 top:
  /*pp(stdout, an);*/
  if (--glob_slice <= 0) {
    EV_SAVE();
    n = slice_end(eng, n);
    EV_LOAD();
  }
  for(;;) {
    if (is_VIRT(n)) {
      /* A virtual pointer, i.e., a combinator, primop, constructor, etc. */
      tag = get_VIRT_TAG(n);
      break;
    }
    NODEPTR f = FUN(n);
    if (is_AP(f)) {
      /* follow AP nodes down the spine */
      PUSH(n);
      n = f;
      continue;
    }
    if (f.node_bits > MK_DATA_TAG(D_JIT)) {
      /* Compact 1-cell C_0_2 / C_1_2 */
      if (STACK_ABOVE(stk) >= 1 && is_VIRT(TOP(0))) {
        enum node_tag ltag = get_VIRT_TAG(TOP(0));
        if (ltag == V_LOOKD || ltag == V_LOOKS) {
          int k = compact2_tag(n);
          NODEPTR p = TOP(0);
          NODEPTR fk;
          int fidx, npop;
          if (ltag == V_LOOKD) {
            fidx = 1 + k;
            npop = 2 + get_CASE_size(p);
          } else {
            struct case_arity *c = get_case_arity(eng, p);
            int lo = 0, hi = c->m;
            npop = 3 + c->m;
            for (;;) {
              if (lo >= hi) {
                fk = ARG(TOP(1));
                POP(npop);
                n = TOP(-1);
                GOIND(fk);
              }
              int mid = (lo + hi) / 2;
              int ki = c->tags[mid];
              if (ki == k) {
                fidx = 2 + mid;
                break;
              } else if (ki < k) {
                lo = mid + 1;
              } else {
                hi = mid;
              }
            }
          }
          struct node *p0;
          PUSH(n);              /* protect n across ALLOC1 -> GC */
          ALLOC1(p0);
          n = POPTOP();
          NODEPTR e0 = compact2_e0(n);
          NODEPTR e1 = compact2_e1(n);
          fk = ARG(TOP(fidx));
          POP(npop);
          n = TOP(-1);
          GOAP2_P(p0, fk, e0, e1);
        }
      }
      RET;
    }
    tag = get_DATA_TAG(f);
    if (tag == D_IND) {
      /* Follow and short-circuit the chain of indirections. */
      NODEPTR on = n;
      do {
        n = ARG(n);
      } while (is_DATA_NODE(n, D_IND));
      ARG(on) = n;              /* short-circuit; on is still an IND */
      continue;                 /* n can be an AP node */
    }
    break;
  }
  /* Invariant: at this point n=current node, tag=get_XTAG(n), and tag is not X_AP or D_IND */

  //printf("%s %d\n", tag_names[tag], (int)stack_ptr);
  //if (stack_ptr < -1)
  //  ERR("stack_ptr");
  switch (tag) {
  case X_AP:   PUSH(n);
    n = FUN(n); goto top;

  case D_INT:    RET;
  case D_DBL:    RET;
  case D_INT64:  RET;
  case D_FLT32:  RET;
  case D_PTR:    RET;
  case D_FUNPTR: RET;
  case D_FORPTR: RET;
  case D_ARR:    RET;
  case D_THID:   RET;
  case D_MVAR:   RET;
  case D_WEAK:   RET;
  case D_JIT:    ERR("D_JIT in C eval");
  case D_BADDYN: ERR1("FFI unknown %s", CSTR(n));

  /*
   * Some of these reductions, (e.g., Z x y = K (x y)) are there to avoid
   * that increase in arity that some "optimizations" in Abstract.hs
   * stop reductions from happening.  This can be important for "full laziness".
   * In practice, these reductions almost never happen, but there they are anyway. :)
   */
  case T_S:    { struct node *p0, *p1; CHECK(3); ALLOC2(p0, p1); POPARG3; GOAP2_P(p0, x, z, mk_ap_node(p1, y, z)); }             /* S x y z = x z (y z) */
  case T_SS:   { struct node *p0, *p1, *p2; CHECK(4); ALLOC3(p0, p1, p2); POPARG4; GOAP2_P(p0, x, mk_ap_node(p1, y, w), mk_ap_node(p2, z, w)); } /* S' x y z w = x (y w) (z w) */
  case T_K:                CHKARG2; GOIND(x);                                             /* K x y = *x */
  case T_A:                CHKARG2; GOIND(y);                                             /* A x y = *y */
  case T_U:                CHKARG2; GOAP(y, x);                                           /* U x y = y x */
  case T_I:                CHKARG1; GOIND(x);                                             /* I x = *x */
  case T_COMPILE:          CHKARG2; GOIND(y);                                             /* compile d x = *x */
  case T_Y:                CHKARG1; GOAP(x, n);                                           /* n@(Y x) = x n */
  case T_B:    { struct node *p0; CHECK(3); ALLOC1(p0); POPARG3; GOAP(x, mk_ap_node(p0, y, z)); }                              /* B x y z = x (y z) */
  /* Under-applied B' x y = B (x y) and Z x y = K (x y) rarely occur during
   * evaluation, so they are handled by GC reductions (and JIT extraction) instead. */
  case T_BB:   { struct node *p0, *p1; CHECK(4); ALLOC2(p0, p1);
                 NODEPTR bxy = TOP(1), p0n; p0n.node_ptr = p0; POPARG4;
                 FUN(bxy) = combB; ARG(bxy) = p0n;                                                                              /* share B' x y = B (x y) */
                 GOAP2_P(p0, x, y, mk_ap_node(p1, z, w));                                                                       /* B' x y z w = x y (z w) */
               }
  case T_Z:    { CHECK(3); NODEPTR zxy = TOP(1); POPARG3;
                 FUN(zxy) = combK; ARG(zxy) = n;                                                                                /* share Z x y = K (x y) */
                 GOAP(x, y);                                                                                                    /* Z x y z = x y */
               }
  t_c:
  case T_C:    { struct node *p0; CHECK(3); ALLOC1(p0); POPARG3; GOAP2_P(p0, x, z, y); }                                       /* C x y z = x z y */
  case T_CC:   { struct node *p0, *p1; CHECK(4); ALLOC2(p0, p1); POPARG4; GOAP2_P(p0, x, mk_ap_node(p1, y, w), z); }           /* C' x y z w = x (y w) z */
  t_p:
  case T_P:    { struct node *p0; CHECK(3); ALLOC1(p0); POPARG3; GOAP2_P(p0, z, x, y); }                                       /* P x y z = z x y */
  /* Under-applied R x y = C y x rarely occurs during evaluation,
   * so it is handled by GC reductions instead. */
  case T_R:    { struct node *p0; CHECK(3); ALLOC1(p0); POPARG3; GOAP2_P(p0, y, z, x); }                                       /* R x y z = y z x */
  case T_O:    { struct node *p0; CHECK(4); ALLOC1(p0); POPARG4; GOAP2_P(p0, w, x, y); }                                       /* O x y z w = w x y */
  /* Under-applied K2 x y = K x and C'B x y z = B (x z) y rarely occur during
   * evaluation, so they are handled by GC reductions (and JIT extraction) instead. */
  case T_K2:   { CHKARG3; GOIND(x); }                                                           /* K2 x y z = *x */
  case T_CCB:  { struct node *p0, *p1; CHECK(4); ALLOC2(p0, p1); POPARG4; GOAP2_P(p0, x, z, mk_ap_node(p1, y, w)); } /* C'B x y z w = x z (y w) */

    /*
     * Strict primitives require evaluating the arguments before we can proceed.
     * The easiest way to do this is to just recursively call evali() for each argument.
     * The drawback of this is that it uses a lot of C stack.  (E.g., recompiling MicroHs
     * uses a stack depth of 1800).
     * Instead we use the following scheme:
     *  When we find a strict binary (int) primitive we push T_BININT2,
     *  set n=second argument.
     *  Continue evaluation of n.
     *  When n is finally evaluated and we are about to return we check if the stack top is T_BININT2.
     *  If so, change the stack top to T_BININT1,
     *  set n=first argument.
     *  Continue evaluation of n.
     *  When n is finally evaluated and we are about to return we check if the stack top is T_BININT1.
     *  If so, we know that both arguments are now evaluated, and we perform the strict operation.
     * If we switch threads at any time during this the BININT1/2 on top of the stack will be lost,
     * but this doesn't matter; the operation is there and we will find it and redo BININT2 again.
     *
     * On my desktop machine this is about 3% slower, on my laptop (Apple M1) it is about 3% faster.
     *
     * Pictorially for BININT
     *  Before the code below:
     *  ----
     *  | --------> @
     *  ----       / \
     *  | ------> @   y
     *  ----     / \
     *  n ----> ADD x
     *
     * After
     *  ----
     *  | --------> @
     *  ----       / \
     *  | ------> @   y
     *  ----     / \
     *  | ->BI2 ADD x
     *  ----        ^
     *  n ----------|
     *
     *  x becomes an INT, stack is not empty, BININT2 found on top
     *  ----
     *  | --------> @
     *  ----       / \
     *  | ------> @   y
     *  ----     / \
     *  | ->BI2 ADD INT
     *  ----        ^
     *  n ----------|
     *
     *  After
     *  ----
     *  | --------> @
     *  ----       / \
     *  | ------> @   y
     *  ----     / \    \
     *  | ->BI1 ADD INT  |
     *  ----             |
     *  n ---------------|
     *
     *  y becomes an INT, stack is not empty, BININT1 found on top
     *  do arithmetic
     *  ----
     *  | --------> @
     *  ----       / \
     *  | ------> @   INT
     *  ----     / \    \
     *  | ->BI1 ADD INT  |
     *  ----             |
     *  n ---------------|
     *
     *  ----
     *  n -------> INT(x+y)
     */
  case T_ADD:
  case T_SUB:
  case T_MUL:
  case T_QUOT:
  case T_REM:
  case T_SUBR:
  case T_UADD:
  case T_USUB:
  case T_UMUL:
  case T_UQUOT:
  case T_UREM:
  case T_USUBR:
  case T_AND:
  case T_OR:
  case T_XOR:
  case T_SHL:
  case T_SHR:
  case T_ASHR:
  case T_EQ:
  case T_NE:
  case T_LT:
  case T_LE:
  case T_GT:
  case T_GE:
  case T_ICMP:
  case T_ULT:
  case T_ULE:
  case T_UGT:
  case T_UGE:
  case T_UCMP:
    CHECK(2);
    n = ARG(TOP(1));
    if (is_DATA_NODE(n, D_INT)) {
      n = ARG(TOP(0));
      PUSH(combBININT1);
      if (is_DATA_NODE(n, D_INT))
        goto binint1;
    } else {
      PUSH(combBININT2);
    }
    goto top;

  case T_NEG:
  case T_UNEG:
  case T_INV:
  case T_POPCOUNT:
  case T_CLZ:
  case T_CTZ:
    CHECK(1);
    n = ARG(TOP(0));
    PUSH(combUNINT1);
    goto top;

  case T_SEQ:  CHECK(2); EV_SAVE(); evali(eng, ARG(TOP(0))); EV_LOAD(); POP(2); n = TOP(-1); y = ARG(n); GOIND(y); /* seq x y = eval(x); y */

  case T_IO_BIND:
    goto t_c;
  case T_IO_RETURN:
    goto t_p;
  case T_IO_THEN:
    {
      struct node *p0, *p1;
      CHECK(3);
      ALLOC2(p0, p1);
      POPARG3;
      GOAP2_P(p0, x, z, mk_ap_node(p1, combK, y));
    }

  /* The scrutinee is the last argument:
   *   CASED_a0_..._a{m-1} f0 ... f{m-1} e
   *   CASES_k1_n1_..._km_nm d f1 ... fm e
   * Push a virtual LOOKx as a continuation marker and evaluate e:
   * LOOKD_m, or LOOKS with the same table entry as the CASES.
   * The arms stay where they are on the stack.
   * Nothing is allocated, and no heap node is written.
   */
  case V_CASED:
    {
      int m = get_case_arity(eng, n)->m;
      CHECK(m + 1);
      n = ARG(TOP(m));
      PUSH(mk_CASE(V_LOOKD, m));
      goto top;
    }
  case V_CASES:
    {
      uint32_t i = get_case_index(n);
      int m = eng->case_arities[i].m;
      CHECK(m + 2);
      n = ARG(TOP(m + 1));
      PUSH(mk_CASE(V_LOOKS, i));
      goto top;
    }
  case V_LOOKD:
  case V_LOOKS:
    RET;
  case V_CONSTR:
    {
      int k, nn;
      get_CON_info(n, &k, &nn);
      /* Compact saturated C_0_2 / C_1_2 in place when returning WHNF (no waiting LOOK). */
      if (nn == 2 && k <= 1 && STACK_ABOVE(stk) >= 2 &&
          (STACK_ABOVE(stk) == 2 || !is_VIRT(TOP(2)) ||
           (get_VIRT_TAG(TOP(2)) != V_LOOKD && get_VIRT_TAG(TOP(2)) != V_LOOKS))) {
        NODEPTR outer = TOP(1);
        set_COMPACT2(outer, k, ARG(TOP(0)), ARG(outer));
        POP(2);
        n = outer;
        RET;
      }
      /* Stack layout when there is a case waiting:
       *   TOP(0) .. TOP(nn-1)   constructor spine, ARG(TOP(i)) is field i
       *   TOP(nn)               LOOKx_m marker
       *   TOP(nn+1) ...         the case spine, the last one is the case redex
       */
      CHECK(nn+1);
      NODEPTR p = TOP(nn);
      if (!is_VIRT(p))
        FATAL("CONSTR: no LOOK");
      enum node_tag ltag = get_VIRT_TAG(p);
      NODEPTR fk;
      int fidx;                 /* stack index of the selected arm */
      int npop;                 /* number of stack entries to pop, the last one is the case redex */
      if (ltag == V_LOOKD) {
        /* CONSTR_k_n e1 ... en LOOKD_m (CASED_a0_..._a{m-1} f0 ... f{m-1} _)  -->  fk e1 ... en */
        fidx = nn + 1 + k;
        npop = nn + 2 + get_CASE_size(p);
      } else if (ltag == V_LOOKS) {
        /* CONSTR_k_n e1 ... en LOOKS (CASES_k1_n1_..._km_nm d f1 ... fm _)  -->  fj e1 ... en, when kj is k
         *                                                                  -->  d, when no kj is k
         * The constructor numbers are increasing, so use binary search.
         */
        struct case_arity *c = get_case_arity(eng, p);
        int lo = 0, hi = c->m;  /* search arms [lo, hi) */
        npop = nn + 3 + c->m;
        for (;;) {
          if (lo >= hi) {
            /* Not found, use the default, which takes no arguments. */
            fk = ARG(TOP(nn + 1));
            POP(npop);
            n = TOP(-1);
            GOIND(fk);
          }
          int mid = (lo + hi) / 2;
          int ki = c->tags[mid];
          if (ki == k) {
            fidx = nn + 2 + mid;
            break;
          } else if (ki < k) {
            lo = mid + 1;
          } else {
            hi = mid;
          }
        }
      } else {
        FATAL1("CONSTR: no LOOK, found %s", TAGNAME(ltag));
      }
      if (nn == 0) {
        fk = ARG(TOP(fidx));
        POP(npop);
        n = TOP(-1);
        GOIND(fk);
      }
      /* Specialize the common 1- and 2-field constructors (e.g., Just, (:), (,)):
       * nn == 1 avoids the allocation check and loop, and nn == 2 uses GOAP2_P to
       * push the constructed AP node directly onto the stack instead of writing it
       * out and immediately unwinding it back from memory. */
      if (nn == 1) {
        fk = ARG(TOP(fidx));
        x = ARG(TOP(0));
        POP(npop);
        n = TOP(-1);
        GOAP(fk, x);
      }
      if (nn == 2) {
        struct node *p0;
        ALLOC1(p0);
        fk = ARG(TOP(fidx));
        x = ARG(TOP(0));
        y = ARG(TOP(1));
        POP(npop);
        n = TOP(-1);
        GOAP2_P(p0, fk, x, y);
      }
      /* Build fk e1 ... e{n-1}, and overwrite the case redex with (fk e1 ... e{n-1}) en.
       * This allocates n-1 nodes, and needs no indirection. */
#if BUMP_ALLOC
      if (UNLIKELY(bump_end - bump_ptr < nn - 1)) {
        fk = ev_constr_alloc(eng, stack_ptr, bump_ptr, bump_end, fidx, nn);
        EV_LOAD_BUMP();
      } else {
        fk = ARG(TOP(fidx));
        for (int i = 0; i < nn - 1; i++)
          fk = mk_ap_node(bump_ptr++, fk, ARG(TOP(i)));
      }
#else
      GCCHECK(nn - 1);
      fk = ARG(TOP(fidx));
      for (int i = 0; i < nn - 1; i++)
        fk = new_ap(eng, fk, ARG(TOP(i)));
#endif
      NODEPTR en = ARG(TOP(nn - 1));
      POP(npop);
      n = TOP(-1);
      GOAP(fk, en);
    }

  default:
    {
      /* Every other primitive */
      EV_SAVE();
      struct prim_res pr = EVALPRIMOP(eng, n, tag, stk);
      EV_LOAD();
      n = pr.n;
      if (pr.next == PRIM_TOP)
        goto top;
      goto ret;
    }
  }


 ret:
  if (stack_ptr != stk) {
    // In this case, n was an AP that got pushed and potentially
    // updated.
    uvalue_t xu, yu, ru;
    NODEPTR p;
    NODEPTR top0 = TOP(0);

    if (!is_VIRT(top0))
      goto ret_done;
    tag = get_VIRT_TAG(top0);
    switch (tag) {
    case T_BININT2:
      n = ARG(TOP(1));
      TOP(0) = combBININT1;
      goto top;

    case T_BININT1:
      /* First argument */
#if SANITY
      if (!is_DATA_NODE(n, D_INT))
        FATAL("BININT 0");
#endif  /* SANITY */
    binint1:
      xu = (uvalue_t)GETVALUE(n);
      /* Second argument */
      y = ARG(TOP(2));
      while (is_DATA_NODE(y, D_IND))
        y = ARG(y);
#if SANITY
      if (!is_DATA_NODE(y, D_INT))
        FATAL("BININT 1");
#endif  /* SANITY */
      yu = (uvalue_t)GETVALUE(y);
      p = FUN(TOP(1));
      POP(3);
      n = TOP(-1);
      while (is_DATA_NODE(p, D_IND))
        p = ARG(p);
      if (!is_VIRT(p))
        FATAL("BININT");
      switch (get_VIRT_TAG(p)) {
      case T_ADD:   ADD_OVERFLOW(value_t, ru, xu, yu, EV_RAISE); break;
      case T_SUB:   SUB_OVERFLOW(value_t, ru, xu, yu, EV_RAISE); break;
      case T_MUL:   MUL_OVERFLOW(value_t, ru, xu, yu, EV_RAISE); break;
      case T_SUBR:  SUB_OVERFLOW(value_t, ru, yu, xu, EV_RAISE); break;
      case T_QUOT:  if (yu == 0)
                      EV_RAISE(exn_dividebyzero);
                    else if ((value_t)xu == VALUE_MIN && (value_t)yu == -1)
                      EV_RAISE(exn_overflow);
                    else
                      ru = (uvalue_t)((value_t)xu / (value_t)yu);
                    break;
      case T_REM:   if (yu == 0)
                      EV_RAISE(exn_dividebyzero);
                    else if ((value_t)yu == -1) /* MIN % -1 traps on x86 */
                      ru = 0;
                    else
                      ru = (uvalue_t)((value_t)xu % (value_t)yu);
                    break;
      case T_UADD:  ru = xu + yu; break;
      case T_USUB:  ru = xu - yu; break;
      case T_UMUL:  ru = xu * yu; break;
      case T_USUBR: ru = yu - xu; break;
      case T_UQUOT: if (yu == 0)
                      EV_RAISE(exn_dividebyzero);
                    else
                      ru = xu / yu;
                    break;
      case T_UREM:  if (yu == 0)
                      EV_RAISE(exn_dividebyzero);
                    else
                      ru = xu % yu;
                    break;
      case T_AND:   ru = xu & yu; break;
      case T_OR:    ru = xu | yu; break;
      case T_XOR:   ru = xu ^ yu; break;
      case T_SHL:   ru = xu << yu; break;
      case T_SHR:   ru = xu >> yu; break;
      case T_ASHR:  ru = (uvalue_t)((value_t)xu >> yu); break;

      case T_EQ:    GOBOOL(xu == yu);
      case T_NE:    GOBOOL(xu != yu);
      case T_ULT:   GOBOOL(xu <  yu);
      case T_ULE:   GOBOOL(xu <= yu);
      case T_UGT:   GOBOOL(xu >  yu);
      case T_UGE:   GOBOOL(xu >= yu);
      case T_UCMP:  GOIND(xu <  yu ? combLT   : xu > yu ? combGT : combEQ);
      case T_LT:    GOBOOL((value_t)xu <  (value_t)yu);
      case T_LE:    GOBOOL((value_t)xu <= (value_t)yu);
      case T_GT:    GOBOOL((value_t)xu >  (value_t)yu);
      case T_GE:    GOBOOL((value_t)xu >= (value_t)yu);
      case T_ICMP:  GOIND((value_t)xu <  (value_t)yu ? combLT   : (value_t)xu > (value_t)yu ? combGT : combEQ);

      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("BININT");
      }
      SETINT(n, (value_t)ru);
      goto ret;

    case T_UNINT1:
      /* The argument */
#if SANITY
      if (!is_DATA_NODE(n, D_INT))
        FATAL("UNINT 0");
#endif
      xu = (uvalue_t)GETVALUE(n);
      p = FUN(TOP(1));
      POP(2);
      n = TOP(-1);
      while (is_DATA_NODE(p, D_IND))
        p = ARG(p);
      if (!is_VIRT(p))
        FATAL("UNINT");
      switch (get_VIRT_TAG(p)) {
      case T_NEG:
#if WANT_OVERFLOW
                       if ((value_t)xu == VALUE_MIN) EV_RAISE(exn_overflow);
#endif
                       ru = -xu; break;
      case T_UNEG:     ru = -xu; break;
      case T_INV:      ru = ~xu; break;
      case T_POPCOUNT: ru = POPCOUNT(xu); break;
      case T_CLZ:      ru = CLZ(xu); break;
      case T_CTZ:      ru = CTZ(xu); break;
      default:
        //fprintf(stderr, "tag=%d\n", get_XTAG(FUN(TOP(0))));
        FATAL("UNINT");
      }
      SETINT(n, (value_t)ru);
      goto ret;

#if WANT_INT64
    case T_BININT64_2:
    case T_BININT64_1:
    case T_UNINT64_1:
#endif  /* WANT_INT64 */
#if WANT_FLOAT32
    case T_BINFLT2:
    case T_BINFLT1:
    case T_UNFLT1:
#endif  /* WANT_FLOAT32 */
#if WANT_FLOAT64
    case T_BINDBL2:
    case T_BINDBL1:
    case T_UNDBL1:
#endif  /* WANT_FLOAT64 */
    case T_BINBS2:
    case T_BINBS1:
#if WANT_GMP || WANT_IMATH
    case T_BINZ2:
    case T_BINZ1:
    case T_UNZ1:
#endif  /* WANT_GMP || WANT_IMATH */
      {
        EV_SAVE();
        struct prim_res pr = EVALPRIMRET(eng, n, tag);
        EV_LOAD();
        n = pr.n;
        if (pr.next == PRIM_TOP)
          goto top;
        goto ret;
      }

    default:
    ret_done:
      stack_ptr = stk;
      n = TOP(-1);
    }
  }
#if MAXSTACKDEPTH
  eng->cur_c_stack = old_cur_c_stack; /* reset rather than counting down, in case of longjump */
#endif
  //fprintf(stderr, "evali exit stack_ptr=%d\n", (int)stack_ptr);
#if EXTRASANITY
  if (!is_whnf(eng, n))
    FATAL("evali: the result is not in WHNF");
#endif
  EV_SAVE();
  return n;
}

/* Back to the normal versions */
#undef REG
#define REG(f) (eng->f)
#undef GCCHECK
#define GCCHECK(n) eng_gc_check(eng, (n))
#endif  /* !HAS_ASM */

/* The message of an RTS generated exception. */
static const char *
rts_exn_msg(enum rts_exn eexn)
{
  static const char * const msgs[] =
    { "stack overflow",
      "heap overflow",
      "thread killed",
      "user interrupt",
      "DivideByZero",
      "blocked MVar",
      "blocked STM",
      "arithmetic overflow",
      "Serialize",
      "Deserialize",
      "<<loop>>",
    };
  if (eexn < 0 || eexn >= exn_last)
    return "unknown";
  return msgs[eexn];
}

static const char *
exn_msg(struct engine *eng, NODEPTR exn)
{
  if (get_XTAG(exn) == D_INT) {
    /* This is the special hack for RTS generated exception, represented by a D_INT */
    return rts_exn_msg(GETVALUE(exn));
  }
  /* just overwrite the top stack element, we don't need it */
  CLEARSTK();
  GCCHECKSAVE(exn, 1);
  PUSH(new_ap(eng, eng->combShowExn, exn));    /* TOP(0) = (combShowExn exn) */
  NODEPTR x = evali(eng, TOP(0));         /* evaluate it */
  const char *msg = evalstring(eng, x).bs_array; /* and convert to a C string */
  POP(1);
  return msg;
}

static void free_engine_ex(struct engine *eng, bool clean);

NORETURN static void die_msg(struct engine *eng, const char *msg, bool free_msg);

NORETURN void
die_exn(struct engine *eng, NODEPTR exn)
{
  /* No handler:
   * First convert the exception to a string by calling displaySomeException.
   * The display function compiles to combShowExn, so we need to build
   * (combShowExn exn) and evaluate it.
   */
  bool is_rts = get_XTAG(exn) == D_INT;
  eng->in_raise = true;
  die_msg(eng, exn_msg(eng, exn), !is_rts);
}

/* End the program (or just this engine, if not glob_engine) because of an
 * uncaught exception, with message msg. */
NORETURN
static void
die_msg(struct engine *eng, const char *msg, bool free_msg)
{
#if WANT_STDIO
  int code;
  bool quiet = false;
  /* A horrible hack until we get proper exceptions */
  if (strcmp(msg, "ExitSuccess") == 0) {
    code = 0;
    quiet = true;
  } else if (strncmp(msg, "ExitFailure ", 12) == 0) {
    code = atoi(msg + 12);
    quiet = true;
  } else {
    code = 1;
  }
#if WANT_ENGINES
  if (!eng->is_glob_engine) {
    if (!quiet)
      fprintf(stderr, "\n%s [engine %"PRIvalue"]: uncaught exception: %s\n",
              eng->params.argv[0], eng->id, msg);
    if (free_msg)
      FREE((void *)msg);
    free_engine_ex(eng, true);
    thrd_exit(code);
  }
#endif
  if (!quiet)
    fprintf(stderr, "\n%s: uncaught exception: %s\n", eng->params.argv[0], msg);
  if (free_msg)
    FREE((void *)msg);
  EXIT(code);
#else  /* WANT_STDIO */
  (void)eng;
  (void)free_msg;
  ERR1("mhs error: %s", msg);
#endif  /* WANT_STDIO */
}

#if WANT_ARGS
heapoffs_t
memsize(const char *p)
{
  heapoffs_t n = 0;
  while (isdigit((unsigned char)*p)) {
    n = n * 10 + (heapoffs_t)(*p - '0');
    p++;
  }
  switch (*p) {
  case 'k': case 'K': n *= 1000; break;
  case 'm': case 'M': n *= 1000000; break;
  case 'g': case 'G': n *= 1000000000; break;
  default: break;
  }
  return n;
}
#endif

extern const uint8_t *combexpr;
extern const int combexprlen;

/*
 * Open the code of the program: the code that is compiled into the binary,
 * or else the file fn, if there is one.  Returns 0 if there is no code.
 */
static BFILE *
open_code(const char *fn, size_t *sizep)
{
  if (combexpr) {
    /* The code is in memory, create a memory buffer BFILE */
    *sizep = combexprlen;
    return openb_rd_mem(combexpr, combexprlen);
  }
#if WANT_STDIO && WANT_ARGS
  if (fn) {
    /* Open a regular file */
    FILE *f = fopen(fn, "rb");
    if (!f)
      FATAL1("file not found %s", fn);
    fseek(f, 0, SEEK_END);
    *sizep = ftell(f);          /* find its size */
    rewind(f);
    return add_FILE(f);
  }
#endif
  return 0;
}

/* Process-wide one-time initialization (platform setup, clocks, signals,
 * immutable primop lookup tables, runtime mutex, and the JS bridge). */
static void
init_runtime_once_body(void)
{
#if 0
  /* MINGW doesn't do buffering right */
  setvbuf(stdout, NULL, _IOLBF, BUFSIZ);
  setvbuf(stderr, NULL, _IONBF, BUFSIZ);
#endif

#if WANT_THREADS
  if (mtx_init(&runtime_mtx, mtx_plain) != thrd_success)
    FATAL("init_runtime_once: mtx_init");
#endif
#if WANT_JIT && WANT_ENGINES
  if (mtx_init(&jit_mtx, mtx_plain) != thrd_success)
    FATAL("init_runtime_once: jit_mtx");
#endif

#ifdef INITIALIZATION
  main_setup(); /* Do platform specific start-up. */
#endif

#ifdef CLOCK_INIT
  CLOCK_INIT();
#endif

#if WANT_SIGINT
  {
    (void)signal(SIGINT, handle_sigint);
    sigset_t set;
    sigemptyset(&set);
    sigaddset(&set, SIGINT);
    sigprocmask(SIG_UNBLOCK, &set, NULL);
  }
#endif

  init_tables();

#if defined(__EMSCRIPTEN__)
  js_init();
#endif
}

static void
init_runtime_once(void)
{
#if WANT_THREADS
  static once_flag runtime_init_once = ONCE_FLAG_INIT;
  call_once(&runtime_init_once, init_runtime_once_body);
#else
  static bool runtime_inited = false;
  if (!runtime_inited) {
    runtime_inited = true;
    init_runtime_once_body();
  }
#endif
}

#if WANT_ENGINES
/* Allocate a new monotonic engine ID and insert its entry into the registry.
 * Returns NULL on allocation/init failure (never calls ERR).
 * Must be called after init_runtime_once(), with runtime_mtx NOT held. */
static struct engine_entry *
registry_alloc_try(void)
{
  struct engine_entry *ee = CALLOC(1, sizeof *ee);
  if (!ee)
    return 0;
#if WANT_C11_ATOMICS
  atomic_init(&ee->ee_has_msg, false);
#endif
#if !WANT_IO_POLL
  if (cnd_init(&ee->ee_wake) != thrd_success) {
    FREE(ee);
    return 0;
  }
#endif
  mtx_lock(&runtime_mtx);
  engine_id_t id = next_engine_id++;
  if (id <= NO_ENGINE_ID) {
    mtx_unlock(&runtime_mtx);
#if !WANT_IO_POLL
    cnd_destroy(&ee->ee_wake);
#endif
    FREE(ee);
    FATAL("engine ID overflow");
  }
  ee->ee_id = id;
  size_t b = (size_t)id & (ENGINE_HASH_BUCKETS - 1);
  ee->ee_next = engine_registry[b];
  engine_registry[b] = ee;
  mtx_unlock(&runtime_mtx);
  return ee;
}

static struct engine_entry *
registry_alloc(void)
{
  struct engine_entry *ee = registry_alloc_try();
  if (!ee)
    ERR("registry_alloc");
  return ee;
}

/* Look up an engine entry by ID.  Caller must hold runtime_mtx. */
static struct engine_entry *
registry_lookup(engine_id_t id)
{
  if (id <= NO_ENGINE_ID)
    return 0;
  size_t b = (size_t)id & (ENGINE_HASH_BUCKETS - 1);
  for (struct engine_entry *ee = engine_registry[b]; ee; ee = ee->ee_next) {
    if (ee->ee_id == id)
      return ee;
  }
  return 0;
}

/* Remove an engine entry from the registry and free its unread messages and
 * wakeup resources.  Caller must NOT hold runtime_mtx. */
static void
registry_remove(struct engine_entry *ee)
{
  if (!ee)
    return;
  mtx_lock(&runtime_mtx);
  size_t b = (size_t)ee->ee_id & (ENGINE_HASH_BUCKETS - 1);
  struct engine_entry **pp = &engine_registry[b];
  while (*pp && *pp != ee)
    pp = &(*pp)->ee_next;
  if (*pp == ee)
    *pp = ee->ee_next;
  ee->ee_next = 0;
  ee->ee_eng = 0;
  struct engine_msg *msgs = ee->ee_mbox_head;
  ee->ee_mbox_head = ee->ee_mbox_tail = 0;
  mtx_unlock(&runtime_mtx);

  while (msgs) {
    struct engine_msg *next = msgs->em_next;
    FREE(msgs->em_data);
    FREE(msgs);
    msgs = next;
  }
#if WANT_IO_POLL
  if (ee->ee_wake_open) {
    close(ee->ee_wake[0]);
    close(ee->ee_wake[1]);
    ee->ee_wake_open = false;
  }
#else
  cnd_destroy(&ee->ee_wake);
#endif
  FREE(ee);
}

/* Fast-path check for queued messages in this engine's mailbox. */
static INLINE bool
mbox_has_msg(struct engine *eng)
{
  struct engine_entry *ee = eng->entry;
  if (!ee)
    return false;
#if WANT_C11_ATOMICS
  return atomic_load_explicit(&ee->ee_has_msg, memory_order_acquire);
#else
  return true;
#endif
}

/* Move queued messages from the C mailbox queue into eng->mailbox while
 * eng->mailbox is empty.  Each put_mvar either hands the message directly to
 * a waiting taker (leaving mv_data == NIL so further waiters are fed too) or
 * stores one message in mv_data (ending the loop).
 * Must be called only where GC is allowed. */
static void
check_mailbox(struct engine *eng)
{
  struct engine_entry *ee = eng->entry;
  if (!ee || !eng->mailbox || !is_NIL(eng->mailbox->mv_data))
    return;
  if (!mbox_has_msg(eng))
    return;

  while (is_NIL(eng->mailbox->mv_data)) {
    /* Ensure room for mkStrNode() before popping from the C queue. */
    GCCHECK(1);
    mtx_lock(&runtime_mtx);
    struct engine_msg *msg = ee->ee_mbox_head;
    if (msg) {
      ee->ee_mbox_head = msg->em_next;
      if (!ee->ee_mbox_head) {
        ee->ee_mbox_tail = 0;
#if WANT_C11_ATOMICS
        atomic_store_explicit(&ee->ee_has_msg, false, memory_order_release);
#endif
      }
    }
#if WANT_C11_ATOMICS
    else {
      atomic_store_explicit(&ee->ee_has_msg, false, memory_order_release);
    }
#endif
    mtx_unlock(&runtime_mtx);
    if (!msg)
      break;
    /* Transfer ownership of msg->em_data directly into the ByteString (zero extra copy),
     * and account for its bytes in this engine's external-memory GC trigger. */
    size_t alloc_sz = msg->em_size ? msg->em_size : 1;
    struct bytestring bs = mk_ro_bytestring(msg->em_size, msg->em_data);
    FREE(msg);
    ext_alloc_add(alloc_sz);
    NODEPTR node = mkStrNode(eng, bs);
    (void)put_mvar(eng, true, eng->mailbox, node);
  }
}

#if WANT_IO_POLL
/* Prepare to sleep in poll() waiting for a mailbox message.  Returns false if
 * a message is already queued; otherwise marks ee_sleeping = true under
 * runtime_mtx so the next sender writes one byte to ee_wake[1]. */
static bool
mbox_sleep(struct engine *eng)
{
  struct engine_entry *ee = eng->entry;
  if (!ee)
    return false;
  if (!ee->ee_wake_open) {
    if (pipe(ee->ee_wake) < 0)
      ERR("mbox_sleep: pipe");
    for (int i = 0; i < 2; i++)
      (void)fcntl(ee->ee_wake[i], F_SETFD, FD_CLOEXEC);
    ee->ee_wake_open = true;
  }
  mtx_lock(&runtime_mtx);
  bool r = (ee->ee_mbox_head == 0);
  ee->ee_sleeping = r;
  mtx_unlock(&runtime_mtx);
  return r;
}

/* Called after poll() returns when mbox_sleep() returned true. */
static void
mbox_awake(struct engine *eng)
{
  struct engine_entry *ee = eng->entry;
  bool woken;

  mtx_lock(&runtime_mtx);
  woken = !ee->ee_sleeping;     /* a sender cleared it and wrote 1 byte before unlocking */
  ee->ee_sleeping = false;
  mtx_unlock(&runtime_mtx);
  if (woken) {
    char c;
    ssize_t r;
    do {
      r = read(ee->ee_wake[0], &c, 1);
    } while (r < 0 && errno == EINTR);
    if (r != 1)
      FATAL("mbox_awake: read");
  }
}
#else  /* WANT_IO_POLL */
/* Wait for a mailbox message, or until usecs microseconds have passed if
 * usecs >= 0 (usecs < 0 waits indefinitely).  May also wake up early. */
static void
mbox_wait(struct engine *eng, int64_t usecs)
{
  struct engine_entry *ee = eng->entry;
  if (!ee)
    return;
  mtx_lock(&runtime_mtx);
  if (!ee->ee_mbox_head && usecs != 0) {
    ee->ee_sleeping = true;
    if (usecs < 0) {
      (void)cnd_wait(&ee->ee_wake, &runtime_mtx);
    } else {
      if (usecs > 86400LL * 1000000)
        usecs = 86400LL * 1000000; /* avoid time_t overflow; caller loops on wakeup */
      struct timespec ts;
      (void)timespec_get(&ts, TIME_UTC);
      ts.tv_sec += (time_t)(usecs / 1000000);
      ts.tv_nsec += (long)(usecs % 1000000) * 1000;
      if (ts.tv_nsec >= 1000000000) {
        ts.tv_sec++;
        ts.tv_nsec -= 1000000000;
      }
      (void)cnd_timedwait(&ee->ee_wake, &runtime_mtx, &ts);
    }
    ee->ee_sleeping = false;
  }
  mtx_unlock(&runtime_mtx);
}
#endif  /* WANT_IO_POLL */

/* Copy bs into a malloc'd message and append it to target_id's mailbox.
 * Returns:
 *   0: message queued
 *  -2: no live engine with target_id
 *  -3: out of memory */
static value_t
send_engine_msg(engine_id_t target_id, struct bytestring bs)
{
  if (target_id <= NO_ENGINE_ID)
    return -2;

  /* Copy bytes outside runtime_mtx.  Use RAW_MALLOC because ownership moves to
   * the receiver, which accounts for the buffer in check_mailbox(). */
  struct engine_msg *msg = RAW_MALLOC(sizeof *msg);
  if (!msg)
    return -3;
  uint8_t *data = RAW_MALLOC(bs.bs_size ? bs.bs_size : 1);
  if (!data) {
    FREE(msg);
    return -3;
  }
  if (bs.bs_size)
    memcpy(data, bs.bs_array, bs.bs_size);
  msg->em_next = 0;
  msg->em_data = data;
  msg->em_size = bs.bs_size;

  mtx_lock(&runtime_mtx);
  struct engine_entry *ee = registry_lookup(target_id);
  if (!ee) {
    mtx_unlock(&runtime_mtx);
    FREE(data);
    FREE(msg);
    return -2;
  }
  if (ee->ee_mbox_tail)
    ee->ee_mbox_tail->em_next = msg;
  else
    ee->ee_mbox_head = msg;
  ee->ee_mbox_tail = msg;
#if WANT_C11_ATOMICS
  atomic_store_explicit(&ee->ee_has_msg, true, memory_order_release);
#endif
  if (ee->ee_sleeping) {
    ee->ee_sleeping = false;
#if WANT_IO_POLL
    char c = 0;
    ssize_t r;
    do {
      r = write(ee->ee_wake[1], &c, 1);
    } while (r < 0 && errno == EINTR);
    if (r != 1)
      FATAL("send_engine_msg: write");
#else
    cnd_signal(&ee->ee_wake);
#endif
  }
  mtx_unlock(&runtime_mtx);
  return 0;
}
#endif  /* WANT_ENGINES */

/* Initialize an already-allocated engine (with id/entry/is_glob_engine and
 * this_engine already set) and deserialize its program from bf (closing bf). */
static void
init_engine(struct engine *eng, const struct engine_params *params, BFILE *bf, bool first)
{
#if WANT_ENGINES
  eng->init_bf = bf;
#endif
#if WANT_GMP
  if (first)
    mp_set_memory_functions(mhs_gmp_alloc, mhs_gmp_realloc, mhs_gmp_free);
#endif
  eng->params = *params;
  eng->heap_size = eng->params.heap_size;
  if (eng->params.argc < 1 || !eng->params.argv) {
    eng->params.argc = default_engine_params.argc;
    eng->params.argv = default_engine_params.argv;
  }
  eng->rts_info = rts_info_init;
  eng->rts_info.case_arities = &eng->case_arities;
  eng->boot_time = GETTIMEMICRO();
  eng->num_thread_create = MAIN_THREAD;
  eng->sp_capacity = 4;         /* initial size of stable pointer table */
  eng->want_gc_red = gc_red_pow2;
#if WANT_SAMPLE
  eng->sample_rand = 1;
#endif

  init_nodes(eng);
  NODEPTR *stack_area = mmalloc(sizeof(NODEPTR) * eng->params.stack_size);
  eng->stack_bot = stack_area + eng->params.stack_size;   /* the stack grows down from here */
  eng->stack_limit = stack_area + 1;
  CLEARSTK();
  init_stableptr(eng);
#if WANT_THREADS
  ffi_init(eng);
#endif
#if WANT_ENGINES
  mtx_lock(&runtime_mtx);
  if (eng->entry)
    eng->entry->ee_eng = eng;
  mtx_unlock(&runtime_mtx);
#endif

#if WANT_ARGS
  /* Initialize an IORef (i.e., single element IOArray
   * to contain the list of program arguments.
   * The 0th element is the program name, and the rest
   * are the non RTS arguments.
   */
  {
    NODEPTR n;
    /* No GC checks, the heap is empty. */
    n = mkNil();
    for(int i = eng->params.argc - 1; i >= 0; i--) {
      n = mkCons(eng, mkStringC(eng, eng->params.argv[i]), n);
    }
    eng->argarray = arr_alloc(eng, 1, n);      /* An IORef contains a single element array */
    eng->argarray->permanent = true;         /* never GC the arguments, because a T_IO_GETARGREF can reach argarray */
  }
#endif  /* WANT_ARGS */

  {
    /* Read the combinator code. */
    int c = getb(bf);
    if (c < 0)
      ERR("deser failed");
#if WANT_BASE64
    /* Compressed combinators start with a 'z', otherwise 'v' (for version) */
    if (c != 'z' && c != 'v') {
      /* Neither z nor v, assume base64 encoded */
      ungetb(c, bf);
      bf = add_base64_decoder(bf);
#if WANT_ENGINES
      eng->init_bf = bf;
#endif
      c = getb(bf);
    }
#endif
    if (c == 'z') {
#if WANT_LZMA
      /* add LZMA decompressor transducer */
      bf = add_lzma_decompressor(bf);
#if WANT_ENGINES
      eng->init_bf = bf;
#endif
#else
      ERR("LZMA compression not supported");
#endif
    } else {
      /* put it back, we need it */
      ungetb(c, bf);
    }
    /* Only the first engine has the foreign exports, see glob_engine. */
    eng->prog = parse_top(eng, bf, first ? xffe_table : 0);
    if (is_NIL(eng->prog))
      ERR("deser failed");
    closeb(bf);
#if WANT_ENGINES
    eng->init_bf = 0;
    if (eng->owned_code) {
      FREE(eng->owned_code);
      eng->owned_code = 0;
    }
#endif
  }

  /* GC unused stuff, nice for -o.  Don't count these as low-memory GCs. */
  {
    enum gc_red oldred = eng->want_gc_red;
    counter_t saved_gc = eng->num_gc;
    if (eng->want_gc_red != gc_red_never)
      eng->want_gc_red = gc_red_always;
    gc(eng);
    gc(eng);                      /* this finds some more GC reductions */
    eng->num_gc = saved_gc;
    eng->want_gc_red = oldred;
  }
}

/*
 * Create an engine and read the code of its program from bf.  This closes bf.
 * Returns 0 if there is no bf.
 * The first engine that is created becomes glob_engine.
 */
struct engine *
new_engine(const struct engine_params *params, BFILE *bf)
{
  struct engine *eng;
  bool first;

  if (!bf)
    return 0;

  init_runtime_once();

  eng = calloc(1, sizeof *eng);
  if (!eng)
    memerr();
#if WANT_ENGINES
  struct engine_entry *ee = registry_alloc();
  eng->entry = ee;
  eng->id = ee->ee_id;
#endif
  struct engine *prev_eng = get_this_engine();
  set_this_engine(eng);
#if WANT_THREADS
  mtx_lock(&runtime_mtx);
#endif
#if !WANT_ENGINES
  eng->id = next_engine_id++;
#endif
  first = (glob_engine == 0);
  if (first)
    glob_engine = eng;
#if WANT_THREADS
  mtx_unlock(&runtime_mtx);
#endif
  eng->is_glob_engine = first;
  init_engine(eng, params, bf, first);
  set_this_engine(prev_eng);
  return eng;
}

/* Return the ID of an engine. */
engine_id_t
engine_id(struct engine *eng)
{
  return eng ? eng->id : NO_ENGINE_ID;
}

/* Check whether an engine with the given ID is currently registered. */
bool
engine_exists(engine_id_t id)
{
  if (id <= NO_ENGINE_ID)
    return false;
#if WANT_ENGINES
  init_runtime_once();
  mtx_lock(&runtime_mtx);
  bool found = registry_lookup(id) != 0;
  mtx_unlock(&runtime_mtx);
  return found;
#else
  struct engine *eng = glob_engine;
#if WANT_THREADS
  init_runtime_once();
  mtx_lock(&runtime_mtx);
  eng = glob_engine;
  bool found = eng && eng->id == id;
  mtx_unlock(&runtime_mtx);
  return found;
#else
  return eng && eng->id == id;
#endif
#endif
}

#if WANT_ENGINES
static void
free_owned_argv(char **argv, int argc)
{
  if (!argv)
    return;
  for (int i = 0; i < argc; i++)
    FREE(argv[i]);
  FREE(argv);
}
#endif

/* Release all resources of an engine.
 * When clean is true, standard handles are flushed and foreign-pointer finalizers
 * are run.  When clean is false (called from ERR, where heap/lists may be mid-GC
 * or half-initialized), nothing is flushed or run, only allocated memory is freed. */
static void
free_engine_ex(struct engine *eng, bool clean)
{
  if (!eng)
    return;
  /* Keep this_engine == eng across teardown finalizers so any finalizer
   * calling hs_free_stable_ptr() targets this engine instead of glob_engine. */
  struct engine *prev_eng = get_this_engine();
  set_this_engine(eng);
#if WANT_ENGINES
  /* Unregister before ffi_shutdown() so sends fail as soon as main ends,
   * rather than queueing messages while waiting for in-flight C calls. */
  registry_remove(eng->entry);
  eng->entry = 0;
#endif
#if WANT_THREADS
  ffi_shutdown(eng);
#endif
  if (eng->is_glob_engine) {
#if WANT_THREADS
    mtx_lock(&runtime_mtx);
#endif
    if (eng == glob_engine) {
      if (xffe_table) {
        for (struct ffe_entry *f = xffe_table; f->ffe_name; f++)
          f->ffe_value = 0;
      }
      glob_engine = 0;
    }
#if WANT_THREADS
    mtx_unlock(&runtime_mtx);
#endif
  }
#if WANT_STDIO
  if (clean) {
    if (!is_NIL(eng->comb_stdout) && FORPTR(eng->comb_stdout))
      flushb((BFILE*)FORPTR(eng->comb_stdout)->payload.bs_array);
    if (!is_NIL(eng->comb_stderr) && FORPTR(eng->comb_stderr))
      flushb((BFILE*)FORPTR(eng->comb_stderr)->payload.bs_array);
  }
#endif
#if WANT_ENGINES
  if (eng->init_bf) {
    closeb(eng->init_bf);
    eng->init_bf = 0;
  }
  if (eng->owned_code) {
    FREE(eng->owned_code);
    eng->owned_code = 0;
  }
#endif
  if (eng->cur_parse_ctx) {
    FREE(eng->cur_parse_ctx->shared_table);
    eng->cur_parse_ctx->shared_table = 0;
    eng->cur_parse_ctx = 0;
  }
  for (struct rnf_state *rs = eng->cur_rnf; rs; rs = rs->rs_old) {
    FREE(rs->rs_done);
    rs->rs_done = 0;
  }
  eng->cur_rnf = 0;
  for (struct handler *h = eng->cur_handler; h; ) {
    struct handler *old = h->hdl_old;
    FREE(h);
    h = old;
  }
  eng->cur_handler = 0;
  /* Run finalizers (if clean) and free all foreign pointers.
   * For runtime-owned buffers (FP_BSTR/FP_MPZ), always release the underlying
   * memory even on ERR teardown so ByteStrings/Integers do not leak. */
  for (struct final *fin = eng->final_root; fin; ) {
    struct final *next = fin->next;
    if (clean) {
      run_c_finalizers(fin);
    } else if ((fin->fptype == FP_BSTR && fin->final == (HsFunPtr)FREE)
#if WANT_GMP || WANT_IMATH
        || (fin->fptype == FP_MPZ && fin->final == (HsFunPtr)free_mpz)
#endif
       ) {
      HsFunPtr f0 = fin->final;
      clear_c_finalizers(fin);
      void (*f)(void *) = (void (*)(void *))f0;
      if (f)
        (*f)(fin->arg);
    } else {
      clear_c_finalizers(fin);
    }
    for (struct forptr *p = fin->back; p; ) {
      struct forptr *q = p->next;
      FREE(p);
      p = q;
    }
    FREE(fin);
    fin = next;
  }
#if WANT_STDIO
  free_std(eng->comb_stdin);
  free_std(eng->comb_stdout);
  free_std(eng->comb_stderr);
#endif
  for (struct ioarray *arr = eng->array_root; arr; ) {
    struct ioarray *next = arr->next;
    FREE(arr);
    arr = next;
  }
  for (struct mthread *mt = eng->all_threads; mt; ) {
    struct mthread *next = mt->mt_next;
#if WANT_THREADS
    ffi_drop(mt);
#endif
    FREE(mt);
    mt = next;
  }
  for (struct mvar *mv = eng->all_mvars; mv; ) {
    struct mvar *next = mv->mv_next;
    FREE(mv);
    mv = next;
  }
  for (struct weak_ptr *wp = eng->allweaks; wp; ) {
    struct weak_ptr *next = wp->next;
    FREE(wp);
    wp = next;
  }
  for (struct jit_desc *jd = eng->all_jits; jd; ) {
    struct jit_desc *next = jd->jd_next;
    if (jd->jd_size > 0)
      FREE(jd->jd_aux);
    FREE(jd);
    jd = next;
  }
  eng->all_jits = NULL;
#if HAS_ASM
  for (struct jit_chunk *jk = eng->jit_chunks; jk; ) {
    struct jit_chunk *next = jk->jk_next;
    munmap(jk->jk_base, jk->jk_size);
    FREE(jk);
    jk = next;
  }
  eng->jit_chunks = NULL;
#endif
#if WANT_SAMPLE
  FREE(eng->sample_table);
  eng->sample_table = NULL;
#endif
  for (uint32_t i = 0; i < eng->num_case_arities; i++) {
    FREE(eng->case_arities[i].arities);
    FREE(eng->case_arities[i].tags);
  }
  FREE(eng->case_arities);
#if WANT_TICK
  if (eng->tick_table) {
    for (size_t i = 0; i < eng->tick_index; i++)
      FREE(eng->tick_table[i].tick_name.bs_array);
    FREE(eng->tick_table);
  }
#endif
  FREE(eng->sp_table);
  if (eng->stack_bot)
    FREE(eng->stack_bot - eng->params.stack_size);
  FREE(eng->free_map);
  FREE(eng->cells);
#if WANT_ENGINES
  free_owned_argv(eng->owned_argv, eng->owned_argc);
#endif
  set_this_engine(prev_eng == eng ? 0 : prev_eng);
  FREE(eng);
}

void
free_engine(struct engine *eng)
{
  free_engine_ex(eng, true);
}

#if WANT_ENGINES
#if WANT_STDIO
static void
engine_err_child_v(const char *fmt, va_list ap)
{
  struct engine *eng = get_this_engine();
  if (!eng || eng->is_glob_engine)
    return;
  if (ffi_on_other_thread(eng))
    FATAL("ERR called from non-evaluator OS thread");
  fprintf(stderr, "ERR [engine %"PRIvalue"]: ", eng->id);
  vfprintf(stderr, fmt, ap);
  fputc('\n', stderr);
  free_engine_ex(eng, false);
  thrd_exit(1);
}

static void
engine_err_child(const char *fmt, ...)
{
  va_list ap;
  va_start(ap, fmt);
  engine_err_child_v(fmt, ap);
  va_end(ap);
}
#else  /* WANT_STDIO */
static void
engine_err_child_quiet(void)
{
  struct engine *eng = get_this_engine();
  if (!eng || eng->is_glob_engine)
    return;
  if (ffi_on_other_thread(eng))
    FATAL("ERR called from non-evaluator OS thread");
  free_engine_ex(eng, false);
  thrd_exit(1);
}
#endif  /* WANT_STDIO */
#endif  /* WANT_ENGINES */

/* Run the program of an engine.  This can only be done once. */
void
run_engine(struct engine *eng)
{
  NODEPTR prog = eng->prog;

  if (is_NIL(prog))
    FATAL("run_engine: no program");
  /* The main thread has what is left of the program, so do not keep all of it alive here. */
  eng->prog = NIL_NODEPTR;
  struct engine *prev_eng = get_this_engine();
  set_this_engine(eng);
#if WANT_THREADS
  ffi_set_scheduling(eng, true);
#endif
  start_exec(eng, prog);
#if WANT_THREADS
  ffi_set_scheduling(eng, false);
#endif
#if WANT_STDIO
  /* Flush standard handles in case there is some BFILE buffering */
  flushb((BFILE*)FORPTR(eng->comb_stdout)->payload.bs_array);
  flushb((BFILE*)FORPTR(eng->comb_stderr)->payload.bs_array);
#endif  /* WANT_STDIO */
  gc(eng);                      /* Run finalizers */
  set_this_engine(prev_eng);
}

#if WANT_ENGINES
struct engine_start {
  struct engine_params params;
  struct engine_entry *entry;
  uint8_t             *code;
  size_t               code_len;
  char               **owned_argv;
  int                  owned_argc;
};

/* Entry point for the OS thread of a child engine created by IO.newengine. */
static void
engine_main(void *p)
{
  struct engine_start *st = (struct engine_start *)p;
  struct engine_params params = st->params;
  struct engine_entry *ee = st->entry;
  uint8_t *code = st->code;
  size_t code_len = st->code_len;
  char **owned_argv = st->owned_argv;
  int owned_argc = st->owned_argc;
  FREE(st);

  struct engine *eng = CALLOC(1, sizeof *eng);
  if (!eng) {
#if WANT_STDIO
    engine_id_t eid = ee->ee_id;
#endif
    registry_remove(ee);
    FREE(code);
    free_owned_argv(owned_argv, owned_argc);
#if WANT_STDIO
    fprintf(stderr, "ERR [engine %"PRIvalue"]: Out of memory\n", eid);
#endif
    thrd_exit(1);
  }
  eng->entry = ee;
  eng->id = ee->ee_id;
  eng->is_glob_engine = false;
  eng->owned_code = code;
  eng->owned_argv = owned_argv;
  eng->owned_argc = owned_argc;
  set_this_engine(eng);

  /* From here on, any ERR() sees this_engine == eng (non-glob), tears down
   * only this engine (freeing entry, init_bf, owned_code, owned_argv, heap,
   * etc.), and ends this OS thread via thrd_exit(1). */
  BFILE *bf = openb_rd_mem(code, code_len);
  init_engine(eng, &params, bf, false);
  run_engine(eng);
  free_engine_ex(eng, true);
}

/*
 * Start a new concurrent engine from IO.newengine.
 * args_list and all of its ByteString elements are already in WHNF.
 * Returns the new engine ID (> 0), or a negative error code:
 *  -2: invalid arguments (negative heap/stack size)
 *  -3: allocation, registry, or OS thread creation failed
 */
static engine_id_t
start_new_engine(struct engine *creator, value_t heap_sz, value_t stack_sz,
                 NODEPTR args_list, int argc, struct bytestring code_bs)
{
  if (heap_sz < 0 || stack_sz < 0)
    return -2;

  struct engine_start *st = CALLOC(1, sizeof *st);
  if (!st)
    return -3;

  st->params = creator->params;
  if (heap_sz > 0)
    st->params.heap_size = (heapoffs_t)heap_sz;
  if (stack_sz > 0)
    st->params.stack_size = (stackptr_t)stack_sz;
  st->params.argc = 0;
  st->params.argv = 0;

  st->code_len = code_bs.bs_size;
  st->code = MALLOC(code_bs.bs_size ? code_bs.bs_size : 1);
  if (!st->code) {
    FREE(st);
    return -3;
  }
  if (code_bs.bs_size)
    memcpy(st->code, code_bs.bs_array, code_bs.bs_size);

  if (argc > 0) {
    st->owned_argv = CALLOC((size_t)argc + 1, sizeof(char *));
    if (!st->owned_argv) {
      FREE(st->code);
      FREE(st);
      return -3;
    }
    st->owned_argc = argc;
    NODEPTR cur = args_list;
    for (int i = 0; i < argc; i++) {
      cur = bsconcat_follow(cur);
      NODEPTR hd, tl;
      if (!is_cons_cell(cur, &hd, &tl))
        FATAL("start_new_engine: args not Cons");
      NODEPTR e = bsconcat_follow(hd);
      struct bytestring bs = FORPTR(e)->payload;
      char *s = MALLOC(bs.bs_size + 1);
      if (!s) {
        free_owned_argv(st->owned_argv, i);
        FREE(st->code);
        FREE(st);
        return -3;
      }
      if (bs.bs_size)
        memcpy(s, bs.bs_array, bs.bs_size);
      s[bs.bs_size] = '\0';
      st->owned_argv[i] = s;
      cur = tl;
    }
    st->owned_argv[argc] = 0;
    st->params.argc = argc;
    st->params.argv = st->owned_argv;
  }

  st->entry = registry_alloc_try();
  if (!st->entry) {
    free_owned_argv(st->owned_argv, st->owned_argc);
    FREE(st->code);
    FREE(st);
    return -3;
  }
  engine_id_t eid = st->entry->ee_id;

  if (!thread_create(engine_main, st, THREAD_STACK_SIZE)) {
    registry_remove(st->entry);
    free_owned_argv(st->owned_argv, st->owned_argc);
    FREE(st->code);
    FREE(st);
    return -3;
  }
  return eid;
}
#endif  /* WANT_ENGINES */

/* What the +RTS flags set for mhs_main, besides the parameters of the engine. */
struct main_flags {
  char *inname;                 /* read the code from this file, -r */
  char *outname;                /* write the code to this file, and exit, -o */
  int   dump_ticks;             /* print the tick table, -T */
};

#if WANT_ARGS
/*
 * Decode the +RTS ... -RTS flags, and remove them from argv.
 * What is left, i.e., the program name and its arguments, becomes the arguments in params.
 * Returns the number of arguments that are left.
 */
static int
decode_args(int argc, char **argv, struct engine_params *params, struct main_flags *mf)
{
  char **av;
  int inrts = 0;

  if (argc < 1)
    return argc;
  av = argv + 1;                /* keep the program name */
  for (int i = 1; i < argc; i++) {
    char *p = argv[i];
    if (inrts) {
      if (strcmp(p, "-RTS") == 0) {
        inrts = 0;
      } else {
        if (strcmp(p, "-v") == 0)
          params->verbose++;
#if WANT_TICK
        else if (strcmp(p, "-T") == 0)
          mf->dump_ticks = 1;
#endif
        else if (strncmp(p, "-H", 2) == 0)
          params->heap_size = memsize(&p[2]);
        else if (strncmp(p, "-g", 2) == 0)
          params->gc_soft_cells = memsize(&p[2]);
        else if (strncmp(p, "-K", 2) == 0)
          params->stack_size = memsize(&p[2]);
        else if (strncmp(p, "-r", 2) == 0)
          mf->inname = &p[2];
#if WANT_JIT
        else if (strncmp(p, "-dj", 3) == 0) {
          if (p[3] == 0)
            jit_debug = JD_DEFAULT;
          else {
            char *q;
            jit_debug = (int)strtol(&p[3], &q, 0);
            if (*q)
              FATAL("Usage: -dj[mask]");
          }
        }
#endif  /* WANT_JIT */
#if WANT_SAMPLE
        else if (strcmp(p, "-nj") == 0) {
          jit_auto = 0;
#if WANT_JIT
          jit_show = 0;
#endif
          if (!sample_report_on)
            sample_interval = 0;
        }
        else if (strncmp(p, "-S", 2) == 0 || strncmp(p, "-j", 2) == 0) {
          /* -S[interval[,threshold]] and -j[j][interval[,threshold]] */
          char *q = &p[2];
          int show_jit = 0;
          if (p[1] == 'j' && *q == 'j') {
            show_jit = 1;
            q++;
          }
          sample_interval = *q && *q != ',' ? (counter_t)strtol(q, &q, 10) : SAMPLE_INTERVAL;
          if (*q == ',')
            sample_threshold = (counter_t)strtol(q + 1, &q, 10);
          if (*q || sample_interval <= 0 || sample_threshold <= 0)
            FATAL("Usage: -S[interval[,threshold]] -j[j][interval[,threshold]]");
          if (p[1] == 'S')
            sample_report_on = 1;
          else {
            jit_auto = 1;       /* without the JIT compiler the nodes that get hot are just not compiled */
#if WANT_JIT
            if (show_jit)
              jit_show = 1;
#else
            (void)show_jit;
#endif
          }
        }
#else  /* WANT_SAMPLE */
        else if (strncmp(p, "-j", 2) == 0 || strcmp(p, "-nj") == 0)
          ;                     /* no JIT; like compile, it then does nothing */
#endif  /* WANT_SAMPLE */
#if WANT_STDIO
        else if (strncmp(p, "-o", 2) == 0)
          mf->outname = &p[2];
        else if (strcmp(p, "-B") == 0)
          params->gcbell++;
#endif  /* WANT_STDIO */
        else
          FATAL("Usage: eval [+RTS [-v] [-B] [-T] [-Hheap-size] [-gsoft-limit] [-Kstack-size] [-rFILE] [-oFILE] [-S[interval[,threshold]]] [-j[j][interval[,threshold]]] [-nj] [-dj[mask]] -RTS] arg ...");
      }
    } else {
      if (strcmp(p, "+RTS") == 0) {
        inrts = 1;
      } else {
        *av++ = p;
      }
    }
  }
  if (av < argv + argc)
    *av = 0;                    /* something was removed, so there is room for the terminator */
  params->argc = (int)(av - argv);
  params->argv = argv;
  return params->argc;
}
#endif  /* WANT_ARGS */

#if WANT_STDIO
/* Print the statistics of a run, for -v. */
static void
print_stats(struct engine *eng, size_t file_size, heapoffs_t start_size, counter_t instrs)
{
  if (eng->params.verbose > 1) {
    PRINT("node size=%"PRIheap", heap size bytes=%"PRIheap"\n", (heapoffs_t)NODE_SIZE, eng->params.heap_size * NODE_SIZE);
  }
  if (eng->is_glob_engine)
    setlocale(LC_NUMERIC, "en_US");  /* Make %' work on platforms that support it */
  PRINT("%"PCOMMA"15"PRIheap" combinator file size\n", (heapoffs_t)file_size);
  PRINT("%"PCOMMA"15"PRIheap" cells at start\n", start_size);
  PRINT("%"PCOMMA"15"PRIheap" cells heap size (%"PCOMMA""PRIheap" bytes)\n", eng->params.heap_size, eng->params.heap_size * NODE_SIZE);
  PRINT("%"PCOMMA"15"PRIcounter" cells allocated (%"PCOMMA".1f Mbyte/s)\n", NUM_ALLOC, NUM_ALLOC * NODE_SIZE / ((double)eng->run_time / 1000) / 1000000);
  PRINT("%"PCOMMA"15"PRIcounter" GCs\n", eng->num_gc);
  PRINT("%"PCOMMA"15"PRIcounter" max cells used\n", eng->max_num_marked);
  PRINT("%"PCOMMA"15"PRIcounter" reductions (%"PCOMMA".1f Mred/s)\n", eng->num_reductions, eng->num_reductions / ((double)eng->run_time / 1000) / 1000000);
  PRINT("%"PCOMMA"15"PRIcounter" yields (%"PCOMMA""PRIcounter" resched)\n", eng->num_yield, eng->num_resched);
#if WANT_JIT
  PRINT("%"PCOMMA"15"PRIcounter" functions compiled (%"PCOMMA""PRIcounter" bytes of code, %"PCOMMA""PRIcounter" PAP rewrites)\n",
        eng->num_jit_funs, eng->jit_code_bytes, eng->num_jit_pap);
#endif  /* WANT_JIT */
  PRINT("%"PCOMMA"15"PRIcounter" array alloc\n", eng->num_arr_alloc);
  PRINT("%"PCOMMA"15"PRIcounter" array free\n", eng->num_arr_free);
  PRINT("%"PCOMMA"15"PRIcounter" foreign alloc\n", eng->num_fin_alloc);
  PRINT("%"PCOMMA"15"PRIcounter" foreign free\n", eng->num_fin_free);
  PRINT("%"PCOMMA"15"PRIcounter" bytestring alloc (max %"PCOMMA""PRIcounter")\n", eng->num_bs_alloc, eng->num_bs_alloc_max);
  PRINT("%"PCOMMA"15"PRIcounter" bytestring alloc bytes (max %"PCOMMA""PRIcounter")\n", eng->num_bs_bytes, eng->num_bs_inuse_max);
  PRINT("%"PCOMMA"15"PRIcounter" bytestring free\n", eng->num_bs_free);
  PRINT("%"PCOMMA"15"PRIcounter" thread create\n", eng->num_thread_create-1);
  PRINT("%"PCOMMA"15"PRIcounter" thread reap\n", eng->num_thread_reap);
#if WANT_THREADS
  PRINT("%"PCOMMA"15"PRIcounter" foreign calls on other OS threads (max %d threads)\n", eng->num_ffi_thread, eng->ffi_max_threads);
#endif
  PRINT("%"PCOMMA"15"PRIcounter" stableptr alloc\n", eng->num_stable_alloc);
  PRINT("%"PCOMMA"15"PRIcounter" stableptr free\n", eng->num_stable_free);
  PRINT("%"PCOMMA"15"PRIcounter" weakptr alloc\n", eng->num_new_weak);
  PRINT("%"PCOMMA"15"PRIcounter" weakptr free\n", eng->num_gc_weak);
  {
    /* XXX temporary */
    size_t bytes = eng->max_case_arities * sizeof(struct case_arity);
    for (uint32_t i = 0; i < eng->num_case_arities; i++)
      bytes += eng->case_arities[i].m * (eng->case_arities[i].tags ? 1 + sizeof(uint16_t) : 1);
    PRINT("%"PCOMMA"15d case arity entries (%"PCOMMA"d bytes)\n", (int)eng->num_case_arities, (int)bytes);
  }
#if MAXSTACKDEPTH
  PRINT("%"PCOMMA"15d max stack depth\n", (int)eng->max_stack_depth);
  PRINT("%"PCOMMA"15d max C stack depth\n", (int)eng->max_c_stack);
#endif
  // PRINT("%"PCOMMA"15d avg gc stack depth\n", (int)(gc_tot / num_gc));
  // PRINT("%"PCOMMA"15"PRIcounter" max mark depth\n", max_mark_depth);
  PRINT("%15.2fs total expired time\n", (double)eng->run_time / 1000);
  PRINT("%15.2fs gc expired time = %3.1f%% (%.2fs mark + %.2fs scan)\n",
        (double)(eng->gc_mark_time + eng->gc_scan_time) / 1000,
        (double)(eng->gc_mark_time + eng->gc_scan_time) / (double)eng->run_time * 100,
        (double)eng->gc_mark_time / 1000,
        (double)eng->gc_scan_time / 1000);
#if WANT_JIT
  PRINT("%15.2fs jit compiler expired time = %3.1f%%\n",
        (double)eng->jit_micros / 1e6,
        eng->run_time ? (double)eng->jit_micros / 1e3 / (double)eng->run_time * 100 : 0.0);
#endif  /* WANT_JIT */
  if (eng->num_system > 0) {
    PRINT("%15.2fs external tools expired time = %3.1f%% (%"PCOMMA""PRIcounter" call%s)\n",
          (double)eng->sys_micros / 1e6,
          eng->run_time ? (double)eng->sys_micros / 1e3 / (double)eng->run_time * 100 : 0.0,
          eng->num_system, eng->num_system == 1 ? "" : "s");
  }
#if WANT_KPERF
  if (instrs > 0) {
    PRINT("%"PCOMMA"15"PRIcounter" instructions (%.1f instr/red)\n", instrs, (double)instrs / (double)eng->num_reductions);
  }
#endif  /* WANT_KPERF */
#if GCRED
  PRINT(" GC reductions A=%"PRIcounter", K=%"PRIcounter", I=%"PRIcounter", int=%"PRIcounter", flip=%"PRIcounter","
        " BI=%"PRIcounter", BxI=%"PRIcounter", C'BxI=%"PRIcounter", CC=%"PRIcounter", C'I=%"PRIcounter", C'BBCP=%"PRIcounter","
        " S'I=%"PRIcounter", B'I=%"PRIcounter", ZI=%"PRIcounter", ZK=%"PRIcounter", CI=%"PRIcounter", KI=%"PRIcounter","
        " BK=%"PRIcounter", BB=%"PRIcounter", C_C=%"PRIcounter", K2=%"PRIcounter", B'2=%"PRIcounter", Z2=%"PRIcounter", R2=%"PRIcounter", sel=%"PRIcounter", prim=%"PRIcounter", C'B3=%"PRIcounter" (max=%"PRIcounter", ovf=%"PRIcounter")\n",
        eng->red_a, eng->red_k, eng->red_i, eng->red_int, eng->red_flip, eng->red_bi, eng->red_bxi, eng->red_ccbi, eng->red_cc, eng->red_cci, eng->red_ccbbcp,
        eng->red_ssi, eng->red_bbi, eng->red_zi, eng->red_zk, eng->red_ci, eng->red_ki, eng->red_bk, eng->red_b_b, eng->red_c_c,
        eng->red_gck2, eng->red_gcbb, eng->red_gcz, eng->red_gcr, eng->red_sel, eng->red_prim, eng->red_ccb3, eng->gc_post_max_depth, eng->gc_post_overflow);
#endif
}
#endif  /* WANT_STDIO */

/* Create the engine for a program that has its main in C, and only uses foreign exports. */
void
mhs_init(void)
{
  size_t file_size;

  if (!new_engine(&default_engine_params, open_code(0, &file_size)))
    FATAL("mhs_init: no code");
}

#if defined(__EMSCRIPTEN__)
EMSCRIPTEN_KEEPALIVE            /* JavaScript calls it, see mhs_js_enter_main */
#else
static
#endif
int
mhs_main_body(int argc, char **argv, const uint8_t *comb, int comblen)
{
  struct engine_params params = default_engine_params;
  struct main_flags mf = { "out.comb", 0, 0 };
  struct engine *eng;
  size_t file_size = 0;
  BFILE *bf;

#if WANT_ARGS
  (void)decode_args(argc, argv, &params, &mf);
#endif
  if (comb) {
    file_size = comblen;
    bf = openb_rd_mem(comb, comblen);
  } else {
    bf = open_code(mf.inname, &file_size);
  }
  eng = new_engine(&params, bf);
  if (!eng)
    FATAL("no code");
  set_this_engine(eng);

  eng->main_file_size = file_size;
#if defined(__EMSCRIPTEN__)
  eng->main_started = 1;        /* here, not in js_enter_main: USE_WEB_INPUT does not go through that */
#endif
#if WANT_TICK
  eng->main_dump_ticks = mf.dump_ticks;
#endif
#if WANT_STDIO
  eng->main_start_size = eng->num_marked;
  if (mf.outname) {
    /* Save GCed file (smaller), and exit. */
    FILE *out = fopen(mf.outname, "wb");
    if (!out)
      FATAL1("cannot open output file %s", mf.outname);
    struct BFILE *obf = add_FILE(out);
    printb(eng, obf, eng->prog, true);
    closeb(obf);
    EXIT(0);
  }
  if (eng->params.verbose > 2) {
    pp(eng, stdout, eng->prog);
  }
#endif
  eng->run_time -= GETTIMEMILLI();

#if WANT_KPERF
  if (eng->is_glob_engine && !start_kperf()) {
    // ERR("kperf init failed");
#if WANT_STDIO
    fprintf(stderr, "start_kperf() failed, ignored\n");
#endif
  }
#endif  /* WANT_KPERF */
#if WANT_THREADS
  /* It stays on when main is done: the program is over then, and an OS thread
   * that calls Haskell after that just waits. */
  ffi_set_scheduling(eng, true);
#endif
  {
    NODEPTR prog = eng->prog;
    eng->prog = NIL_NODEPTR;
    start_exec(eng, prog);
  }
#if defined(__EMSCRIPTEN__)
  js_main_done(eng);            /* does not return */
#endif
  main_finish(eng);
  return 0;
}

static int
mhs_main_with_code(int argc, char **argv, const uint8_t *comb, int comblen)
{
#if defined(__EMSCRIPTEN__) && !defined(USE_WEB_INPUT)
  return js_enter_main(argc, argv, comb, comblen); /* records a trap that unwinds main */
#else
  /* With USE_WEB_INPUT (target emscripten_web) the input routine sleeps with ASYNCIFY,
   * which cannot unwind the C stack through the JavaScript frame of js_enter_main. */
  return mhs_main_body(argc, argv, comb, comblen);
#endif
}

int
mhs_main(int argc, char **argv)
{
  return mhs_main_with_code(argc, argv, 0, 0);
}

/* The end of the program: flush, run the finalizers, print the statistics,
 * and exit.  Under emscripten this can also run from mhs_js_run_threads(),
 * when the main thread finishes after main() has returned to the JavaScript
 * event loop.  While JavaScript callbacks keep the program alive it is not
 * over: then this does nothing, and mhs_js_run_threads() calls it again when
 * the last callback has been freed. */
static void
main_finish(struct engine *eng)
{
  counter_t instrs = 0;         /* instructions executed, if they are counted */
#if defined(__EMSCRIPTEN__)
  if (eng->js_keep_alive)
    return;
#endif
#if WANT_SAMPLE
  sample_report(eng);           /* before the GC below frees everything */
#endif
#if WANT_STDIO
  /* Flush standard handles in case there is some BFILE buffering */
  flushb((BFILE*)FORPTR(eng->comb_stdout)->payload.bs_array);
  flushb((BFILE*)FORPTR(eng->comb_stderr)->payload.bs_array);
#endif  /* WANT_STDIO */
  gc(eng);                      /* Run finalizers */
#if WANT_KPERF
  if (eng->is_glob_engine)
    instrs = end_kperf();
#endif  /* WANT_KPERF */
  eng->run_time += GETTIMEMILLI();

#if WANT_STDIO
  if (eng->params.verbose)
    print_stats(eng, eng->main_file_size, eng->main_start_size, instrs);
#else
  (void)instrs;
#endif  /* WANT_STDIO */

#if WANT_TICK
  if (eng->main_dump_ticks) {
    dump_tick_table(eng, stdout);
  }
#endif

#ifdef TEARDOWN
  main_teardown(); /* do some platform specific teardown */
#endif
  EXIT(0);
}

#if WANT_MD5
#include "md5.c"
#endif  /* WANT_MD5 */

#if WANT_LZ77
#include "lz77.c"
#endif

/***************************/
/* Foreign export helpers  */

/* Read glob_engine safely across OS threads. */
static struct engine *
get_glob_engine(void)
{
#if WANT_THREADS
  init_runtime_once();
  mtx_lock(&runtime_mtx);
  struct engine *eng = glob_engine;
  mtx_unlock(&runtime_mtx);
  return eng;
#else
  return glob_engine;
#endif
}

/* The engine that an external call without an engine argument operates on:
 * the engine this OS thread belongs to (if any), otherwise glob_engine. */
static INLINE struct engine *
current_engine(void)
{
  struct engine *eng = get_this_engine();
  return eng ? eng : get_glob_engine();
}

/* The engine for the wrapper of a foreign export, see glob_engine. */
struct engine *
ffe_engine(void)
{
  return get_glob_engine();
}

/* The ffe_value in the C code is a struct node*, but it is really a NODEPTR,
 * so it can be a virtual pointer. */
void
ffe_push(struct engine *eng, struct node *p)
{
  NODEPTR n;
#if WANT_THREADS
  ffi_check_evaluator(eng);
#endif
  n.node_ptr = p;
  PUSH(n);
}

void
ffe_pop(struct engine *eng)
{
  POP(1);
}

/* Allocate a new node (will be overwritten) */
stackptr_t
ffe_alloc(struct engine *eng)
{
  PUSH(alloc_node(eng, D_DBL));
  return STACK_INDEX(eng->stack_ptr);
}

void
ffe_apply(struct engine *eng)
{
  NODEPTR arg = POPTOP();
  NODEPTR fun = POPTOP();
  PUSH(new_ap(eng, fun, arg));
}

/* For stand-alone exported functions this is called with the threading inactive.
 * On the other hand, if a 'foreign import' calls back to a 'foreign export' the
 * threading is alread running.
 */
/* XXX This is not quite right.  The surrounding mhs_to_xxx should be in the thread. */
stackptr_t
ffe_eval(struct engine *eng)
{
  if (eng->main_thread) {
    /* threading active, run on current stack */
    (void)evali(eng, TOP(0));
  } else {
#if defined(__EMSCRIPTEN__)
    /* JavaScript calls the export from its event loop: the threads wait there, or
     * there is no main at all (a module compiled with -c).  The export runs as a
     * thread of its own, and must not block; start_exec() would return to JavaScript
     * without a result if it did, and is only for main. */
    js_ffe_eval(eng);
#else  /* __EMSCRIPTEN__ */
    /* Start up the threading to evaluate the node.
     * start_exec() runs an IO action, i.e., it applies its argument to World.
     * The node is a value, not an IO action, so pass (K node), which
     * ignores World.  Applying the node itself to World would give it an
     * extra argument, which a constructor cannot take.
     */
    GCCHECK(2);                 /* K node, and the World application in start_exec */
    start_exec(eng, new_ap(eng, combK, TOP(0)));
#endif  /* __EMSCRIPTEN__ */
  }
  /* The mhs_to_xxx functions bizarrely return the ARG(TOP(n+1)) value.
   * The wrapper will call with n=-1, so we need to put the result at ARG(TOP(0))
   */
  GCCHECK(1);
  TOP(0) = new_ap(eng, combI, TOP(0));
  return STACK_INDEX(eng->stack_ptr);
}

stackptr_t
ffe_exec(struct engine *eng)
{
  NODEPTR n = POPTOP();
  PUSH(new_ap(eng, combPERFORMIO, n));
  return ffe_eval(eng);
}

/* Marshal a C value slot into a Haskell node (caller has done GCCHECK). */
static NODEPTR
ffe_from_val(struct engine *eng, char t, union mhs_ffi_val v)
{
  NODEPTR n;
  switch (t) {
  case 'B':
    return v.i ? combTrue : combFalse;
  case 'I':
    n = alloc_node(eng, D_INT);
    SETINT(n, (value_t)v.i);
    return n;
  case 'W':
    n = alloc_node(eng, D_INT);
    SETINT(n, (uvalue_t)v.u);
    return n;
#if WANT_INT64
  case 'L':
    n = alloc_node(eng, D_INT64);
    SETINT64(n, v.i);
    return n;
  case 'Q':
    n = alloc_node(eng, D_INT64);
    SETINT64(n, (int64_t)v.u);
    return n;
#endif
#if WANT_FLOAT64
  case 'D':
    n = alloc_node(eng, D_DBL);
    SETDBL(n, v.d);
    return n;
#endif
#if WANT_FLOAT32
  case 'F':
    n = alloc_node(eng, D_FLT32);
    SETFLT(n, (flt32_t)v.d);
    return n;
#endif
  case 'P':
    n = alloc_node(eng, D_PTR);
    SETPTR(n, (void *)(uintptr_t)v.u);
    return n;
  case 'X':
    n = alloc_node(eng, D_FUNPTR);
    SETFUNPTR(n, (HsFunPtr)(uintptr_t)v.u);
    return n;
  default:
    FATAL1("ffe_from_val: unknown type '%c'", t);
  }
}

/* Unmarshal an already-evaluated WHNF Haskell node into a C value slot. */
static void
ffe_store_val(char t, NODEPTR res, union mhs_ffi_val *out)
{
  switch (t) {
  case 'U':
    return;
  case 'B':
    out->i = eq_NODEPTR(res, combTrue) ? 1 : 0;
    return;
  case 'I':
#if SANITY
    if (get_XTAG(res) != D_INT)
      FATAL1("ffe_store_val(I), bad tag %s", TAGNAME(get_XTAG(res)));
#endif
    out->i = (int64_t)GETVALUE(res);
    return;
  case 'W':
#if SANITY
    if (get_XTAG(res) != D_INT)
      FATAL1("ffe_store_val(W), bad tag %s", TAGNAME(get_XTAG(res)));
#endif
    out->u = (uint64_t)(uvalue_t)GETVALUE(res);
    return;
#if WANT_INT64
  case 'L':
#if SANITY
    if (get_XTAG(res) != D_INT64)
      FATAL1("ffe_store_val(L), bad tag %s", TAGNAME(get_XTAG(res)));
#endif
    out->i = GETINT64VALUE(res);
    return;
  case 'Q':
#if SANITY
    if (get_XTAG(res) != D_INT64)
      FATAL1("ffe_store_val(Q), bad tag %s", TAGNAME(get_XTAG(res)));
#endif
    out->u = (uint64_t)GETINT64VALUE(res);
    return;
#endif
#if WANT_FLOAT64
  case 'D':
#if SANITY
    if (get_XTAG(res) != D_DBL)
      FATAL1("ffe_store_val(D), bad tag %s", TAGNAME(get_XTAG(res)));
#endif
    out->d = GETDBLVALUE(res);
    return;
#endif
#if WANT_FLOAT32
  case 'F':
#if SANITY
    if (get_XTAG(res) != D_FLT32)
      FATAL1("ffe_store_val(F), bad tag %s", TAGNAME(get_XTAG(res)));
#endif
    out->d = (flt64_t)GETFLTVALUE(res);
    return;
#endif
  case 'P':
#if SANITY
    if (get_XTAG(res) != D_PTR)
      FATAL1("ffe_store_val(P), bad tag %s", TAGNAME(get_XTAG(res)));
#endif
    out->u = (uintptr_t)PTR(res);
    return;
  case 'X':
#if SANITY
    if (get_XTAG(res) != D_FUNPTR)
      FATAL1("ffe_store_val(X), bad tag %s", TAGNAME(get_XTAG(res)));
#endif
    out->u = (uintptr_t)FUNPTR(res);
    return;
  default:
    FATAL1("ffe_store_val: unknown type '%c'", t);
  }
}

/* Build the Haskell application (f arg0 ... argN-1) for a callback. */
static NODEPTR
ffe_build_app(struct engine *eng, struct ffi_cb *cb)
{
  GCCHECK(2 * (size_t)cb->cb_nargs + 4);
  NODEPTR app;
  if (cb->cb_kind == CB_APPLY_SP)
    app = deref_stableptr(eng, cb->cb_sp);
  else
    app.node_ptr = xffe_table[cb->cb_export].ffe_value;
  for (int i = 0; i < cb->cb_nargs; i++) {
    NODEPTR a = ffe_from_val(eng, cb->cb_args[i], cb->cb_vals[i]);
    app = new_ap(eng, app, a);
  }
  return app;
}

/* Build the thread root for a callback: IO actions become ((app World) K) so
 * evaluating the root runs the action and forces the result to WHNF. */
static NODEPTR
ffe_build_cb(struct engine *eng, struct ffi_cb *cb)
{
  NODEPTR app = ffe_build_app(eng, cb);
  if (cb->cb_io)
    app = new_ap(eng, new_ap(eng, app, eng->combWorld), combK);
  return app;
}

/* Complete a callback thread that has finished evaluating its root to res. */
static void
ffe_complete_cb(struct engine *eng, struct mthread *mt, NODEPTR res)
{
  struct ffi_cb *cb = mt->mt_cb;
  mt->mt_cb = 0;
#if WANT_ERRNO
  int cb_errno = errno;
#endif
  ffe_store_val(cb->cb_ret, res, &cb->cb_vals[cb->cb_nargs]);
#if WANT_ERRNO
  cb->cb_errno = cb_errno;
#endif
#if WANT_THREADS
  if (cb->cb_async) {
    if (cb->cb_from_pool)
      eng->ffi_num_in_cb--;
    mtx_lock(&eng->ffi_mtx);
    eng->ffi_num_cb_pending--;
    cb->cb_done = true;
    (void)cnd_signal(&cb->cb_cond);
    mtx_unlock(&eng->ffi_mtx);
  }
#endif
}

/* Run a callback synchronously on the evaluator OS thread while main_thread is
 * active (called from an unsafe foreign import, or when WANT_THREADS=0).
 * Blocking is fatal because a C stack frame sits between evali() and sched. */
static void
run_direct_callback(struct engine *eng, struct ffi_cb *cb)
{
  struct handler *saved_handler = eng->cur_handler;
  struct rnf_state *saved_rnf = eng->cur_rnf;
  bool saved_doing_rnf = eng->doing_rnf;
  int saved_slice = eng->glob_slice;
  NODEPTR *saved_sp = eng->stack_ptr;
  jmp_buf saved_sched;

  memcpy(&saved_sched, &eng->sched, sizeof(jmp_buf));
  NODEPTR root = ffe_build_cb(eng, cb);
  PUSH(root);
  eng->cur_handler = 0;
  eng->cur_rnf = 0;
  eng->doing_rnf = false;
  eng->glob_slice = SLICE_LEN;
  eng->num_reductions += eng->glob_slice - 1;
  eng->in_direct_callback++;
  switch (MHS_SETJMP(eng->sched)) {
  case mt_main: {
    NODEPTR res = evali(eng, TOP(0));
    ffe_store_val(cb->cb_ret, res, &cb->cb_vals[cb->cb_nargs]);
    break;
  }
  case mt_resched:
    ERR("a callback into Haskell from an unsafe foreign call blocked");
  case mt_raise:
    die_exn(eng, eng->the_exn);
  }
  eng->in_direct_callback--;
  eng->num_reductions -= eng->glob_slice;
  eng->stack_ptr = saved_sp;
  memcpy(&eng->sched, &saved_sched, sizeof(jmp_buf));
  eng->glob_slice = saved_slice;
  eng->doing_rnf = saved_doing_rnf;
  eng->cur_rnf = saved_rnf;
  eng->cur_handler = saved_handler;
}

/* Dispatch a foreign export or apply_sp callback from any OS thread. */
static void
ffe_invoke_cb(struct engine *eng, struct ffi_cb *cb)
{
#if WANT_THREADS
  if (ffi_on_other_thread(eng)) {
#if WANT_ERRNO
    cb->cb_errno = errno;
#endif
    ffi_submit_cb(eng, cb);
#if WANT_ERRNO
    errno = cb->cb_errno;
#endif
    return;
  }
  cb->cb_async = false;
  cb->cb_from_pool = false;
#endif  /* WANT_THREADS */

  if (eng->main_thread) {
    run_direct_callback(eng, cb);
    return;
  }

#if defined(__EMSCRIPTEN__)
  NODEPTR app = ffe_build_app(eng, cb);
  if (cb->cb_io)
    app = new_ap(eng, combPERFORMIO, app);
  PUSH(app);
  js_ffe_eval(eng);
  ffe_store_val(cb->cb_ret, TOP(0), &cb->cb_vals[cb->cb_nargs]);
  POP(1);
#else  /* !__EMSCRIPTEN__ */
  /* Stand-alone foreign export called from C main() after mhs_init(). */
#if WANT_ERRNO
  int saved_errno = errno;
#endif
  NODEPTR root = ffe_build_cb(eng, cb);
  struct mthread *mt = new_thread(eng, root);
  mt->mt_id = MAIN_THREAD;
  mt->mt_cb = cb;
#if WANT_ERRNO
  mt->mt_errno = saved_errno;
#endif
  eng->main_thread = mt;
#if WANT_THREADS
  ffi_set_scheduling(eng, true); /* other OS threads can call Haskell until this call is done */
#endif
  run_threads(eng);
#if WANT_THREADS
  ffi_set_scheduling(eng, false);
#endif
#if WANT_ERRNO
  errno = cb->cb_errno;
#endif
#endif  /* !__EMSCRIPTEN__ */
}

void
mhs_ffe_call(int exp_no, int is_io, const char *arg_types, char ret_type, union mhs_ffi_val *vals)
{
  struct engine *eng = get_glob_engine();
  if (!eng)
    FATAL("mhs_ffe_call: no engine");
  struct ffi_cb cb;
  cb.cb_kind = CB_EXPORT;
  cb.cb_export = exp_no;
  cb.cb_sp = 0;
  cb.cb_io = is_io != 0;
  cb.cb_args = arg_types;
  cb.cb_ret = ret_type;
  cb.cb_nargs = (int)strlen(arg_types);
  cb.cb_vals = vals;
  ffe_invoke_cb(eng, &cb);
}

/* apply_sp :: StablePtr (Ptr a -> IO (Ptr b)) -> Ptr a -> IO (Ptr b) */
void *
apply_sp(uvalue_t sp, void *arg)
{
  union mhs_ffi_val vals[2];
  struct ffi_cb cb;
  MHS_FFI_PUT_Ptr(vals[0], arg);
  cb.cb_kind = CB_APPLY_SP;
  cb.cb_export = 0;
  cb.cb_sp = sp;
  cb.cb_io = true;
  cb.cb_args = "P";
  cb.cb_ret = 'P';
  cb.cb_nargs = 1;
  cb.cb_vals = vals;
#if WANT_ENGINES
  engine_id_t eid = SP_ENG_ID(sp);
  struct engine *eng = get_this_engine();
  if (eng && eng->id == eid) {
    ffe_invoke_cb(eng, &cb);
    return MHS_FFI_GET_Ptr(vals[1]);
  }
  init_runtime_once();
  mtx_lock(&runtime_mtx);
  struct engine_entry *ee = registry_lookup(eid);
  eng = ee ? ee->ee_eng : 0;
  if (!eng) {
    mtx_unlock(&runtime_mtx);
    FATAL("apply_sp: no engine");
  }
  if (!ffi_on_other_thread(eng)) {
    mtx_unlock(&runtime_mtx);
    ffe_invoke_cb(eng, &cb);
    return MHS_FFI_GET_Ptr(vals[1]);
  }
#if WANT_ERRNO
  cb.cb_errno = errno;
#endif
  ffi_submit_cb_ex(eng, &cb, true);
#if WANT_ERRNO
  errno = cb.cb_errno;
#endif
  return MHS_FFI_GET_Ptr(vals[1]);
#else  /* !WANT_ENGINES */
  struct engine *eng = current_engine();
  if (!eng)
    FATAL("apply_sp: no engine");
  ffe_invoke_cb(eng, &cb);
  return MHS_FFI_GET_Ptr(vals[1]);
#endif  /* !WANT_ENGINES */
}

/*********************/
/* FFI adapters      */

#define MHS_FROM(name, set, type) \
from_t \
name(struct engine *eng, stackptr_t stk, int n, type x) \
{ \
  NODEPTR r = TOP(0);           /* The pre-allocated cell for the result, */ \
  set(r, x);                    /* Put result in pre-allocated cell. */ \
  return n;                     /* return arity */ \
}
#if WANT_FLOAT64
MHS_FROM(mhs_from_Double, SETDBL, flt64_t);
#endif
#if WANT_FLOAT32
MHS_FROM(mhs_from_Float, SETFLT, flt32_t);
#endif
MHS_FROM(mhs_from_Int, SETINT, value_t);
/* A Bool is the C_0_0 (False) or C_1_0 (True) constructor, not an int node. */
#define SETBOOL(n, x) SETIND((n), (x) ? combTrue : combFalse)
MHS_FROM(mhs_from_Bool, SETBOOL, value_t);
#if WANT_INT64
MHS_FROM(mhs_from_Int64, SETINT64, int64_t);
#endif
MHS_FROM(mhs_from_Word, SETINT, uvalue_t);
MHS_FROM(mhs_from_Word8, SETINT, uvalue_t);
#if WANT_INT64
MHS_FROM(mhs_from_Word64, SETINT64, uint64_t);
#endif
MHS_FROM(mhs_from_Ptr, SETPTR, void*);
MHS_FROM(mhs_from_ForPtr, SETFORPTR, struct forptr *);
MHS_FROM(mhs_from_FunPtr, SETFUNPTR, HsFunPtr);
MHS_FROM(mhs_from_CChar, SETINT, char);
MHS_FROM(mhs_from_CSChar, SETINT, signed char);
MHS_FROM(mhs_from_CUChar, SETINT, unsigned char);
MHS_FROM(mhs_from_CShort, SETINT, short);
MHS_FROM(mhs_from_CUShort, SETINT, unsigned short);
MHS_FROM(mhs_from_CInt, SETINT, int);
MHS_FROM(mhs_from_CUInt, SETINT, unsigned int);
MHS_FROM(mhs_from_CLong, SETINT, long);
MHS_FROM(mhs_from_CULong, SETINT, unsigned long);
#if WANT_INT64
/* CLLong and CULLong are newtypes of Int64 and Word64 */
MHS_FROM(mhs_from_CLLong, SETINT64, long long);
MHS_FROM(mhs_from_CULLong, SETINT64, unsigned long long);
#else
MHS_FROM(mhs_from_CLLong, SETINT, long long);
MHS_FROM(mhs_from_CULLong, SETINT, unsigned long long);
#endif
MHS_FROM(mhs_from_CSize, SETINT, size_t);
#if WANT_TIME || WANT_FILE_TIME
MHS_FROM(mhs_from_CTime, SETINT, time_t);
#endif
// MHS_FROM(mhs_from_CSSize, SETINT, ssize_t);
MHS_FROM(mhs_from_CIntPtr, SETINT, intptr_t);
MHS_FROM(mhs_from_CUIntPtr, SETINT, uintptr_t);
from_t
mhs_from_Unit(struct engine *eng, stackptr_t stk, int n)
{
  POP(1);                       /* return value cell */
  PUSH(combUnit);               /* push unit instead */
  return n;
}

#define MHS_TO(name, eval, type) \
type name(struct engine *eng, stackptr_t stk, int n) \
{ \
  return eval(eng, ARG(TOP(n+1)));                /* The stack has a reserved cell on top of the arguments */ \
}
#if WANT_FLOAT32
MHS_TO(mhs_to_Float, evalflt, flt32_t);
#endif
#if WANT_FLOAT64
MHS_TO(mhs_to_Double, evaldbl, flt64_t);
#endif
MHS_TO(mhs_to_Int, evalint, value_t);
MHS_TO(mhs_to_Bool, evalbool, value_t);
#if WANT_INT64
MHS_TO(mhs_to_Int64, evalint64, int64_t);
#endif
MHS_TO(mhs_to_Word, evalint, uvalue_t);
MHS_TO(mhs_to_Word8, evalint, uint8_t);
#if WANT_INT64
MHS_TO(mhs_to_Word64, evalint64, uint64_t);
#endif
MHS_TO(mhs_to_Ptr, evalptr, void*);
MHS_TO(mhs_to_FunPtr, evalfunptr, HsFunPtr);
MHS_TO(mhs_to_CChar, evalint, char);
MHS_TO(mhs_to_CSChar, evalint, signed char);
MHS_TO(mhs_to_CUChar, evalint, unsigned char);
MHS_TO(mhs_to_CShort, evalint, short);
MHS_TO(mhs_to_CUShort, evalint, unsigned short);
MHS_TO(mhs_to_CInt, evalint, int);
MHS_TO(mhs_to_CUInt, evalint, unsigned int);
MHS_TO(mhs_to_CLong, evalint, long);
MHS_TO(mhs_to_CULong, evalint, unsigned long);
#if WANT_INT64
/* CLLong and CULLong are newtypes of Int64 and Word64 */
MHS_TO(mhs_to_CLLong, evalint64, long long);
MHS_TO(mhs_to_CULLong, evalint64, unsigned long long);
#else
MHS_TO(mhs_to_CLLong, evalint, long long);
MHS_TO(mhs_to_CULLong, evalint, unsigned long long);
#endif
MHS_TO(mhs_to_CSize, evalint, size_t);
#if WANT_TIME
MHS_TO(mhs_to_CTime, evalint, time_t);
#endif
// MHS_TO(mhs_to_CSSize, evalint, ssize_t);
MHS_TO(mhs_to_CIntPtr, evalint, intptr_t);
MHS_TO(mhs_to_CUIntPtr, evalint, uintptr_t);

#include "jsffi.c"

/* The rest of this file was generated by the compiler, with some minor edits with #if. */
from_t mhs_GETRAW(struct engine *eng, int s) { return  mhs_from_Int(eng, s, 0, GETRAW()); }
from_t mhs_GETTIMEMICRO(struct engine *eng, int s) { return  mhs_from_Int(eng, s, 0, GETTIMEMICRO()); }
from_t mhs_GETBOOTTIMEMICRO(struct engine *eng, int s) { return  mhs_from_Int(eng, s, 0, eng->boot_time); }
#if WANT_MATH
#if WANT_FLOAT64
from_t mhs_acos(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, acos(mhs_to_Double(eng, s, 0))); }
from_t mhs_asin(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, asin(mhs_to_Double(eng, s, 0))); }
from_t mhs_atan(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, atan(mhs_to_Double(eng, s, 0))); }
from_t mhs_atan2(struct engine *eng, int s) { return mhs_from_Double(eng, s, 2, atan2(mhs_to_Double(eng, s, 0), mhs_to_Double(eng, s, 1))); }
from_t mhs_cos(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, cos(mhs_to_Double(eng, s, 0))); }
from_t mhs_exp(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, exp(mhs_to_Double(eng, s, 0))); }
from_t mhs_log(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, log(mhs_to_Double(eng, s, 0))); }
from_t mhs_sin(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, sin(mhs_to_Double(eng, s, 0))); }
from_t mhs_sqrt(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, sqrt(mhs_to_Double(eng, s, 0))); }
from_t mhs_tan(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, tan(mhs_to_Double(eng, s, 0))); }
from_t mhs_scalbn(struct engine *eng, int s) { return mhs_from_Double(eng, s, 2, scalbn(mhs_to_Double(eng, s, 0), mhs_to_Int(eng, s, 1))); }
from_t mhs_pow(struct engine *eng, int s) { return mhs_from_Double(eng, s, 2, pow(mhs_to_Double(eng, s, 0), mhs_to_Double(eng, s, 1))); }
#endif  /* WANT_FLOAT64 */
#if WANT_FLOAT32
from_t mhs_acosf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, acosf(mhs_to_Float(eng, s, 0))); }
from_t mhs_asinf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, asinf(mhs_to_Float(eng, s, 0))); }
from_t mhs_atanf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, atanf(mhs_to_Float(eng, s, 0))); }
from_t mhs_atan2f(struct engine *eng, int s) { return mhs_from_Float(eng, s, 2, atan2f(mhs_to_Float(eng, s, 0), mhs_to_Float(eng, s, 1))); }
from_t mhs_cosf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, cosf(mhs_to_Float(eng, s, 0))); }
from_t mhs_expf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, expf(mhs_to_Float(eng, s, 0))); }
from_t mhs_logf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, logf(mhs_to_Float(eng, s, 0))); }
from_t mhs_sinf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, sinf(mhs_to_Float(eng, s, 0))); }
from_t mhs_sqrtf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, sqrtf(mhs_to_Float(eng, s, 0))); }
from_t mhs_tanf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, tanf(mhs_to_Float(eng, s, 0))); }
from_t mhs_scalbnf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 2, scalbnf(mhs_to_Float(eng, s, 0), mhs_to_Int(eng, s, 1))); }
from_t mhs_powf(struct engine *eng, int s) { return mhs_from_Float(eng, s, 2, powf(mhs_to_Float(eng, s, 0), mhs_to_Float(eng, s, 1))); }
#endif  /* WANT_FLOAT32 */
#endif  /* WANT_MATH */

#if defined(__EMSCRIPTEN__)
from_t mhs_js_debug(struct engine *eng, int s) { EM_ASM({ console.log(UTF8ToString($0)) }, mhs_to_Ptr(eng, s, 0)); return mhs_from_Unit(eng, s, 1); }
from_t mhs_js_eval_run(struct engine *eng, int s) { EM_ASM({ eval(UTF8ToString($0)) }, mhs_to_Ptr(eng, s, 0)); return mhs_from_Unit(eng, s, 1); }
from_t mhs_js_eval_call(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, EM_ASM_PTR({ return stringToNewUTF8(JSON.stringify(eval(UTF8ToString($0)))) }, mhs_to_Ptr(eng, s, 0))); }
from_t mhs_js_set_haskellCallback(struct engine *eng, int s) { EM_ASM({ globalThis._haskellCallback = $0 }, mhs_to_Int(eng, s, 0)); return mhs_from_Unit(eng, s, 1); }
#endif

#if WANT_STDIO
from_t mhs_add_FILE(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_FILE(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_putchar(struct engine *eng, int s) { putchar(mhs_to_Int(eng, s, 0)); return mhs_from_Unit(eng, s, 1); } /* for debugging */
from_t mhs_fopen(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 2, fopen(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1))); }
from_t
mhs_system(struct engine *eng, int s)
{
  char *cmd = mhs_to_Ptr(eng, s, 0);
  eng->num_system++;
  uvalue_t t0 = GETTIMEMICRO();
#if defined(MHS_SYSTEM)
  int r = MHS_SYSTEM(cmd);
#else
  int r = system(cmd);
#endif
  eng->sys_micros += (uvalue_t)(GETTIMEMICRO() - t0);
  return mhs_from_Int(eng, s, 1, r);
}
from_t mhs_tmpname(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 2, TMPNAME(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1))); }
from_t mhs_remove(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, remove(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_STDIO */
#if WANT_FD
from_t mhs_add_fd(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_fd(mhs_to_Int(eng, s, 0))); }
from_t mhs_open(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, open(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1), mhs_to_Int(eng, s, 2))); }
#endif  /* WANT_FD */
#if WANT_BUF
from_t mhs_add_buf(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 2, add_buf(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1))); }
#endif  /* WANT_BUF */
#if WANT_CRLF
from_t mhs_add_crlf(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_crlf(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_CRLF */
#if WANT_UTF8
from_t mhs_add_utf8(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_utf8(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_UTF8 */
#if WANT_BASE64
from_t mhs_add_base64_encoder(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_base64_encoder(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_add_base64_decoder(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_base64_decoder(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_BASE64 */
from_t mhs_closeb(struct engine *eng, int s) { closeb(mhs_to_Ptr(eng, s, 0)); return mhs_from_Unit(eng, s, 1); }
from_t mhs_addr_closeb(struct engine *eng, int s) { return mhs_from_FunPtr(eng, s, 0, (HsFunPtr)&closeb); }
static from_t mhs_rt_ffi_add_closeable(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_closeable(mhs_to_Ptr(eng, s, 0))); }
static from_t mhs_rt_ffi_closeb_inner(struct engine *eng, int s) { closeb_inner(mhs_to_Ptr(eng, s, 0)); return mhs_from_Unit(eng, s, 1); }
from_t mhs_flushb(struct engine *eng, int s) { flushb(mhs_to_Ptr(eng, s, 0)); return mhs_from_Unit(eng, s, 1); }
from_t mhs_getb(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, getb(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_putb(struct engine *eng, int s) { putb(mhs_to_Int(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_ungetb(struct engine *eng, int s) { ungetb(mhs_to_Int(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_openwrmem(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 0, openb_wr_mem()); }
from_t mhs_openrdmem(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 2, openb_rd_mem(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1))); }
from_t mhs_getmem(struct engine *eng, int s) { get_mem(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2));  return mhs_from_Unit(eng, s, 3); }
from_t mhs_readb(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, readb(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1), mhs_to_Ptr(eng, s, 2))); }
from_t mhs_writeb(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, writeb(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1), mhs_to_Ptr(eng, s, 2))); }
from_t mhs_isattyb(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, isattyb(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_bfile_fd(struct engine *eng, int s) { return mhs_from_CInt(eng, s, 1, filenob(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_bfile_is_text(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, bfile_is_text(mhs_to_Ptr(eng, s, 0))); }
#if WANT_INT64
from_t mhs_filesizeb(struct engine *eng, int s) { return mhs_from_Int64(eng, s, 1, filesizeb(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_setfilesizeb(struct engine *eng, int s) { return mhs_from_Int(eng, s, 2, setfilesizeb(mhs_to_Int64(eng, s, 0), mhs_to_Ptr(eng, s, 1))); }
from_t mhs_seekb(struct engine *eng, int s) { return mhs_from_Int64(eng, s, 3, seekb(mhs_to_Int64(eng, s, 0), mhs_to_Int(eng, s, 1), mhs_to_Ptr(eng, s, 2))); }
#endif  /* WANT_INT64 */

#if WANT_MD5
from_t mhs_md5Array(struct engine *eng, int s) { md5Array(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Int(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_md5BFILE(struct engine *eng, int s) { md5BFILE(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_md5String(struct engine *eng, int s) { md5String(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#endif  /* WANT_MD5 */

#if WANT_LZ77
from_t mhs_add_lz77_compressor(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_lz77_compressor(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_add_lz77_decompressor(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_lz77_decompressor(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_lz77c(struct engine *eng, int s) { return mhs_from_CSize(eng, s, 3, lz77c(mhs_to_Ptr(eng, s, 0), mhs_to_CSize(eng, s, 1), mhs_to_Ptr(eng, s, 2))); }
#endif  /* WANT_LZ77 */

#if WANT_LZMA
from_t mhs_add_lzma_compressor(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_lzma_compressor(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_add_lzma_decompressor(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_lzma_decompressor(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_LZ77 */

#if WANT_RLE
from_t mhs_add_rle_compressor(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_rle_compressor(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_add_rle_decompressor(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_rle_decompressor(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_RLE */

#if WANT_BWT
from_t mhs_add_bwt_compressor(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_bwt_compressor(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_add_bwt_decompressor(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, add_bwt_decompressor(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_BWT */

from_t mhs_calloc(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 2, CALLOC(mhs_to_CSize(eng, s, 0), mhs_to_CSize(eng, s, 1))); }
from_t mhs_realloc(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 2, REALLOC(mhs_to_Ptr(eng, s, 0), mhs_to_CSize(eng, s, 1))); }
void free_bytes(void *p, size_t s) { FREE_SZ(p, s); }
from_t mhs_free(struct engine *eng, int s) { FREE(mhs_to_Ptr(eng, s, 0)); return mhs_from_Unit(eng, s, 1); }
static from_t mhs_rt_ffi_free_bytes(struct engine *eng, int s) { FREE_SZ(mhs_to_Ptr(eng, s, 0), mhs_to_CSize(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_addr_free(struct engine *eng, int s) { return mhs_from_FunPtr(eng, s, 0, (HsFunPtr)&FREE); }
from_t mhs_iswindows(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, iswindows()); }
from_t mhs_ismacos(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, ismacos()); }
from_t mhs_islinux(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, islinux()); }
from_t mhs_ismingw(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, ismingw()); }
static from_t mhs_wantOverflow(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, wantOverflow()); }
from_t mhs_malloc(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, MALLOC(mhs_to_CSize(eng, s, 0))); }
from_t mhs_memcpy(struct engine *eng, int s) { memcpy(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_CSize(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_strlen(struct engine *eng, int s) { return mhs_from_CSize(eng, s, 1, strlen(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_strcpy(struct engine *eng, int s) { strcpy(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_memmove(struct engine *eng, int s) { memmove(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_CSize(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_memset(struct engine *eng, int s) { memset(mhs_to_Ptr(eng, s, 0), mhs_to_CInt(eng, s, 1), mhs_to_CSize(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_peekPtr(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, peekPtr(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_peekWord(struct engine *eng, int s) { return mhs_from_Word(eng, s, 1, peekWord(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_pokePtr(struct engine *eng, int s) { pokePtr(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_pokeWord(struct engine *eng, int s) { pokeWord(mhs_to_Ptr(eng, s, 0), mhs_to_Word(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }

from_t mhs_peek_uint8(struct engine *eng, int s) { return mhs_from_Word(eng, s, 1, peek_uint8(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_uint8(struct engine *eng, int s) { poke_uint8(mhs_to_Ptr(eng, s, 0), mhs_to_Word(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_uint16(struct engine *eng, int s) { return mhs_from_Word(eng, s, 1, peek_uint16(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_uint16(struct engine *eng, int s) { poke_uint16(mhs_to_Ptr(eng, s, 0), mhs_to_Word(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_uint32(struct engine *eng, int s) { return mhs_from_Word(eng, s, 1, peek_uint32(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_uint32(struct engine *eng, int s) { poke_uint32(mhs_to_Ptr(eng, s, 0), mhs_to_Word(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#if WANT_INT64
from_t mhs_peek_uint64(struct engine *eng, int s) { return mhs_from_Word64(eng, s, 1, peek_uint64(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_uint64(struct engine *eng, int s) { poke_uint64(mhs_to_Ptr(eng, s, 0), mhs_to_Word64(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#endif  /* WANT_INT64 */

from_t mhs_peek_int8(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, peek_int8(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_int8(struct engine *eng, int s) { poke_int8(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_int16(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, peek_int16(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_int16(struct engine *eng, int s) { poke_int16(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_int32(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, peek_int32(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_int32(struct engine *eng, int s) { poke_int32(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#if WANT_INT64
from_t mhs_peek_int64(struct engine *eng, int s) { return mhs_from_Int64(eng, s, 1, peek_int64(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_int64(struct engine *eng, int s) { poke_int64(mhs_to_Ptr(eng, s, 0), mhs_to_Int64(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#endif  /* WANT_INT64 */
from_t mhs_peek_char(struct engine *eng, int s) { return mhs_from_CChar(eng, s, 1, peek_char(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_char(struct engine *eng, int s) { poke_char(mhs_to_Ptr(eng, s, 0), mhs_to_CChar(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_schar(struct engine *eng, int s) { return mhs_from_CSChar(eng, s, 1, peek_schar(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_schar(struct engine *eng, int s) { poke_schar(mhs_to_Ptr(eng, s, 0), mhs_to_CSChar(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_uchar(struct engine *eng, int s) { return mhs_from_CUChar(eng, s, 1, peek_uchar(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_uchar(struct engine *eng, int s) { poke_uchar(mhs_to_Ptr(eng, s, 0), mhs_to_CUChar(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_short(struct engine *eng, int s) { return mhs_from_CShort(eng, s, 1, peek_short(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_short(struct engine *eng, int s) { poke_short(mhs_to_Ptr(eng, s, 0), mhs_to_CShort(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_ushort(struct engine *eng, int s) { return mhs_from_CUShort(eng, s, 1, peek_ushort(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_ushort(struct engine *eng, int s) { poke_ushort(mhs_to_Ptr(eng, s, 0), mhs_to_CUShort(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_int(struct engine *eng, int s) { return mhs_from_CInt(eng, s, 1, peek_int(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_int(struct engine *eng, int s) { poke_int(mhs_to_Ptr(eng, s, 0), mhs_to_CInt(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_uint(struct engine *eng, int s) { return mhs_from_CUInt(eng, s, 1, peek_uint(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_uint(struct engine *eng, int s) { poke_uint(mhs_to_Ptr(eng, s, 0), mhs_to_CUInt(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_long(struct engine *eng, int s) { return mhs_from_CLong(eng, s, 1, peek_long(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_long(struct engine *eng, int s) { poke_long(mhs_to_Ptr(eng, s, 0), mhs_to_CLong(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_ulong(struct engine *eng, int s) { return mhs_from_CULong(eng, s, 1, peek_ulong(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_ulong(struct engine *eng, int s) { poke_ulong(mhs_to_Ptr(eng, s, 0), mhs_to_CULong(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_llong(struct engine *eng, int s) { return mhs_from_CLLong(eng, s, 1, peek_llong(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_llong(struct engine *eng, int s) { poke_llong(mhs_to_Ptr(eng, s, 0), mhs_to_CLLong(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_ullong(struct engine *eng, int s) { return mhs_from_CULLong(eng, s, 1, peek_ullong(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_ullong(struct engine *eng, int s) { poke_ullong(mhs_to_Ptr(eng, s, 0), mhs_to_CULLong(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_size_t(struct engine *eng, int s) { return mhs_from_CSize(eng, s, 1, peek_size_t(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_size_t(struct engine *eng, int s) { poke_size_t(mhs_to_Ptr(eng, s, 0), mhs_to_CSize(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_wchar(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, peek_wchar(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_wchar(struct engine *eng, int s) { poke_wchar(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_useconds(struct engine *eng, int s) { return mhs_from_Word(eng, s, 1, peek_useconds(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_useconds(struct engine *eng, int s) { poke_useconds(mhs_to_Ptr(eng, s, 0), mhs_to_Word(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_peek_suseconds(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, peek_suseconds(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_suseconds(struct engine *eng, int s) { poke_suseconds(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#if WANT_FLOAT32
from_t mhs_peek_flt32(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, peek_flt32(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_flt32(struct engine *eng, int s) { poke_flt32(mhs_to_Ptr(eng, s, 0), mhs_to_Float(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#endif  /* WANT_FLOAT32 */
#if WANT_FLOAT64
from_t mhs_peek_flt64(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, peek_flt64(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_poke_flt64(struct engine *eng, int s) { poke_flt64(mhs_to_Ptr(eng, s, 0), mhs_to_Double(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#endif  /* WANT_FLOAT64 */
from_t mhs_sizeof_char(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(char)); }
from_t mhs_sizeof_short(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(short)); }
from_t mhs_sizeof_int(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(int)); }
from_t mhs_sizeof_llong(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(long long)); }
from_t mhs_sizeof_long(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(long)); }
from_t mhs_sizeof_size_t(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(size_t)); }
from_t mhs_sizeof_wchar(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(wchar_t)); }
from_t mhs_sizeof_useconds(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(mhs_useconds_t)); }
from_t mhs_sizeof_suseconds(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, sizeof(mhs_suseconds_t)); }
#if WANT_DIR
from_t mhs_closedir(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, closedir(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_opendir(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, opendir(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_readdir(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, readdir(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_c_d_name(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, ((struct dirent *)(mhs_to_Ptr(eng, s, 0)))->d_name); }
from_t mhs_chdir(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, chdir(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_mkdir(struct engine *eng, int s) { return mhs_from_Int(eng, s, 2, MKDIR(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1))); }
from_t mhs_getcwd(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 2, getcwd(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1))); }
from_t mhs_get_permissions(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, get_permissions(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_set_permissions(struct engine *eng, int s) { return mhs_from_Int(eng, s, 2, set_permissions(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1))); }
from_t mhs_get_file_size(struct engine *eng, int s) { return mhs_from_Int64(eng, s, 1, get_file_size(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_rmdir(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, RMDIR(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_rename_path(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, rename_path(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Int(eng, s, 2))); }
from_t mhs_canon_path(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, canon_path(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_is_symlink(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, is_symlink(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_DIR */
#if WANT_FILE_TIME
from_t mhs_get_file_mtime(struct engine *eng, int s) { return mhs_from_CTime(eng, s, 1, get_file_mtime(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_get_file_atime(struct engine *eng, int s) { return mhs_from_CTime(eng, s, 1, get_file_atime(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_FILE_TIME */
from_t mhs_getcpu(struct engine *eng, int s) { GETCPUTIME(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#if WANT_ENV
from_t mhs_getenv(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 1, getenv(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_environ(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 0, environ); }
from_t mhs_unsetenv(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, unsetenv(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_setenv(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, setenv(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Int(eng, s, 2))); }
#endif  /* WANT_ENV */

/* Use this to detect if we have (and want) GMP/imath or assembly evaluator. */
from_t mhs_want_gmp(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, WANT_GMP); }
from_t mhs_want_imath(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, WANT_IMATH); }
from_t mhs_has_asm(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, HAS_ASM); }

#if WANT_GMP || WANT_IMATH
/* Legacy FFI stubs for GMP/IMath functions (kept for bootstrapping existing combinator files). */
from_t mhs_new_mpz(struct engine *eng, int s) { return mhs_from_ForPtr(eng, s, 0, new_mpz(eng)); }

from_t mhs_mpz_abs(struct engine *eng, int s) { mpz_abs(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_mpz_add(struct engine *eng, int s) { mpz_add(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_and(struct engine *eng, int s) { mpz_and(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_cmp(struct engine *eng, int s) { return mhs_from_Int(eng, s, 2, mpz_cmp(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1))); }
from_t mhs_mpz_gcd(struct engine *eng, int s) { mpz_gcd(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
#if WANT_FLOAT64
from_t mhs_mpz_get_d(struct engine *eng, int s) { return mhs_from_Double(eng, s, 1, mpz_get_flt64(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_FLOAT64 */
#if WANT_FLOAT32
from_t mhs_mpz_get_f(struct engine *eng, int s) { return mhs_from_Float(eng, s, 1, mpz_get_flt32(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_FLOAT32 */
#if WANT_INT64 && WORD_SIZE == 64 && LONG_MAX < INT64_MAX
/* LLP64: Int and Word are wider than the long the GMP interface takes. */
from_t mhs_mpz_get_si(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, mpz_get_si64(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_mpz_init_set_si(struct engine *eng, int s) { mpz_init_set_si64(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_mpz_init_set_ui(struct engine *eng, int s) { mpz_init_set_ui64(mhs_to_Ptr(eng, s, 0), mhs_to_Word(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#else
from_t mhs_mpz_get_si(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, mpz_get_si_(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_mpz_init_set_si(struct engine *eng, int s) { mpz_init_set_si(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_mpz_init_set_ui(struct engine *eng, int s) { mpz_init_set_ui(mhs_to_Ptr(eng, s, 0), mhs_to_Word(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
#endif
from_t mhs_mpz_ior(struct engine *eng, int s) { mpz_ior(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_mul(struct engine *eng, int s) { mpz_mul(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_mul_2exp(struct engine *eng, int s) { mpz_mul_2exp(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Int(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_neg(struct engine *eng, int s) { mpz_neg(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_mpz_popcount(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, mpz_popcount_signed(mhs_to_Ptr(eng, s, 0))); }
from_t mhs_mpz_sub(struct engine *eng, int s) { mpz_sub(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_fdiv_q(struct engine *eng, int s) { mpz_fdiv_q(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_fdiv_r(struct engine *eng, int s) { mpz_fdiv_r(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_fdiv_qr(struct engine *eng, int s) { mpz_fdiv_qr(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2), mhs_to_Ptr(eng, s, 3)); return mhs_from_Unit(eng, s, 4); }
from_t mhs_mpz_fdiv_q_2exp(struct engine *eng, int s) { mpz_fdiv_q_2exp(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Int(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_tdiv_q(struct engine *eng, int s) { mpz_tdiv_q(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_tdiv_r(struct engine *eng, int s) { mpz_tdiv_r(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
from_t mhs_mpz_tdiv_qr(struct engine *eng, int s) { mpz_tdiv_qr(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2), mhs_to_Ptr(eng, s, 3)); return mhs_from_Unit(eng, s, 4); }
from_t mhs_mpz_tstbit(struct engine *eng, int s) { return mhs_from_Int(eng, s, 2, mpz_tstbit(mhs_to_Ptr(eng, s, 0), mhs_to_Int(eng, s, 1))); }
from_t mhs_mpz_xor(struct engine *eng, int s) { mpz_xor(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2)); return mhs_from_Unit(eng, s, 3); }
#if WANT_INT64
from_t mhs_mpz_init_set_si64(struct engine *eng, int s) { mpz_init_set_si64(mhs_to_Ptr(eng, s, 0), mhs_to_Int64(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_mpz_init_set_ui64(struct engine *eng, int s) { mpz_init_set_ui64(mhs_to_Ptr(eng, s, 0), mhs_to_Word64(eng, s, 1)); return mhs_from_Unit(eng, s, 2); }
from_t mhs_mpz_get_si64(struct engine *eng, int s) { return mhs_from_Int64(eng, s, 1, mpz_get_si64(mhs_to_Ptr(eng, s, 0))); }
#endif  /* WANT_INT64 */
from_t mhs_mpz_log2(struct engine *eng, int s) {
  mpz_ptr a = mhs_to_Ptr(eng, s, 0);
  return mhs_from_Int(eng, s, 1, mpz_sizeinbase(a, 2) - 1);
}
#endif  /* WANT_GMP || WANT_IMATH */
#if WANT_TIME
from_t mhs_gettimeofday(struct engine *eng, int s) { return mhs_from_Int(eng, s, 2, gettimeofday(mhs_to_Ptr(eng, s, 0), mhs_to_Ptr(eng, s, 1))); }
#endif
from_t mhs_get_executable_path(struct engine *eng, int s) { return mhs_from_Ptr(eng, s, 0, get_executable_path()); }

#if WANT_SOCKET
#include <sys/socket.h>
from_t mhs_F_SETFL(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, F_SETFL); }
from_t mhs_O_NONBLOCK(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, O_NONBLOCK); }
from_t mhs_SOL_SOCKET(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, SOL_SOCKET); }
from_t mhs_SO_DEBUG(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, SO_DEBUG); }
from_t mhs_SO_ERROR(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, SO_ERROR); }
from_t mhs_SO_REUSEADDR(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, SO_REUSEADDR); }
from_t mhs_SO_TYPE(struct engine *eng, int s) { return mhs_from_Int(eng, s, 0, SO_TYPE); }
from_t mhs_accept(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, accept(mhs_to_Int(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Ptr(eng, s, 2))); }
from_t mhs_bind(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, bind(mhs_to_Int(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Int(eng, s, 2))); }
from_t mhs_close(struct engine *eng, int s) { return mhs_from_Int(eng, s, 1, close(mhs_to_Int(eng, s, 0))); }
from_t mhs_connect(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, connect(mhs_to_Int(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Int(eng, s, 2))); }
from_t mhs_fcntl(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, fcntl(mhs_to_Int(eng, s, 0), mhs_to_Int(eng, s, 1), mhs_to_Int(eng, s, 2))); }
from_t mhs_getsockopt(struct engine *eng, int s) { return mhs_from_Int(eng, s, 5, getsockopt(mhs_to_Int(eng, s, 0), mhs_to_Int(eng, s, 1), mhs_to_Int(eng, s, 2), mhs_to_Ptr(eng, s, 3), mhs_to_Ptr(eng, s, 4))); }
from_t mhs_listen(struct engine *eng, int s) { return mhs_from_Int(eng, s, 2, listen(mhs_to_Int(eng, s, 0), mhs_to_Int(eng, s, 1))); }
from_t mhs_recv(struct engine *eng, int s) { return mhs_from_Int(eng, s, 4, recv(mhs_to_Int(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Word(eng, s, 2), mhs_to_Int(eng, s, 3))); }
from_t mhs_send(struct engine *eng, int s) { return mhs_from_Int(eng, s, 4, send(mhs_to_Int(eng, s, 0), mhs_to_Ptr(eng, s, 1), mhs_to_Word(eng, s, 2), mhs_to_Int(eng, s, 3))); }
from_t mhs_setsockopt(struct engine *eng, int s) { return mhs_from_Int(eng, s, 5, setsockopt(mhs_to_Int(eng, s, 0), mhs_to_Int(eng, s, 1), mhs_to_Int(eng, s, 2), mhs_to_Ptr(eng, s, 3), mhs_to_Int(eng, s, 4))); }
from_t mhs_socket(struct engine *eng, int s) { return mhs_from_Int(eng, s, 3, socket(mhs_to_Int(eng, s, 0), mhs_to_Int(eng, s, 1), mhs_to_Int(eng, s, 2))); }
#endif  /* WANT_SOCKET */

const struct ffi_entry ffi_table[] = {
  { "GETRAW", 0, mhs_GETRAW},
  { "GETTIMEMICRO", 0, mhs_GETTIMEMICRO},
  { "GETBOOTTIMEMICRO", 0, mhs_GETBOOTTIMEMICRO},
#if WANT_MATH
#if WANT_FLOAT64
  { "acos",   1, mhs_acos,   "dd",  (HsFunPtr)acos},
  { "asin",   1, mhs_asin,   "dd",  (HsFunPtr)asin},
  { "atan",   1, mhs_atan,   "dd",  (HsFunPtr)atan},
  { "atan2",  2, mhs_atan2,  "ddd", (HsFunPtr)atan2},
  { "cos",    1, mhs_cos,    "dd",  (HsFunPtr)cos},
  { "exp",    1, mhs_exp,    "dd",  (HsFunPtr)exp},
  { "log",    1, mhs_log,    "dd",  (HsFunPtr)log},
  { "sin",    1, mhs_sin,    "dd",  (HsFunPtr)sin},
  { "sqrt",   1, mhs_sqrt,   "dd",  (HsFunPtr)sqrt},
  { "tan",    1, mhs_tan,    "dd",  (HsFunPtr)tan},
  { "scalbn", 2, mhs_scalbn, "ddi", (HsFunPtr)scalbn},
  { "pow",    2, mhs_pow,    "ddd", (HsFunPtr)pow},
#endif  /* WANT_FLOAT64 */
#if WANT_FLOAT32
  { "acosf",   1, mhs_acosf,   "ff",  (HsFunPtr)acosf},
  { "asinf",   1, mhs_asinf,   "ff",  (HsFunPtr)asinf},
  { "atanf",   1, mhs_atanf,   "ff",  (HsFunPtr)atanf},
  { "atan2f",  2, mhs_atan2f,  "fff", (HsFunPtr)atan2f},
  { "cosf",    1, mhs_cosf,    "ff",  (HsFunPtr)cosf},
  { "expf",    1, mhs_expf,    "ff",  (HsFunPtr)expf},
  { "logf",    1, mhs_logf,    "ff",  (HsFunPtr)logf},
  { "sinf",    1, mhs_sinf,    "ff",  (HsFunPtr)sinf},
  { "sqrtf",   1, mhs_sqrtf,   "ff",  (HsFunPtr)sqrtf},
  { "tanf",    1, mhs_tanf,    "ff",  (HsFunPtr)tanf},
  { "scalbnf", 2, mhs_scalbnf, "ffi", (HsFunPtr)scalbnf},
  { "powf",    2, mhs_powf,    "fff", (HsFunPtr)powf},
#endif  /* WANT_FLOAT32 */
#endif  /* WANT_MATH */
#if WANT_FLOAT64
  { "poke_flt64", 2, mhs_poke_flt64, "vpd", (HsFunPtr)poke_flt64 },
  { "peek_flt64", 1, mhs_peek_flt64, "dp",  (HsFunPtr)peek_flt64 },
#endif  /* WANT_FLOAT64 */
#if WANT_FLOAT32
  { "poke_flt32", 2, mhs_poke_flt32, "vpf", (HsFunPtr)poke_flt32 },
  { "peek_flt32", 1, mhs_peek_flt32, "fp",  (HsFunPtr)peek_flt32 },
#endif  /* WANT_FLOAT32 */

#if defined(__EMSCRIPTEN__)
  { "js_debug", 1, mhs_js_debug},
  { "js_eval_run", 1, mhs_js_eval_run},
  { "js_eval_call", 1, mhs_js_eval_call},
  { "js_set_haskellCallback", 1, mhs_js_set_haskellCallback},
#endif

#if WANT_STDIO
  { "add_FILE", 1, mhs_add_FILE},
  { "putchar", 1, mhs_putchar},
  { "fopen", 2, mhs_fopen},
  { "tmpname", 2, mhs_tmpname},
  { "remove", 1, mhs_remove},
  { "system", 1, mhs_system},
#endif  /* WANT_STDIO */
#if WANT_FD
  { "add_fd", 1, mhs_add_fd},
  { "open", 3, mhs_open},
#endif  /* WANT_FD */
#if WANT_BUF
  { "add_buf", 2, mhs_add_buf},
#endif  /* WANT_BUF */
#if WANT_CRLF
  { "add_crlf", 1, mhs_add_crlf},
#endif  /* WANT_CRLF */
#if WANT_UTF8
  { "add_utf8", 1, mhs_add_utf8},
#endif  /* WANT_UTF8 */
#if WANT_BASE64
  { "add_base64_encoder", 1, mhs_add_base64_encoder},
  { "add_base64_decoder", 1, mhs_add_base64_decoder},
#endif  /* WANT_BASE64 */
  { "closeb", 1, mhs_closeb},
  { "&closeb", 0, mhs_addr_closeb},
  { "add_closeable", 1, mhs_rt_ffi_add_closeable},
  { "closeb_inner", 1, mhs_rt_ffi_closeb_inner},
  { "flushb", 1, mhs_flushb},
  { "getb", 1, mhs_getb},
  { "putb", 2, mhs_putb},
  { "ungetb", 2, mhs_ungetb},
  { "openb_wr_mem", 0, mhs_openwrmem},
  { "openb_rd_mem", 2, mhs_openrdmem},
  { "get_mem", 3, mhs_getmem},
  { "readb", 3, mhs_readb},
  { "writeb", 3, mhs_writeb},
  { "isattyb", 1, mhs_isattyb},
  { "bfile_fd", 1, mhs_bfile_fd},
  { "bfile_is_text", 1, mhs_bfile_is_text},
#if WANT_INT64
  { "filesizeb", 1, mhs_filesizeb},
  { "setfilesizeb", 2, mhs_setfilesizeb},
  { "seekb", 3, mhs_seekb},
#endif  /* WANT_INT64 */

#if WANT_MD5
  { "md5Array", 3, mhs_md5Array},
  { "md5BFILE", 2, mhs_md5BFILE},
  { "md5String", 2, mhs_md5String},
#endif  /* WANT_MD5 */

#if WANT_LZ77
  { "add_lz77_compressor", 1, mhs_add_lz77_compressor},
  { "add_lz77_decompressor", 1, mhs_add_lz77_decompressor},
  { "lz77c", 3, mhs_lz77c},
#endif  /* WANT_LZ77 */

#if WANT_LZMA
  { "add_lzma_compressor", 1, mhs_add_lzma_compressor},
  { "add_lzma_decompressor", 1, mhs_add_lzma_decompressor},
#endif  /* WANT_LZ77 */

#if WANT_RLE
  { "add_rle_compressor", 1, mhs_add_rle_compressor},
  { "add_rle_decompressor", 1, mhs_add_rle_decompressor},
#endif  /* WANT_RLE */

#if WANT_BWT
  { "add_bwt_compressor", 1, mhs_add_bwt_compressor},
  { "add_bwt_decompressor", 1, mhs_add_bwt_decompressor},
#endif  /* WANT_RLE */

  { "calloc", 2, mhs_calloc},
  { "realloc", 2, mhs_realloc},
  { "free", 1, mhs_free},
  { "free_bytes", 2, mhs_rt_ffi_free_bytes},
  { "&free", 0, mhs_addr_free},
  { "iswindows",    0, mhs_iswindows,    "I",    (HsFunPtr)iswindows},
  { "ismacos",      0, mhs_ismacos,      "I",    (HsFunPtr)ismacos},
  { "islinux",      0, mhs_islinux,      "I",    (HsFunPtr)islinux},
  { "ismingw",      0, mhs_ismingw,      "I",    (HsFunPtr)ismingw},
  { "wantOverflow", 0, mhs_wantOverflow, "I",    (HsFunPtr)wantOverflow},
  { "malloc",       1, mhs_malloc},
  { "memcpy",       3, mhs_memcpy,       "vppI", (HsFunPtr)memcpy},
  { "memmove",      3, mhs_memmove,      "vppI", (HsFunPtr)memmove},
  { "memset",       3, mhs_memset,       "vpiI", (HsFunPtr)memset},
  { "strlen",       1, mhs_strlen,       "Ip",   (HsFunPtr)strlen},
  { "strcpy",       2, mhs_strcpy,       "vpp",  (HsFunPtr)strcpy},
  { "peekPtr",      1, mhs_peekPtr,      "pp",   (HsFunPtr)peekPtr},
  { "peekWord",     1, mhs_peekWord,     "Ip",   (HsFunPtr)peekWord},
  { "pokePtr",      2, mhs_pokePtr,      "vpp",  (HsFunPtr)pokePtr},
  { "pokeWord",     2, mhs_pokeWord,     "vpI",  (HsFunPtr)pokeWord},

  { "peek_uint8",   1, mhs_peek_uint8,   "Ip",   (HsFunPtr)peek_uint8},
  { "poke_uint8",   2, mhs_poke_uint8,   "vpI",  (HsFunPtr)poke_uint8},
  { "peek_uint16",  1, mhs_peek_uint16,  "Ip",   (HsFunPtr)peek_uint16},
  { "poke_uint16",  2, mhs_poke_uint16,  "vpI",  (HsFunPtr)poke_uint16},
  { "peek_uint32",  1, mhs_peek_uint32,  "Ip",   (HsFunPtr)peek_uint32},
  { "poke_uint32",  2, mhs_poke_uint32,  "vpI",  (HsFunPtr)poke_uint32},
#if WANT_INT64
  { "peek_uint64",  1, mhs_peek_uint64,  "Lp",   (HsFunPtr)peek_uint64},
  { "poke_uint64",  2, mhs_poke_uint64,  "vpL",  (HsFunPtr)poke_uint64},
#endif  /* WANT_INT64 */
  { "peek_uint",    1, mhs_peek_uint,    "Ip",   (HsFunPtr)peek_uint},
  { "poke_uint",    2, mhs_poke_uint,    "vpI",  (HsFunPtr)poke_uint},

  { "peek_int8",    1, mhs_peek_int8,    "Ip",   (HsFunPtr)peek_int8},
  { "poke_int8",    2, mhs_poke_int8,    "vpI",  (HsFunPtr)poke_int8},
  { "peek_int16",   1, mhs_peek_int16,   "Ip",   (HsFunPtr)peek_int16},
  { "poke_int16",   2, mhs_poke_int16,   "vpI",  (HsFunPtr)poke_int16},
  { "peek_int32",   1, mhs_peek_int32,   "Ip",   (HsFunPtr)peek_int32},
  { "poke_int32",   2, mhs_poke_int32,   "vpI",  (HsFunPtr)poke_int32},
#if WANT_INT64
  { "peek_int64",   1, mhs_peek_int64,   "Lp",   (HsFunPtr)peek_int64},
  { "poke_int64",   2, mhs_poke_int64,   "vpL",  (HsFunPtr)poke_int64},
#endif  /* WANT_INT64 */
  { "peek_int",     1, mhs_peek_int,     "Ip",   (HsFunPtr)peek_int},
  { "poke_int",     2, mhs_poke_int,     "vpI",  (HsFunPtr)poke_int},
  { "peek_char",    1, mhs_peek_char,    "Ip",   (HsFunPtr)peek_char},
  { "poke_char",    2, mhs_poke_char,    "vpI",  (HsFunPtr)poke_char},
  { "peek_schar",   1, mhs_peek_schar,   "Ip",   (HsFunPtr)peek_schar},
  { "poke_schar",   2, mhs_poke_schar,   "vpI",  (HsFunPtr)poke_schar},
  { "peek_uchar",   1, mhs_peek_uchar,   "Ip",   (HsFunPtr)peek_uchar},
  { "poke_uchar",   2, mhs_poke_uchar,   "vpI",  (HsFunPtr)poke_uchar},
  { "peek_short",   1, mhs_peek_short,   "Ip",   (HsFunPtr)peek_short},
  { "poke_short",   2, mhs_poke_short,   "vpI",  (HsFunPtr)poke_short},
  { "peek_ushort",  1, mhs_peek_ushort,  "Ip",   (HsFunPtr)peek_ushort},
  { "poke_ushort",  2, mhs_poke_ushort,  "vpI",  (HsFunPtr)poke_ushort},
#if WANT_INT64
  { "peek_llong",   1, mhs_peek_llong,   "Lp",   (HsFunPtr)peek_llong},
  { "poke_llong",   2, mhs_poke_llong,   "vpL",  (HsFunPtr)poke_llong},
  { "peek_ullong",  1, mhs_peek_ullong,  "Lp",   (HsFunPtr)peek_ullong},
  { "poke_ullong",  2, mhs_poke_ullong,  "vpL",  (HsFunPtr)poke_ullong},
#else
  { "peek_llong",   1, mhs_peek_llong},
  { "poke_llong",   2, mhs_poke_llong},
  { "peek_ullong",  1, mhs_peek_ullong},
  { "poke_ullong",  2, mhs_poke_ullong},
#endif
  { "peek_long",    1, mhs_peek_long,    "Ip",   (HsFunPtr)peek_long},
  { "peek_ulong",   1, mhs_peek_ulong,   "Ip",   (HsFunPtr)peek_ulong},
  { "peek_size_t",  1, mhs_peek_size_t,  "Ip",   (HsFunPtr)peek_size_t},
  { "poke_long",    2, mhs_poke_long,    "vpI",  (HsFunPtr)poke_long},
  { "poke_ulong",   2, mhs_poke_ulong,   "vpI",  (HsFunPtr)poke_ulong},
  { "poke_size_t",  2, mhs_poke_size_t,  "vpI",  (HsFunPtr)poke_size_t},
  { "peek_wchar",   1, mhs_peek_wchar,   "Ip",   (HsFunPtr)peek_wchar},
  { "poke_wchar",   2, mhs_poke_wchar,   "vpI",  (HsFunPtr)poke_wchar},
  { "peek_useconds",  1, mhs_peek_useconds,  "Ip",  (HsFunPtr)peek_useconds},
  { "poke_useconds",  2, mhs_poke_useconds,  "vpI", (HsFunPtr)poke_useconds},
  { "peek_suseconds", 1, mhs_peek_suseconds, "Ip",  (HsFunPtr)peek_suseconds},
  { "poke_suseconds", 2, mhs_poke_suseconds, "vpI", (HsFunPtr)poke_suseconds},
  { "sizeof_char", 0, mhs_sizeof_char},
  { "sizeof_short", 0, mhs_sizeof_short},
  { "sizeof_int", 0, mhs_sizeof_int},
  { "sizeof_llong", 0, mhs_sizeof_llong},
  { "sizeof_long", 0, mhs_sizeof_long},
  { "sizeof_size_t", 0, mhs_sizeof_size_t},
  { "sizeof_wchar", 0, mhs_sizeof_wchar},
  { "sizeof_useconds", 0, mhs_sizeof_useconds},
  { "sizeof_suseconds", 0, mhs_sizeof_suseconds},
#if WANT_DIR
  { "c_d_name", 1, mhs_c_d_name},
  { "closedir", 1, mhs_closedir},
  { "opendir", 1, mhs_opendir},
  { "readdir", 1, mhs_readdir},
  { "chdir", 1, mhs_chdir},
  { "mkdir", 2, mhs_mkdir},
  { "getcwd", 2, mhs_getcwd},
  { "set_permissions", 2, mhs_set_permissions},
  { "get_permissions", 1, mhs_get_permissions},
  { "get_file_size", 1, mhs_get_file_size},
  { "rmdir", 1, mhs_rmdir},
  { "rename_path", 3, mhs_rename_path},
  { "canon_path", 1, mhs_canon_path},
  { "is_symlink", 1, mhs_is_symlink},
#endif  /* WANT_DIR */
#if WANT_FILE_TIME
  { "get_file_mtime", 1, mhs_get_file_mtime},
  { "get_file_atime", 1, mhs_get_file_atime},
#endif  /* WANT_FILE_TIME */
  { "getcpu", 2, mhs_getcpu},
  { "want_gmp", 0, mhs_want_gmp},
  { "want_imath", 0, mhs_want_imath},
  { "has_asm", 0, mhs_has_asm},
#if WANT_GMP || WANT_IMATH
  { "new_mpz", 0, mhs_new_mpz},
  { "mpz_abs", 2, mhs_mpz_abs},
  { "mpz_add", 3, mhs_mpz_add},
  { "mpz_and", 3, mhs_mpz_and},
  { "mpz_cmp", 2, mhs_mpz_cmp},
  { "mpz_gcd", 3, mhs_mpz_gcd},
#if WANT_FLOAT64
  { "mpz_get_d", 1, mhs_mpz_get_d},
#endif  /* WANT_FLOAT64 */
  { "mpz_get_si", 1, mhs_mpz_get_si},
  { "mpz_init_set_si", 2, mhs_mpz_init_set_si},
  { "mpz_init_set_ui", 2, mhs_mpz_init_set_ui},
  { "mpz_ior", 3, mhs_mpz_ior},
  { "mpz_mul", 3, mhs_mpz_mul},
  { "mpz_mul_2exp", 3, mhs_mpz_mul_2exp},
  { "mpz_neg", 2, mhs_mpz_neg},
  { "mpz_popcount", 1, mhs_mpz_popcount},
  { "mpz_sub", 3, mhs_mpz_sub},
  { "mpz_fdiv_q", 3, mhs_mpz_fdiv_q},
  { "mpz_fdiv_r", 3, mhs_mpz_fdiv_r},
  { "mpz_fdiv_qr", 4, mhs_mpz_fdiv_qr},
  { "mpz_fdiv_q_2exp", 3, mhs_mpz_fdiv_q_2exp},
  { "mpz_tdiv_q", 3, mhs_mpz_tdiv_q},
  { "mpz_tdiv_r", 3, mhs_mpz_tdiv_r},
  { "mpz_tdiv_qr", 4, mhs_mpz_tdiv_qr},
  { "mpz_tstbit", 2, mhs_mpz_tstbit},
  { "mpz_xor", 3, mhs_mpz_xor},
#if WANT_FLOAT32
  { "mpz_get_f", 1, mhs_mpz_get_f},
#endif  /* WANT_FLOAT32 */
#if WANT_INT64
  { "mpz_init_set_si64", 2, mhs_mpz_init_set_si64},
  { "mpz_init_set_ui64", 2, mhs_mpz_init_set_ui64},
  { "mpz_get_si64", 1, mhs_mpz_get_si64},
#endif  /* WANT_INT64 */
  { "mpz_log2", 1, mhs_mpz_log2},
#endif  /* WANT_GMP || WANT_IMATH */
#if WANT_TIME
  { "gettimeofday", 2, mhs_gettimeofday},
#endif
#if WANT_ERRNO
  { "E2BIG", 0, mhs_E2BIG},
  { "EACCES", 0, mhs_EACCES},
  { "EADDRINUSE", 0, mhs_EADDRINUSE},
  { "EADDRNOTAVAIL", 0, mhs_EADDRNOTAVAIL},
  { "EADV", 0, mhs_EADV},
  { "EAFNOSUPPORT", 0, mhs_EAFNOSUPPORT},
  { "EAGAIN", 0, mhs_EAGAIN},
  { "EALREADY", 0, mhs_EALREADY},
  { "EBADF", 0, mhs_EBADF},
  { "EBADMSG", 0, mhs_EBADMSG},
  { "EBADRPC", 0, mhs_EBADRPC},
  { "EBUSY", 0, mhs_EBUSY},
  { "ECHILD", 0, mhs_ECHILD},
  { "ECOMM", 0, mhs_ECOMM},
  { "ECONNABORTED", 0, mhs_ECONNABORTED},
  { "ECONNREFUSED", 0, mhs_ECONNREFUSED},
  { "ECONNRESET", 0, mhs_ECONNRESET},
  { "EDEADLK", 0, mhs_EDEADLK},
  { "EDESTADDRREQ", 0, mhs_EDESTADDRREQ},
  { "EDIRTY", 0, mhs_EDIRTY},
  { "EDOM", 0, mhs_EDOM},
  { "EDQUOT", 0, mhs_EDQUOT},
  { "EEXIST", 0, mhs_EEXIST},
  { "EFAULT", 0, mhs_EFAULT},
  { "EFBIG", 0, mhs_EFBIG},
  { "EFTYPE", 0, mhs_EFTYPE},
  { "EHOSTDOWN", 0, mhs_EHOSTDOWN},
  { "EHOSTUNREACH", 0, mhs_EHOSTUNREACH},
  { "EIDRM", 0, mhs_EIDRM},
  { "EILSEQ", 0, mhs_EILSEQ},
  { "EINPROGRESS", 0, mhs_EINPROGRESS},
  { "EINTR", 0, mhs_EINTR},
  { "EINVAL", 0, mhs_EINVAL},
  { "EIO", 0, mhs_EIO},
  { "EISCONN", 0, mhs_EISCONN},
  { "EISDIR", 0, mhs_EISDIR},
  { "ELOOP", 0, mhs_ELOOP},
  { "EMFILE", 0, mhs_EMFILE},
  { "EMLINK", 0, mhs_EMLINK},
  { "EMSGSIZE", 0, mhs_EMSGSIZE},
  { "EMULTIHOP", 0, mhs_EMULTIHOP},
  { "ENAMETOOLONG", 0, mhs_ENAMETOOLONG},
  { "ENETDOWN", 0, mhs_ENETDOWN},
  { "ENETRESET", 0, mhs_ENETRESET},
  { "ENETUNREACH", 0, mhs_ENETUNREACH},
  { "ENFILE", 0, mhs_ENFILE},
  { "ENOBUFS", 0, mhs_ENOBUFS},
  { "ENODATA", 0, mhs_ENODATA},
  { "ENODEV", 0, mhs_ENODEV},
  { "ENOENT", 0, mhs_ENOENT},
  { "ENOEXEC", 0, mhs_ENOEXEC},
  { "ENOLCK", 0, mhs_ENOLCK},
  { "ENOLINK", 0, mhs_ENOLINK},
  { "ENOMEM", 0, mhs_ENOMEM},
  { "ENOMSG", 0, mhs_ENOMSG},
  { "ENONET", 0, mhs_ENONET},
  { "ENOPROTOOPT", 0, mhs_ENOPROTOOPT},
  { "ENOSPC", 0, mhs_ENOSPC},
  { "ENOSR", 0, mhs_ENOSR},
  { "ENOSTR", 0, mhs_ENOSTR},
  { "ENOSYS", 0, mhs_ENOSYS},
  { "ENOTBLK", 0, mhs_ENOTBLK},
  { "ENOTCONN", 0, mhs_ENOTCONN},
  { "ENOTDIR", 0, mhs_ENOTDIR},
  { "ENOTEMPTY", 0, mhs_ENOTEMPTY},
  { "ENOTSOCK", 0, mhs_ENOTSOCK},
  { "ENOTSUP", 0, mhs_ENOTSUP},
  { "ENOTTY", 0, mhs_ENOTTY},
  { "ENXIO", 0, mhs_ENXIO},
  { "EOPNOTSUPP", 0, mhs_EOPNOTSUPP},
  { "EPERM", 0, mhs_EPERM},
  { "EPFNOSUPPORT", 0, mhs_EPFNOSUPPORT},
  { "EPIPE", 0, mhs_EPIPE},
  { "EPROCLIM", 0, mhs_EPROCLIM},
  { "EPROCUNAVAIL", 0, mhs_EPROCUNAVAIL},
  { "EPROGMISMATCH", 0, mhs_EPROGMISMATCH},
  { "EPROGUNAVAIL", 0, mhs_EPROGUNAVAIL},
  { "EPROTO", 0, mhs_EPROTO},
  { "EPROTONOSUPPORT", 0, mhs_EPROTONOSUPPORT},
  { "EPROTOTYPE", 0, mhs_EPROTOTYPE},
  { "ERANGE", 0, mhs_ERANGE},
  { "EREMCHG", 0, mhs_EREMCHG},
  { "EREMOTE", 0, mhs_EREMOTE},
  { "EROFS", 0, mhs_EROFS},
  { "ERPCMISMATCH", 0, mhs_ERPCMISMATCH},
  { "ERREMOTE", 0, mhs_ERREMOTE},
  { "ESHUTDOWN", 0, mhs_ESHUTDOWN},
  { "ESOCKTNOSUPPORT", 0, mhs_ESOCKTNOSUPPORT},
  { "ESPIPE", 0, mhs_ESPIPE},
  { "ESRCH", 0, mhs_ESRCH},
  { "ESRMNT", 0, mhs_ESRMNT},
  { "ESTALE", 0, mhs_ESTALE},
  { "ETIME", 0, mhs_ETIME},
  { "ETIMEDOUT", 0, mhs_ETIMEDOUT},
  { "ETOOMANYREFS", 0, mhs_ETOOMANYREFS},
  { "ETXTBSY", 0, mhs_ETXTBSY},
  { "EUSERS", 0, mhs_EUSERS},
  { "EWOULDBLOCK", 0, mhs_EWOULDBLOCK},
  { "EXDEV", 0, mhs_EXDEV},
  { "&errno", 0, mhs_addr_errno},
  { "strerror_r", 3, mhs_strerror_r},
#endif
  { "get_executable_path", 0, mhs_get_executable_path},
#if WANT_ENV
  { "getenv", 1, mhs_getenv},
  { "environ", 0, mhs_environ},
  { "unsetenv", 1, mhs_unsetenv},
  { "setenv", 3, mhs_setenv},
#endif  /* WANT_ENV */
#if WANT_SOCKET
  { "F_SETFL", 0, mhs_F_SETFL},
  { "O_NONBLOCK", 0, mhs_O_NONBLOCK},
  { "SOL_SOCKET", 0, mhs_SOL_SOCKET},
  { "SO_DEBUG", 0, mhs_SO_DEBUG},
  { "SO_ERROR", 0, mhs_SO_ERROR},
  { "SO_REUSEADDR", 0, mhs_SO_REUSEADDR},
  { "SO_TYPE", 0, mhs_SO_TYPE},
  { "accept", 3, mhs_accept},
  { "bind", 3, mhs_bind},
  { "close", 1, mhs_close},
  { "connect", 3, mhs_connect},
  { "fcntl", 3, mhs_fcntl},
  { "getsockopt", 5, mhs_getsockopt},
  { "listen", 2, mhs_listen},
  { "recv", 4, mhs_recv},
  { "send", 4, mhs_send},
  { "setsockopt", 5, mhs_setsockopt},
  { "socket", 3, mhs_socket},
#endif  /* WANT_SOCKET */
  { 0,0 }
};

const int num_ffi = sizeof(ffi_table) / sizeof(ffi_table[0]);



/*******************************/
/* HsFFI.h API */

/* Create the engine, like mhs_init(), but with the +RTS flags decoded and removed from the arguments. */
void
hs_init(int *argc, char **argv[])
{
  struct engine_params params = default_engine_params;
  size_t file_size;

  if (get_glob_engine())
    return;                     /* hs_init() may be called more than once */
#if WANT_ARGS
  if (argc && argv) {
    struct main_flags mf = { 0, 0, 0 };  /* these flags are only for mhs_main */
    *argc = decode_args(*argc, *argv, &params, &mf);
  }
#endif
  if (!new_engine(&params, open_code(0, &file_size)))
    FATAL("hs_init: no code");
}

void
hs_exit(void)
{
  extern void _exit(int);       /* XXX why do we need this */
  _exit(0);
}

void
hs_set_argv(int argc, char *argv[])
{
  FATAL("hs_set_argv not implemented");
}

void
hs_perform_gc(void)
{
  struct engine *eng = current_engine();
  if (!eng)
    FATAL("hs_perform_gc: no engine");
#if WANT_THREADS
  if (ffi_on_other_thread(eng)) {
    struct ffi_cb cb;
    cb.cb_kind = CB_GC;
    ffi_submit_cb(eng, &cb);
    return;
  }
#endif
  gc(eng);
}

void
hs_free_stable_ptr(void *sp)
{
#if WANT_ENGINES
  uvalue_t usp = (uvalue_t)sp;
  engine_id_t eid = SP_ENG_ID(usp);
  struct engine *eng = get_this_engine();
  if (eng && eng->id == eid) {
    if (ffi_on_other_thread(eng)) {
      ffi_submit_free_sp(eng, usp);
      return;
    }
    free_stableptr(eng, usp);
    return;
  }
  init_runtime_once();
  mtx_lock(&runtime_mtx);
  struct engine_entry *ee = registry_lookup(eid);
  eng = ee ? ee->ee_eng : 0;
  if (!eng) {
    /* Owning engine has already exited; its StablePtr table is gone. */
    mtx_unlock(&runtime_mtx);
    return;
  }
  if (!ffi_on_other_thread(eng)) {
    mtx_unlock(&runtime_mtx);
    free_stableptr(eng, usp);
    return;
  }
  ffi_submit_free_sp_ex(eng, usp, true);
#else  /* !WANT_ENGINES */
  struct engine *eng = current_engine();
  if (!eng)
    FATAL("hs_free_stable_ptr: no engine");
#if WANT_THREADS
  if (ffi_on_other_thread(eng)) {
    ffi_submit_free_sp(eng, (uvalue_t)sp);
    return;
  }
#endif
  free_stableptr(eng, (uvalue_t)sp);
#endif  /* !WANT_ENGINES */
}

void
hs_free_fun_ptr(HsFunPtr fp)
{
  FATAL("hs_free_fun_ptr not implemented");
}
