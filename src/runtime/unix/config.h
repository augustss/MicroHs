/* Copyright 2025-2026 Lennart Augustsson
 * See LICENSE file for full license.
 */

/*
 * Various platform specific configuration.
 */

/*
 * Include stdio functions.
 * Without this none of the file I/O in System.IO is available.
 */
#define WANT_STDIO 1

/*
 * Include file descriptor functions.
 * Without this none of the file I/O in System.IO is available.
 */
#define WANT_FD 1

/*
 * Include ops for floating point arithmetic.
 * Without this +,-,* etc will not be available for the Float type.
 */
#define WANT_FLOAT32 1

/*
 * Include ops for floating point arithmetic.
 * Without this +,-,* etc will not be available for the Double type.
 * Using this on a 32 bit platform will make cells be 12 bytes instead of 8,
 */
#define WANT_FLOAT64 1

/*
 * Include <math.h>
 * Without this exp,sin,sqrt etc will not be available.
 */
#define WANT_MATH 1

/*
 * Include ops for 64 bit integer arithmetic.
 * Using this on a 32 bit platform will make cells be 12 bytes instead of 8.
 * On 64 bit platforms there is always 64 bit arithmetic.
 */
#define WANT_INT64 1

/*
 * Include MD5 checksumming code
 */
#define WANT_MD5 1

/*
 * Include profiling code
 */
#define WANT_TICK 1

/*
 * Include directory manipulation
 */
#define WANT_DIR 1

/*
 * Include file modification and access times
 */
#define WANT_FILE_TIME 1

/*
 * Include time_t type
 */
#define WANT_TIME 1

/*
 * We want a signal handler for SIGINT.
 */
#define WANT_SIGINT 1

/*
 * Symbolic names for tag when things go wrong.
 */
#define WANT_TAGNAMES 1

/*
 * errno related stuff
 */
#define WANT_ERRNO 1

/*
 * Overflow detection in Int and Int64 arithmetic.
 * It is off, so they wrap around, as in GHC.  Data.Hashable relies on that.
 */
#if !defined(WANT_OVERFLOW)
#define WANT_OVERFLOW 0
#endif

/*
 * Enable non-blocking IO polling.
 */
#define WANT_IO_POLL 1

/*
 * Include socket() & co
 */
#define WANT_SOCKET 1

/*
 * Call foreign imports that are marked safe on other OS threads,
 * so the Haskell threads keep running while the C function does.
 * This needs <threads.h> (or the replacement c11threads.h) and pthreads.
 * Emscripten uses this configuration too, and has no threads by default.
 */
#if !defined(WANT_THREADS)
#if defined(__EMSCRIPTEN__)
#define WANT_THREADS 0
#else
#define WANT_THREADS 1
#endif
#endif

/*
 * Use GMP for bignums
 */
#if !defined(WANT_GMP)
#define WANT_GMP 0
#endif

/*
 * Use imath for bignums, unless GMP is used.
 * With -DWANT_IMATH=0 (and no GMP) Integer is implemented in Haskell.
 */
#if !defined(WANT_IMATH)
#if WANT_GMP
#define WANT_IMATH 0
#else
#define WANT_IMATH 1
#endif
#endif

/*
 * Use assembly evaluator when available (e.g., ARM64, standard build config).
 */
#if !defined(WANT_ASM)
#define WANT_ASM 1
#endif

/*
 * Include the sampler for hot function nodes (+RTS -S).
 * It costs nothing when it is not used.
 */
#if !defined(WANT_SAMPLE)
#define WANT_SAMPLE 1
#endif

/*
 * Use CPU counters.
 * Only available on:
 *  - MacOS with M4 CPU
 *  - Linux with supported CPUs (e.g., x86_64)
 */
#define WANT_KPERF 0

/*
 * This is the character used for comma-separation in printf.
 * Defaults to "'".
 */
/* #define PCOMMA "'" */


/*
 * The ERR/FATAL macros should report an error and stop the engine / exit.
 * If not defined, generic ones will be used.
 */
/* #define ERR(s) */
/* #define ERR1(s,a) */
/* #define FATAL(s) */
/* #define FATAL1(s,a) */

#define GCRED    1              /* do some reductions during GC */
#define INTTABLE 1              /* use fixed table of small INT nodes */
#define SANITY   1              /* do some sanity checks */
#define STACKOVL 1              /* check for stack overflow */

#ifndef __ASSEMBLER__
/******** Utility functions ********/

#include <inttypes.h>
#include <termios.h>
#include <sys/types.h>
#include <unistd.h>
#include <string.h>
#include <strings.h>
#include <stdlib.h>
#include <fcntl.h>
#include <errno.h>
#include <time.h>
#include <sys/time.h>
#include <stdio.h>
#include <locale.h>
#include <limits.h>
#include <stdbool.h>

#if defined(__APPLE__) && defined(__MACH__)   // any Darwin (macOS, iOS, tvOS, watchOS)
  #include <TargetConditionals.h>
  #if TARGET_OS_OSX
    #define ISMACOS 1
  #endif
#endif

#if defined(__linux__)
  #define ISLINUX 1
#endif
#endif  /* !__ASSEMBLER__ */
